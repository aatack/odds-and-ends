# egdb architecture

> **Rebuilt.** The reads are now two functions, value events and link events, with `values`, `links`, `find`, `walk` and `prove` built on them (README.md, "Goals"; API.md). The sections here on the log, find, walk and prove describe the design before that rebuild.

This document gives the principles of the store and the reasons for them.
It does not give the implementation. For tables, types and functions, see `DESIGN.md` and the code.
The text uses ASD-STE100 Simplified Technical English.

## 1. Purpose

egdb keeps a graph of entities as a list of events.
Agents and people write to the graph.
Agents work in branches, so that their errors do not damage the main data.
The store must be fast, simple to set up, and safe for many small writes.

## 2. Events are the source of truth

```mermaid
flowchart LR
    W[Write batch] --> E[Events]
    E --> C[Current tables]
    E --> H[History tables]
    C --> R[Reads]
    H -. bounded ranges only .-> R
```

- The store records each change as an event. It does not change data in place.
- Why: events give a full record. Branches, undo and sync all need that record.
- There are only two kinds of event:
  - A **value event** sets one key of one entity.
  - A **link event** sets the state of one link between two entities.
- Why only two: a small model is easy to merge, to sync and to explain.
- One write call is one batch. A batch is one transaction. All of its events are written, or none.

## 2a. Write middleware

- A caller can register middleware that transforms the ops of a batch before the store writes them.
- It runs inside the write transaction, so a batch is still all or nothing: a middleware error rolls the whole batch back.
- Why one transform point: every write goes through one path, so one hook covers them all. There is no second place to change the data.
- Middleware changes ops only. It adds no new kind of event, and it does not touch the current and history tables itself. So the rest of the store is unchanged.
- There is no cost when no middleware is registered. The write path then builds no context and does not touch the ops.

## 3. Entities

- **An entity exists when it has events.** There is no "create" event and no "delete" event.
  - Why: a create event adds an order problem. Two branches could create one entity. Without create events, there is nothing to conflict.
- **Null clears a value.** There is no "clear" event.
  - Why: one rule for all values. A clear is just a value.
- **There is no delete and no restore.** An entity is never hidden from reads.
  - The `type` value names the kind of entity. It is a normal value: it can be null, or never set.
  - Reads of links, `walk`, `prove` and `find` treat an entity with no type like any other.
  - Why: one rule for every read, and no hidden state. A caller that wants to hide some entities filters them itself (for example with `include` in a walk).

## 4. Links

- A link joins a source and a destination with a link type. It carries no other data.
  - Why: data on links makes merges hard. If a link needs data, use an entity.
- Each link has one sort key, a number that can be null.
  - The default key is the timestamp of the event that added the link. New links thus go to the end.
  - A caller can give an explicit number. This puts the link at a chosen place.
  - Null means "removed".
  - Why: one number gives the order, and the "removed" state, in one field. It is the same pattern as "null clears a value".
- A read of links takes the last event for each link, drops removed links, groups them, and sorts them by the key.

## 5. Sequence IDs

- Each branch numbers its own events: 1, 2, 3 and so on.
- The pair (branch, sequence ID) identifies an event everywhere.
- Why: a per-branch counter needs no global lock and no clock. Sequence IDs order events even when clocks are wrong.
- Sequence IDs are never used again, also after an undo.
  - Why: a sync peer must never see two events with one ID.
- Timestamps do not order events. They only give the default sort key of links.

## 6. Branches

### 6.1 Branches are agent sandboxes

- An agent works in its own branch. It can make errors freely.
- After the work, a person does one of these:
  - Merge the branch.
  - Undo some of its work.
  - Do not merge it.
- Branches are archived, never deleted.
  - Why: the record stays complete. An archived branch can be read and restored.
- A branch ID is fixed when the branch is made.
  - Why: a later sync between stores must match branches by ID.

### 6.2 Parent lists and ranges

- A branch has a list of parents. Each entry is a branch and a range of its sequence IDs.
- A range with an upper bound is **frozen**. It never shows new events of that parent.
- A range with no upper bound is **open**. It follows the parent live.
- A branch can take events from any number of other branches.
- Why ranges: a range is a small record. It shows events of another branch without a copy of them.

```mermaid
flowchart BT
    main[main]
    agent[agent branch] -- "main, 1..=40 (frozen)" --> main
    feed[feed branch]
    main -- "feed, 1.. (open)" --> feed
```

### 6.3 Fork, merge, rebase

- **Fork** makes a new branch that sees what its source sees now, frozen.
  - Why frozen: after a fork, the agent must not see new events of the parent. Its work must not change under it.
- **Merge** puts the other branch's work on top of what the target has now.
  - There is no conflict resolution. The data is conflict-free. A stack of layers always gives a valid result.
  - Why: the layer order decides each value. Nothing can be in conflict, so there is nothing to resolve.
  - The merge does not add the other branch's old copy of the target. That copy would hide the target's own later edits.
- **Rebase** changes the parent list. It does not rewrite events.
- **Do not copy events** unless there is a very good reason.
  - Why: copies make two versions of one fact. Ranges show the same events with no copy.
- Fork and merge freeze ranges at the current heads. They record numbers only.

## 7. Flattening the parent graph

Each read first turns the parent graph into one flat list of branches.

```mermaid
flowchart LR
    X[X] --> A[A]
    X --> B[B]
    A --> M[M]
    B --> M
```

The expansion of X is `M, A, M, B, X`. After dedupe, the list is `M, A, B, X`.

The rules:

1. **Expand depth-first, in parent-list order.** For each entry, put the entry's own parents first, then the entry.
   - Thus a branch always comes after its parents.
   - Only open entries expand. A frozen entry gives only that branch's own events.
   - Why: frozen means frozen. A later change to the parent's parents must not appear.
2. **Dedupe by branch.** Each branch stays once, at the place where it **first** appears.
   - Why: a shared base (M above) must stay below every branch that builds on it.
   - Alexander accepted this effect: a branch that is reached low and high stays low.
3. **Take the greatest range.** The branch's range runs from its lowest start to its highest end. An open end beats a frozen end.
   - Why: the dedupe must not lose events that some path shows.
   - Alexander accepted this effect: the range also covers the gaps between appearances.
4. **Cycles are cut.** If the expansion meets a branch that it is already expanding, it stops there.
   - Why: two branches can follow each other live. This is a valid use, not an error.
5. **The branch's own events are last.**

## 8. Layered priority

- The flat list is a stack of layers. The first layer has the lowest priority.
- For each value or link, the winning event has the highest layer. In one layer, the highest sequence ID wins.
- The branch's own events are the top layer. They always win.
- Why: the order is clear and has no dependency on clocks. A later layer is a deliberate choice to override an earlier one.

## 9. Current and history tables

- Each kind of event has a **current** table and a **history** table.
- The current table holds the newest event for each target on each branch. When a new event replaces it, the old row moves to history, in the same transaction.
- Why: normal reads touch only small current tables. History stays complete and can be searched.
- History tables have the same lookups as the current tables, with the sequence ID added.
  - Why: a read of an old range must be as direct as a read of the head.

## 10. Two entry points: value history and link history

```mermaid
flowchart LR
    A[1. Flatten the view into entries] --> B[2. value history / link history]
    B --> C[3. Roll up]
    B -. latest, open range .-> CT[(current)]
    B -. otherwise .-> CH[(current + history)]
```

- **Every read of events goes through two functions: value history and link history** (`history.rs`). Each takes a list of entries (a branch and a range of its sequence IDs), filters (entities or link ends, keys or link types, values, authors) and a `latest` flag, and gives the events of each entry in turn.
- Everything else is written on top: `values`, `links`, `exists`, `find`, `walk`, `prove` and the log turn a branch into its entries (the flattened view, one entry per interval), read history, and roll up. Only writes, undo and branch bookkeeping use SQL directly.
- Why: one place knows the tables and indexes. A new read is a composition, not a new query.
- **`latest`** keeps only the newest event per target in each entry's range. On an open range that is the current table alone; a bounded (frozen) range adds the history rows still newest at its end. Why: most reads only need the winner of each layer, and the current table is small.
- Without `latest`, an entry gives every event in its range: the log and the change feed.
- The history functions choose the index from the filters given (entities or link ends first, then keys). The tests check the query plans.
- The same two functions are public (`Store::value_history`, `Store::link_history`) and HTTP endpoints, with a page cursor `{entry, seq}`.
- The flat view of each branch is kept in memory until a parent list changes.

## 11. Batch reads

- Every low-level read takes a batch of entity IDs and gives the results by ID.
- The store resolves the view once for the call. It sends all IDs in one query for each layer.
- Why: callers often need many entities, for example to show a list. One query for each entity is slow.

## 12. Walk

```mermaid
flowchart TD
    root --> a
    root --> b
    root --> c
    a --> a1
    a --> a2
```

The walk reads `root, a, a1, a2, b, c`, one node at a time.

- **Depth-first, in link order.** Why: this is the reading order of an outline.
- **The entity type decides which links to follow, by link type only.** Each rule names a link type and a direction. Every entity it links to is a child, whatever its type. Rules under `*` apply to every entity, typed or not. Why: a list and a task have different children, so one map gives each kind its own links. Filtering children by their type is the job of `include`, so the walk stays simple.
- **Two questions for each node: "continue?" and "include?".** Why: "continue" stops the walk below a node (depth limits, closed nodes). "Include" only filters the output. A filter must not change where the walk goes.
- **A step limit, and the path of the next node.** Why: a page has a fixed cost. The walk keeps no state between pages. The returned path is all that is necessary to go on from the same place.
- **Every visited node is a step, also when it is not emitted.** Why: a narrow filter on a big tree must return quickly, with few rows and a path to go on.
- **A row is a path and its node.** Why: one entity can be reached by many paths. The path is the identity of the row.
- **No cycles.** A node that is already on the current path is skipped. Why: an entity cannot be its own ancestor. Without this rule, a walk could go on forever.
- **Optional visited set.** It skips an entity that the walk already visited on any path. Why: in a graph with many links, the same subtree would be read many times. The set goes back to the caller with the next path, so pages stay stateless.
- **Read-ahead in batches.** On a miss, the walk loads the needed entities and about two layers below them, in batches. Why: fewer round trips to the database. The read-ahead is limited by the steps left, so a small page does not load the whole graph.
- **Optional cache in the result.** Why: a frontend can show the rows without a second read of the same data.
- **Backward walks.** A walk can go in reverse order, from a path back to the start. Why: a client that shows rows from a point in the middle of the tree must also find the rows above that point, without a walk from the top.

## 12a. Find

- **Find gives a flat list of entities that match a filter on their values.** Why: lists ("all open tasks", "titles with this word") do not follow links.
- **The answer is defined by the roll-up.** The result is what the filter gives on the final values of every entity in the view. Indexes only find candidates; each candidate is rolled up and checked again. Why: an index row can be an overridden or cleared value. Only the roll-up knows the winner.
- **Candidates come from history.** Each indexed term (`Eq`, `In`, ranges, `Prefix`, `Contains`, `NotNull`, `HasLink`) is one value or link history read with `latest`; `And` intersects, `Or` unites. A filter with no indexed term reads the entity dictionary. Why: find needs no SQL of its own.
- **Typed comparisons.** Numbers compare with numbers, text with text. Why: `"10" > 9` has no useful meaning.
- **Keyset pages, sorted by id.** The cursor is the last id returned. Why: no state between pages, like the walk. A page has a bounded cost.
- **Optional order by a value.** The cursor is then the last value and id. Candidates are rolled up and sorted in memory.
- **No new indexes.** Find uses the value indexes that already exist (two gained a column, schema V2 and V3, so checks read the index alone). Why: a full text index costs build time, space and work on each write, and the scan is fast enough at this size (BENCHMARKS.md).
- **Insertion order pages through history in entity order.** Each page reads value or link history by entity from the cursor, a chunk at a time, and stops once the page is full. An exact match reads the value index, which holds its rows by entity; other terms walk the entities in order and check each row; `And` reads only its most selective-looking part and the check applies the rest. Why: a page costs about the same however many entities match (BENCHMARKS.md, "Entity order").
- **Other orders sort in memory.** For ID and value order, candidates are all read, sorted and checked in chunks after the cursor, on every page. Why: simple and correct; their cost grows with the number of candidates, not the page.
- **No planner.** Nothing estimates how common a term is. Why: simpler. A rare term that is not an exact match walks every entity until the page fills, so it costs one scan of the key.

## 12b. Prove

- **Prove answers a walk question.** It takes the same query as `walk` (start path, follow map, `descend`, `include`) and an item, and proves that the walk from the start would emit the item. Why: one query language for "show me the tree" and "is this entity in it", so a permission or scope check cannot drift from what the tree shows.
- **Prove searches from the item up first, then walks down only through what it found.** Phase 1 reverses each follow rule and does a breadth-first search from the item: every ancestor that can reach the item by valid steps, with its distance. Phase 2 is the walk from the start, with the walk's own loader, rules and predicates, cut down to those ancestors (within `max_depth`). Phase 2 starts as soon as phase 1 reaches the start; if it finds no path, phase 1 reads more layers and phase 2 runs again. Why: in a permission graph, the ancestors of one item are few and the descendants of a start are many (an org has thousands of folders), so the start's subtree is never read beyond the paths that lead to the item. The predicates depend on the whole path from the start, so they can only run in the forward phase; phase 1 gives that phase a small graph, and phase 2 makes the answer exactly the walk's.
- **Breadth-first, one batch per layer.** Each backward layer is one batch link read and one batch type read. Why: the round trips are the proof depth, not the number of nodes.
- **The parent's type decides if a link counts.** The follow map is keyed by the upper entity's type, and each rule names a link type and a direction. So each candidate parent's `type` is read before the step is accepted. Why: the same link type (`child`) can mean "grants access" from a folder and nothing from a note.
- **Same reads as everything else.** One view per call, the shared batch reads and the roll-up. Why: branches, frozen views, history and undo are then right with no extra code. A link removed today does not prove access today, but it proves access on a view from before.
- **Unknown is not No.** A node budget can stop the search. It then answers `Unknown`, never a false `NoPath`. Why: a permission check must not deny or grant by accident when it ran out of budget.
- **One search, no strategies.** The old API had Backward, Bidirectional and Walk strategies over a set of roots. Bidirectional and Walk lost when roots had a large fan-out or there were many roots (BENCHMARKS.md, "Prove"), and the backward phase keeps what made Backward fast.

## 13. Undo

- Undo removes the newest batch of one user on one branch. The batch must be less than five minutes old.
- Undo really removes the events. It then puts back the rows that they replaced, from history to current.
  - Why: reads must never need history to find the current state. Compensating events would leave old state in the current tables.
- Undo refuses when:
  - A later event replaced one of the batch's events. Why: a partial undo is hard to explain.
  - Another branch froze a range over the batch. Why: that branch must keep what it saw.
- Events older than five minutes can never be removed.
  - Why: the window keeps undo for quick corrections. Old events stay part of the permanent record.

## 14. Storage

- The store is one SQLite file, embedded in the program.
- Why: no server, simple setup, full transactions, and good indexes for many small reads and writes.

## 14a. HTTP API

- An optional HTTP API wraps the store. It is a minimal subset of the store API (17 JSON endpoints, including the two history entry points), not one per store operation, with no logic of its own. Operations without an endpoint that remain as library helpers (`value`, `exists`, `pull`, …) are composed from the endpoints that remain (see `API.md`). `value_events`, `children` and `parents` were also removed from the library.
- Why a separate cargo feature: the library gains no web dependencies when it is not used. The store itself still needs no server.
- Why thin: the HTTP layer only maps JSON to store calls, so the store stays the one place with the rules.
- The embedder registers write middleware on the store before it serves it, so the HTTP writes go through the same hook.
- The store is not thread safe, so it sits behind one mutex and each call runs on a blocking task.

## 15. Out of scope and pending

- Diffs between branches are out of scope for now.
- Sync between two stores is not built. Fixed branch IDs and per-branch sequence IDs prepare for it.
