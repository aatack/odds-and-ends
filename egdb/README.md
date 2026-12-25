# egdb

A standalone, event-sourced store of entities, values and links, with branches.
It runs on SQLite (`rusqlite` with the `bundled` feature), so a store is one file and needs no server.
An optional HTTP server exposes it, and [`client/`](client) is a TypeScript client with React hooks for it.

## Goals

egdb has an extremely minimal core that the rest is built on and extended from. Its core queries are:

- **Walk** the graph starting from a particular path (paginated).
- **Find** entities matching a condition (paginated).
- **State:** query the current values and links of one or more entities.
- **History:** query the history of an entity, a branch, a group of entities, and so on.
- **Prove** a path from one entity to another.

Every one of them runs at any point in time, on any branch.

The core is two functions, the only ones that read the stored events: **value events** and **link events**. Everything else is written on top of them:

- `value_events` / `link_events`: filter the events of a list of branch ranges (by entity, key, value, link type and author), in sequence order (either way) or entity order, a page at a time. This is history.
- `values` / `links`: the state, rolled up from those events.
- `find`: candidates from value events in entity order, optionally confirmed against the current values. Anything richer (text search, `and`/`or`/`not`) is applied by the caller to what it reads.
- `walk`: a frontier walk from an entity, following link types by the entity's type, bounded by `width` and `depth`. The browser computes the paginated, path-ordered tree from what walks load (see [`client/PARADIGM.md`](client/PARADIGM.md)).
- `prove`: a shortest path from one entity to another along the walk's rules.

Writes, undo and branch bookkeeping are the only other code that touches the tables. Simplicity wins over speed and over features that need their own machinery.

## Model in brief

- **Events.** There are two kinds:
  - A value event sets `(entity, key) = value`. Writing `Value::Null` clears a field.
  - A link event writes the state of `(source, destination, link_type)`. The write API takes a `SortOrder`:
    - `Timestamp`: stored as the event's timestamp in ms.
    - `Explicit(f64)`: stored as is.
    - `Removed`: stored as NULL.
  - The tables keep one nullable `sort REAL` column. Reads sort live links by it.
- **Entities.** There are no create or delete events. An entity exists when it has events. There is no delete or restore: no read hides an entity, whatever its `type`. An index on `(key, value)` serves "entities of type X".
- **Sequence IDs.** Every event has a per-branch sequence ID, and `(branch, seq)` is unique.
- **Current and history tables.**
  - `value_current` and `link_current` hold only the last event per target.
  - When an event is superseded, it moves to `value_history` or `link_history` in the same transaction.
- **Branches.**
  - Each branch has a fixed UUIDv7 id.
  - Each branch has a parent list of `(branch, seq range)` entries. An upper bound freezes that parent.
  - `fork` copies the source's whole stack, frozen.
  - `merge` puts another branch's whole stack, frozen, on top of what the branch has now.
  - `pull` adds one raw range.
  - `set_parents` is rebase.
  - Branches are archived, never deleted.
- **Batch reads.** `values` and `links` take a batch of entity IDs and return results keyed by ID (one SQL query per view layer, IDs passed with `json_each`). `value` is a thin one-entity helper. Who set a value, and when, is in the value events.
- **Merged views.** The parent list is a stack. Per target, the winner is ordered by `(layer, seq)`: a later entry wins, and the branch's own events are on top. Timestamps do not order events. Every read flattens the parent graph first (depth-first expansion; each branch kept once, at its first place, with its greatest range; open ranges chain, frozen ranges do not), loads each layer from the current table (open) or current + history (bounded), and rolls up with one shared function.
- **Undo.** Undo works on one branch, for one author, on batches from the last five minutes. It removes the newest batch and moves the rows it replaced back from history. It refuses when a later event changed a target, or when another branch has a frozen range over the batch. Sequence IDs are never reused.

## Use

```rust
use egdb::{BranchId, Direction, EventOrder, FindQuery, Op, Scope, SortOrder, Store, Value, ValueFilter, WriteBatch};

let mut store = Store::open("notes.db")?;
let main = store.create_branch(BranchId::generate(), &[])?;
store.write(WriteBatch::new(main, "alex", vec![
    Op::set("@index", "text", "Index"),
    Op::link("@index", "note-1", "child", SortOrder::Timestamp),
]))?;
let agent = store.fork(main, "agent sandbox")?;
store.write(WriteBatch::new(agent, "agent", vec![Op::set("note-1", "text", "draft")]))?;
store.merge(main, agent)?;                       // or skip it, or archive the branch
let scope = Scope::branch(main);                  // or Scope::Branch { branch, at: Some(time) }
let children = store.links(&scope, &["@index"], Direction::Outbound, Some(&["child".into()]))?;
store.undo(main, "alex")?;

// Every task, a page at a time.
let tasks = FindQuery { values: [("type".into(), vec![Value::from("task")])].into(), confirm: true, ..Default::default() };
let mut after = None;
loop {
    let page = store.find(&scope, &tasks, after.as_deref(), 1000)?;
    let values = store.values(&scope, &page.ids.iter().map(String::as_str).collect::<Vec<_>>(), None)?;
    match page.next { Some(next) => after = Some(next), None => break }
}

// Who changed note-1, newest first.
let history = store.value_events_page(&scope, &ValueFilter { entities: Some(vec!["note-1".into()]), ..Default::default() },
    EventOrder::SeqDesc, None, 50)?;
```

### Write middleware

Register middleware to transform the ops of every write batch. It runs inside the write transaction: it can change, drop or add ops, or reject the whole batch. See DESIGN.md section 8.1.1.

```rust
use egdb::{Error, Op, WriteContext};

// Stamp who last touched each entity.
store.add_middleware(|ctx: &WriteContext, ops: &mut Vec<Op>| {
    let touched: Vec<String> = ops.iter()
        .filter_map(|op| match op { Op::SetValue { entity, .. } => Some(entity.clone()), _ => None })
        .collect();
    for e in touched {
        ops.push(Op::set(e, "updated_by", ctx.author));
    }
    Ok(())
});

// Reject every write by an agent author.
store.add_middleware(|ctx: &WriteContext, _ops: &mut Vec<Op>| {
    if ctx.author.starts_with("agent-") {
        return Err(Error::Rejected("agents may not write through this handle".into()));
    }
    Ok(())
});
```

## REST API

An optional HTTP wrapper, behind the `server` cargo feature, exposes the store API as 18 JSON endpoints: the two event reads, `values`, `links`, `find`, `walk`, `prove`, `head` (held open for the change feed), writes, undo and branches. The library has no web dependencies without the feature.

```sh
cargo run --release --features server --bin egdb-server -- notes.db --addr 127.0.0.1:7878
```

An embedder can open a `Store`, register middleware, and serve it with `egdb::server::{router, serve}`. Every endpoint, its request and response, and curl examples are in [`API.md`](API.md).

## TypeScript client and demo

- [`client/`](client) is the `egdb-client` npm package: a typed client for the HTTP API, plus a client-side helper (`valueEvents`), and React hooks (`useWalk`, `useWalkViewport`, `useFind`, `useWrite`) over a browser cache with optimistic writes. [`client/PARADIGM.md`](client/PARADIGM.md) explains how it reads a large tree.
- [`demo/`](demo) is an outline app on the hooks, to try them.

## Develop

```sh
cargo test
cargo clippy --all-targets -- -D warnings
cargo fmt

# The server feature and its integration tests:
cargo test --features server
cargo clippy --all-targets --features server -- -D warnings
```
