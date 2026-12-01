# egdb

A standalone, event-sourced store of entities, values and links, with branches.
It runs on SQLite (`rusqlite` with the `bundled` feature), so a store is one file and needs no server.
An optional HTTP server exposes it, and [`client/`](client) is a TypeScript client with React hooks for it.

The design is in [`DESIGN.md`](DESIGN.md).

## Model in brief

- **Events.** There are two kinds:
  - A value event sets `(entity, key) = value`. Writing `Value::Null` clears a field.
  - A link event writes the state of `(source, destination, link_type)`. The write API takes a `SortOrder`:
    - `Timestamp`: stored as the event's timestamp in ms.
    - `Explicit(f64)`: stored as is.
    - `Removed`: stored as NULL.
  - The tables keep one nullable `sort REAL` column. Reads sort live links by it.
- **Entities.** There are no create or delete events. An entity exists when it has events. To delete (archive) an entity, write null to its `type` with a plain write. To restore it, write the type again. An index on `(key, value)` serves "entities of type X". `links` shows only entities whose `type` is not null. Entities that never had a type are hidden too. `links_including_archived` skips this filter.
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
- **Batch reads.** `values`, `links`, `links_including_archived`, `exists` and `is_archived` take a batch of entity IDs and return results keyed by ID (one SQL query per view layer, IDs passed with `json_each`). `value` is a thin one-entity helper. Who set a value, and when, is in the log (`log` with `entities` and `keys`: the newest event per key).
- **Merged views.** The parent list is a stack. Per target, the winner is ordered by `(layer, seq)`: a later entry wins, and the branch's own events are on top. Timestamps do not order events. Every read flattens the parent graph first (depth-first expansion; each branch kept once, at its first place, with its greatest range; open ranges chain, frozen ranges do not), loads each layer from the current table (open) or current + history (bounded), and rolls up with one shared function.
- **Undo.** Undo works on one branch, for one author, on batches from the last five minutes. It removes the newest batch and moves the rows it replaced back from history. It refuses when a later event changed a target, or when another branch has a frozen range over the batch. Sequence IDs are never reused.

## Use

```rust
use egdb::{BranchId, Direction, Op, SortOrder, Store, WriteBatch};

let mut store = Store::open("notes.db")?;
let main = store.create_branch(BranchId::generate(), &[])?;
store.write(WriteBatch::new(main, "alex", vec![
    Op::set("@index", "text", "Index"),
    Op::link("@index", "note-1", "child", SortOrder::Timestamp),
]))?;
let agent = store.fork(main, "agent sandbox")?;
store.write(WriteBatch::new(agent, "agent", vec![Op::set("note-1", "text", "draft")]))?;
store.merge(main, agent)?;                       // or skip it, or archive the branch
let children = store.links(main, &["@index"], &[("child", Direction::Outbound)])?;
store.undo(main, "alex")?;

use egdb::{Filter, FindOptions, Value};
let open_tasks = Filter::And(vec![
    Filter::Eq("type".into(), Value::Text("task".into())),
    Filter::Contains("title".into(), "report".into()),
    Filter::Gt("score".into(), Value::Int(50)),
]);
let mut cursor = None;
loop {
    let page = store.find(main, &open_tasks, FindOptions { cursor, ..Default::default() })?;
    for row in &page.rows { println!("{} {:?}", row.id, row.values.get("title")); }
    match page.next { Some(next) => cursor = Some(next), None => break }
}

// Top 20 tasks by score, highest first (the cursor of the next page is in `next`).
let top = store.find(main, &Filter::Eq("type".into(), Value::Text("task".into())),
    FindOptions { limit: 20, order: egdb::FindOrder::ValueDesc("score".into()), ..Default::default() })?;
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

## Status

- **Implemented:**
  - Schema with migrations (`PRAGMA user_version`)
  - Writes
  - Current/history split
  - Values
  - Links grouped by type, with sorting
  - Entity existence and archiving
  - Branches: create, fork, pull, merge, rebase, archive
  - Undo
  - Write middleware
  - REST API (behind the `server` feature)
- **Walk:** `walk` is a paginated depth-first walk (type-based follow map, continue/include predicates, step limit, `next` path to resume, read-ahead, the cache of the entities on the returned paths, optional visited set). It can also walk backward, in the reverse order. See DESIGN.md section 11.1.
- **Find:** `find` gives a paginated flat list of entities that match a `Filter` (Eq, ranges, contains, prefix, in, null, and/or/not, custom), ordered by entity id, insertion, or a value. See DESIGN.md section 11.2.
- **Prove:** `prove` takes a `walk` query (start path, follow map, `descend`, `include`) and an item, and shows that the walk would emit the item (for example, a permission or scope check). It searches backward from the item for its ancestors, then walks forward from the start through them only, with the walk's rules and predicates. It returns the path with its links, and answers `Proved`, `NoPath` or `Unknown` (budget). It works on every view. See DESIGN.md section 11.3.

## REST API

An optional HTTP wrapper, behind the `server` cargo feature, exposes a minimal subset of the store API (15 JSON endpoints), not one per store operation. Library-only operations that remain (`value`, `links_including_archived`, `exists`, `is_archived`, `pull`, …) are reached over HTTP by composing those endpoints; see the "Replaced endpoints" section of [`API.md`](API.md). The library has no web dependencies without the feature.

```sh
cargo run --release --features server --bin egdb-server -- notes.db --addr 127.0.0.1:7878
```

An embedder can open a `Store`, register middleware, and serve it with `egdb::server::{router, serve}`. Every endpoint, its request and response, and curl examples are in [`API.md`](API.md).

## TypeScript client and demo

- [`client/`](client) is the `egdb-client` npm package: a typed client for the HTTP API, plus a few client-side helpers (`valueEvents`, `linksIncludingArchived`), and React hooks (`useWalk`, `useWalkViewport`, `useFind`, `useWrite`) over a browser cache with optimistic writes. [`client/PARADIGM.md`](client/PARADIGM.md) explains how it reads a large tree.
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
