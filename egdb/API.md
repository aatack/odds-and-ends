# egdb HTTP API

A thin REST wrapper over the `egdb` store. JSON goes in and JSON comes out.
The HTTP surface is a minimal subset of the store API: 17 endpoints. Many store
operations have no endpoint of their own and are reached by composing these (see
[Replaced endpoints](#replaced-endpoints)). The API is behind the `server` cargo
feature, so the library has no web dependencies by default.

## Run the server

```sh
cargo run --release --features server --bin egdb-server -- notes.db [--addr 127.0.0.1:7878] [--token T]
```

- The first argument is the database file. It is made if it does not exist.
- `--addr` sets the bind address. The default is `127.0.0.1:7878` (loopback).
- `--token` sets a bearer token (see [Auth](#auth)).

Environment variables are fallbacks for the arguments: `EGDB_DB`, `EGDB_ADDR`
and `EGDB_TOKEN`. The server stops on Ctrl+C.

The examples below use two shell variables:

```sh
URL=http://127.0.0.1:7878
B=$(uuidgen)
curl -s -X POST $URL/create_branch -H 'content-type: application/json' \
  -d '{"id":"'$B'","parents":[]}'
```

## Embed the server

An embedder opens a `Store`, registers any write middleware on it, and then
builds a router or serves it. Middleware must be registered on the `Store`
before it is passed in.

```rust
use egdb::server::{self, Config};
use egdb::{Error, Op, Store, WriteContext};

#[tokio::main]
async fn main() -> std::io::Result<()> {
    let mut store = Store::open("notes.db").unwrap();
    // Reject writes to the reserved author.
    store.add_middleware(|ctx: &WriteContext, _ops: &mut Vec<Op>| {
        if ctx.author == "system" {
            return Err(Error::Rejected("the system author is reserved".into()));
        }
        Ok(())
    });

    let addr = "127.0.0.1:7878".parse().unwrap();
    let listener = server::bind(addr).await?;
    server::serve(store, listener, Config::default()).await
}
```

The public items are in `egdb::server`:

- `router(store, config) -> axum::Router` wraps the store in an `Arc<Mutex<..>>`.
- `router_with(shared, config)` takes an `Arc<Mutex<Store>>` the embedder keeps.
- `bind(addr) -> TcpListener` and `serve(store, listener, config)` run it.
- `Config { token: Option<String> }`.

The store is not thread safe, so all calls run behind one mutex, one at a time.

## Auth

When `--token` (or `Config.token`) is set, every request must send
`Authorization: Bearer <token>`. A missing or wrong token gets `401`. `/health`
is always open.

```sh
curl -s $URL/branches -H "Authorization: Bearer $EGDB_TOKEN"
```

## Errors

Every error is a JSON body with a kind and a message:

```json
{ "error": "unknown_branch", "message": "no branch 0191..." }
```

| kind | status | when |
| --- | ---: | --- |
| `invalid` | 400 | bad JSON, bad UUID, or an invalid op (empty id, non-finite number, empty batch) |
| `rejected` | 400 | a write middleware rejected the batch |
| `unauthorized` | 401 | missing or wrong bearer token |
| `unknown_branch` | 404 | no branch with that ID |
| `branch_archived` | 409 | the branch is archived and refuses writes |
| `undo_refused` | 409 | undo cannot run (a later event, or a frozen follower) |
| `schema`, `corrupt`, `internal`, `not_implemented` | 500 | other errors |

## Values as JSON

| `Value` | JSON |
| --- | --- |
| `Null` | `null` |
| `Bool` | `true` / `false` |
| `Int` | an integer, for example `7` |
| `Float` | a non-integer number; `2.0` stays a float |
| `Text` | a string |
| `Json` | an array or an object |

When JSON comes in, an integer becomes `Int` and any other number (for example
`2.0`) becomes `Float`. An array or an object becomes `Json`. A `Null` value in
a write clears the key, so a later read does not return it.

## Not exposed

- `Filter::Custom` and any closure predicate. A `walk` can take `descend` and
  `include` only as filters (see [`/walk`](#post-walk)), not as free closures.
- All store calls are serialised behind one mutex; there is no parallel read.

---

## Endpoints

### GET /health

```sh
curl -s $URL/health
```

```json
{ "ok": true }
```

### POST /write

Request: `{branch, author, timestamp?, ops}`. An op is `{"set": {entity, key,
value}}` or `{"link": {source, destination, link_type, sort?}}`. `sort` is
`"timestamp"` (the default), `{"explicit": <number>}` or `"removed"`.

```sh
curl -s -X POST $URL/write -H 'content-type: application/json' -d '{
  "branch":"'$B'","author":"u","ops":[
    {"set":{"entity":"a","key":"type","value":"task"}},
    {"set":{"entity":"b","key":"type","value":"task"}},
    {"link":{"source":"a","destination":"b","link_type":"child","sort":{"explicit":1.5}}}
  ]}'
```

```json
{ "branch": "...", "first_seq": 1, "last_seq": 3, "timestamp": 1700000000000 }
```

A batch that middleware drops to empty returns an empty range (`first_seq =
last_seq + 1`).

### POST /undo

Request: `{branch, author, seq?}`. Response: the undo outcome, or `null` when there
is nothing to undo. With `seq`, undo only when the newest batch starts at that
seq; otherwise it is refused (`undo_refused`). A client names the batch it wrote,
so it never removes a newer one that the same author wrote elsewhere.

```sh
curl -s -X POST $URL/undo -H 'content-type: application/json' \
  -d '{"branch":"'$B'","author":"u"}'
```

```json
{ "removed": [1, 2], "events": 2, "restored": 0 }
```

### POST /values

Request: `{branch, entities}`. Response: a map of entity ID to its values.

```sh
curl -s -X POST $URL/values -H 'content-type: application/json' \
  -d '{"branch":"'$B'","entities":["a"]}'
```

```json
{ "a": { "type": "task" } }
```

### POST /log

The log, and the change feed. Request:
`{branch, entities?, authors?, keys?, since?, until?, limit?, kind?, removed?, after?, wait?}`;
each filter left out keeps everything. `keys` are value keys and link types; a
link matches an entity at either end; `since` is inclusive, `until` exclusive,
both in ms. `kind` is `"values"` or `"links"` (both when left out); `removed:
true` keeps only clears and link removals.

Response: `{events, head, reset}`. `events` are every event the branch sees that
the filter keeps, current and superseded alike, values and links together, the
newest first; `limit` keeps the newest. A value event is
`{kind: "value", entity, key, value, event}` (a clear is `value: null`); a link
event is `{kind: "link", source, destination, link_type, sort, event}` (a removal
is `sort: null`). `head` is the branch's head seq.

**The feed.** With `after: <seq>`, only the branch's own events after that seq
are kept, oldest first (events it sees through its parents are left out), and
`limit` keeps the oldest. `head` is the seq to pass as `after` next time: the
last event's when `limit` cut the answer short, else the branch's head (so a
filter that matches nothing still moves a cursor on). With `wait: <ms>` (at most
60000) and nothing to answer, the request is held until a write through this
server lands, or the wait runs out. `reset: true` says the cursor is past the
head: it came from another store, so a client must read what it holds again.

```json
{ "events": [
    { "kind": "value", "entity": "a", "key": "title", "value": "alpha", "event": { "branch": "...", "seq": 3, "timestamp": 1700000000000, "author": "u" } },
    { "kind": "link", "source": "a", "destination": "b", "link_type": "child", "sort": null, "event": { "branch": "...", "seq": 4, "timestamp": 1700000000001, "author": "u" } }
  ],
  "head": 4, "reset": false }
```

### POST /value_history and /link_history

The two entry points that every other read is built on. Each reads the events
of a list of entries, `{branch, range: {start, end}}` (the shape of a parent
entry; `end: null` is open, and a branch may appear more than once), in entry
order and then by seq, a page at a time.

`/value_history` request:
`{entries, entities?, keys?, values?, authors?, latest?, limit, after?}`.
`/link_history` request:
`{entries, sources?, destinations?, link_types?, authors?, latest?, limit, after?}`.
Each filter left out keeps everything; `values` are exact matches. With
`latest: true`, each entry gives only the newest event per `(entity, key)` (or
per link) in its range: on an open range, that is the current row.

Response: `{events, next}`. The events have the shapes of the log's. `next`
(`{entry, seq}`, or `null` when nothing is left) goes back as `after` for the
next page; a full page may be followed by an empty one. `limit` must be at
least 1 and `entries` not empty (else 400).

```json
{ "events": [
    { "kind": "value", "entity": "a", "key": "title", "value": "alpha", "event": { "branch": "...", "seq": 3, "timestamp": 1700000000000, "author": "u" } }
  ],
  "next": { "entry": 0, "seq": 3 } }
```

### POST /links

Request: `{branch, entities, groups}`. A group is a
`[link_type, direction]` pair; direction is `"outbound"` or `"inbound"`.
Response: a map of entity ID to an array of groups, each with its links. A JSON
object cannot key on the `(type, direction)` pair, so the groups are an array.

```sh
curl -s -X POST $URL/links -H 'content-type: application/json' \
  -d '{"branch":"'$B'","entities":["a"],"groups":[["child","outbound"]]}'
```

```json
{
  "a": [
    { "link_type": "child", "direction": "outbound", "links": [
      { "source": "a", "destination": "b", "link_type": "child", "sort": 1.5,
        "event": { "branch": "...", "seq": 3, "timestamp": 1700000000000, "author": "u" } }
    ] }
  ]
}
```

### POST /find

Request: `{branch, filter, options?}`. A filter is one of:

- `{"eq": {key, value}}`, and `ne`, `lt`, `le`, `gt`, `ge` with the same shape;
- `{"contains": {key, value}}`, `contains_ignore_case`, `prefix` (text);
- `{"in": {key, values}}`;
- `{"is_null": {key}}`, `{"not_null": {key}}`;
- `{"and": [..]}`, `{"or": [..]}`, `{"not": <filter>}`;
- `{"has_link": {link_type, direction}}`: the entity has at least one live
  link of that type in that direction (`"outbound"` or `"inbound"`), as
  `/links` returns it. Only `/find` takes it: a
  `/walk` or `/prove` filter with it is refused (400).

`options` is `{limit?, cursor?, order?, values?, scan_limit?}`. `order` is `"entity_id"` (the default), `"insertion"`,
`{"value_asc": key}` or `{"value_desc": key}`. Each absent field uses the
library default. Response: `{rows, next, scanned}`; `next` is the cursor of the
next page, or `null`.

```sh
curl -s -X POST $URL/find -H 'content-type: application/json' \
  -d '{"branch":"'$B'","filter":{"eq":{"key":"type","value":"task"}},"options":{"limit":100}}'
```

```json
{ "rows": [ { "id": "a", "values": { "type": "task" } } ], "next": null, "scanned": 1 }
```

### POST /walk

Request: `{branch, start, follow, descend?, include?, collapsed?, options?}`.

- `start` is a path; its last ID is the first node to visit.
- `follow` maps an entity's type to the `[link_type, direction]` rules to
  follow. A rule follows the links of that type and direction to entities of
  any type. From a system, follow outbound `contains` and `verified by` links:
  `{ "system": [["contains", "outbound"], ["verified by", "outbound"]] }`.
  Children come link group by link group, in the order the rules first name
  each `(link_type, direction)`, in link order within a group. The rules under
  the key `"*"` apply to every entity, typed or not, after those of its own
  type: `{ "*": [["notes", "outbound"]] }` follows `notes` out of anything.
  To leave out children of some type, use `include`.
- `descend` and `include` are filters (the same shape as [`/find`](#post-find)),
  tested on each node's id and values. Absent means always true. `include`
  decides if a node is in the result; `descend` decides if the walk goes below
  it.
- `collapsed` is a list of paths (each from `start[0]`) that the walk does not
  go below, as if `descend` said no for them. A client uses it for the rows
  that the user has folded.
- `options` is `{steps?, read_ahead?: {depth?, width?}, visited?,
  direction?}`. `direction` is `"forward"` (the default) or
  `"backward"`: a backward walk visits the same nodes in reverse order, from
  `start` back to `start[0]`, nearest first. It cannot use `visited`.
  `include_ancestors: true` also emits a node that `include` refuses when a
  node below it on the walk passes `include`, so each match comes with the
  path to it (a tree search). Each path is emitted at most once.

Response: `{paths, matched, cache, next, steps, loads}`, plus `visited` when a
visited set is used. `paths` are the paths of the emitted nodes, in visiting
order. `matched` has one entry per path: `true` when `include` accepted it,
`false` for an ancestor emitted by `include_ancestors`.
`cache` is `{nodes, links}` for the entities on those paths only: `nodes` maps
each ID to `{id, values}`, and `links` maps each ID whose type follows rules
to its link groups (every live link of each followed `(link_type, direction)`,
as from `/links`). `next` is the path to resume from, or `null`.

```sh
curl -s -X POST $URL/walk -H 'content-type: application/json' -d '{
  "branch":"'$B'","start":["a"],
  "follow":{"task":[["child","outbound","task"]]},
  "include":{"eq":{"key":"type","value":"task"}}}'
```

```json
{ "paths": [ ["a"] ], "matched": [ true ],
  "cache": { "nodes": { "a": { "id": "a", "values": { "type": "task" } } },
             "links": { "a": [ { "link_type": "child", "direction": "outbound", "links": [] } ] } },
  "next": null, "steps": 1, "loads": 1 }
```

### POST /prove

Request: `{branch, start, follow, descend?, include?, collapsed?, item,
options?}`. The walk query fields are the same as for [`/walk`](#post-walk).
The answer is whether that walk emits `item`, with the path it emits it on.
`options` is `{max_depth?, max_nodes?}`: `max_depth` is the most links below
the start; past `max_nodes` expanded entities the outcome is `"unknown"`.
Response: `{outcome, stats}`. `outcome` is `{"proved": {path, links}}`,
`"no_path"` or `"unknown"`. `path` is the walk's path to the item (the start
path, then the steps); `links` holds the link of each step below the start.

```sh
curl -s -X POST $URL/prove -H 'content-type: application/json' -d '{
  "branch":"'$B'","start":["a"],"item":"b",
  "follow":{"task":[["child","outbound",null]]}}'
```

```json
{ "outcome": { "proved": { "path": ["a", "b"], "links": [ ... ] } },
  "stats": { "nodes_visited": 3, "link_reads": 3, "value_reads": 4, "sql_queries": 7, "depth_reached": 1 } }
```

### GET /branches

```sh
curl -s $URL/branches
```

```json
[ { "id": "...", "name": "main", "archived": false, "head": 2, "parents": [], "created_at": 1700000000000 } ]
```

### POST /create_branch

Request: `{id, parents}`. `id` is the branch's id, a UUID the caller chooses;
one already in use is refused (400). A branch has no name: its id is how it is
found again. A parent is `{branch, range: {start, end?}}`; an absent or null
`end` is an open range. Response: `{branch}`, the id.

```sh
curl -s -X POST $URL/create_branch -H 'content-type: application/json' \
  -d '{"id":"0191...","parents":[]}'
```

```json
{ "branch": "0191..." }
```

### POST /fork

Request: `{from, id}`: `id` is the new branch's, chosen by the caller as for
`/create_branch`. Response: `{branch}`.

```sh
curl -s -X POST $URL/fork -H 'content-type: application/json' \
  -d '{"from":"'$B'","id":"'$(uuidgen)'"}'
```

### POST /merge

Request: `{into, from}`. Response: `{}`.

```sh
curl -s -X POST $URL/merge -H 'content-type: application/json' \
  -d '{"into":"'$B'","from":"'$B'"}'
```

### POST /set_parents

Request: `{branch, parents}` (parents as in [`/create_branch`](#post-create_branch)).
Response: `{}`.

```sh
curl -s -X POST $URL/set_parents -H 'content-type: application/json' \
  -d '{"branch":"'$B'","parents":[]}'
```

### POST /archive_branch

Request: `{branch, archived}`. `archived` true archives the branch; false
restores it. Response: `{}`.

```sh
curl -s -X POST $URL/archive_branch -H 'content-type: application/json' \
  -d '{"branch":"'$B'","archived":true}'
```

---

## Replaced endpoints

Earlier versions had an endpoint for every store operation. The surface is now a
minimal subset; the operations below have no endpoint of their own and are done
by composing the ones above. `value`, `exists`, `branch` and `pull` stay as
library helpers on `Store`. `value_events`, `children` and `parents` were also
removed from the library: who set a value is the newest event in the log, and a one-group link read goes
through `links`.

| Removed route | Do this instead |
| --- | --- |
| `/value` | `/values`, then take the one key. |
| `/value_events` | `/log` filtered by `entities` (and `keys` if you want), newest event per key. A clear (`value: null`) means that key has no current value, so drop it. |
| `/children` | `/links` with one `[link_type, "outbound"]` group. |
| `/parents` | `/links` with one `[link_type, "inbound"]` group. |
| `/exists` | `/log` with those `entities`; an entity exists if any event mentions it (a batch needs more than `limit: 1` across all of them). |
| `/branch` | `GET /branches`, then pick the one you want. |
| `/pull` | `GET /branches` (the branch's current parents), then `/set_parents` with that list plus the new `ParentRef`. |

`/fork` and `/merge` are **not** in this table: they are not equivalent to a
plain `/create_branch` or a single-parent append, so they stay as endpoints.
