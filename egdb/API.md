# egdb HTTP API

A thin REST wrapper over the `egdb` store. JSON goes in and JSON comes out.
It has 18 endpoints. The API is behind the `server` cargo feature, so the
library has no web dependencies by default.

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

### Scope

Every read takes a scope: `branch` (the branch as it is now), `branch` and
`at` (as it was at that time, Unix ms: each range reads only events up to it),
or `ranges`: `[{branch, min?, max?}]`, one layer each, later ranges winning.
Point in time covers each branch's own events; parent lists are not versioned,
so a branch's parents are read as they are now.

### POST /value_events and /link_events

The two reads every other read is built on. Request: a scope, filters, `order`,
`after`, `limit`.

- Value filters: `entities`, `keys`, `values` (exact matches), `authors`; each
  left out keeps everything. Link filters: `sources`, `destinations`,
  `link_types`, `authors`.
- `latest: true`: each range gives only its newest event per target. Ignored
  with `at`.
- `order`: `"seq"` (the default: by range, then seq), `"seq_desc"` (the
  reverse) or `"entity"` (by entity, the source for links, then range and seq;
  a page holds whole entities, so it can be longer than `limit`).
- `next` is the `after` of the next page, `null` at the end: `{range, seq}` in
  seq order, `{entity}` in entity order.

```sh
curl -s -X POST $URL/value_events -H 'content-type: application/json' \
  -d '{"branch":"'$B'","entities":["a"],"order":"seq_desc","limit":20}'
```

```json
{ "events": [{ "entity": "a", "key": "title", "value": "alpha",
  "event": { "branch": "...", "seq": 2, "timestamp": 1700000000000, "author": "u" } }],
  "next": null }
```

A link event is `{source, destination, link_type, sort, event}`; `sort: null`
is a removal.

### POST /values

Request: a scope, `entities`, and `keys` (all when left out). Response: each
entity's current values, nulls left out. Every asked-for ID is a key.

```json
{ "a": { "type": "task" } }
```

### POST /links

Request: a scope, `entities`, `direction` (`"outbound"` or `"inbound"`), and
`link_types` (all when left out). Response: each entity's live links by link
type, sorted by sort key, then the other end's ID.

```json
{ "a": { "child": [{ "source": "a", "destination": "b", "link_type": "child", "sort": 1.5, "event": {} }] } }
```

### POST /find

Request: a scope, `values` (a map from key to options, `{"type": ["task"]}`;
empty options match any value), `authors`, `confirm`, `after`, `limit`.
Candidates are entities with an event (the newest of each range) that sets one
of the keys to one of its options, in entity order. With `confirm`, only those
whose current value of every key is one of its options (not null, for empty
options). Response: `{ids, next}`; pass `next` back as `after`.

### POST /walk

Request: a scope, `start` (the first frontier: a list of entities, in order;
unknown ones are left out), `links` (entity type to `[link_type,
direction]` pairs; `"*"` applies to every entity, typed or not), `width`,
`depth`, `collapse` (entities reached but not expanded), `keys` (the values
returned; all when left out). Each round expands the frontier: the links its
types follow are read, their other ends are reached, and those not seen or
collapsed, cut to `width`, are the next frontier. Response: the values of every
reached entity, and each expanded entity's links, as `{link_type, direction,
links}` groups.

### POST /prove

Request: a scope, `start`, `target`, `links` (as `/walk`) and `max_depth`.
Response: `{path}`, a shortest path from `start` to `target` that the rules
follow, or `null`.

### POST /head

Request: `{branch, after?, wait?}`. Response: `{head}`, the branch's last seq.
With `after` and `wait` (ms, at most a minute), the request is held until the
head moves from `after`. A change feed holds `/head`, then reads the branch's
own events after its cursor with a `ranges` scope.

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
