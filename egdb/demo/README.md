# egdb demo

An outline over an egdb server, drawn with `egdb-client/react` and TanStack
Virtual. It shows the client's paradigm (see `../client/PARADIGM.md`): rows
are calculated in the browser, data loads in batches, and writes show at once.

```sh
# 1. the server (from egdb/)
cargo run --release --features server --bin egdb-server -- demo.db

# 2. the demo (from egdb/demo/); this also builds ../client
npm install
npm run seed          # 200k entities: node seed.mjs [url] [entities]
                      # --add: that many more, in a database already seeded
                      # --fields: give entities seeded by an older version their fields
npm run dev           # proxies /api to EGDB_URL (default http://127.0.0.1:7878)
```

The demo runs the client from its source (`../client/src`, by a Vite alias),
so after a `git pull` there is nothing to rebuild.

Try:

- Set the simulated network delay at the top. It is a round trip in ms, added to
  every request in the browser, and kept in local storage.
- Watch the stats. The toolbar has the client's: entities in the cache, requests
  by endpoint, time and size. Each half has its own under its search box: rows,
  and how many entities its last calculation read from the cache and how long it
  took. Point at a stat to see what it means.
- Press "Discard unused" to forget the cached entities that neither half needs for
  what it shows now. Scroll or search again to see them load.
- Press "Load … more" at the end of the walk to load the next stretch; "Load … at a
  time" sets how many entities one press asks for. The find has "More".
- Tick "Load automatically" in either half to load as you scroll near the end instead.
  Each half's choice is kept in local storage.
- Read the calls to the backend in the panel on the right: what each asked for,
  what came back, and how long it took: the work and the simulated delay apart. It
  collapses.
- Scroll far down. The walk still reads only the entities near the screen.
- Click ▾ to fold a row: no request is sent.
- Type in the left box to filter the rows of the walk. The table stays at the same place in the
  tree. Clear the box to go back.
- Double-click a row's text to edit it; ＋ adds a child, × archives the row.
  Each shows before the server answers.
- Each half shows owner, value, unit, priority and due as columns. The seed gives
  each entity only some of them.
- The right half is `useFind`, with a search box of its own: tasks whose text
  contains it.
