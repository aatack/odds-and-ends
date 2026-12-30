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
- Scroll far down. The footer shows the anchor (the first row on screen) and
  how many rows are calculated: always a few dozen.
- Click ▾ to fold a row: no request is sent.
- Type in the left box to filter the rows of the walk. The table stays at the same place in the
  tree. Clear the box to go back.
- Double-click a row's text to edit it; ＋ adds a child, × archives the row.
  Each shows before the server answers.
- Each half shows owner, value, unit, priority and due as columns. The seed gives
  each entity only some of them.
- The right half is `useFind`, with a search box of its own: tasks whose text
  contains it.
