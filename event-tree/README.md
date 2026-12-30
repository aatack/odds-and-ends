# Event tree

Shows how work unfolds across tools, as a tree of items that you can open to see more detail.
It is a page over an [`egdb`](../egdb) database.

```sh
npm install
npm start        # http://127.0.0.1:5188
npm run dev      # the same, and reloads as you edit
npm test
```

Both commands build `egdb-server` when it is missing or old, and run it on `~/pensive-data/event-tree.db` while the page is served.
Set `EVENT_TREE_DB` to use another file. A file that does not exist yet starts with one empty item.

**This repo is public, and the database can hold private data. Keep database files and real examples out of it.**

## Data

Everything is an entity on one branch. Times are in ms.

| `type` | Values | Links out |
| --- | --- | --- |
| `item` | `name`, `at`, `says`; for a single event also `tool`, `who`, `source` (a URL) | `event`: what is inside it. `effect`: what it caused. `file` |
| `decision` | `name`, `at`, `says`, `who` (a list), `options`, `source`; later `due`, or `end` and `answer` (the item it became) | `effect`, `file` |
| `file` | `name`, `url`, `number` (of a pull request), `blob`, `width`, `height` | |
| `blob` | `data` (an image as a data URL), loaded only when it is on screen | |
| `person` | `name`: who a decision can be given to | |
| `app` | `root`: the ID of the top item. The entity's ID is `app` | |

- `says` is a list of `[time, text]`. Each text applies until the next one, so the page can show any past day. It is a value, not `egdb`'s own history, because the past can be edited: a long thread is made simpler later.
- An item with `event` links is a group. It starts with its first event.
- An `effect` is drawn only when both ends are in the layer on screen.
- `options` are the answers to a decision: see `Option` in [`src/model.ts`](src/model.ts). An answer only writes to this database. It sends nothing to other tools.

## Code

It is a React page. `egdb-client` keeps the whole tree in memory and current, so each move draws at once and never waits for the server.

- `model.ts` turns the records into the tree on a day. `order.ts` orders rows and `layout.ts` places cards. None of them touch the page.
- `state.ts` holds what is on screen. `actions.ts` has everything that a person can do, and the keys. An action changes the state, then calls `draw`.
- `App.tsx` has the top bar. `Columns.tsx`, `Graph.tsx` and `Dial.tsx` are the two views and the date strip. `Ask.tsx` is the answers to a decision.
- `canvas.ts` moves the graph's cards. React draws what is in a card, and the canvas sets its place on every frame.
