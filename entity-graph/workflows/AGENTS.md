# YAWN — agent & contributor guide

YAWN (Yet Another Workflow Nanny) is the app's name: on screen, and in what is said of it. The code keeps
`workflows` wherever a name is stored or connected to (the package, the folder, local storage keys, the
`workflows-egdb` profile, the `workflows` MCP server that bots' tools are named after), so nothing kept is lost.

An Electron + React + TypeScript app that gives the operator, at the press of a
button, the next thing that needs their decision, and hands everything else to
bots. What each workflow must achieve is in
[`workflow-descriptions/`](./workflow-descriptions): read the relevant one before
building anything for it.

## INVARIANTS

These rules apply to all work on this app. They are written in ASD-STE100 (Simplified Technical English). The
sections after this one give the details. Do not break an invariant. If a change must break one, ask aatack first.

### Store all data in egdb

- Store all data in egdb. Only these are not in egdb: configuration and secrets, file bytes, the runtime state of the backend, and the UI state of the window. Do not add to this list without explicit approval from aatack.
- Read and write all data through egdb-client, in the window and in the backend. Do not make a cache, list, search or tree walk of your own.
- Write all changes from the window through egdb-client, so that Undo can remove them. Do not send a change to the backend to resolve.
- If egdb does not have a function that you need, do not make a workaround in the app. Ask a person for explicit approval before you add the function to egdb.
- egdb keeps the history. Do not keep logs, run records or "last seen" values as data. Read them from the events in egdb.
- Add data. Do not change stored data, and do not migrate it in place. Read old data as it is.

### Ownership and assignment are the only state

- The state of an item is only who owns it and who has it. Do not add open, closed, done, cancelled or deleted states. Change this rule only with explicit approval.
- `open` is only a checkbox in a tree of notes. It has no other meaning.
- Drop removes the owner and the assignees of an item. Drop does not change other data.
- The person or bot that makes an item owns it. If no person or bot makes it, nobody owns it. A topic gets an owner only when somebody gives it to a person or bot.
- Give an item only to the people and bots that a change names. Do not assign an item automatically. For example, a comment in the chat of a bot does not give the item to the bot.

### Do not validate on write

- Do not refuse a write because of its shape, type, values or links. Do not refuse it if the item does not exist.
- An item can have any values, any type and any links. Any person, bot or item can own it or have it.
- Do not give a special meaning to a key. Treat all values the same.
- Check a value when you use it, not when you write it. The exceptions are connections to external systems (Slack, ports, tokens, phone access) and runtime contracts (tool arguments, the return value of a script).

### Use the structure of egdb

- Items make a graph, not a tree. An item can be in many places. A note can be in two parts of a tree.
- A new link adds a place. When you remove a link, you remove only that place. Moves and views use the place where the item shows, not one fixed parent.
- The URL of an item is its id. If you paste a URL again, the app uses the same item.
- Bots link to items that exist. Bots do not make copies of them.

### Treat all types the same

- All types have the same behaviour. Only the presentation can change with the type: icons, cards and focus views.
- The picture of an item is always the icon of its type. Find searches the card text of each item.
- Make the list of special cases (docs/special-rules.md) shorter. Do not add to it without explicit approval from aatack.

### Actions outside the app

- Bots do actions outside the app (post, merge, send) only when a person asks for them. Mark each action that changes an external system as unsafe.

## TOP-LEVEL RULE: ownership and assignment are the whole state

**This is core, top-level logic. Change it only with aatack's very explicit approval** (decided in topics
fb114a46 "Remove closed restrictions" and bde479d1 "Tidy up unused scripts").

- **There is no open or closed, done or not done, anywhere in the code.** An item's standing is exactly two things:
  who owns it (its `owns` link in) and who has it (its `assignees` links out). Everything that asks "is this live?"
  asks one of those directly: the lists and search show what someone owns or has (`LISTED`); a bot runs only while
  someone owns it, a script only while reached along `owns` from the person signed in (`runnableScripts`); a topic is a
  task card while someone owns it (`isTask`; who has it is to action it now, and says nothing of whether it is a task:
  decided in topic 362e474f "Check the docs match the new task model").
- **No value means open or closed.** `open` is only a checkbox in a tree of notes (on any type). Never add a `closed`/`done`/`ended`/`deleted` flag, field,
  check or helper, and never filter on a value to decide whether an item counts.
- **Drop** (the top-right button, `Engine.drop`, a bot update's `drop`) takes its owner and every
  assignee off, and changes nothing else. There is no Close and no Reopen: to take something on, assign it or own it.
  Agents have no drop tool: they unlink `owns` and `assignees` directly with `write` (or `assign`/`set_owner`). A bot
  update's old `close` is still read, as drop.
- A new bot or script is owned as it is made (by the person signed in when nobody else would own it); unowned, it would
  never run.

## TOP-LEVEL RULE: all data is stored in egdb

**This is core, top-level logic. Never add to the exceptions below without aatack's very explicit approval** (decided
in topic 7cf13c1c "Review: the workflows app's endpoints, and which go through egdb-client").

- **Every piece of data the app keeps is in egdb**, and is read and written only through egdb-client: in the window,
  its cache and hooks (state/items.ts, state/detail.ts, shared/history.ts) and its `write`; in the backend, the engine's
  `EgdbSink`. Items, people, bots, scripts, their settings, who owns and has what, and the history are all egdb's.
  Never add a backend call that reads or writes the store for the window: read with egdb-client in the window, and
  write ops with its `write` (state/ops.ts), so the window's Undo covers them.
- **The only exceptions** (none of them data in the store's sense):
  1. **Configuration and secrets**: `<source>.data/settings.json` and its key (integrations' tokens, ports, the MCP and
     phone settings), and the main process's `remote.json`.
  2. **File bytes**: a kept file's bytes (`keepFile`), files on disk a file item names, and the bots' folders.
  3. **The backend's runtime state**, in memory only: what is running, bots' last runs and marks, scripts' runs, and
     what is cached from outside (Slack). The overview carries only this, and who is signed in.
  4. **The window's own state**: local and session storage (the views' stack, what was viewed lately, the source and
     person signed in, and the phone's kept copies of the overview, the outbox and the catalog).
- Anything not on that list goes in egdb. If something seems to need a new exception, ask aatack first, in a topic,
  and add nothing until they explicitly agree.

## Never run the app

Do not start the app (`npm start`, `npm run dev`, `electron-vite`, `electron`)
unless the user asks. It opens the user's store and starts bots that spend real money.
The same goes for the backend on its own (`npm run backend`, `out/main/backend.js`)
on the user's source; on a temporary `--file` it is safe.
Check work with `npm run typecheck`, `npm run build` and `npm test` (`test/egdb.mts`
needs the egdb-server binary: `npm run egdb:build`; it is skipped without it).
`npx tsx test/smoke-claude.mts` does real `claude -p` runs, headless, against
an in-memory store; it costs runs, so use it only when the bot wiring changes.

## Seeing the UI (expensive: only to check a specific change)

`npx tsx scripts/screenshot.mts [view ...]` builds the app, renders views in headless Chromium on a throwaway
in-memory engine (never the user's source), and saves PNGs at desktop and phone widths to `./screenshots`, to look
at with Read. **Treat it as expensive**: it costs a build, a browser and large images in your context. Run it only
to check a UI change you just made (a layout, a theme, an empty state), for the one or two views it touches, and
not as a routine step. Views: `tasks`, `task`, `file`, `bot`, `bots`, `integrations`, `types`, `log`,
`item:<id>`; `--desktop-only` / `--phone-only` halve it, `--no-build` skips the build, `--seed <module>` seeds your own
fixture, `--press <keys>` presses keys before each shot (see the script's header).

## Running it (for the user)

`npm install`, then `npm start`: it builds egdb-server and egdb's client whenever
egdb's sources are newer than them (with rustup's cargo where there is one;
`npm run egdb:build` builds them again; or set `EGDB_SERVER` to a binary), builds the app once and runs it from a snapshot of that build (`.run/`, made by `scripts/start.mjs`), watching nothing:
bots can edit and build the code (in their worktrees) without restarting the app
under themselves. `npm run dev` hot-reloads the window.

The app asks first for a **username** and a **source**: a file path (`~/` is the
home folder), made if it is not there, which is the store (egdb's SQLite). Everything the app keeps is on one egdb branch of it, found by a fixed id (`STORE_BRANCH` in `engine/egdb.ts`: egdb's
branches have no names; a source made before that keeps the branch it named `workflows`); other branches sit beside it. Both
are kept in local storage, so the next start opens them at once; the menu signs
out of either. Beside the source, `<source>.data/` holds the rest: the secrets'
key, the settings (`settings.json`: the backend's, read as it starts and written whole on each change; secrets in it
are encrypted with that key), the bots' folders, and the running backend's `backend.json` and lock. Settings are not
in the store, and nothing in the store is read as settings.

The backend is a process of its own, on one source. The app uses one already
running on the source (its `backend.json` says where); otherwise it starts one,
with Electron's own Node, and stops it as it leaves the source or quits.
`npm run backend -- --file <source>` runs one on its own (and `--port <n>`),
which lasts while apps come and go: then restarting the app restarts no bot.
For a headless host (no Electron), the phone options that are otherwise the
person's on the Phone page come by flag, or its env twin (the flag wins), set
through `Settings` at boot: `--phone-token <t>`/`WORKFLOWS_PHONE_TOKEN` (24
characters or more, else it refuses to start), `--tailnet`/`WORKFLOWS_TAILNET=1`
(the setting alone; the install script runs `tailscale serve`), `--phone-port
<n>`/`WORKFLOWS_PHONE_PORT`, and `--print-phone-token` (prints it once to stdout;
it is never otherwise logged). The data folder is always `<source>.data` (no
`--data-dir`). At boot it warns, without failing, if `claude` is off PATH or the
built renderer is missing. Nothing under `src/backend`, `src/engine` or
`src/shared` may import Electron (`test/headless.mts` scans for it).

The app's Electron profile is `workflows-egdb` (not the older app's `workflows`),
and its MCP endpoint's port is 47391 by default (the older app's is 47390), so
the two run side by side; it reads nothing of the older app's.

## The phone

The same app reaches a phone as a PWA, served by the backend, over Tailscale. Nothing of it runs in the app's
window: there `window.workflows` is the preload's, as always.

- **Two listeners, one handler** (`src/backend/http.ts`). The app's: loopback, a new port each start, the token in
  `backend.json`, every method. The phone's: loopback too, on a port that lasts (`phone.port`, 47392 by default, for
  `tailscale serve` to point at), behind the phone token (`phone.token`, kept as a secret, read on every request so a
  new one takes at once, compared in constant time). It also serves the built app (`out/renderer`, beside
  `out/main/backend.js`) to whoever asks, and refuses `PHONE_REFUSED` (the Phone page's own calls): the phone may not
  change how it is reached. A port that is taken is said on the Phone page, and the backend goes on without it.
- **Loopback only, unless let in.** `tailscale serve` forwards to loopback, so a bind can't tell the tailnet apart;
  the handler does: a request that is forwarded (`X-Forwarded-For`, `Forwarded`, `Tailscale-User-Login`) or names a
  host that is not loopback is refused (403) while `phone.tailnet` is off, which it is by default. The Phone page
  turns it on.
- **The transport** is `src/renderer/src/transport.ts`: WorkflowsAPI over `POST /rpc/<method>` and `GET /events`,
  with the token and the person signed in on each call, and no DOM, so `test/phone.mts` drives it. `api()` uses it
  wherever there is no preload (`phone.ts`, which adds the browser's own Back: a phone's back gesture takes the top
  view off the stack). `openSource` asks the backend which source it is (`source`), and so checks the token;
  `closeSource` forgets the token; `setToken`/`token` exist only here. A refused token sends the phone back to
  signing in.
- **The window's egdb** (`renderer/src/egdb.ts`, moving in screen by screen): egdb-client's `Egdb`, one per App, its
  requests sent as the app's `egdb(route, body)` call (IPC or `/rpc`, so the same on both listeners) to
  `egdbProxy.ts`: reads on the store's branch without settings, `write` (the engine's `writeLanding`, answered once
  egdb has it, so egdb-client's read-back sees it, with the seqs of the one batch it landed as), and `undo` (the
  engine's, as the person, naming that batch's first seq). It follows the change feed (`/log` held open) while the App is open, so what
  bots and the other device write shows with no refetch. The notes tree (`notes/store.ts`) reads and writes through
  it (`useEntityView`, ops through `Egdb.write`); a note made by a write is bare (nobody owns it or has it). The
  outbox's changes go through it too, as ops (`state/ops.ts`'s `opsFor`, worked out from what was shown before the
  change: `cache.writeVia`, set by `WithEgdb`): a comment (and handing on), a new task (given to its maker, pinned in
  the topic it is made in), dropping, assigning, owning, renaming, a value, pinning. The item a change is
  about is loaded first, so one not on screen goes as ops too. Whoever a change names is an id, as picked, and is written as
  given (anything may hold or own anything); those a text refers to are read from egdb first (`loadsFor`), to tell a
  person, bot or script (who it goes to) from any other reference. So is a paste (`pasteThrough`): the window infers it (`inferPasted`), a file's bytes kept first by the
  backend (`keepFile`), and writes it; an item whose id is its web address is made by ops too. The
  Dropping an item (`drop.ts`: any `Pill` or `Card` drags, as `[id]()` in a text box) goes wherever a paste would
  (`pasteHere`), or where `dropHere` says (a note: into its notes; a bot or person: assigned; the left pane's Inbox and
  Favourites): each a link, as ops.
  screenshot script runs on an egdb-server of its own (a temp file) so these screens have data.
- **Undo and redo** (Ctrl+Z, and Ctrl+Shift+Z or Ctrl+Y, outside a text box: `useUndoKeys` in `App.tsx`; and Undo and
  Redo at the top of the app's menu, the same on a desktop and a phone, always shown, greyed out while there is nothing
  for it: `MenuOptions`) are
  egdb-client's: the window keeps its own stack of the changes it wrote through its egdb (the notes tree, the outbox's
  changes and pastes; not the calls still sent as the backend's own), with what each replaced, so an undo shows at once and a redo is a write again. Behind,
  egdb takes the change's events off (only the person's own, from the last five minutes, and only their newest: a
  change made since, any way, refuses it, and the refusal shows as an error with the change drawn again). The sink
  keeps the ops of each batch it wrote lately (`EgdbSink.undo`), so the backend's egdb cache reads exactly the entities
  it touched again (`load`, and who made each: `loadSetBy`), and the engine reads them as egdb now has them. Only a change this backend wrote can be
  undone: after a restart, the window's stack is gone anyway.
- **An item's details are read from the window's egdb** (`useItemDetail`, `state/detail.ts`): the shared model's
  `detailOf` (`src/shared/model.ts`) over `useEntityView()`, loading what it lacks (`detailNeeds`) with egdb's `load`.
  So a change made here shows at once (egdb's pending write), and anyone else's as the change feed brings it. Outside
  React (copy as text) the same is `loadDetail` (`src/shared/reads.ts`). Only what the backend keeps in memory (the
  bot running on an item, a script's runs: `Overview.running`, `Overview.scriptRuns`) comes from the overview.
  **Exception** (approved in topic 42f1c387, listed in `docs/special-rules.md`): to the rule of drawing at once
  whatever the cache has, loaded or not, the main view (`useWorkflows`) keeps the last item drawn while the one opened
  loads, as it flickered otherwise. Nothing else waits so.
- **The bots, people and scripts are read from the window's egdb** (`useOverview` in `state/items.ts`): egdb's `find`
  for each, read by the shared model (`agentOf`, `userOf`, `scriptOwnerOf`, `recentAssigneesIn` in
  `src/shared/overview.ts`, which the engine uses too), with what the backend's memory holds laid over them
  (`BackendOverview.botRuns`, `scriptRuns`, `checking`). The backend's overview holds nothing egdb does. The Debug view
  and the Edit log read egdb's history from the window too (`inspectItem`, `useLog` and `logEntryOf` in
  `src/shared/history.ts`), and the Types page each type's scripts (`useTypeScripts`).
- **The overview is cached** (`state/cache.ts`, in the app's window too): as the backend last said it, drawn at once,
  and asked again in the background after a change (one refresh at a time, once more if changes came meanwhile).
  `/events` is listened to once.
- **Next is worked out in the window** (`next` in `useWorkflows.ts`): the first of a walk (`useWalk`, kept loaded) from
  the person signed in along `assignees` links backwards, the last given first, that the overview says is with them,
  is not on screen, and was not viewed here in the last half hour unless someone else has since given it again or said
  something in it. So it opens at once. The backend's `next` is asked only while that walk is not loaded yet.
- **Changes go in an outbox.** `api()` is `withOptimism`: `send`, `create`, `drop`, `assign`,
  `setOwner`, `rename`, `setValue`, `pin` are drawn at once (a patch over the cache), answer at once (`create` with
  its id), and are written behind, in order, only through the window's egdb-client (`cache.writeVia`: what each
  names is loaded with egdb's own `load` first, `loadsFor`, which reads only what the cache lacks; each shows as soon
  as its ops are written, and the next is handed on without waiting for it to land, the window's egdb being `ordered`;
  they wait in the outbox until the window's egdb is there, and one with no ops is refused, never sent another way). Refused: taken off, and the error shown (`cache.onError`).
  Not reaching it (`Offline` from the transport: no network, a 5xx that is not the backend's, a refused token): kept
  drawn, sent again (1, 2, 5, then 10 s, or at once when the backend is heard from), and the view says how many wait.
  What they add has an id chosen here (`ItemSpec.id`, `create`'s and `send`'s last argument: any string, a person's
  only), so sending one twice adds it once. The backend's other calls change nothing in the store from the window (running
  a bot or script, files' bytes, settings).
- **On the phone** the overview, the outbox and the catalog are kept in local storage (per person), the open items in
  the person's lists are loaded into egdb's cache ahead (40), and a phone signed in before opens straight onto what was
  kept while it signs in behind (refused: back to signing in). The phone's listener gzips what it answers when asked.
- **Timers tick here.** Every count (an item's age, a bot's run, when something wakes) is worked out from the time it
  counts from, on one clock in the window (`useNow`, `Elapsed` in `time.tsx`), never by asking the backend.
- **Phone view** (the Phone page, on a screen that is not a phone's: `usePhoneView`, `setPhoneView` in `phone.ts`) lays
  the views out as on a phone, in a phone-sized frame (`.phone-frame`, whose transform holds fixed things inside it).
  It is kept in session storage only: it lasts a reload, and is gone when the app restarts.
- **Signing in on the phone** is `Start` with a token instead of a source. The Phone page's QR code (and its link)
  is the phone address with `#token=…` after it, which the browser never sends: opened, it fills the token in and
  signs in. `helpers/qr.ts` draws it (no dependency; checked against `qrencode` in the tests, where there is one).
- **The PWA's files** are in `src/renderer/public` (copied as they are into the build): the manifest, the icons
  (`node scripts/make-icons.mjs` makes them), and `sw.js`, which keeps the app's files so it opens offline and never
  touches `/rpc` or `/events`. It registers only in a browser, in a secure context.
- **`mobile`** is decided once, in `Root` (`useMobile`: a screen at most 640px wide, or the app installed), and passed
  down as a prop to each main view (the search page, the chat and its input, the bot's page, the settings pages, the
  header, the menu). Each lays itself out for a phone when it is true, through a `mobile` class and the `.mobile`
  rules at the end of `styles.css`: one column, targets of 40px and more, 16px inputs (no zoom on focus), the safe
  areas kept clear, and the menu at the top right. The header is the desktop's (Back, Forward, the title, Next),
  with a button after Next that opens the right pane (people, actions, type scripts, pins) as a sheet over the view. Views also act
  differently where a phone needs it: nothing is focused for the person (it would raise the keyboard), the chat
  input's icon is tapped to change what is sent and Enter is a new line. Without `mobile` nothing changes: a new view takes the prop and keeps the desktop as it was.

**The remote server.** The window opens a backend running elsewhere (a headless host) instead of a local file: on the
Start screen the Source is a URL (`https://host.tailnet.ts.net:8443/`, `http://127.0.0.1:47392/`) and a Token field
shows for the server's phone token (`--print-phone-token`, or the Phone page). The window reaches the server's phone
listener over Tailscale, as a phone does, so it is the phone's transport that answers: `src/main/backend.ts` `remote()`
returns the same `Backend` (not owned; closing it only stops listening), reusing the local one's `call` and `/events`
reconnect, and checks the URL and token on opening by asking `source`. The token is kept by the main process per URL
(`remote.json` in the app's userData, mode 0600, encrypted with the OS keychain where there is one), so the next start
opens straight away; the window never receives it back, and `closeSource` keeps it. Two limits: the Phone page's own
settings are `PHONE_REFUSED` by the server (they are changed on the machine it runs on, and the page says so when the
source is remote), and `copyFile` always sends the file's bytes, since the server's path names nothing here.
`src/backend/info.ts` `isRemote(typed)` is the URL test, shared with Node (the renderer matches `/^https?:\/\//`).

**Setting it up** (the person does this; agents never run `tailscale`'s writes: the app runs them only on the person's
own press on the Phone page, which the phone itself may not call). The Phone page is these steps, numbered, each
holding what it needs and turning to a ✓ once the app can see it is done:

1. Tailscale on this machine, with MagicDNS and HTTPS certificates on.
2. Tailscale on the phone, signed in to the same tailnet and switched on (it must be on whenever the phone uses YAWN;
   otherwise its browser just can't open the page). The step lists the tailnet's Android and iOS devices and whether
   each is connected (`tailscale status --json`'s peers).
3. Once, in a terminal: `sudo tailscale set --operator=$USER`, so the app may run `tailscale serve`.
   If Tailscale also serves a folder or a Unix socket (anywhere), it lets only root change what it serves, operator
   or not; the Phone page names any such folder and gives the `sudo tailscale serve --https=<port> --set-path=<path> off`
   that removes it, and the error from the box says so too (with the `sudo` serve command as the other way out).
4. Tick *Serve it on the tailnet*: the app runs `tailscale serve --bg --https=<tailnet port> http://127.0.0.1:<port>`
   (and `… off` when unticked), and lets what comes through it in. Both ports are under *Ports* there (8443 on the
   tailnet by default, leaving 443 to whatever else this machine serves). What goes wrong here shows in this step.
5. Scan the QR code with the phone (or open `https://<machine>.<tailnet>.ts.net:8443/` and paste the token).
6. Sign in with your username.
7. Add to Home Screen.

The phone runs the build the app was started from (`.run/renderer`, which `npm start` rebuilds); the Phone page shows
its commit (`__BUILD__`, defined in `electron.vite.config.ts`).

## Don't validate; read defensively

The store is event sourced and untyped (egdb), and its data model changes over time. So the app accepts what it is
given and checks it where it is used, not where it is written:

- **Don't refuse a write** for its shape, its type, its values, what it links to, or who owns or has its target: any item may have any values, any type, any links, sit anywhere and be assigned or owned by
  anyone. A type's params are advice (docs, and the bots' schemas), never a check.
- **Validate when reading**, as far as that use needs: a file path that is no file says so where the file is read; a
  URL that is not a web page, where the page is opened; a name, where it is resolved to an id. Values nothing uses are
  ignored, not stripped. egdb's walk cuts a loop along the path that makes it, rather than writes preventing loops.
- **No special cases for how an item stands** in views and lists: there is only who owns it and who has it (see the
  top-level rule).

- **The exceptions** are where the app meets the outside world and skipping a check would do real, irrecoverable
  damage (a Slack write, a port, a token, the phone's access), and the contracts of runtime interfaces (a tool's
  arguments, a script's return value). egdb's own rules (undo only your newest change) stay.

When in doubt, remove the check and handle the bad value where it is read.

## Read the store only through egdb's primitives

**Invariant: everything read from the store is read with egdb's own primitives**: `values`, `links`, `find`, `walk`,
`log` (the client's `EgdbClient`), and in the window egdb-client's cache and hooks (`useEntity`, `useWalk`, `useFind`,
`useLog`, `egdb.load`, `egdb.preloadWalk`). Don't write a walk, a search, a filter or a cache of your own:
- **A tree** (notes, ownership, anything along links) is egdb's walk: `useWalk` in a component; `computeWindow` over
  the cache (`egdb.view()`, loaded with `preloadWalk`) outside one; `shared/walk.ts` over the engine's data in the
  backend. Never recurse over links by hand.
- **In the backend**, the engine reads only `EgdbSink.view()` (egdb's cache, with its pending writes: a running `batch`'s too, egdb's `batch`) and
  `egdb.findLoaded`, through the shared model (`infoOf`, `others`, `placeOf`) and shared/reads.ts; it writes only egdb
  ops (`EgdbSink.put`, in the engine's `put*` helpers). It keeps no item of its own: what it holds in memory is only
  what egdb doesn't (marks, runs going, a script's run count and last error).
- **Missing in egdb?** Don't work around it here. Ask a person for explicit approval first; then it is added to egdb
  (by Chromie, who builds it).
- **Sync or async.** A sync read inside an action (`Egdb.batch`: name lookup, assigning, a type's scripts) uses
  `findLoaded` over the cache, which sees the batch's own pending writes. An async read calls egdb's `find` directly
  (`findIds` in shared/reads.ts), after the backend's writes so far have landed (`EgdbSink.flush`). In the window, `useFind` shows the cache's
  matches first and fills in from the server.
- **No known exceptions.** `overview` carries only what egdb doesn't hold: who is signed in, and the backend's memory
  (the bot running on each item, each bot's runs, each script's runs, which scripts are running). See the top-level
  rule: all data is stored in egdb.

## Deploying it on a server

[`deploy/DEPLOY.md`](./deploy/DEPLOY.md) puts the headless backend on an always-on Ubuntu 24.04 VPS (Hetzner),
reached only over Tailscale, so the phone and the laptop work with the laptop off and the bots run Claude there.
The kit is `deploy/`: `install.sh` (idempotent, `--update`/`--no-tailscale`/`--no-claude`), `workflows.service` (the
systemd unit: `node out/main/backend.js --file /var/lib/workflows/store.sqlite --tailnet --phone-port 47392`),
`backup.sh` with a daily timer, and `doctor.sh` (read-only checks). **When the backend's flags, ports or data layout
change, update `deploy/` in the same commit** — the unit and DEPLOY.md must match the backend.

## Special rules

[`docs/special-rules.md`](./docs/special-rules.md) lists every place the app treats an item type, a value, a link
or an id specially, and whether the backend or the window does it. **Add a rule to it only with aatack's
explicit approval.** When you change or remove one, update that list in the same commit. The list is meant to shrink.

## The paradigm

[`docs/paradigm.md`](./docs/paradigm.md) is the idea, in a page.
[`docs/items.md`](./docs/items.md) is how it is built; read it before changing the engine.

- Everything is an **event**, topics included, held in egdb as entities joined by `comments` and `notes` links. These
  follow egdb's structure, a graph: **an item may sit in any number of places** (several chats, several notes trees),
  and a note in two parts of a tree is wanted. A link adds a place and taking it off takes off only that one; nothing
  moves an item out of one place because it was put in another. Bots link to what exists elsewhere rather than copying
  it. Views work relative to where an item is shown, never to a single "parent". A **topic** is the one type people write (a comment, a task, a note: the old `task` and `note`): `text` (its
  first line its title), `open` (only its checkbox in a tree of notes: true unticked, false ticked, absent none; no
  status), and `section`. Which view it opens on is the window's, not the item's (see **Views** under UI). Its comments are its history; its notes a tree of topics. A topic is a
  **task** while someone owns it (who is to see it through: `isTask` in `shared/views.ts`); whoever has it (its
  assignees) is to action it now. Dropping it takes both off and writes nothing else. Unticked notes mark what still
  needs working on. Speak of owners and assignees only: there are no blockers. To wait, a topic is assigned to a
  script (or a bot or person). Topics don't depend on, or attach to, each other: a task in another is a card in its
  chat. There are eleven types: `topic`, `script`, `link`, `github_pr`, `file`, `slack_message`,
  `slack_channel`, `bot`, `user` (a person), `computer` and `widget`. A type the app doesn't know is never hidden, and is treated as a topic
  would be (its likeliest name as its card; it opens on its comments), as an older build's `task`, `note`, `process`,
  `search` and `approval` items are. Every entity with a type is an item: none is hidden, read specially or migrated.
- **Widgets** (`widget`; its doc is `WIDGET_DOC` in `engine/itemTypes.ts`): `name`, `source`, `queries`, `tools`. The
  backend runs `source` as a script (`Engine.renderWidget`), as the person looking, with only `queries.<key>()` to call and
  `card` (drawn in a chat, or on its own); `WidgetView` draws what it returns: markdown, `{ html }` in a frame with
  `allow-scripts` and a CSP that fetches nothing, or JSON. The frame's `yawn.query`/`yawn.tool` come to the window by
  postMessage and go to `widgetCall`, which runs only that widget's own query or tool. Nothing drawn is kept.
- **Find with AI** (`engine/aiFind.ts`, kept apart to remove in one go): Ctrl+Enter in a finder's search line starts a
  one-off `claude -p` (opus, no folder, no built-in tools, no saved session) with only the app's reading tools (Slack, GitHub
  and calendar reads too) and `add_results`, which takes URLs as ids (shown as the item they look like) (the MCP server's `find-` scope); the window polls `aiFound` and shows what it found first, as "Found with AI". The inbox keeps
  its search text and what was found in its view on the stack (`View.find`; home's in `workflows.homeFind`), so Back
  brings both back.
- **Inferred types** (`shared/infer.ts`): what an item looks like from its id and values (a Slack link a Slack
  message or channel, a GitHub PR link a `github_pr`, any other URL a `link`; values only one type has, that type).
  URLs in text are pulled in by it; an id no item has is shown as the item it looks like (`Engine.inferredInfo`, not
  kept); the debug view shows what an item looks like and, when its type differs, offers to set it (`setInferredType`).
- **People** are items too (`user` items, in no item, whose id is their username); they sign in to the
  app by typing their username (no password: the app is local). Anything can be **assigned** to people, bots and
  scripts: an `assignees` link from the item, not an item (`Engine.setAssignee`; what someone has is their links
  followed backwards). Tasks, bots and scripts have an **owner**, a person or bot: an `owns` link to it. A bot or script
  is owned as it is made; a topic only once it is given to someone (`assignees` as it is made, or assigned later while
  nobody owns it; the window's `create` gives it to its maker), so comments and notes are nobody's. The owner is
  whoever made or gave it (a person, or a bot itself), else nobody, when there is no natural owner (a script, the
  system, an MCP client) (the `set_owner` tool changes it). Who made an item, and when, is who set its `type` value; a move changes neither. It
  is a person's turn when they have it (`withYou`).
- A **bot** is an item of its own (a `bot` item, in no item, its settings in its params): a name,
  instructions, a provider and model (opus by default), a `cycle_minutes` (30), and a folder and
  Claude session of its own, which last. Its comments are its own chat; writing there gives the bot nothing unless it is named, as anywhere.
  **Bots and scripts run by one rule** (`Engine.due`), **on one item at a time**: the runner checks each second; for
  each one not running, it takes the first item assigned to it (the longest held first) that it hasn't run on in the
  last `cycle_minutes` (`CYCLE_MINUTES`), unless someone else assigned it to it again since; a person writing in an
  item while a run on it went on makes it due at once (without making its whole history news again). The marks are in memory only. Changing its settings doesn't wake it; Wake now runs it on its first held item at once. A run may
  end with a `handoff` (optional, in its output): done for
  now, so its next run starts a fresh session told the handoff once (else it carries on, and Claude's auto-compaction
  keeps the session in bounds). Due more than `bots.idle_minutes` (30) after its last run ended, it starts a fresh
  session too, since the prompt cache is cold by then; a fresh session also gets a recap from the edit log
  (`Engine.recap`: topics given to or taken from it, what it wrote, each named beside its id). A run is asked to action
  its item and give it a new assignee, and told what is new in it since it last ran on it (`promptFor` in
  `workers.ts`: people's comments as written, after their name; anything else in [brackets]; `[current topic ID: …]`
  every ten lines). It answers with
  `{ updates: [{ item, message?, items?, assign?, drop? }] }` as structured output (`close` is drop's old name). An item it says
  nothing of who has goes back to its owner, unless it is left waiting on something (`Engine.settle`).
  It is told never to drop a topic unless someone explicitly asked it to. The runner remembers, in memory
  only, how its last run went, which items its session has seen, and where it last ran on each item; none of it is
  written to the store, and a restart forgets it (what a bot still holds is then due again).
- A `script` is a bot without a model: it can sit on its own (with a `name`), is given topics as a bot is (`@` it,
  or assign it), runs by the same rule, and runs its JavaScript on one topic a run. Its source is the body of a
  function of `tools`, `item` (what it runs on) and `focus` (the item on screen, when a person ran it); the older
  `context` is still in scope, and a source declaring its own `item` still runs (`runScript` nests it). The app keeps
  what it has run on (in memory); it need not. **The loop runs only the scripts reached from the person signed in**
  along `owns` links, through bots they own, recursively (`runnableScripts`); any other runs only when pressed. A script
  may be owned by an **item type** (`set_owner` to `topic`, `bot`…): every item of that type offers it in its right
  pane, under its actions (`typeScripts`, in `ItemInfoDetail`), as a card that runs it on that item; a script on Focus
  shows them at the top of its right column instead (beside its notes: Generate writes its source from them). A script's card
  (`ScriptCard`: in a chat, pinned in the right pane) has a play button that runs it on the item it is in, with the
  item on screen as focus (`runNow`'s `item` and `focus`). Like a bot, it runs while
  someone owns it: it can't drop itself, a run that throws says so in its chat (once per new error) and it runs
  again on its cycle, and dropping a topic it sits in leaves it be. `mentions(topic)` and
  `refs(item, type)` help it read what it was asked. See `SCRIPT_DOC` in `itemTypes.ts` (the summary, in item_types) and `SCRIPTS_GUIDE` in `src/shared/paradigm.ts` (`paradigm` `page: scripts`: scope, tool answers, returns, memory, trying it, and a worked Snooze that `test/engine.mts` runs; keep it in step with `runScript` and `runScriptItem`). Useful scripts (Snooze, Slack wait, Merge) are
  made in the app, not written into the code; the default actions hand topics to them by name. There are no custom actions any more: a script
  owned by an item type does their job; `run_script` runs code once, given `item_id`, `focus_id` and `script_id` as a script would be; it answers what it returns without acting on it.
- The chat input sends a comment by default; `@` a bot or a person in it to hand them the item (and take it
  off the sender). With nothing typed it offers the default actions, a curated list in code
  (`renderer/src/defaultActions.ts`): assign to the last bot, and, when scripts by these names exist, "Slack wait" for each recent Slack message and "Snooze" for an hour or a day. Tab steps through the
  choices; its icon and hint show which.
- Nothing about the running app is stored: what is running is held in memory.

## Terminology

- **Item** is the general word for a thing stored in the database (an egdb entity): every event is an item.
- **Topic** is the `topic` item type: what people write. Its items sit in it (`comments` and `notes` links).
  The MCP tools' names (`list_items`, `get_item`, `item_id`, …) still say *item*; a bot's prompt says *topic*
  (`[current topic ID: …]`, `[topic: …]`).

## The unsafe rule

**An action that changes anything outside this app is `unsafe: true`.** That covers posting, commenting, reviewing,
merging, sending, deploying and deleting, in any integration.

- `unsafe` is a required field on `Action`, so every new action has to declare it. If in doubt, it is unsafe.
- **For now it is a label, not a gate** (aatack, Nov 2026): bots, scripts and custom-made scripts are given every tool,
  unsafe ones too (the only ones are GitHub's, which a bot could run with its shell anyway). The
  bots' instructions say to act outside the app only when a person asked. The MCP page marks
  unsafe tools. There are no approvals any more.
- Slack (`slack.ts`) is the app's one integration with tools: its reads are safe (through a cache in the backend's
  memory: names a day, channels an hour, messages five minutes). Its one write is `slack_post` (unsafe; aatack, Dec 2026):
  `chat.postMessage` to an internal channel only, every message starting `🤖 `. `internalOnly` reads the channel fresh
  and refuses a Slack Connect channel (shared, or invited to be), a DM, a group DM, or one Slack doesn't say of; `slackCall`
  calls `READS`, and `WRITES` only when asked to write, and never tries a write twice. A Slack message's link
  in a comment (or pasted alone) is pulled in as a `slack_message`, whose card reads the message as it is shown.
- **Bots have a shell** (auto mode), and `gh` is logged in. Give bots no new credentials lightly.

## Pins

An item sits in at most one topic (its `comments` or `notes` link: `parent_id`, `via`). Anything can also be **pinned** to any item: a `pins` link
from it, saying the pinned item is useful in actioning it (a subtask, a pull request, a preview link, a file). Followed
backwards, pins say where an item is referenced. `ItemInfo.pins` / `pinnedIn` list the ids; `ItemInfoDetail.pins` /
`pinnedIn` the items. Pinning moves nothing and counts for nothing else (runs, dropping).

- **Made**: the `pin` tool (`link_items`, its old name, still answers; `unpin: true` takes them off), `pin: true` on an
  item in `add_items`, a task as it is made in another's comments (pinned to it), a person's right-click: *Pin to
  <the item on screen>* (or *Unpin from*) and *Pin to…* (a picker), and the + beside either list in the right pane.
- **Shown**: in the right pane of every item's view, as pills in two lists, *Pinned* and *Pinned in* (`Pins`); on a
  phone, in the debug view. A pin's × takes it off; each list's + opens the picker, to pin what is picked, or (Tab) to
  make a set of notes there.
- A URL mentioned in a topic's text is still pulled in as an item (its id the URL), but in no topic: it shows in no chat
  until someone pins it.

## Notes

An item's Notes view (a set of notes, made from the right pane's +, opens on it while it has no comments) is a dense tree (`notes/NotesView.tsx`), worked as
entity-graph's outliner is, with its pins in the right pane as every view's are. Everything of it is in `src/renderer/src/notes/`
(the view, its store, its CSS); what it shares it takes from the rest (the picker, the text box, the find
line, markdown). A note is typed in the app's one text box (`Editor`, as the chat input and every other text is: Markdown drawn as it will look, pills for references, `@` inserts one)
and drawn by the one `Markdown`. Its structure is only `notes` links: the items in each topic's notes (`subtree` walks
the root's notes, then topics' notes below it; anything else is a leaf; added there by `addItems` with `notes`). Typing a title in the
picker of the right pane's + and pressing Tab makes a topic showing its notes (`newNotes`), in no item, pinned there. Every change shows at once and is sent after (`notes/store.ts`: pending ops over what was read, in order, a new note
on a temporary id until the backend gives its own), so nothing waits on the backend. It is set in the theme and serif
chosen in the menu, as the app's lists are.

Keys: `w`/`s` (or the arrows) move, `a` to the parent, Home/End; ←/→ fold; `d` opens the row (a note as its own tree,
anything else as itself) and `Shift+A` (or Alt+←) goes back; Enter adds a note in the row, `/` a section, `?` a
checkbox, `e` edits (Enter, or pressing another row, writes; Escape doesn't; leaving the window or the view keeps the
draft, per note, to finish); `Ctrl+/` toggles a section, `>` steps the checkbox (none, open, ticked); `x` then select
where it goes and `x` again moves the row there (out of the note it is shown under, into the one selected: anywhere
else it sits, it stays), `r` then select what and `r` again puts it in the row, `Shift+R` the other way, the row into
what is selected (both add a link, leaving the old place as it is; either `r` finishes a link; either across
trees reached with `d`; the corner says what waits, and its Pick… opens the app's picker); Delete/Backspace takes the
row out of the note it is shown under (anywhere else it sits, it stays); `q` sections only, `Shift+Q` open ones only; Ctrl+F finds (Enter hands the keys back),
Escape clears a find or the filters. Where each tree was left (the row, what is folded) is kept per note. The wheel
anywhere on the page scrolls the tree.

**Margins** (`Margin.tsx`): on a desktop a chat and a tree keep to a column (`--col-l`, `--col-r`) with a margin to
its right, outside it; there, level with each topic, an icon with how many notes it has (in a chat) or comments (in a
tree) (`ItemInfo.comments`/`notes`, counted by `toInfo`), and one with how many pins it has (`Pins`, the right pane's
lists, which are also an item's Pins view). Pressing it opens that view over the page, its top left at
the right of the icon, always 380px wide, as a comment thread opens beside a document, moving nothing under it; on a
phone it opens beneath the row (`previewAtom`, drawn by `Preview` in `App.tsx`). It is
the same view as the main one: the chat with its input, or the tree with its keys, `bare` (no title, parent or find
line), without margins of its own. It is a dialog while open (`openModal`; the views in it read `DialogContext` so `modalOpen(mine)` leaves them
their keys, and the tree's wheel is left alone); Escape leaves a box being typed in, then shuts it; pressing outside it
or its icon again shuts it. Who else has the topic (`ItemInfo.assignees`, less the person looking) shows there too, lit
while a bot works on it.

Bots read a topic's notes at its focus, as text (see the four sizes below): `get_item` gives them as `focus`, an
indented tree with ids, cut at 100 lines with the ids to ask for the rest; a run's prompt tells its item's pins so.

## The search page

**Help** (the ? beside who is signed in, at the foot of the left pane, `kind: 'home'`), **Integrations** and **Types** each open on a guide:
`guide(page, reader)` in `shared/paradigm.ts`, in sections written once for two readers (`GuideDoc.tsx`). *For people*
is markdown that draws a link to `#<page>` as a button that goes there (`#next` does Next; `GoContext` in
`Markdown.tsx`) and `code` as keys; *For bots* is the raw markdown, which Copy copies and the `paradigm` tool answers
(`page`: home, integrations or types). Home's is `PARADIGM`, the MCP server's instructions. A change to the bots' text
is a change to what bots are told. **Inbox** (Ctrl+L, the items view, or nothing on the stack: signing in empties the
stack, so it is where a person lands) is the person signed in's own item, shown as any item is
(`selected` in `useWorkflows` is them): its title is their name, it opens on their Inbox (the `assignments` display: the finder: see The
finder, under UI), and its header, right pane and views are every item's. Your own Inbox has a Help link above the
finder; with nothing open assigned to you, Help's cards instead (`GuideDoc` with `people`: no toggle). Only Home's finder makes topics with Tab. A bot's or another person's home is their item. There are no configurable sections
any more: an older build's `search` item (its `sections`) shows as a plain item of its type.

## Integrations

**This is how every integration works** (aatack's direction, Oct 2026). Each is an `Integration`
(`src/engine/integrations.ts`), drawn by the Integrations page from that alone. `github.ts` (over `gh`) is the model.

- **Auth is written once and reused**: a CLI's own login, a token, or OAuth. A new integration picks one rather than
  building its own.
- **Tools are a registry**: thin wrappers round the service's calls, each marked **read** (safe) or **write**
  (`unsafe`: see the unsafe rule). Their tools join the actions, so bots,
  scripts and the MCP see them as any other. (Later: who may run each tool, per automation, or for some users; for
  now, anyone may.)
- **Setup** is custom where it must be, under rules: each value it is set up with (a token, a default repo, a channel
  allowlist and other app-specific permissions) is its own field, with how to get it beside it. A value is always
  shown, unless it is a secret: then only that it is set, with a way to remove it. Values are settings
  (`integration.<id>.<key>`), secrets encrypted.
- **Triggers** (webhooks, or what the service can tell us has happened) are listed last. Until one is built, a script
  polling the read tools stands in.
- On the page, each integration has four sections, each folding: **setup, read, write, triggers**.

Google Calendar (`calendar.ts`) is read only, from the person's own calendar's secret iCal address (`ical_url`, a
secret): no Cloud project and no OAuth (an OAuth prototype was tried and taken out, as too much setup). `ical.ts` reads
the feed with ical.js, expands repeating events, keeps Google's event ids and holds the feed for a minute. Only that
one calendar: no colleagues' free/busy.

Computers (`computer.ts`) are E2B Desktop sandboxes, by an API key (`e2b_api_key`, a secret), behind a
`ComputerProvider` (tests hand in their own: `EngineOptions.computers`). The bot is the model: the app gives only the
computer. A `computer` item's id is the sandbox's, made by `computer_start` with its `stream_url` and nothing else (no
topic, no UI). Its state (running, paused, stopped) is read from E2B, never stored; every computer pauses itself
`TIMEOUT_MS` (30 minutes) after it starts or resumes, fixed, and E2B keeps it paused `PAUSED_KEPT_MS` (7 days). Its screen is 1280×800, so coordinates are never scaled.
An action answering `{ image: { data, mimeType }, … }` (`isImageAnswer`) goes over MCP as an image, the rest as text. Its live
screen is a webview in the main process's in-memory `computers` session, which adds the stream's headers (E2B's traffic
token) to each request to `<port>-<id>.<domain>`: asked of E2B (`computerHeaders`) each time the view opens, held in
the main process only, never in egdb. The phone, with no main process, says the screen shows only in the desktop app.

Slack (`slack.ts`) predates this and is still to be moved into it; Deepgram (a key for the window, no tools) is
setup alone.

## Layout

```
src/engine     everything but the window; plain Node, so the tests drive it headlessly
  engine.ts      topics and their items, assignments and owners, what bots and scripts run on, the loop
  store.ts       the store, in memory; every change goes on as egdb ops; older items read as topics
  egdb.ts        the store's home: writing to egdb, reading it back, running egdb-server
  itemTypes.ts   the item types
  presets.ts     what the chat input can send
  actions.ts     the actions on items: the MCP tools
  script.ts      scripts, in QuickJS
  schema.ts      JSON Schema from the zod shapes: forms, docs, the bots' output schema
  mcp.ts         the MCP server: the actions, in two scopes
  settings.ts    configuration in the store: the MCP port and token, integration secrets (not used yet)
  admin.ts       what the Integrations and MCP pages show and change
  workers.ts     the bots' runner: one run at a time per bot, on one item, by its provider (`claude -p`)
  integrations.ts  the interfaces: Action, ItemType
src/backend    the backend as a process: an HTTP API (api.ts, answered by http.ts) and a change stream for the app,
               the phone's listener (http.ts); info.ts, where a source keeps its things
src/main       Electron main: finds or starts the backend, passes the renderer's calls to it
src/preload    the renderer's API (WorkflowsAPI in src/shared/types.ts)
src/renderer   the React UI; public/ the PWA's files; src/transport.ts and src/phone.ts the app in a browser
test/          engine.mts: the whole engine with a fake gh and fake bots;
               phone.mts: the two listeners, the phone token, the tailnet's gate and the HTTP transport;
               egdb.mts: the store against a real egdb-server, the backend process on a fresh source
```

## UI

- **One of each control.** Menus and pickers are the app's `Dropdown` (`components/ui/Dropdown.tsx`, with
  `menuClassName="popover"`), not a native `<select>` .
  Tooltips are `title=` as ever: `Tooltips` (mounted once in `main.tsx`) moves each to `data-tip` on hover and draws it
  as a small popover, so the browser's own never shows. Don't add another tooltip component.
- **Two kinds of form.**
  - The forms used all day are condensed: the new-item form, and the chat input
    (`Composer`: one growing line, its preset's icon and hint, Tab between presets,
    Enter to send; what is typed is kept per item in
    `draftsAtom`, in local storage, until it is sent). Keep them tight.
  - Everything else (settings) uses `SchemaForm`, through
    `Form` in `forms.tsx`, which adds the app's own editors (`secret` for tokens).
    `withHints` gives the engine's schemas text boxes for prose fields.
  - `SchemaForm` and `SchemaBuilder` are copied from entity-graph
    (`components/schema/`, with the `ui/` primitives they need and its `index.css`
    tokens). Keep them in step with entity-graph rather than editing them here.
- **Rule: show anything at one of the four sizes.** Whenever the app shows an item (or anything else: a person, a
  bot, a result), draw it as its avatar, pill, card or focus from `sizes.tsx`, not with markup of its own. An exception
  needs a good reason: weigh it first, mark it in the code with a comment saying why, and say so plainly in the task
  or commit that adds it.
- **Four sizes.** Anything is drawn as an avatar (its picture in the chat), a pill (inline in text, as `[id]()` is),
  a card (in a chat or list, by its type: `CARDS`) or its view (filling the window: see Views).
  They are all in `sizes.tsx`: a new type's views go there. Each but the avatar has a text version, what would appear
  in it, for models (`shared/text.ts`): `pillText` (its short title, cut with an ellipsis at `PILL_MAX`), `cardText`
  (all the text it holds) and `focusText` (its default view: a chat's latest messages, notes as nested bullets, else
  its values; `offset` and `limit`, saying what was left out and the offset for it). `ids` adds ids (in focus, a column
  on the left); bots always get them (`Engine.view`, `get_item` with `size`, the prompt's lines), Copy doesn't. The
  default pill and card draw these. **Status** (`status.tsx`): where it says something (a bot working and for how long
  on what, starting soon, at a usage limit or offline; a script running or due), a dot after the pill's name, and the dot and a
  line in a card. The other assignees of an item show as cards over its chat's input. What the text and the window
  share (`displayOf`, `focusKind`) is in `shared/views.ts`: a type's text goes in step with how it is drawn.
- **Views.** Every item, whatever its type, has the same views, chosen from its header (pressed anywhere but a button: `viewMenu`),
  the item menu's Open, or the keys (`c` Comments, `n` Notes, Shift+C or Shift+N Split, the keys in the chat input or the
  tree). A view picked so is kept in the window only (`itemLocal.ts`: local storage by item, swept after 30 days unused),
  never on the item: nothing on an item (no `display` value) says how it opens, and bots can't set it. Without one,
  its type's (`DISPLAY` in `shared/views.ts`), but a topic with notes and no comments opens on Notes (`displayOf`): **Focus** (its type's own: a
  file itself, a bot's settings and runs (`BotView`), anything else's details), **Comments** (its chat: any item can
  be commented in), **Notes** (its tree: any item can have notes), **Inbox** (`assignments`: what is assigned to it, then what
  it owns, and so on: the finder for that item; a person's or bot's home), and **Debug** (pushed, the same
  for everything). People and bots open on Inbox; topics and scripts on Comments; the rest on Focus.
- **The same design rules as entity-graph:** no motion, no pointer cursor,
  restrained colour, tone rather than borders. **For now, the Demo theme alone breaks two** (asked for in topic
  8b904529, "Demo theme styling", to make it demo-ready; temporary): it has Flow's motion (short eased transitions:
  the whole column sliding in from the left after Back, from the right after Forward, popping in when opened (`<html data-nav>`; the column is keyed on the view, so it moves once per change), menus scaling in, the left pane's sections folding, hover tints; `@media (prefers-reduced-motion:
  no-preference)` in `themes.css`, outranking `index.css`'s rule against motion), and a spot of colour (each item
  type's icon its hue, `t-<type>` from `typeClass`; the left pane's sections; buttons by purpose, as `tone`s:
  `assign`, `unassign`, `drop`). Every other theme stays still and grey. Tailwind v4 provides the tokens.
  The app's own CSS (`styles.css`) sits in `@layer components`, so the
  components' utilities win over it. Its buttons are `button[data-ui]`, so it
  never styles the components' buttons.

- **Styles on trial.** For now the left pane's menu switches between three themes (Linear, the default, dark; Notebook, light
  and warm; Terminal, dark and in Fira Code) and five serifs (or none: the UI's own font) for what the human typed (their messages, the chat
  input, topic titles). each in a light or a dark mode. `appearance.ts` keeps the choice and sets `data-theme`/`data-serif`/`data-mode` (and `.dark`) on `<html>`;
  `themes.css` holds the overrides (Blueprint, asked for in topic 580460c1, is a drafting board: a cyanotype dark, a whiteprint light, a grid under the sheet). Code is Fira Code everywhere; weights lean light.
- **The content pane is a stack of views** (`views.ts`, a Jotai atom kept in
  local storage), with a second for what Back took off (`forwardAtom`), each kept to 250 (`HISTORY_LIMIT`). Opening any
  view (the list, Next, links, Open, Debug) pushes it and clears the second; Back moves the top onto the second;
  Forward moves it back. Nothing else touches either. A view is `{ kind, id }`: `item` shows an item in the view picked for it here, else its default (see Views); `debug`
  (`DebugView`) shows the item as egdb holds it (`inspectItem`, read from the window's egdb): its id, who made it and when (who set its
  `type`), its values (a comment's are just `type` and `text`), and its links, each with when and by whom. A new kind of view is a new `kind`.
- **Three columns, the same for every view** (on a desktop; a phone has the middle alone, and its menu at the top
  right). **Left** (`SideNav`): the pages (Help, Inbox, Bots, with how many are working, Integrations, Types, MCP, Phone
  (only in the app), Edit log), views on the stack like any other; below them, a menu with Sign out, Close source and
  the look (style, mode, serif). **Middle**: the view, under its header: Back, the item as its pill, and Next; pressed
  anywhere else, an item's header opens its views (and Debug, and Rename for a topic). **Right** (`side-pane`): for an
  item, its assignees and owner (`AssigneePill`, `OwnerPill`; beside the assignees, `AssignMeButton` adds or takes
  off the person signed in, as Ctrl+U does anywhere) and its actions as buttons, then its pins
  (`Pins`); for Home, whose it is. On a phone the header has the assignees and actions instead.
  The middle is its full width: the header always spans it and every scroller reaches the right pane. A chat, the
  finder, notes and pages keep to a reading column by padding (`--gutter` in styles.css: 12px from each edge, centred, at most 920px wide; a row's margin icons sit in the row beside it, so no room is kept for them; topic b38751ba); a focus that wants the
  whole width fills it (`view-body fill`: a file, a bot, a link, whose focus is the page itself,
  `LinkFocus`: in the app a locked-down webview in the `persist:links` session, top-level as in a browser so sign-ins
  work and last, its user agent without Electron's name; on the phone a frame). An HTML file's preview is a webview too
  (`HtmlPage`, `main/filePages.ts`): in the in-memory `files` session, at `yawn-file://<a host per item>/<name>`, read from
  the backend on each load, with the page assets beside a file on this machine (never data files, dotfiles or anything
  outside its folder); links out open in the browser. On the phone it is a frame with scripts but no origin.
  **Next** (a button in every header on the desktop, in the menu on the phone, and Ctrl+Enter anywhere)
  goes to the next item assigned to you that you haven't looked at in the last half hour, never the one on screen.
- **The items view** (`ItemsList`) is what shows when the stack is empty, and
  Ctrl+L puts it on top (or, when it is already showing, puts the cursor in its
  search line); a view is never pushed onto an identical one; Ctrl+W and Alt+Left take the top view off, and Alt+Right puts the
  last one taken off back on (`forwardAtom`, cleared by going anywhere new); the main process catches them in
  `before-input-event`, so the window's menu doesn't close the window. Typing filters titles fuzzily; the arrows
  move; Enter opens; Tab makes a new item with the typed title; Escape with nothing typed goes Back. What the items view opens is pushed as anything is, so Back
  returns to the list.
- **The finder** (`ItemsList`) is one view: home, an item's Assignments, and every item picker (`ItemPicker`, the
  same list in a modal, picking rather than opening: one item, or with `multiple` toggling each) show the same
  **sections** (`FINDER_SECTIONS` in `sections.ts`), for whoever it is for (`recent.who`, else you): **History** (what Back goes through: the views of items below the one
  on screen, the nearest first, each once, never what Forward would bring back; read from `viewsAtom`, the rows by
  `api().items(ids)`), **Assigned**,
  **Owned**, **Pinned** (what is pinned to them), **Recently unassigned** (what was assigned to them and no longer is,
  the latest 16, from egdb's history of `assignees` links), then, while something is typed, **Everything else** that
  matches. Pinned and Recently unassigned come from the store (`Engine.finder`). An item shows in every section
  that has it (Everything else only has what none above does). Given `act` (home, Assignments), Assigned, Owned and Pinned show even when empty, each with a + that
  opens the picker and links what is picked. People pickers offer people and bots alone (`sections={[]}`). Each
  section shows a number of rows before an "n more" row (Enter or a click shows the rest). Home shows 12 a
  section; pickers in a modal, 6. Recently viewed is kept by the app, in local storage (`viewedAtom`). A
  row's grey text says only what its icon can't (what a script waits for); "needs you" and "waits for a bot" are
  the icon's job.
- **Text is markdown, always through `Markdown`.** Rule: any text that is or could be markdown-like, anywhere in the
  app (messages, notes, descriptions, bot output, script results, code samples, new views too), is drawn by
  `Markdown` (`components/ui/`, react-markdown with GFM; fences drawn by `CodeBlock`), never as a raw string or a
  second renderer. Code that is not inside prose goes in as `fenced(code, language)`. `[id]()` in it is drawn as that
  item's pill (`ItemRefContext`, `Pill` in `sizes.tsx`).
- **Picking** is `ItemPicker`: the finder in a `Modal` over the blurred window, calling back with the item (or
  bot, or person) picked (Enter or a click); Tab only where a caller gives `onTab` (the Tasks view starts a topic). With `multiple`, its `value` and `setValue` are a list:
  what is selected shows first, ticked; picking a row adds it, or takes it off.
- **Who has an item** (`AssigneePill`, in the right pane) shows their name, or with more than one, their pictures;
  clicking it opens the multiselect picker over people and bots. Its owner (`OwnerPill`) is one, or nobody.
- **`@` in the chat input refers to a bot, a person or an item**: typed at the start of a word, it opens the finder
  (`ItemPicker`), and what is picked (or made, with Tab) takes its place as `[id]()`, and the cursor goes back to
  the chat input. `Markdown` draws such a link, to nowhere with an
  item's id as its text, through `ItemRefContext`: the app gives `ItemRef`, the item's icon and title, which open it.
- **Ctrl+F finds in the view.** On the items view it is the search line; over a chat it opens `FindLine`, and the
  chat keeps only the items whose *displayed* text (`shows`, markdown stripped) has the phrase, marked in yellow
  (`Markdown`'s `highlight`). The phrase (`findAtom`) belongs to the view and is cleared when the view changes.
- **A task is a card** (`TaskCard`, for a topic `isTask` says is one: someone owns it): its first line, with
  a pending ring. Clicking it opens it. Once nobody owns it, it shows as its words, as a comment does.
- **A topic's chat is its comments** (`Chat`: its `comments` links, in the order they were added), each as its
  card: a comment (or a topic nobody owns) its words; a task its `TaskCard`; a script (`ScriptCard`) its name, what it does, how it stands, and a play button;
  Agents are told that what should show in the chat must be an item in the topic.
- **The app never moves on by itself.** Whatever the human does to the topic on screen (sends, drops,
  hands on) leaves it on screen; they press Next (or Ctrl+Enter) when they are ready; Ctrl+Shift+Enter drops the item
  on screen, then is Next. Both are caught in the capture phase (App.tsx), before a text box's own Enter. Moving on automatically when a topic
  was dropped confused people (and, misfiring, stopped voice recordings), so it was taken out.
- **A view's title opens its item's menu** when right-clicked: Open, Debug, Rename (for the topic on
  screen: its first line becomes a text box, `renameAtom`) and its actions. `[id]()` references in text (topics, bots,
  people) have the same menu on right-click.
- **The Types page** (`TypesPage`) lists every item type: what it is for, its fields (the
  Fields button: its params' schema and its data), its actions (the app's own, in `itemActions.ts`), and
  the **scripts it owns** (`typeScripts`), as cards that open them; **New script** makes one owned by the type. Every
  item of the type offers those scripts in its right pane. Bots add them as any script (`set_owner` to the type).
- **Starting** (`Start`, before anything else): a username and a source, both needed. Opening the source
  starts (or finds) its backend; signing in makes the person if there is nobody by that username yet. Both
  are kept in local storage (`userAtom`, `sourceAtom`), and the preload sends the username with every call.
  The left pane's menu has Sign out and Close source (which stops the source's backend, if the app started it).
  Everything is as that person sees it: `withYou`, Next, the recent lists. Another source starts with an
  empty stack of views.
- **The left pane** (`SideNav`, desktop only) has three sections, each opened by its chevron (which are open is kept
  in local storage; all shut at first) to list its items beneath, smaller and indented: **Inbox** (what is assigned to you; its name
  opens the inbox), **Bots** (those you own; its name opens the bots page) and **Favourites** (what is pinned to you,
  `finder`'s pinned, up to 16: notes and sources of truth more than tasks). Each item opens it and has the item menu.
  At its foot, who is signed in (a menu with Integrations, Types, MCP, Phone and Edit log, then the source and the
  looks) and Help beside it.
- **Cards open in the chat** (`focusWidget.ts`): a card that isn't a topic (or is a topic shown as notes) has an
  expand button, which opens its focus inside its bubble (`FocusWidget` in `App.tsx`: a file, a page, a computer's
  screen, a Slack thread, a bot's focus, a tree of notes), held open only while the chat is.
- **A bot's Focus** (`BotView`): its avatar, name and state (Wake now), its instructions (Settings folded beneath
  them), then two columns: Assigned and Recently unassigned (`finder`'s). Its Inbox view is still the finder's sections.
- **`ListSection`** (`ListSection.tsx`): the one way items are listed beside or in a view: the left pane's Inbox, Bots
  and Favourites, an inbox's (the finder's) sections, the right pane's Pinned and Pinned in. A chevron opens and shuts
  it (kept in local storage by its id, `nav:…`, `inbox:…`, `finder:…`, `pins:…`; everything open while something is
  searched for), then its icon and name, then on the right a count (Inbox; Bots with how many are working; a section
  nothing can be added to) or a + that opens a picker; its rows are `Card`s, the first 16 (`LIST_LIMIT`), then
  "Show n more".
- **`Card`** (`sizes.tsx`): an item as one borderless line (its own icon or avatar, its name, how it stands), opening
  it; the left pane's lists and the right pane's pins both use it (class `item-line`: `item-card` is Slack's).
- **Avatars** (`avatars.tsx`): every bot and person is drawn as a circle with one of eight drawings (a plain face for bots,
  a head and shoulders for people) on one of eight of Flow's hues, chosen by a hash of their id, so it never changes. It is drawn as
  an `.icon`, wherever a bot's or person's icon would be: the chat (once per run of messages from one sender, beside its last, at the bottom; your own too), pills, assignees, the left pane, the bots page.
- **The right pane** starts with Assignees and Owner (`.side-fields`: the labels a column as wide as the wider, each
  box filling the rest), then the actions: Assign me or Unassign me (Ctrl+U), Drop, the type's own.
- **Bots** (`BotsPage`, in the left pane) lists the bots, with what each has and whether it is working or when it
  runs next, counting down), and creates new ones (a name and instructions; the rest has defaults). A bot opens on its
  Assignments; its Focus is `BotView` (its model, cycle and state; Wake now; its last run in a line; Settings,
  folded, as a `Form`, with Delete there, asking first, which hands what it had back); its Comments are its own chat.
  Its header has no Delete.
- **Every item has a right-click menu** (`useItemMenu`, `ItemMenu`), the same for every type, in sections; a row with
  a submenu does its own thing when pressed and shows the submenu on hover. **Open** (its focus; hover: Comments,
  Notes, Assignments, Debug, Edit log; a view picked is kept in the window, as the header's is), **Edit** where what was pressed can be
  edited in place (`useItemMenu(id, edit)`: a topic's bubble in a chat becomes a text box, Enter or leaving it saves,
  Escape doesn't; a note in a tree, as `e`), Rename for the topic on screen, and
  **Copy** (its card text; hover: pill, card or focus text, as bots read it (`viewText`), or its id). Then the
  links: **Pin to**, **Assign to**, **Set owner**, each pressed opening Choose… (the picker, a multiselect but for the
  owner) and on hover offering a few suggestions (for pins, the item on screen and what was viewed lately; for people,
  you, whoever things went to lately, the bots), Choose…, and under Unlink the links it has, each taken off when
  pressed. Then **Move to** and **Put in it**, the notes tree's `x` (or `Shift+R`) and `r`: in a tree
  (`useItemMenu(id, edit, move)`) they start the same pick there, the next row picked being the other end; elsewhere
  Move to offers the item on screen and what was viewed lately, Choose… (the picker), and where it is shown (pressed,
  it is taken out of there), and Put in it opens the picker. Both are relative to where the menu was opened
  (`useItemMenu`'s `from`: a chat's comments): a move takes it out of there and puts it in by the same link (in a chat
  it stays a comment; shown in no place, a note, and nothing is taken out); Put in it adds what is picked to its notes,
  leaving it wherever else it is. Last, what can be done to it (`itemActions.ts`: Drop, for anything; its
  type's own, `TYPE_ACTIONS`, none yet). The right pane
  draws the same list as buttons (on a phone, the header's ⋯ menu), so they never differ. The keys work it as
  Windows' do (`menuKey`): each option underlines its access key (`mnemonics.ts`: the first letter of its label no
  option before it took, the fixed options choosing before the dynamic ones, so theirs never move; W, A, S and D are
  never taken), and typing it presses the option (or opens its submenu); up/down or W/S move, Enter presses, right or D
  opens a submenu, left or A leaves it (or the menu), Escape closes. It has no tooltips. There are no thumbs-ups:
  stored `reactions` values are left as they are, and read by nothing. Dropping anything is plain changes and
  nothing else: its owner and assignees off, whatever its type (see the top-level rule). Spread
  it on anything that stands for an item. Clicking an item does nothing else.

## Rules

- **The engine is the only writer.** Every change goes through `Engine` and emits
  `change`. Items are added in `add`, and a script's runs go one at a time
  (`serial`).
- **egdb is the history.** Every write is an egdb event, with its author and time, and egdb keeps every value an
  entity had and every state a link had. So the app keeps no trace, runs or transcripts of its own:
  - An item's values are its params (`open` is only a checkbox in notes, on any type: see the top-level rule). A script keeps no `state` of its own: what it remembers about an item it sets on that item (returning `state` fails). Who
    made it and when is egdb's event for its `type`; who has it, its `assignees` links; who owns it, its `owns` link.
  - A bot keeps only its `session_id` and `handoff` as values. Its last run (`{ id, startedAt, endedAt, items, costUsd,
    turns, error, output }`) is the runner's, in memory (`lastRuns`); what happened in each run is egdb's edit log.
    Claude Code keeps its own session files.
  - What happened in an item since a bot last ran on it is told by egdb's order (each link's and value's event),
    against the bot's mark on that item, set as each run starts, in memory only (`marks`).
- **The store is egdb.** The backend runs an egdb-server of its own on the
  source's file (loopback, a token). The engine reads it synchronously from
  egdb-client's `Egdb` (its cache, loaded whole on start and kept current by the change feed), and writes every change
  as egdb ops through it, in order (`EgdbSink`). The tests run on an egdb-server of their own (test/egdbStore.mts).
- **The backend is one process.** It holds the store, the loop (every minute; scripts checked each second),
  the bots' runner and the MCP server; the app is a window onto it, over HTTP
  (`/rpc/<method>` and `/events`, loopback, a token), and so is the phone (its own listener and token: see The phone). Every call the renderer
  makes is a WorkflowsAPI method listed in `API_METHODS` and answered in
  `src/backend/api.ts`, as the person in `x-workflows-user` (only signing in works without one). Secrets are encrypted under
  `<source>.data/secret.key`.
- **One toolset for every agent.** Both MCP endpoints serve every action, the
  unsafe ones too (see the unsafe rule), and every call goes through `Engine.callAction`. Tools about an
  item take its id, so an agent may act on any item, its own included. Agents
  are author `bot`, so the bots' rules (which item types they may add) apply.
  The endpoints are `run` (a bot's run, at `/mcp/<runId>` on a free port; it
  ties calls to the run and its bot, and records what it adds as `bot:<id>`) and `operator` (any other agent, at
  `/mcp` on port 47391 by default, with a bearer token). Both bind to loopback only.
- **Bots run in auto mode, each in its own folder.** A Claude bot runs
  `claude -p --permission-mode auto` with the usual tools and the workflows MCP
  server, the output schema as `--json-schema`, its model, its own session
  (`--session-id`, then `--resume`), and the app's instructions and its own as
  its system prompt (`--append-system-prompt`), not in any prompt; a
  SessionStart `compact` hook says them again after a compaction. Its folder is
  `<data>/bots/<name>-<id>` unless it says otherwise, and lasts. Another provider
  is another `SpawnBot` in `PROVIDERS`. A new capability for bots that touches this app is an action.
- **Adding an integration** means adding its actions (each declaring `unsafe`), an item type if it is something to pin or show, a preset if the chat
  input should offer it, and a source if it produces items. Update `docs/items.md`
  when a type changes. Run CLIs and
  HTTP through `engine.exec` and `engine.fetch`, so the tests can stand in for them.
