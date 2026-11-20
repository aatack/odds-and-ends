# Items

Everything is an **event**, topics included. Each is an item in egdb (an entity),
and *item* is the general word for one; *topic* is the `topic` type.

- A **topic** is what people write: something said, a thing to be done, a note in
  a tree; one type for all of them (an older build's `task` and `note`). Its
  `text`'s first line is its title. It is a **task** while someone owns it (an
  `owns` link: who is to close it out), **blocked** while someone has it
  (`assignees`: who is to action it now), and done when neither; a topic nobody
  owns or has is a comment or a note. Its `open` is only its checkbox in a tree
  of notes (true unticked, false ticked, left out none), and says nothing of how
  it stands: open notes mark what still needs working on.
- A topic holds two lists: its **comments** (its chat, its history: `comments`
  links) and its **notes** (a tree of topics: `notes` links). Its `display` says
  which its view shows (`comments`, the default, or `notes`). A bot's or script's
  own chat is its comments too. The items form one tree.
- A **blocker** is an item, among another's comments, that stays open while it
  lasts (until it is closed: `open` false). Nothing blocks a topic in practice now: topics don't block
  each other (a task in another is a card in its chat), a script never does, and
  bots and people, the other blocking types, sit in no item. To wait, a topic is
  given to a script.
- Anything can be **assigned** to people, bots and scripts (`assignees` links,
  not items). A person is a `user` item and a bot a `bot` item, each in no item.
  Tasks, bots and scripts also have an **owner** (an `owns` link). See
  [People, and who has what](#people-and-who-has-what) and [Bots](#bots).
- An item not done is **a person's turn** when it is assigned to them and
  nothing blocks it.
- There are no top-level items as such. An item may sit in none, but every list
  shows every item, at any depth.

A blocker is closed (`open` false) when it ends (a bot deleted, a person
removed). An older build's kept **data** when it ended; nothing writes it now.

## The interface

Every item has the same shape, whatever its type: `ItemInfo`, in
`src/shared/types.ts`. A type decides only what its `params` and `data` hold,
how it reads (`summary`, `message`), and whether it blocks.

### Every item (`ItemInfo`)

| field | what it is |
| --- | --- |
| `id` | Its id: its egdb entity. |
| `parentId`, `via` | The item (or bot or script) it sits in, and the link it sits there by (`comments` or `notes`). Null for an item that sits in none. |
| `owner` | Who owns it (its `owns` link): a person or a bot, or null. |
| `type` | Its type: one of the table below. |
| `params` | What it was given, as its type's params schema says. |
| `createdBy`, `createdAt` | Who added it, and when (the author and time of the write that set its `type`; a move changes neither): a person's username, `bot:<id>` (a bot's run), `bot` (an agent acting as a bot), `system`, `script`, `script:bot`, or `mcp`. |
| `closed` | Done, as the lists show it (`Engine.done`): a topic when nobody owns it or has it; a bot, script or person once closed (`open` false). |
| `cancelled` | An older build's: ended without happening. Never written now. |
| `data` | What an older build's blocker ended with, as its type's data says (a script's logs). Never written now; else null. |
| `actor` | Who made it: `createdBy`. The chat puts the signed-in person's on the right. |
| `summary` | One line saying what it is, from its type's `describe`. This is a blocker's row while it is open, and how prompts name it. |
| `message` | What it says in the chat, from its type's `said`, or `Cancelled: …` when cancelled. Null for a blocker that never ended (an older build's), or when it says nothing. A topic's is its text. |
| `nextCheckAt`, `lastError`, `runs` | For scripts: when it is next due, what went wrong on its last run, and how many runs since the app started. |

Items are ordered within their topic by when they were added. Items added
together keep the order they were given in.

An item's summary as the lists read it (`Item`) is read from its values: its title, its
checkbox (`open`) and whether it is done, its open blockers, who has it (`assignees`) and who owns it (`owner`),
and whether it is the turn of the person looking (`withYou`). Which bot is running on it is held in
memory, not stored, so a crash leaves nothing to clean up.

**For agents:** `src/shared/paradigm.ts` is the paradigm and its guides: the MCP
server's instructions, the `paradigm` action, and the window's Help. Keep it short.

**Scripts for a type:** a script owned by an item type (`set_owner` to its name)
is listed on the Types page and offered in the right pane of every item of that
type, which runs it on the item. (They replace custom actions.)

**Reads:** `get_item` (an item in full, with its owner), `get_children` (the items
in an item's comments; with `notes`, its notes; with `open`, its blockers),
`list_items` (every task, a topic someone owns or has, and anything else
someone has), `items_waiting_on`
(the open items waiting on a person, any bot, one bot, or one blocking type),
`next_for_human` (what a person's Next would show: of the items that are their
turn, the least recently touched), `list_people` and `list_bots`.

### Every type (`ItemType`)

Defined in `src/engine/integrations.ts` and written in `src/engine/itemTypes.ts`.

| member | what it is |
| --- | --- |
| `type`, `description` | Its name, and what it is for (shown to bots by `item_types`, and on the MCP page). |
| `params` | A zod shape: advice, for the docs and the bots' schemas. Nothing is checked against it: an item keeps whatever values it is given. |
| `data` | What an older build's item of it ended with, in words. |
| `blocking` | True: it stays open while it lasts (a script, bot or person), until it is closed. |
| `describe(params)` | Its `summary`. |
| `said(params, data)` | Its `message`; null for nothing. Left out, it says its summary. Not called when the item is cancelled. |
| `expand(params, author)` | Optional: turns it into the items actually added. |

A type the app has no item type for is kept and shown as any item is (`genericType`: its name from its `title`, `name`, `text` or `url`). **To add a type:** write it in `itemTypes.ts` and add its name to `ItemKind`.
Give it an icon in the renderer's `icons.tsx`, and a row in the table below. If
the chat input should offer it, add a preset in `presets.ts`.

## Types

| type | blocks | params | data |
| --- | --- | --- | --- |
| `topic` | no (a task while someone owns or has it) | `text` (its first line its title), `open?` (its checkbox in a tree of notes: true unticked, false ticked, absent none), `section?` (a heading, in a tree), `display?` (the view it opens on: `comments`, the default, `notes`, or any other), `comments?` and `notes?` (its first items, added in it), `assignees?` (who has it from the start; links, not kept in its params), `detached?` (sits in no item, wherever it is added), `key?` (so it is added once) | — |
| `script` | while it lasts; it blocks nothing (a topic waits on it by being assigned to it) | `source`, `name?`, `description?`, `cycle_minutes?` (30); the app sets `last_seen` | none: it runs till cancelled (an older one may have `{ result, runs, logs }` or `{ error }`) |
| `bot` | while the bot lasts (sits in no item) | `name`, `instructions?`, `provider?`, `model?` (opus), `cycle_minutes?` (30), `folder?`; the app sets `session_id`, `seen`, `last_seen` and `last_run` | `{ cancelled }`, once deleted |
| `file` | no | `path` (a file on this machine, read as it is when shown; one that is not there says so then), or `copy: true` with it (a copy kept in `<source>.data/files/<sha256>`, as `hash`; `copy` and `path` not kept); `name?`, `title?`; the app sets `mime` (from the name), and `size` for a copy | — (its card and view read it through the backend: `fileData`, `fileText`) |
| `slack_message` | no | `link`, or `channel` and `ts` (`thread_ts?`), `workspace?` | — (its card and view read Slack, through the cache, as shown) |
| `slack_channel` | no | `channel` (id or #name), `oldest`, `latest?`, `workspace?` | — (as `slack_message`) |
| `link` | no | `url`, `title?`: a web page; its id is its URL | — |
| `user` | while the person lasts (sits in no item) | `username` (its id), `name?` | `{ cancelled }`, once removed |

An older build's `task` and `note` are added as topics (a task's `title` its
text, `items` its comments, `open: true`: a task only if given `assignees`, as any topic); stored ones read as topics (see The store).
An older build's `widget`, `process`, `search` and `approval` items are left out as a store loads.

- **`script`** is a bot without a model (`SCRIPT_DOC` in `itemTypes.ts`, which
  agents read): it may sit on its own with a `name`, is given topics as a bot
  is (assigned, or `@`-ed), and runs by the bot rule (`Engine.due`), on one
  topic at a time. Each run: `context` (the script's values, `state`, `runs`,
  `topics`: the one topic it is run on, `now`, `trigger`) and `tools` in scope,
  with `mentions` and `refs`; it returns `{ messages, assign, state }`.
  It keeps its state on the topics it works on (`set_value`). It never ends on
  its own: throwing, it says so in its chat (once per new error) and runs again
  on its cycle; cancelled, it hands back what it holds. Where it last ran on
  each topic is its `last_seen`.
  - It is given every tool, unsafe ones too (see Who may do what). Pressed
    by a person (`runNow`), it acts as them; else as `script`.
  - `run_script` runs a body once, now, with the caller's tools.

## People, and who has what

- A **person** is a `user` item, in no item, whose id is their **username**.
  People sign in to the app by typing it (no password: the app is local); every
  call the app makes says who it is from (`x-workflows-user`). Signing in as a
  username nobody has yet makes that person.
- **Assignment is a link, not an event**: an `assignees` link in egdb from any
  item to the person, bot or script (`Store.setAssigned`), sorted by when; taking
  it off removes the link. The items someone has are their `assignees` links
  followed backwards (`Engine.assignedTo`, the longest held first). egdb keeps
  the link's history: who assigned it, and when.
- **Ownership is a link too**: an `owns` link from a person or bot to each
  task, bot and script they own (`Store.setOwner`; `set_owner` changes it). A
  new bot or script is owned as it is made; a topic only once it is given to
  someone (`assignees` as it is made, or assigned later while nobody owns it),
  and `create` gives it to its maker. Either way the owner is whoever made or
  gave it if a person; else the owner of what it is in; else the owner of the
  bot that made it (`Engine.ownerFor`). A comment or a note is nobody's.
- **Pinning is a link too**: a `pins` link from an item to what is pinned to it
  (`Store.pin` / `unpin`), sorted by when; followed backwards, where an item is
  referenced. A task is pinned to the topic it is made in; an item added with
  `pin: true` (beside `type` and `params`) to the item it is added in. See
  AGENTS.md, Pins.
- A new topic goes to its `assignees` param if it has one (and is then a task,
  owned as above); else to nobody: it is a comment or a note. The window's
  `create` (a new topic of its own) gives it to the person who made it. An item a bot lets go of goes back to its
  **owner** (`Engine.owner`), if nobody else has it.
- Agents assign with the `assign` action; a bot's update may say `assign` too.

## Bots

- A **bot** is a `bot` item, in no item: a name (people `@` it by that),
  instructions of its own, a provider (`claude`, Claude Code, for now: another is
  another entry in `PROVIDERS`, `workers.ts`) and model (opus, unless it says
  otherwise), a cycle (30 minutes), and a folder and a Claude session of its own,
  which last. Its settings are its params: changing them writes them anew (egdb
  keeps the old values). Its comments are its **own chat**; writing in it
  assigns the bot item to the bot.
  Deleting it cancels it, and what it had goes back to each item's owner. People make and edit bots on the Bots page; agents may make
  them too (`add_items`).
- **It runs by the one rule** (`Engine.due`), as a script does: on **one item
  at a time**. The runner checks each second; for each bot not running, it takes
  the first item assigned to it (the longest held first) that it has not run on
  in the last `cycle_minutes` (`CYCLE_MINUTES`, 30), unless someone else assigned
  it to the bot again since (then at once). A person writing in an item while a
  run on it went on makes it due again at once, without making its whole history
  news again. Where it last ran on each item is its `last_seen` value. Woken by
  hand (Wake now), its first held item runs at once.
- **One run at a time**, in **one session**
  (`--session-id`, then `--resume`), in its own folder. Its instructions are its
  system prompt (`--append-system-prompt`), not part of any prompt; a
  SessionStart hook on `compact` says them again into the conversation after a
  compaction.
- **Prompt:** "Please action this topic, assigned to you, and give it a new
  assignee to carry it on", then the item's comments new since the bot last ran
  on it (its mark there, set as the run starts), less what its own runs did, or
  "nothing new"; the item's whole history the first time its session sees it
  (`seen`). People's comments are given as they wrote them, after their name;
  anything else in brackets; `[current topic ID: …]` every ten lines.
- **Output:** `{ updates: [{ item, message?, items?, assign?, close? }] }`, as
  structured output: for its item, what to say, items to add, who has it from now on
  (usernames, bots' names; itself to keep it), and whether it is done. An update
  for its own id is its reply in its own chat.
- **After a run**, the item it said nothing of who has goes back to its owner,
  unless the run changed who has it, it waits on a blocker the bot added, or a
  person wrote in it while it ran. A run that
  fails says so in the item, and gives it back to its owner. A bot
  deleted while it runs lands nothing.
- The bot's `last_run` value says how its last run went: when it started and
  ended, its item, cost, turns, error and the bot's own words. egdb keeps the
  earlier ones as old values. A run cut short (the app stopped) is marked ended
  when the app starts again, and its item goes back to its owner.
- **It is told never to close a topic unless someone explicitly asked it to**;
  finishing the work is not being asked, so it hands the topic back instead.

## The chat input

What a person types goes through a **preset**, which turns the text into items
(`src/engine/presets.ts`). Tab steps through the presets.

| preset | adds |
| --- | --- |
| Comment (the default) | the comment (a topic with no status) |

- `@` refers to a bot, a person or an item: `[id]()`. A bot or person referred to
  in what is sent is assigned the item, and the sender is taken off it.
- With nothing typed, the choices are "Assign to @someone" instead (preset
  `assign:<id>`), the likeliest first: whoever else has this item, then
  whoever the sender assigned things to last, then the bots, then the people.

## The store

- The engine holds the store in memory (`store.ts`) and reads it synchronously.
  Every change is also queued as egdb ops and written, in order, to an
  egdb-server (`egdb.ts`, `EgdbSink`), each write with its author and time: an
  entity per item, setting and custom action. An item's values are its `type`
  and its params (a comment's are just `type` and `text`; a topic's `open` is only
  its checkbox in the notes); a bot, script or person is closed by `open` false,
  and a script has the `state` it hands on. It is linked from the topic it
  sits in by a `comments` or `notes` link (sorted by its place; an item in none
  has none), and who made it and when is the author and time of its `type`. Who
  has an item is an `assignees` link per assignee, and its owner an `owns` link
  to it. egdb keeps every value an entity had, and
  every state a link had, so nothing is lost by a change: there is no trace,
  run or transcript store of the app's own.
- A source made by an earlier build (values `params` and `created_by`) is
  refused: start a new source.
- A source the older build of this app wrote (`task` and `note` items, `contains`
  and `assigned_to` links) is read, never rewritten, so that build still reads it
  as before. A stored task or note reads as a topic, keeping its id
  (`legacyValues` in `store.ts`: a task's `title` is its text, open till its
  `resolved` turned true; a note shows its notes; a bot, script or person whose
  `resolved` is true is closed, as `open` false). Its links are read in by
  `migrate` (`egdb.ts`) as the store loads, adding links only: an item's first
  `contains` becomes a `comments` link (`notes` if the parent was a note), a later
  one (the old `link_items`) a `pins` link, each `assigned_to` an `assignees`
  link, each written as the original's author; and each task still open, bot and script
  gets an `owns` link (by `system`) by the old owner rule (a note or a done task
  is no task, so nobody's). The setting
  `migration.links_until` (the newest old link read) keeps it idempotent: a
  later load reads only what the older build added since. The older build doesn't
  see items this build makes (they have no `contains` link).
- When a script is next due, and its last error, are held in memory only.
- A source starts empty: nothing is brought in from the older app's store.

## Who may do what

There is one list of **actions**, and every call goes through `Engine.callAction`.

- **Unsafe** actions change something outside this app. For now that is a
  label, not a gate: every agent and script gets them, and bots are told to run
  one only when a person asked. See the unsafe rule in AGENTS.md.
- Every action is the same for every agent, a bot or anything connected:
  `add_items`, `cancel_item` and `close_item` included, on any item. A bot can
  also add items through its output, and a script by what it returns.
- Closing anything takes its owner and assignees off and nothing else: its
  blockers and the topics in it are left as they are.
