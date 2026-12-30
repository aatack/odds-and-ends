// The shapes the main process and the renderer both read. docs/items.md is the
// long form of what an item is.

import type { Op } from 'egdb-client'

/**
 * Everything is an item, topics included. An item may sit in another (its
 * parent): a topic, a bot or a script. How it stands is only who owns it and
 * who has it.
 */
export type ItemKind = 'topic' | 'script' | 'link' | 'github_pr' | 'slack_message' | 'slack_channel' | 'file' | 'bot' | 'user' | 'computer' | 'widget'

/** An item as it is added. `ref` names it, so another added alongside can point at it. */
/**
 * Where something pasted goes: in an item's comments or notes (`into`; null, in none: a file pasted into a text box,
 * which then refers to it), pinned to an item (`pinTo`), or an item pinned to it (`pinIn`).
 */
export type PasteTarget = { into: string | null; via?: 'comments' | 'notes' } | { pinTo: string } | { pinIn: string }
/** What was pasted: text, or a file (its name and its bytes, base64). */
export type Pasted = { text: string } | { file: { name: string; base64: string } }

export interface ItemSpec {
  /** Its type; an older build's `task` and `note` are taken as topics. */
  type: ItemKind | 'task' | 'note'
  params: Record<string, unknown>
  ref?: string
  /** Pin it to the item it is added in, too. */
  pin?: boolean
  /** Nobody owns it or is given it, whoever made it: only its values (a note made in the notes view). */
  bare?: boolean
  /**
   * Its id, chosen by the app (a UUID), so it can be drawn before the backend answers; a person's only. Added again
   * (a change sent twice, as the phone does after losing the network), it is not added twice.
   */
  id?: string
}

/**
 * One item on one item: the interface every type shares. docs/items.md has
 * the table. What an item *is* (its params, data, and how it reads) depends
 * on its type; everything else here is the same for all of them.
 */
export interface ItemInfo {
  id: string
  /** The item it sits in; null only for an item that sits in none. */
  parentId: string | null
  /** The link it sits in its parent by: its comments (the chat) or its notes (the tree); null in none. */
  via: 'comments' | 'notes' | null
  /** Who owns it (an `owns` link to it): who it goes back to. Null for nobody. */
  owner: string | null
  type: ItemKind
  /** What it was given, as its type's params schema says. */
  params: Record<string, unknown>

  /** Who added it: 'human', 'bot', 'system', 'script', 'script:bot', 'mcp', or a source's id. */
  createdBy: string
  createdAt: number

  /** Who made it: createdBy. The chat puts the human's on the right. */
  actor: string
  /** One line saying what it is, from its type's `describe`: how rows and prompts name it. */
  summary: string
  /** What it says in the chat, from its type's `said`; null when it says nothing. */
  message: string | null

  /** For a script: when it is next due, and what went wrong last. */
  nextCheckAt: number | null
  lastError: string | null
  /** How many times it has been checked (a script, run) since the app started. */
  runs: number
  /** What is pinned to it (`pins` links from it): items useful in actioning it, the first pinned first. */
  pins: string[]
  /** The items it is pinned to (`pins` links to it): where it is referenced. */
  pinnedIn: string[]
  /** How many items are in its comments, and in its notes (the margins of a chat and a tree show it has some). */
  comments?: number
  notes?: number
  /** Who it is assigned to, the earliest first: as `Item.assignees`. */
  assignees?: string[]
}

/** A topic (or any other item someone has: a bot, for its own chat), as the lists and its view read it. */
export interface Item {
  id: string
  type: ItemKind
  title: string
  /** The item it sits in, if any. */
  parentId: string | null
  /** Its checkbox in a tree of notes: unticked (true), ticked (false), or none (null). Nothing else. */
  open: boolean | null
  /** Who owns it: who it goes back to when a bot lets go of it. */
  owner: string | null
  /**
   * Who it is assigned to: people (their usernames) and bots (their ids), the earliest assigned first. These are
   * `assignees` links from the item, not items in it.
   */
  assignees: string[]
  /** Assigned to the person looking: it is their turn. */
  withYou: boolean
  /** The bot running on it now, if one is. Held in memory only. */
  bot: string | null
  /** Since when it has been as it is: the last child added, or the last assigned. */
  since: number
  createdAt: number
}

export interface ItemDetail {
  item: Item
  /** The item it sits in, if any. */
  parent: { id: string; title: string } | null
  /** Its comments, oldest first: what is said in it, topics in it included. */
  children: ItemInfo[]
}

/** Any item, with what its views need: the task it sits in, and (for a task, or a bot) it in full. */
export interface ItemInfoDetail {
  info: ItemInfo
  parent: { id: string; title: string } | null
  /** What is pinned to it, and the items it is pinned to, in full. */
  pins: ItemInfo[]
  pinnedIn: ItemInfo[]
  /** For an item, or a bot (whose own chat it is): it in full. */
  item: ItemDetail | null
  /** The open scripts its type owns (an `owns` link from the type's name, `topic`, `bot`…): run from its right pane. */
  typeScripts: ItemInfo[]
}

/**
 * A bot: a `bot` item, in no item, its settings in its params, and its own chat in it. It is assigned items, and
 * wakes when something happens to it. One bot runs one thing at a time, in one Claude session of its own, in a
 * folder of its own.
 */
export interface Agent {
  id: string
  name: string
  /** What it is for and how it works: its system prompt, after the app's own instructions. */
  instructions: string
  /** Who runs it: 'claude' (Claude Code) for now. */
  provider: string
  /** The model, as the provider names it (for Claude: opus, sonnet, haiku or a full id). */
  model: string
  /** How long before it runs on an item again that it still holds (and that was not given to it again since). */
  cycleMinutes: number
  /** Where it runs: its own folder, which lasts, so it can keep repositories there. */
  folder: string
  /** Its Claude session, once it has run. */
  sessionId: string | null
  /** How its last run went, as the runner remembers it (in memory: null after a restart, or before it has run). */
  lastRun: LastRun | null
  createdAt: number
  /** Who owns it: only a bot someone owns runs. */
  owner: string | null
  /** The run going now, if any. */
  runId: string | null
  /** When it runs next, on the first item it holds that is due (it may already be due); null with none. */
  wakesAt: number | null
  /** Until when its provider waits out a usage limit: it runs nothing till then. */
  pausedUntil: number | null
  /** Until when the runner waits for the internet to come back (a run could not reach its provider): no bot runs till then. */
  offlineUntil?: number | null
  /** The open items assigned to it. */
  assigned: string[]
}

/** A bot's last run, as the runner remembers it. */
export interface LastRun {
  id: string
  startedAt: number
  /** Null while it runs. */
  endedAt: number | null
  /** The tasks it was woken for (and its own id, for its chat). */
  items: string[]
  costUsd: number | null
  turns: number | null
  error: string | null
  /** What it wrote along the way, cut short. */
  output: string | null
}

/** An item as egdb holds it, for the debug view: its values, its links (each with who wrote it and when), and who made it. */
export interface Inspection {
  id: string
  values: Record<string, unknown>
  /** When each value was set, and by whom (egdb's event for it); empty with no egdb. */
  set: Record<string, { at: number; by: string }>
  links: { type: string; direction: 'outbound' | 'inbound'; other: string; sort: number | null; at: number | null; by: string | null }[]
  createdAt: number | null
  createdBy: string | null
  /** The type it looks like (from its id and values: `inferType`), if any; the debug view offers it when `type` differs. */
  inferred?: string | null
}

/** A person: a `user` item in no item, whose id is their username. */
export interface User {
  id: string
  name: string
}

/**
 * What the backend says that egdb can't: who is looking, who there is, and what only its memory holds. The lists
 * (`Overview.items`) are read from egdb by the window itself (state/items.ts `useListed`).
 */
/**
 * What the backend's overview says: who is looking, and only what its memory holds, which egdb doesn't (the window reads
 * everything else from egdb, and lays this over it: `Overview`).
 */
export interface BackendOverview {
  /** Who is looking. */
  me: User
  /** The bot running on each item, by item. */
  running?: Record<string, string>
  /** Each script's runs since the backend started: how many, what went wrong last, and when it runs next. */
  scriptRuns?: Record<string, { runs: number; lastError: string | null; nextCheckAt: number | null }>
  /** Each bot's runs, as the runner holds them, by bot. */
  botRuns?: Record<string, BotRuntime>
  /** The scripts running now. */
  checking?: string[]
}

/** What only the runner's memory holds of a bot. */
export interface BotRuntime {
  lastRun: LastRun | null
  runId: string | null
  /** When it runs next, on the first item it holds that is due. */
  wakesAt: number | null
  pausedUntil: number | null
  offlineUntil: number | null
  /** Its folder when its settings name none: one under the app's. */
  folder: string
}

/** The overview as the window shows it: the bots, people, scripts and lists, read from egdb, with the backend's memory laid over them. */
export interface Overview extends BackendOverview {
  bots: Agent[]
  users: User[]
  /** Whoever (people and bots) the person looking assigned things to, the most recent first: the chat input offers them first. */
  recentAssignees: string[]
  /** The scripts with tasks or a name of their own: who they are, as an assignee. */
  scripts: ScriptOwner[]
  /** Every item someone has or owns (shared/reads.ts `LISTED`). */
  items: Item[]
}

/** A script that has tasks: its description as its name, when it runs next, and whether it is running now. */
export interface ScriptOwner {
  id: string
  name: string
  /** It has a name of its own: it is offered to be given topics, as a bot is. */
  named: boolean
  wakesAt: number | null
  running: boolean
}

/** A JSON Schema for a flat object, as far as the forms read it. */
export interface ObjectSchema {
  properties?: Record<string, PropertySchema>
  required?: string[]
}

export interface PropertySchema {
  type?: string | string[]
  description?: string
  enum?: string[]
  items?: PropertySchema
  default?: unknown
}

/** One action, as MCP lists it. */
export interface ToolInfo {
  name: string
  description: string
  inputSchema: ObjectSchema
}

export interface ActionInfo extends ToolInfo {
  /** Changes things outside this app: bots, and scripts bots wrote, never get it. */
  unsafe: boolean
}

export interface ItemTypeInfo {
  type: ItemKind
  description: string
  params: ObjectSchema
}

/** A way to send from the chat input: what the typed text becomes. */
export interface PresetInfo {
  id: string
  name: string
  /** What happens, after the name, in the empty input. */
  hint: string
  /** The item type whose icon stands for it. */
  icon: ItemKind
  /** What it does instead with nothing typed, if that differs: the input shows this while it is empty. */
  whenEmpty?: { name: string; hint: string; icon: ItemKind }
}

export interface Catalog {
  actions: ActionInfo[]
  types: ItemTypeInfo[]
  presets: PresetInfo[]
}

export interface Check {
  ok: boolean
  detail: string
}

/** One integration, as the Integrations page draws it: setup, read, write and triggers. */
export interface IntegrationView {
  id: string
  name: string
  description: string
  auth: { kind: 'cli' | 'token' | 'oauth'; instructions: string }
  /** Whether it can say how it stands: a check of its own (integrationStatus), as it can take seconds. */
  checks: boolean
  /** Each value it is set up with: shown, unless it is a secret (then only whether it is set). */
  setup: { key: string; label: string; instructions: string; secret: boolean; value: string | null; set: boolean }[]
  read: { name: string; description: string }[]
  write: { name: string; description: string }[]
  triggers: { name: string; description: string }[]
}

export interface IntegrationsView {
  /** The integrations in the one shape (integrations.ts): GitHub, so far. */
  registered: IntegrationView[]
  /** How it stands is a check of its own: integrationStatus('claude'). */
  claude: { bots: number }
  slack: { id: string; name: string; team: string; user: string; tokenHint: string; url?: string }[]
  /** How many Slack answers are cached, and when the oldest was fetched. */
  slackCache: { entries: number; oldest: number | null }
  /** The Deepgram key, for recording into the chat input: where it comes from, and its ends; null with none. */
  deepgram: { from: 'settings' | 'env'; hint: string } | null
}

/** A Slack message as the app shows it: its text as markdown, its author by name. */
export interface SlackMessage {
  ts: string
  /** The thread it is in, when it is a reply, or the thread it starts. */
  thread_ts?: string
  /** The author's user id, if a person wrote it. */
  user?: string
  author: string
  /** Its text, as markdown. */
  text: string
  /** How many replies it has, when it starts a thread. */
  replies?: number
  files?: string[]
  /**
   * What it carries from elsewhere: a message forwarded into it or linked from it (its author, text, files and link),
   * or a link's preview (its title and text).
   */
  shared?: SlackShared[]
  permalink?: string
}

/** A message forwarded or linked in a Slack message, or a link's preview. */
export interface SlackShared {
  author?: string
  /** Its title, for a link's preview. */
  title?: string
  /** Its text, as markdown. */
  text: string
  files?: string[]
  /** Where it is: the message's link, or the page's. */
  link?: string
}

/** What a Slack item's card and view show: its messages, oldest first, and which one it is about. */
export interface SlackView {
  workspace: string
  channel: string
  channelName: string
  messages: SlackMessage[]
  /** For a slack_message: the message itself, among the thread's. */
  focus?: string
}

export interface McpView {
  url: string
  token: string
  port: number
  error: string | null
}

/**
 * Reaching the app from a phone: the backend's phone listener (loopback, a port that lasts), which serves the app
 * as a PWA and its API behind a token of its own. `tailscale serve` takes it to the tailnet; the backend answers what
 * comes from there only while `tailnet` is on.
 */
export interface PhoneView {
  /** Where it listens, on this machine. */
  url: string
  port: number
  token: string
  /** Whether what comes from the tailnet (through `tailscale serve`) is answered. */
  tailnet: boolean
  /** Why it is not listening, if it is not. */
  error: string | null
  /** This machine's name on the tailnet (MagicDNS), if Tailscale says. */
  tailnetName: string | null
  /** The HTTPS port it is served on, on the tailnet. */
  tailnetPort: number
  /** Whether Tailscale serves that port now; null when Tailscale can't be asked. */
  serving: boolean | null
  /**
   * Folders Tailscale serves elsewhere on this machine (`Path` handlers). While there are any, Tailscale lets only root
   * (or an operator with passwordless sudo) change what it serves, so the app can't; each with the command that removes it.
   */
  servedFolders: { address: string; folder: string; removeCommand: string }[]
  /** Phones (Android and iOS devices) on the tailnet, as Tailscale sees them, and whether each is connected now. */
  phones: { name: string; os: string; online: boolean }[]
  /** What the app runs to serve it on the tailnet (to run by hand, if it can't). */
  serveCommand: string
  /** Where the phone opens it: on the tailnet, if this machine has a name there. */
  phoneUrl: string | null
}

/** The renderer's whole view of the main process. */
export interface WorkflowsAPI {
  overview: () => Promise<BackendOverview>
  catalog: () => Promise<Catalog>
  /** A new item, in `parentId` or in none. */
  /** With `id` (a UUID the app chose), it is that; made already, nothing is made again. */
  create: (title: string, parentId: string | null, id?: string) => Promise<string>
  /** Sends from the chat input: `text` through a preset. */
  /** With `commentId` (a UUID the app chose), what it adds has that id; sent already, nothing happens again. */
  send: (id: string, preset: string, text: string, commentId?: string) => Promise<void>
  /** Runs an open script that has no schedule, once. */
  /** Runs a script now: on `item` (left out, the first topic it holds), with `focus` the item on screen. */
  runNow: (itemId: string, given?: { item?: string | null; focus?: string | null }) => Promise<void>
  /** Draws a widget, as the person signed in: what its source returned, and what it logged (`Engine.renderWidget`). */
  widget: (itemId: string, given?: { card?: boolean; focus?: string | null }) => Promise<{ value: unknown; logs: string[] }>
  /** Runs one of a widget's queries or tools, for its HTML, as the person signed in: what it returned. */
  widgetCall: (itemId: string, kind: 'query' | 'tool', key: string, args: Record<string, unknown>) => Promise<unknown>
  /** Drops an item: its owner and every assignee off it, nothing else. */
  drop: (id: string) => Promise<void>
  /**
   * Raw egdb ops (`Engine.write`): the one write, as the `write` tool is for agents. Set values (a `type` on a new id
   * makes an item), and add or remove `comments`, `notes`, `assignees`, `owns` and `pins` links. Answers the ids made.
   */
  write: (ops: Op[]) => Promise<string[]>
  /**
   * One egdb call through the backend (egdbProxy.ts), as the person signed in: a read (`values`, `links`, `walk`,
   * `find`, `log`) on the store's branch, without settings; or `write`, the engine's write. What egdb-client's
   * hooks read the window's data with (renderer/src/egdb.ts).
   */
  egdb: (route: string, body: unknown) => Promise<unknown>
  /**
   * Something pasted or dropped, made the item it looks like (`inferPasted`: a web address what it is, a file a file,
   * other text a topic) and put where it was pasted (`PasteTarget`). Answers the item's id.
   */
  paste: (target: PasteTarget, pasted: Pasted) => Promise<string>
  /** Keeps a file's bytes with the source, for a paste the window writes itself: its name, hash and size, as a file item's values take them (`inferPasted`). */
  keepFile: (name: string, base64: string) => Promise<{ name: string; hash: string; size: number }>
  /** A file item's bytes (base64), name and type. */
  fileData: (itemId: string) => Promise<{ name: string; mime: string; base64: string }>
  /** A file item as text (null unless it is text), whether it can be edited (a file here, not a kept copy), and how it stands. */
  fileText: (itemId: string) => Promise<{ text: string | null; editable: boolean; path: string | null; size: number | null; missing: boolean }>
  /** Writes text over the file on this machine a file item refers to. */
  saveFileText: (itemId: string, text: string) => Promise<void>
  /** Pins items to an item, or (with `on` false) unpins them. */
  pin: (itemId: string, itemIds: string[], on: boolean) => Promise<void>
  /** Sets one value on an item (null clears it): a topic's text, `section`, or `open` (its status). */
  setValue: (itemId: string, key: string, value: unknown) => Promise<void>
  /** Gives an item to an owner (a username or a bot), or to nobody (null). */
  setOwner: (itemId: string, owner: string | null) => Promise<void>
  /** Renames an item: its title changes (egdb keeps the old one). */
  rename: (id: string, title: string) => Promise<void>
  /** Assigns an item to a person or a bot (on), or takes the assignment away (off). */
  /** `own` false: only the assignee changes; a topic nobody owns is not given an owner. */
  assign: (itemId: string, to: string, on: boolean, own?: boolean) => Promise<void>
  /** Every person. */
  users: () => Promise<User[]>
  /** Checks a username, to sign in with: no password, as the app is local. */
  signIn: (username: string) => Promise<User>
  /** Who the calls from here on are made as (kept by the preload, sent with each call). */
  setUser: (username: string | null) => void
  /**
   * Opens a source and answers what the window keeps for it. A file (made if it is not there; `~/` is the home folder)
   * opens a backend of its own and answers its absolute path. In the window a URL (http/https) opens a remote backend
   * reached by `token` (the server's phone token), kept by the main process per URL so a later open needs none, and
   * answers the URL. The browser (the phone) ignores `token` here; its token is `setToken`.
   */
  openSource: (path: string, token?: string) => Promise<string>
  /** Lets go of the source open now (its backend stops, if the app started it). Over HTTP, forgets the token. */
  closeSource: () => Promise<void>
  /**
   * Over HTTP (the phone) only: the token its calls carry, kept in local storage (null forgets it). The app on this
   * machine has none, as its main process holds the backend's token.
   */
  setToken?: (token: string | null) => void
  token?: () => string | null
  /**
   * The app on this machine only: puts a file item on the clipboard as a file (its path, or a copy of a kept one in
   * the temporary folder), for a file manager or another app to paste. The phone has none.
   */
  copyFile?: (itemId: string) => Promise<void>
  /** The app on this machine only: the address of an HTML file item's page, for its webview (main/filePages.ts). */
  filePage?: (itemId: string) => Promise<string>
  /** Wakes a bot now, whatever its debounce says. */
  wakeBot: (id: string) => Promise<void>
  /** Find with AI (engine/aiFind.ts): starts a find for what was typed, and answers its id. */
  aiFind: (text: string) => Promise<string>
  /** What a find has found so far (item ids, best first), and whether it has ended. */
  aiFound: (id: string) => Promise<{ ids: string[]; done: boolean; error: string | null }>
  /** Stops a find. */
  aiFindStop: (id: string) => Promise<void>
  integrations: () => Promise<IntegrationsView>
  /** Keeps a Slack workspace's user token (encrypted), once Slack says whose it is. Nothing uses it yet. */
  addSlack: (token: string) => Promise<void>
  removeSlack: (id: string) => Promise<void>
  /** Sets an integration's setup value, or (null) removes it. */
  setIntegrationValue: (id: string, key: string, value: string | null) => Promise<void>
  /** How an integration stands now (`claude`: the Claude Code that runs the bots): a check, which can take seconds. */
  integrationStatus: (id: string) => Promise<Check>
  /** Empties the Slack cache: everything is fetched again when next asked for. */
  clearSlackCache: () => Promise<void>
  /** Marks every bot's folder, the repos in it and their main repos as trusted by Claude Code: how many there are, and those new. */
  trustBotFolders: () => Promise<{ trusted: number; folders: string[] }>
  /** A slack_message's thread, or a slack_channel's messages; with `thread`, the replies to one of them. */
  /** A Slack item's messages, from its type and params (what the window already has: a link, or channel and ts), not its id. */
  slackView: (item: { type: string; params: Record<string, unknown> }, thread?: string) => Promise<SlackView>
  /** Every Slack conversation the person is in (channels, private channels, group DMs, DMs), for the Assignments page; empty with no Slack. */
  slackConversations: () => Promise<{ workspace: string; id: string; kind: 'channel' | 'private' | 'group' | 'dm'; label: string; link: string }[]>
  /**
   * A computer item's state, read from its provider: running (and when it pauses itself, ms), paused or stopped. With
   * `act`, pauses, resumes or stops it first.
   */
  computer: (itemId: string, act?: 'pause' | 'resume' | 'stop') => Promise<{ state: 'running' | 'paused' | 'stopped'; endsAt: number | null }>
  /**
   * The headers a running computer's stream needs (E2B's traffic token), read from its provider now and never stored.
   * The app's main process asks for them and sends them with the stream's requests (`computerStream`).
   */
  computerHeaders: (itemId: string) => Promise<{ id: string; headers: Record<string, string> }>
  /**
   * The app on this machine only: readies the computers' session to open this computer's stream (its headers, from
   * `computerHeaders`, kept in the main process only). The phone has none: there the live view is not shown.
   */
  computerStream?: (itemId: string) => Promise<void>
  /** Keeps a Deepgram key (encrypted), or forgets it (null). */
  setDeepgramKey: (key: string | null) => Promise<void>
  /** The Deepgram key, for the window to stream what is said to Deepgram; null with none. */
  deepgramKey: () => Promise<string | null>
  /** Whether there is a Deepgram key (the record button shows only then). */
  hasDeepgram: () => Promise<boolean>
  mcp: () => Promise<McpView>
  regenerateMcpToken: () => Promise<void>
  setMcpPort: (port: number) => Promise<void>
  /** The source the backend is on (its file); for the phone, which cannot choose one. */
  source: () => Promise<string>
  /** The phone page: only from the app on this machine, never from the phone. */
  phone: () => Promise<PhoneView>
  setPhoneTailnet: (on: boolean) => Promise<void>
  setPhonePort: (port: number) => Promise<void>
  setPhoneTailnetPort: (port: number) => Promise<void>
  regeneratePhoneToken: () => Promise<void>
  onChange: (cb: () => void) => () => void
  /** Ctrl+W, caught before the window's menu can close the window: take the top view off the stack. */
  onBack: (cb: () => void) => () => void
  /** Alt+Right: put the view last taken off the stack back on. */
  onForward: (cb: () => void) => () => void
  /**
   * The app on this machine only: each page a link's webview goes to, with its HTTP status (main/index.ts), by the
   * guest's webContents id. The webview's own events don't say the status.
   */
  onLinkStatus?: (cb: (guestId: number, code: number, status: string) => void) => () => void
}

/** What the edit log keeps: each filter left out keeps everything. */
export interface LogQuery {
  /** Who did it: usernames, or bots' actors (`bot:<id>`), or 'system', 'script'… */
  authors?: string[]
  /** What it was done to: items' ids (for links, either end). */
  entities?: string[]
  /** Value keys, or link types. */
  keys?: string[]
  /** At or after, in ms. */
  since?: number
  /** Before, in ms. */
  until?: number
  /** At most this many, the newest kept (200 by default). */
  limit?: number
}

/** One thing done, as egdb keeps it: a value set (null: cleared), or a link made or removed. */
export interface LogEntry {
  at: number
  by: string
  kind: 'value' | 'link'
  /** The entity the value is on, or the link's source. */
  entity: string
  /** The value's key, or the link's type. */
  key: string
  /** The value set (null: cleared); null for a link. */
  value: unknown
  /** For a link: its destination, and whether this removed it. */
  other: string | null
  removed: boolean
}

/** WorkflowsAPI's calls (all but the subscriptions), by name: each goes to the backend as it is. */
export const API_METHODS = [
  'overview', 'catalog', 'create', 'send', 'runNow', 'widget', 'widgetCall', 'drop', 'write', 'egdb', 'paste', 'keepFile', 'fileData', 'fileText', 'saveFileText', 'pin', 'setValue', 'setOwner',
  'rename',
  'assign', 'wakeBot', 'aiFind', 'aiFound', 'aiFindStop', 'users', 'signIn', 'integrations', 'addSlack', 'removeSlack', 'setIntegrationValue', 'integrationStatus', 'clearSlackCache', 'trustBotFolders', 'slackView', 'slackConversations', 'computer', 'computerHeaders', 'setDeepgramKey', 'deepgramKey', 'hasDeepgram', 'mcp', 'regenerateMcpToken', 'setMcpPort',
  'source', 'phone', 'setPhoneTailnet', 'setPhonePort', 'setPhoneTailnetPort', 'regeneratePhoneToken',
] as const satisfies readonly ApiMethod[]

type ApiMethod = Exclude<keyof WorkflowsAPI, 'onChange' | 'onBack' | 'onForward' | 'onLinkStatus' | 'setUser' | 'openSource' | 'closeSource' | 'setToken' | 'token' | 'copyFile' | 'filePage' | 'computerStream'>
/** Fails to compile while a call is left out of API_METHODS. */
export const API_METHODS_COMPLETE: Exclude<ApiMethod, (typeof API_METHODS)[number]> extends never ? true : never = true
