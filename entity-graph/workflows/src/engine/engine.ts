import { runScript } from './script'
import { github } from './github'
import { slackActions } from './slack'
import { Files, isText } from './files'
import { randomUUID } from 'node:crypto'
import { EventEmitter } from 'node:events'
import { mkdirSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { z } from 'zod'
import type { Agent, ItemInfoDetail, ItemSpec, Pasted, PasteTarget, Item, ItemDetail, ItemInfo, LastRun, Overview, User } from '../shared/types'
import { current, itemActions } from './actions'
import { asTopic, ITEM_TYPES, scriptResult } from './itemTypes'
import { execCli, type Action, type ActionContext, type Author, type ItemType, type Exec, type Integration } from './integrations'
import { PRESETS, type Preset } from './presets'
import { IDLE_MINUTES, MAX_SCRIPTS, plainSecrets, Settings, type Secrets } from './settings'
export { IDLE_MINUTES, MAX_SCRIPTS } from './settings'
import type { Egdb, EntityView, Op, Values } from 'egdb-client'
import { ROOT, STATE_KEYS, Store, type ItemRow, type Inspection, type Landed, type Via } from './store'
import { viewText, type Size, type Who } from './views'
import { walk, type Graph } from '../shared/walk'
import { assignedTo, changesTo, ofType, runnableScripts, seqOf, type Stamp } from '../shared/reads'
import { ended, infoOf, key, notAnItem, others } from '../shared/model'
import { legacyValues } from '../shared/legacy'
import { focusKind, titleKey } from '../shared/views'
import { inferPasted, inferType, inferUrl } from '../shared/infer'

/** What the app keeps on items for itself: never set by `setValue`. */
const OWN_KEYS = new Set(['session_id', 'seen', 'last_run', 'last_wake', 'last_seen', 'handoff', 'key', 'last_owner', 'last_assignees'])

const MINUTE = 60_000
/** A bot's model, unless it says another. */
export const DEFAULT_MODEL = 'opus'
/** How long a bot or script waits before running on an item again that it still holds, unless it says otherwise (`cycle_minutes`). */
export const CYCLE_MINUTES = 30
/** Who the engine acts as when nobody is said and there is nobody yet (the tests, mostly). */
export const NOBODY = 'human'

/** What a bot says about one task (or its own chat), in its run's output. */
export interface BotUpdate {
  /** The task's id (or the bot's own, for its chat). */
  item: string
  /** To the people in it: what it did, or one direct question. */
  message?: string
  /** Items to add in it: comments, scripts, child topics. */
  items?: ItemSpec[]
  /** Who has the task from now on: people by username, bots by name or id. Left out: see Engine.settle. */
  assign?: string[]
  close?: boolean
}

/** What a bot's run returns, as its structured output. */
export interface BotOutput {
  updates?: BotUpdate[]
  /** Done for now: a few lines for its next run, which starts a fresh session with them. */
  handoff?: string
}

/**
 * A point in the branch's order: where egdb stood (`pos.seq`, raised once what was written before it lands) and the
 * time. An older build's mark (`last_seen`) has no place in the order (`pos` null): it is a time only.
 */
interface Mark {
  pos: { seq: number; settled: boolean } | null
  /** Settles once what was written before the mark has landed, and `pos` holds it. */
  ready?: Promise<unknown>
  at: number
  /** Due again at once (a person wrote in the item while the run went on), though what came before it is not news. */
  again?: boolean
}
/**
 * Whether an event (egdb's: a link's or a value's) came after `mark`. A pending write's comes after every settled mark;
 * while a mark is settling (what came before it still landing), only what has landed since counts.
 */
const after = (s: Stamp, mark: Mark) =>
  !mark.pos ? s.timestamp > mark.at : mark.pos.settled ? seqOf(s) > mark.pos.seq : s.seq !== 0 && s.seq > mark.pos.seq

/** A run going now: in memory only. */
interface Run {
  id: string
  agentId: string
  itemIds: string[]
  startedAt: number
  /** The items whose assignees the run changed. */
  assigned: Set<string>
  /** Where the bot stood before it: put back if the run never really happened (a usage limit). */
  before: { mark: Mark | undefined; seen: string[] }
  /** Its own mark on the item: what came after is news it has not seen. */
  mark: Mark
}

/** A person added it, or the system did; a bot, or a bot's script, is a bot. */
const authorOf = (createdBy: string): Author => (createdBy === 'bot' || createdBy === 'script:bot' || createdBy.startsWith('bot:') ? 'bot' : 'human')

/** `[id]()` in text: a reference to an item (a task, a bot, or a person by their username). */
/** The item a URL is pulled in as: a Slack message, a Slack channel (its last day), a pull request, or a link (`inferUrl`). */
function pulledIn(url: string, at: number): ItemSpec {
  const got = inferUrl(url, at)!
  return { type: got.type as ItemSpec['type'], params: got.params }
}

export const refsIn = (text: string): string[] => [
  ...[...text.matchAll(/\[([\w.-]+)\]\(\)/g)].map((m) => m[1]),
  // `[label](id)`, as markdown writes a link, refers to the item `id` too.
  ...[...text.matchAll(/\[[^\]]*\]\(([\w.-]+)\)/g)].map((m) => m[1]),
]

/** Every URL a text mentions: bare, `[label](url)`, or `[url]()`; each once, in order. */
export const urlsIn = (text: string): string[] => [...new Set([...text.matchAll(/https?:\/\/[^\s<>()\[\]]+[^\s<>()\[\].,;:!?'"]/g)].map((m) => m[0]))]

/** A task as a run's prompt tells it: its items new to the bot, and what was pinned to it lately (each as text: views.ts). */
export interface PromptItem {
  item: Item
  children: ItemInfo[]
  first: boolean
  own?: boolean
  pins?: { info: ItemInfo; text: string }[]
}

/** What may sit in no topic: what is its own (topics, bots, people, scripts, the search item), and what is pinned rather than said (links, Slack, files). */
/** What has an owner (an `owns` link): who it goes back to. */
const OWNED = ['topic', 'bot', 'script']
/** The links the app reads; any other is written as it is and read by nothing. */
const KNOWN_LINKS = ['comments', 'notes', 'assignees', 'owns', 'pins']

/** A type the app has no item type for: kept and shown as any item is, its name from its likeliest value. */
function genericType(name: string): ItemType {
  return {
    type: name as ItemType['type'],
    description: `An item of type ${name}, which the app has nothing special for.`,
    params: {},
    data: '—',
    blocking: false,
    describe: (p) => String(p.title ?? p.name ?? p.text ?? p.url ?? name),
  }
}

const slug = (name: string) => name.toLowerCase().replace(/[^a-z0-9]+/g, '-').replace(/^-|-$/g, '') || 'bot'

export interface EngineOptions {
  store?: Store
  secrets?: Secrets
  exec?: Exec
  fetch?: typeof fetch
  now?: () => number
  /** Where bots get their own folders (`<dataDir>/bots/…`); a folder under the temp dir if left out. */
  dataDir?: string
}

/**
 * The whole system, short of the processes: one tree of items (tasks, bots and
 * people among them), who has what, the bots' wakes, and the loop that checks
 * the blockers. Every change goes through here, and emits `change`. The history
 * is egdb's: every write says who made it and when.
 */
export class Engine extends EventEmitter {
  readonly store: Store
  readonly settings: Settings
  readonly exec: Exec
  readonly fetch: typeof fetch
  readonly now: () => number
  readonly dataDir: string
  /** What file items hold: kept copies under `<dataDir>/files`, or files on this machine they refer to. */
  readonly files: Files
  /** The integrations, each in the one shape (integrations.ts): their tools are among the actions. */
  readonly integrations: Integration[] = [github]
  readonly actions: Action[] = [...itemActions, ...slackActions, ...this.integrations.flatMap((i) => i.tools)]
  readonly itemTypes: ItemType[] = ITEM_TYPES
  readonly presets: Preset[] = PRESETS
  /** People's own actions, per item type (the Types page). */
  /** Stops a bot's run. Set by the runner. */
  onCancel: (agentId: string) => void = () => {}
  /** The run each bot has going, by the bot's id. In memory only: a crash leaves nothing behind. */
  private running = new Map<string, Run>()
  /** When each bot and script last ran on each item it holds (by bot, then item): what came after is new to it. */
  private marks = new Map<string, Map<string, Mark>>()
  /** What each bot's session has seen (the items in its runs since the session began): kept in memory, not the store. */
  private sessionSeen = new Map<string, string[]>()
  /**
   * Each bot's last run, in memory only (the runner's own record, not the store's): a run the app stopped during is
   * simply gone, and what it was on, still the bot's, runs again. A `last_run` value an older build wrote is not read.
   */
  private lastRuns = new Map<string, LastRun>()
  /** When each bot was woken by hand: it runs then, on its first item, whatever it last saw. */
  private woken = new Map<string, number>()
  /** The items being checked right now: a check never starts while the last is still going. */
  private checking = new Set<string>()
  /** Who pressed play on each item about to run (`runNow`): its next check is theirs. */
  private pressed = new Map<string, string>()
  private queues = new Map<string, Promise<unknown>>()

  constructor(opts: EngineOptions = {}) {
    super()
    this.store = opts.store ?? new Store(null, opts.now)
    this.settings = new Settings(this.store, opts.secrets ?? plainSecrets, opts.dataDir ? join(opts.dataDir, 'settings.json') : null)
    this.exec = opts.exec ?? execCli
    this.fetch = opts.fetch ?? fetch
    this.now = opts.now ?? Date.now
    this.dataDir = opts.dataDir ?? join(tmpdir(), 'workflows')
    this.files = new Files(join(this.dataDir, 'files'))
    for (const r of [...this.store.ofType('bot'), ...this.store.ofType('script')]) {
      const seen = r.params.last_seen && typeof r.params.last_seen === 'object' ? (r.params.last_seen as Record<string, number>) : {}
      this.marks.set(r.id, new Map(Object.entries(seen).map(([item, at]) => [item, { pos: null, at: Number(at) }])))
    }
  }

  /** What the engine reads from: egdb-client's cache, which holds everything and follows the change feed. */
  get egdb(): Egdb {
    const egdb = this.store.egdb
    if (!egdb) throw new Error('This engine has no egdb to read from: give it a store loaded from egdb (loadStore).')
    return egdb
  }

  type(name: string): ItemType {
    return this.typeOrNull(name) ?? genericType(name)
  }

  private typeOrNull(name: string): ItemType | null {
    return this.itemTypes.find((t) => t.type === name) ?? null
  }

  /** Whether items of a type are blockers: for the loader. */
  blocking = (type: string): boolean => Boolean(this.typeOrNull(type)?.blocking)

  /** Runs `fn` after everything already queued for this item: one change to an item at a time. */
  private serial<T>(itemId: string, fn: () => Promise<T>): Promise<T> {
    const run = (this.queues.get(itemId) ?? Promise.resolve()).then(fn, fn)
    const tail = run.catch(() => {})
    this.queues.set(itemId, tail)
    void tail.then(() => this.queues.get(itemId) === tail && this.queues.delete(itemId))
    return run
  }

  /** Settles once nothing is in flight. For the tests. */
  async idle(): Promise<void> {
    while (this.queues.size) await Promise.all(this.queues.values())
  }

  // ---- reads ----

  /** A row as the shared item shape, its text filled in by its type. */
  private toInfo(r: ItemRow): ItemInfo {
    const type = this.type(r.type)
    const params = r.params
    const data = r.data
    const summary = type.type === 'bot' ? this.title(r.id, params) : type.describe(params)
    return {
      id: r.id,
      parentId: r.parent_id,
      via: r.parent_id ? (r.via ?? 'comments') : null,
      owner: this.owner(r.id),
      type: type.type,
      params,
      createdBy: r.created_by,
      createdAt: r.created_at,
      closed: this.done(r.id),
      cancelled: r.cancelled,
      data,
      actor: r.created_by,
      summary,
      message: r.type === 'topic' ? summary : type.blocking && !r.data && !r.cancelled ? null : r.cancelled ? `Cancelled: ${summary}` : type.said ? type.said(params, data ?? {}) : summary,
      nextCheckAt: r.next_check_at,
      runs: r.runs,
      lastError: r.last_error,
      pins: this.store.pins(r.id).map((p) => p.id),
      pinnedIn: this.store.pinnedIn(r.id),
      comments: this.store.children(r.id, 'comments').length,
      notes: this.store.children(r.id, 'notes').length,
      assignees: this.assignees(r.id),
    }
  }

  private row(id: string): ItemRow | undefined {
    return this.store.items.get(id)
  }

  /**
   * An item as egdb's cache holds it: the shared model's `infoOf`, with what its type says of it, and what memory keeps
   * of a script's runs. Null for an id the cache has no item for, or an entity that is no item (`notAnItem`).
   */
  private infoIn(view: EntityView, id: string): ItemInfo | null {
    const base = infoOf(view, id)
    if (!base || notAnItem(base.type)) return null
    const x = legacyValues(view.get(id)!.values as Record<string, unknown>)
    const type = this.type(base.type)
    const topic = base.type === 'topic'
    const cancelled = !topic && x.cancelled === true
    const data = topic ? null : x.data && typeof x.data === 'object' && !Array.isArray(x.data) ? (x.data as Record<string, unknown>) : null
    const summary = base.type === 'bot' ? this.agentName(id) : type.describe(base.params)
    // What memory keeps of a script's runs (not in the store).
    const mem = this.row(id)
    return {
      ...base,
      cancelled,
      data,
      summary,
      message: topic ? summary : type.blocking && !data && !cancelled ? null : cancelled ? `Cancelled: ${summary}` : type.said ? type.said(base.params, data ?? {}) : summary,
      nextCheckAt: mem?.next_check_at ?? null,
      runs: mem?.runs ?? 0,
      lastError: mem?.last_error ?? null,
    }
  }

  /** An item, read from egdb's cache (`infoIn`). */
  info(id: string): ItemInfo | null {
    return this.infoIn(this.egdb.view(), id)
  }

  /** The comments in an item (its chat), oldest first; only the open blockers among them with `open`. From egdb's cache. */
  children(itemId: string, open = false): ItemInfo[] {
    const view = this.egdb.view()
    return others(view, itemId, ['comments', 'outbound'])
      .flatMap((k) => this.infoIn(view, k) ?? [])
      .filter((i) => !open || (!ended(view.get(i.id)?.values) && this.blocking(i.type)))
  }

  /** The notes in an item (its tree's first level), oldest first. From egdb's cache. */
  notes(itemId: string): ItemInfo[] {
    const view = this.egdb.view()
    return others(view, itemId, ['notes', 'outbound']).flatMap((k) => this.infoIn(view, k) ?? [])
  }

  /** An item's name: a topic's first line, a bot's @name, a script's name; anything else as its type describes it. */
  private title(id: string, params: Record<string, unknown>, type: string | undefined = this.row(id)?.type): string {
    if (type === 'bot') return this.agentName(id)
    if (type === 'script') return String(params.name ?? params.description ?? 'Script')
    if (type === 'topic') return String(params.text ?? '').split('\n')[0]
    return type ? this.type(type).describe(params).split('\n')[0] : id
  }

  /**
   * Whether an item is closed for good: a bot, script or person closed (gone). A topic never is: anyone may write in
   * it, assign it or own it again. Whether a topic is still to be done is `done`.
   */
  isClosed(id: string): boolean {
    const r = this.row(id)
    return !r || this.ended(r)
  }

  /**
   * Whether an item other than a topic is closed, from its row: `open: false`. A topic's `open` is only whether the
   * notes draw it as a checkbox.
   */
  private ended(r: ItemRow): boolean {
    return r.type !== 'topic' && r.params.open === false
  }

  /**
   * Whether an item is done, as the lists and views show it (`closed`): a topic when nobody owns it (it is no task left
   * to close out) and nobody has it (nobody is to action it); anything else when it is closed.
   */
  done(id: string): boolean {
    const r = this.row(id)
    if (!r) return true
    return r.type === 'topic' ? !this.owner(id) && !this.assignees(id).length : this.ended(r)
  }

  /** Who owns an item (its `owns` link), or null. */
  owner(itemId: string): string | null {
    return this.store.owner(itemId)?.owner ?? null
  }

  /** Who a new item is owned by: the person who made it; else the owner of what it is in; else the owner of the bot that made it. */
  private ownerFor(createdBy: string, parentId: string | null): string | null {
    if (this.isUser(createdBy)) return createdBy
    if (parentId && this.owner(parentId)) return this.owner(parentId)
    const bot = /^bot:(.+)$/.exec(createdBy)?.[1]
    return bot ? this.owner(bot) : null
  }

  /**
   * Gives an item to an owner (a person or a bot), or to nobody (null). An item type (`topic`, `bot`…) may own scripts:
   * they are offered in the right pane of every item of that type (`typeScripts`).
   */
  async setOwner(itemId: string, owner: string | null, actor = this.me()): Promise<void> {
    if (!this.row(itemId)) throw new Error(`No item ${itemId}.`)
    const isType = owner !== null && this.itemTypes.some((t) => t.type === owner)
    const to = owner === null ? null : isType ? owner : this.resolveAssignee(owner)
    this.store.setOwner(itemId, to, actor, this.now())
    this.emit('change')
  }

  /** What someone owns: their tasks (topics they are to close out), and bots and scripts that last. */
  ownedBy(owner: string): string[] {
    return this.store.owned(owner).filter((id) => this.row(id) && !this.isClosed(id))
  }

  /**
   * What the finder reads from the store for whoever it is for (any of `who`): what is pinned to them (their `pins`
   * links), and what was assigned to them and no longer is, the latest first, at most `limit` (from egdb's history of
   * `assignees` links: one removed is how an item left them; none in a store with no history, in memory).
   */
  async finder(who: string[], limit = 16, viewer = this.me()): Promise<{ pinned: Item[]; unassigned: Item[] }> {
    const items = (ids: string[]) => ids.flatMap((id) => this.get(id, viewer) ?? [])
    const pinned = [...new Set(who.flatMap((w) => this.store.pins(w).map((p) => p.id)))]
    if (!who.length) return { pinned: [], unassigned: [] }
    // Every item taken off them, the latest taken off first, each once, whether or not it is theirs again since. Not a
    // topic an older build closed (`open: false` outside a tree of notes): its leftover assignees were taken off it all
    // at once, by `disownComments`, which is no news.
    const log = await this.store.log({ entities: who, keys: ['assignees'], limit: 5000 })
    const ids: string[] = []
    for (const e of log) {
      if (ids.length >= limit) break
      if (e.kind !== 'link' || !e.removed || !e.other || !who.includes(e.other) || ids.includes(e.entity)) continue
      const r = this.row(e.entity)
      if (r && !(r.type === 'topic' && r.params.open === false && r.via !== 'notes')) ids.push(e.entity)
    }
    return { pinned: items(pinned), unassigned: items(ids) }
  }

  /** The open scripts an item type owns: offered in the right pane of every item of that type. */
  typeScripts(type: string): ItemInfo[] {
    return this.store.owned(type).flatMap((id) => {
      const r = this.row(id)
      return r?.type === 'script' && !this.ended(r) ? [this.toInfo(r)] : []
    })
  }

  /**
   * The scripts the loop runs: those the person signed in owns, or a bot they own does, or a bot that bot owns, and so
   * on (a walk along `owns` links, through bots). Anyone else's, or nobody's, run only when pressed.
   */
  runnableScripts(): Set<string> {
    return runnableScripts(this.egdb.view(), this.me())
  }

  /** The store as egdb's walk reads it (shared/walk.ts): each item's values, and where its `notes` and `owns` links go. */
  graph(): Graph {
    return {
      values: (id) => {
        const r = this.row(id)
        return r ? ({ ...r.params, type: r.type } as Values) : undefined
      },
      out: (id, linkType) =>
        linkType === 'owns' ? this.store.owned(id) : linkType === 'notes' || linkType === 'comments' ? this.store.children(id, linkType).map((r) => r.id) : [],
    }
  }

  /** Who an item is assigned to: its `assignees` links, the earliest first. */
  assignees(itemId: string): string[] {
    return this.store.assignees(itemId)
  }

  /** An item as the lists read it, from egdb's cache: what blocks it, who has it, and when it was last touched. */
  private itemIn(view: EntityView, id: string, viewer: string): Item | null {
    const info = this.infoIn(view, id)
    if (!info) return null
    const kids = others(view, id, ['comments', 'outbound']).flatMap((k) => this.infoIn(view, k) ?? [])
    // Neither a script nor a topic sits in another as a dependency: a topic waits on something by being assigned to it.
    const blockers = kids.filter((k) => !ended(view.get(k.id)?.values) && k.type !== 'script' && this.blocking(k.type))
    const given = (view.get(id)?.links[key(['assignees', 'outbound'])] ?? []).map((l) => l.event?.timestamp ?? Number(l.sort ?? 0))
    const touched = Math.max(info.createdAt, ...kids.map((k) => k.createdAt), ...given)
    const closed = info.closed
    const bot = [...this.running.values()].find((run) => run.itemIds.includes(id))?.agentId ?? null
    return {
      id,
      type: info.type as Item['type'],
      title: this.title(id, info.params, info.type),
      parentId: info.parentId,
      open: info.type === 'topic' ? (typeof info.params.open === 'boolean' ? info.params.open : null) : !closed,
      closed,
      owner: info.owner,
      blockers,
      assignees: info.assignees ?? [],
      withYou: !closed && !!info.assignees?.includes(viewer) && blockers.length === 0,
      bot,
      since: touched,
      createdAt: info.createdAt,
      ...(typeof info.params.display === 'string' ? { display: info.params.display } : {}),
    }
  }

  /** The item with this id as the lists read it (a topic, or anything else someone may have), or null; `withYou` for `viewer`. From egdb's cache. */
  get(id: string, viewer = this.me()): Item | null {
    return this.itemIn(this.egdb.view(), id, viewer)
  }

  private must(id: string, viewer = this.me()): Item {
    const item = this.get(id, viewer)
    if (!item) throw new Error(`No item ${id}.`)
    return item
  }

  /**
   * What the lists show, as `viewer` sees them: every topic with a status that is open, or closed in the last day, and
   * anything else someone has; the bots and the people.
   */
  overview(viewer = this.me()): Overview {
    const view = this.egdb.view()
    const items = this.egdb
      .findLoaded({ not_null: { key: 'type' } })
      .filter((id) => {
        const values = view.get(id)?.values
        const has = others(view, id, ['assignees', 'outbound']).length > 0
        const owned = others(view, id, ['owns', 'inbound']).length > 0
        // A topic is listed while it is a task (someone owns it) or someone has it; anything else while someone has it,
        // and a bot or script someone owns (a search page can be anyone's), unless it is closed.
        return values?.type === 'topic' ? has || owned : (has || ((values?.type === 'bot' || values?.type === 'script') && owned)) && !ended(values)
      })
      .flatMap((id) => this.itemIn(view, id, viewer) ?? [])
      // The most recently touched first: what is moving stays on top.
      .sort((a, b) => b.since - a.since)
    const scripts = this
      .rowsOf('script')
      .filter((r) => !this.ended(r) && (r.params.name || this.assignedTo(r.id).length))
      .map((r) => ({ id: r.id, named: !!r.params.name, name: String(r.params.name ?? r.params.description ?? 'Script'), wakesAt: r.next_check_at, running: this.checking.has(r.id) }))
    return { me: this.user(viewer) ?? { id: viewer, name: viewer }, items, bots: this.agents(), users: this.users(), recentAssignees: this.recentAssignees(viewer), scripts }
  }

  /** Whoever `viewer` gave the tasks they have now, the most recently first. */
  private recentAssignees(viewer: string): string[] {
    const view = this.egdb.view()
    const given = this.egdb
      .findLoaded({ not_null: { key: 'type' } })
      .flatMap((id) => view.get(id)?.links[key(['assignees', 'outbound'])] ?? [])
      .flatMap((l) => (l.event && l.event.author === viewer && l.destination !== viewer ? [{ to: l.destination, given: l.event }] : []))
      .sort((a, b) => b.given.timestamp - a.given.timestamp || seqOf(b.given) - seqOf(a.given))
    return [...new Set(given.map((a) => a.to))]
  }

  /** Any item in full, its comments being its chat (a bot's or script's own chat; a person's, a file's: any item has one). */
  detail(id: string, viewer = this.me()): ItemDetail | null {
    const item = this.get(id, viewer)
    if (!item) return null
    const parent = item.parentId ? this.get(item.parentId) : null
    return { item, parent: parent && { id: parent.id, title: parent.title }, children: this.children(id) }
  }

  /** Any item, with what its views need. */
  itemInfoDetail(id: string, viewer = this.me()): ItemInfoDetail | null {
    // An id no item has (a URL in text, say) is shown as what it looks like: `inferType`.
    const info = this.info(id) ?? this.inferredInfo(id)
    if (!info) return null
    const parent = info.parentId ? this.get(info.parentId) : null
    const infos = (ids: string[]) => ids.flatMap((i) => this.info(i) ?? [])
    return {
      info,
      parent: parent && { id: parent.id, title: parent.title },
      pins: infos(info.pins),
      pinnedIn: infos(info.pinnedIn),
      item: this.detail(id, viewer),
      typeScripts: this.typeScripts(info.type),
    }
  }

  /** An item as egdb holds it: its values and links, and who made it and when. */
  /** An item as egdb holds it, with the type it looks like (`inferType`), for the debug view to offer. */
  async inspect(id: string): Promise<Inspection> {
    const it = await this.store.inspect(id)
    const got = inferType(id, it.values)
    return { ...it, inferred: got && this.typeOrNull(got.type) ? got.type : null }
  }

  /**
   * What needs `viewer` next, of the open tasks assigned to them that nothing blocks: the one most
   * recently touched, so the few in hand get closed out before the rest come round. Those in `later` (what the window
   * says was viewed lately) go after all the rest. Those in `viewed` (when each was viewed lately) are passed over too,
   * unless someone else has changed it (or what sits in it) since.
   */
  next(skip: string[] = [], viewer = this.me(), later: string[] = [], viewed: Record<string, number> = {}): string | null {
    const view = this.egdb.view()
    const stale = (id: string) => id in viewed && !changesTo(view, id).some((c) => c.author !== viewer && c.timestamp > viewed[id])
    const open = this.assignedTo(viewer)
      .flatMap((id) => this.get(id, viewer) ?? [])
      .filter((i) => i.withYou && !skip.includes(i.id) && !stale(i.id))
    const last = (id: string) => (later.includes(id) ? 1 : 0)
    return open.sort((a, b) => last(a.id) - last(b.id) || b.since - a.since)[0]?.id ?? null
  }

  /**
   * Renames an item: a topic's first line of its `text` changes; anything else's name (`titleKey`: a script's, bot's or
   * person's `name`, else its `title`). egdb keeps the old one, and who changed it.
   */
  async rename(itemId: string, title: string, actor = this.me()): Promise<void> {
    const t = title.trim()
    const row = this.row(itemId)
    if (!row) throw new Error(`No item ${itemId}.`)
    if (row.type !== 'topic') return this.setValue(itemId, titleKey(row.type), t || null, actor)
    if (!t || this.must(itemId).title === t) return
    const rest = String(this.row(itemId)!.params.text ?? '').split('\n').slice(1)
    this.store.setParams(itemId, { ...this.row(itemId)!.params, text: [t, ...rest].join('\n') }, actor, this.now())
    this.emit('change')
  }

  /**
   * Runs a tool for a person, from a task's chat input (`/`): any action, through `callAction` as theirs (so unsafe ones
   * too: they pressed it). What it answered, or why it failed, is a note in the task.
   */
  async runTool(itemId: string, name: string, args: Record<string, unknown>, actor = this.me()): Promise<unknown> {
    let out: unknown
    try {
      out = await this.callAction(name, args, { engine: this, author: this.isUser(actor) ? 'human' : 'bot', actor, itemId, runId: null })
    } catch (e) {
      this.add(itemId, [{ type: 'topic', params: { text: `Ran \`${name}\`: it failed: ${(e as Error).message}` } }], actor)
      throw e
    }
    const shown = typeof out === 'string' ? out : JSON.stringify(out, null, 2)
    const text = shown && shown !== 'null' ? `Ran \`${name}\`:\n\n\`\`\`${typeof out === 'string' ? '' : 'json'}\n${shown.length > 3000 ? `${shown.slice(0, 3000)}\n…` : shown}\n\`\`\`` : `Ran \`${name}\`.`
    this.add(itemId, [{ type: 'topic', params: { text } }], actor)
    await this.idle()
    return out
  }

  /**
   * Sets one value on an item (null clears it): any key, any value (a topic's text, status or display, a bot's
   * instructions, a script's state on a topic it holds); a type's params are advice. Not how it stands (`type`, `state` and the like: those
   * have their own ways), nor what the app keeps for itself on a bot. egdb keeps every value it had. Whatever shows it
   * is told at once (every change is).
   */
  async setValue(id: string, key: string, value: unknown, actor = this.me()): Promise<void> {
    const row = this.row(id)
    if (!row) throw new Error(`No item ${id}.`)
    if (STATE_KEYS.has(key)) throw new Error(`${key} can't be set this way.`)
    // A topic's `open` is only its checkbox in the notes. Anything else closed (`false`) or reopened (`true`) is
    // `close` or `reopen`, and the rest of what each does. Any other value is stored as it is.
    if (key === 'open' && row.type !== 'topic' && value === false && !this.isClosed(id)) return this.close(id, { actor })
    if (key === 'open' && row.type !== 'topic' && value === true && this.isClosed(id)) return this.reopen(id, actor)
    // Duck typed: any key, any value. A type's params are advice, not a check.
    const next = { ...row.params, [key]: value ?? undefined }
    if (JSON.stringify(row.params[key] ?? null) === JSON.stringify(value ?? null)) return
    this.store.setParams(id, Object.fromEntries(Object.entries(next).filter(([, v]) => v !== undefined)), actor, this.now())
    this.emit('change')
  }

  /**
   * Sets a topic's status (open, closed, or none) and nothing else: unlike `close` and `reopen`, its owner and who has
   * it stay as they are, and nothing is cancelled or said. The notes view's, where a status is a checkbox.
   */
  async setOpen(id: string, open: boolean | null, actor = this.me()): Promise<void> {
    const row = this.row(id)
    if (!row) throw new Error(`No item ${id}.`)
    if ((row.params.open ?? null) === open) return
    this.store.setOpen(id, open, actor, this.now())
    this.emit('change')
  }

  // ---- people, and who has what ----

  /** Every person, the first made first. */
  users(): User[] {
    return this.store
      .ofType('user')
      .filter((r) => !this.ended(r))
      .sort((a, b) => a.created_at - b.created_at)
      .map((r) => this.user(r.id)!)
  }

  /** A person by their username; null if there is none. */
  user(id: string): User | null {
    const r = this.row(id)
    return r?.type === 'user' && !this.ended(r) ? { id, name: String(r.params.name || id) } : null
  }

  /** Whether an actor is a person. */
  isUser(id: string): boolean {
    return this.user(id) !== null
  }

  /** Who the engine acts as when nobody says: the first person, else NOBODY. The app always says. */
  me(): string {
    return this.store.ofType('user').find((r) => !this.ended(r))?.id ?? NOBODY
  }

  /** Adds a person (or names one anew). Their username is their id, and stays. */
  async saveUser(username: string, name = '', actor = this.me()): Promise<User> {
    const id = username.trim().toLowerCase()
    if (this.user(id)) {
      if (name.trim() && name.trim() !== this.user(id)!.name) this.store.setParams(id, { ...this.row(id)!.params, name: name.trim() }, actor, this.now())
      this.emit('change')
      return this.user(id)!
    }
    await this.addItems(null, [{ type: 'user', params: { username: id, ...(name.trim() ? { name: name.trim() } : {}) } }], this.isUser(actor) ? actor : id)
    return this.user(id)!
  }

  /** Signing in: the person with this username, made if there is nobody by it yet. */
  async signIn(username: string): Promise<User> {
    const id = username.trim().toLowerCase()
    return this.user(id) ?? this.saveUser(id, '', id)
  }

  /**
   * Who can hold a task, by any name for it: the id of an open item that can (a person by username, a bot by name, with or
   * without the @, or id; an open script by id); null if there is none. Which of them it is doesn't matter to holding.
   */
  holder(ref: string): string | null {
    const r = ref.trim().replace(/^@/, '')
    if (this.user(r.toLowerCase())) return r.toLowerCase()
    const kind = this.row(ref.trim())?.type
    if (kind === 'script' || kind === 'bot') return ref.trim()
    const named = (x: ItemRow) => String(x.params.name ?? '').toLowerCase() === r.toLowerCase()
    // A name the open ones have first; else a closed one's. From the store, not egdb's cache: an update names a script it
    // makes in the same batch, which the cache has not been given yet (until writes go through egdb: step 5).
    const all = [...this.store.ofType('bot'), ...this.store.ofType('script')].filter(named)
    return (all.find((x) => !this.ended(x)) ?? all[0])?.id ?? null
  }

  resolveAssignee(ref: string): string {
    const id = this.holder(ref)
    if (id) return id
    throw new Error(`Nobody is called ${ref}, to assign. People: ${this.users().map((u) => u.id).join(', ') || 'none'}; bots: ${this.agents().map((a) => a.name).join(', ') || 'none'}; scripts: ${this.rowsOf('script').filter((x) => !this.ended(x) && x.params.name).map((x) => String(x.params.name)).join(', ') || 'none'}.`)
  }

  /**
   * Assigns an item to someone (an `assignees` link from it), or takes it off them. Assigning someone who has it
   * already writes the link again: for a bot, that makes it due on the item again.
   */
  setAssignee(itemId: string, to: string, on: boolean, actor: string, runId: string | null = null, own = true): void {
    if (!this.row(itemId)) throw new Error(`No item ${itemId}.`)
    if (on && this.holder(to) !== to) throw new Error(`Nobody is ${to}, to assign.`)
    if (!on && !this.assignees(itemId).includes(to)) return
    // Given to someone, a topic nobody owns becomes a task: whoever gave it (a person; a bot's, its owner) is to close it out.
    // Not with `own` false (Ctrl+U in the window): that only sets or unsets the assignee.
    const r = this.row(itemId)!
    if (own && on && r.type === 'topic' && !this.owner(itemId)) {
      const owner = this.ownerFor(actor, r.parent_id)
      if (owner) this.store.setOwner(itemId, owner, actor, this.now())
    }
    this.store.setAssigned(itemId, to, on, actor, this.now())
    for (const run of this.running.values()) if (run.id === runId) run.assigned.add(itemId)
    this.emit('change')
  }

  /** Assigns an item to a person or a bot (by username, name or id), or takes it off them. `own` false leaves its owner as it is. */
  async assign(itemId: string, to: string, on: boolean, actor = this.me(), runId: string | null = null, own = true): Promise<void> {
    this.must(itemId)
    this.setAssignee(itemId, on ? this.resolveAssignee(to) : (this.assignees(itemId).find((a) => a === to) ?? this.resolveAssignee(to)), on, actor, runId, own)
    // A script is run from inside a task's queue, so waiting for the queues to empty would wait for itself.
    if (actor !== 'script') await this.idle()
  }

  // ---- bots ----

  /** A bot's settings: its params (egdb keeps every value they had). A script's too, where both run alike. */
  private agentParams(id: string): Record<string, unknown> {
    const v = this.store.egdb?.view().get(id)?.values
    if (v) return v.type === 'bot' || v.type === 'script' ? (legacyValues(v as Record<string, unknown>) as Record<string, unknown>) : {}
    // Made in the batch still being written (not in the cache yet).
    const r = this.row(id)
    return r?.type === 'bot' || r?.type === 'script' ? r.params : {}
  }

  private agentName(id: string): string {
    return String(this.agentParams(id).name ?? id)
  }

  /** Who did something, for reading: a bot's actor (`bot:<id>`) as its @name, a person by their name; anyone else as they are. */
  actorName(actor: string): string {
    if (actor.startsWith('bot:')) return `@${this.agentName(actor.slice(4))}`
    if (this.row(actor)?.type === 'bot') return `@${this.agentName(actor)}`
    return this.user(actor)?.name ?? actor
  }

  /** A bot's own folder: given in its settings, or one under the app's that lasts. */
  agentFolder(id: string): string {
    const dir = this.agent(id)!.folder
    mkdirSync(dir, { recursive: true })
    return dir
  }

  /** The open items assigned to someone (their `assignees` links, followed backwards), the longest held first. */
  assignedTo(assignee: string): string[] {
    return assignedTo(this.egdb.view(), assignee).map((a) => a.item)
  }

  /** The ids of a type's items, from egdb's cache, as the store's rows (the store goes with step 5 of the reads plan). */
  private rowsOf(type: string): ItemRow[] {
    return ofType(this.egdb, type).flatMap((id) => this.row(id) ?? [])
  }

  /** Now in the branch's order, for a bot or script that runs on an item now: what comes after is new to it. */
  private markNow(at = this.now()): Mark {
    const { seq, landed } = this.store.position()
    const pos = { seq, settled: false }
    // What was written before now but has not landed yet is not new: once it lands, it is before the mark.
    const ready = landed.then((s) => {
      pos.seq = Math.max(pos.seq, s)
      pos.settled = true
    })
    return { pos, at, ready }
  }

  agent(id: string): Agent | null {
    const r = this.row(id)
    if (r?.type !== 'bot') return null
    const p = this.agentParams(id)
    const name = String(p.name)
    return {
      id,
      name,
      instructions: String(p.instructions ?? ''),
      provider: String(p.provider ?? 'claude'),
      model: String(p.model || DEFAULT_MODEL),
      cycleMinutes: this.cycleMinutes(id),
      folder: p.folder ? String(p.folder) : join(this.dataDir, 'bots', `${slug(name)}-${id.slice(0, 8)}`),
      sessionId: (p.session_id as string) ?? null,
      lastRun: this.lastRuns.get(id) ?? null,
      createdAt: r.created_at,
      deleted: this.ended(r),
      runId: this.running.get(id)?.id ?? null,
      wakesAt: this.ended(r) ? null : (this.due(id)?.at ?? null),
      pausedUntil: this.pausedUntil(String(p.provider ?? 'claude')),
      offlineUntil: this.offlineUntil(),
      assigned: this.assignedTo(id),
    }
  }

  /** Every bot that lasts, the oldest first. */
  agents(): Agent[] {
    return this.rowsOf('bot')
      .filter((r) => !this.ended(r))
      .sort((a, b) => a.created_at - b.created_at)
      .map((r) => this.agent(r.id)!)
  }

  /** A bot by its id or its name (any case, with or without the @), among those that last. */
  findAgent(ref: string): Agent | null {
    const name = ref.replace(/^@/, '').toLowerCase()
    return this.agents().find((a) => a.id === ref || a.name.toLowerCase() === name) ?? null
  }

  /** Makes a bot (no id) or changes its settings (which wakes it). Answers its id. */
  async saveAgent(
    a: { id?: string; name: string; instructions: string; provider: string; model: string; debounceMinutes?: number; cycleMinutes?: number; folder?: string },
    actor = this.me(),
  ): Promise<string> {
    const name = a.name.trim().replace(/^@/, '')
    const params: Record<string, unknown> = {
      name,
      instructions: a.instructions,
      provider: a.provider || 'claude',
      model: a.model.trim() || DEFAULT_MODEL,
      ...(a.folder?.trim() ? { folder: a.folder.trim() } : {}),
      ...(a.cycleMinutes !== undefined && String(a.cycleMinutes) !== '' && Number.isFinite(Number(a.cycleMinutes)) ? { cycle_minutes: Math.max(0, Number(a.cycleMinutes)) } : {}),
    }
    if (!a.id) {
      const [id] = await this.addItems(null, [{ type: 'bot', params }], actor)
      return id
    }
    const now = this.agentParams(a.id)
    if (!this.agent(a.id) || this.agent(a.id)!.deleted) throw new Error(`No bot ${a.id}.`)
    const changed = Object.fromEntries(Object.entries(params).filter(([k, v]) => String(now[k] ?? '') !== String(v ?? '')))
    if (Object.keys(changed).length) {
      this.store.setParams(a.id, { ...this.row(a.id)!.params, ...changed }, actor, this.now())
      this.emit('change')
    }
    return a.id
  }

  /** Deletes a bot: closes it (see `close`). */
  async deleteAgent(id: string, actor = this.me()): Promise<void> {
    const agent = this.agent(id)
    if (!agent || agent.deleted) throw new Error(`No bot ${id}.`)
    await this.close(id, { actor })
  }

  /** Runs a bot now, on the first item it holds, whatever it last saw. */
  wakeAgent(id: string): void {
    if (!this.agent(id)) throw new Error(`No bot ${id}.`)
    this.woken.set(id, this.now())
    this.emit('change')
  }

  /** How long a bot or script waits before running on an item again that it still holds. */
  private cycleMinutes(id: string): number {
    const c = Number(this.agentParams(id).cycle_minutes ?? CYCLE_MINUTES)
    return Number.isFinite(c) ? Math.max(0, c) : CYCLE_MINUTES
  }

  /** When a bot or script last ran on an item (its mark there), if it has. */
  private markOn(agentId: string, itemId: string): Mark | null {
    return this.marks.get(agentId)?.get(itemId) ?? null
  }

  /**
   * What a bot or script runs on next, and when: the one rule for both. Of the open items assigned to it, the longest
   * held first, the first that is due: one it has not run on yet, or that was assigned to it again (by anyone else) since
   * it last ran on it, or that someone else changed since (it, or what sits in it), is due at once; one it ran on is due
   * again its cycle (`cycle_minutes`, CYCLE_MINUTES) after. Woken
   * by hand, its first item is due at once. Null when it holds nothing.
   */
  due(agentId: string): { item: string; at: number } | null {
    // Who it is when it writes: a bot as itself, a script as `script` (any script: they write by one name).
    const self = this.row(agentId)?.type === 'bot' ? [`bot:${agentId}`] : [agentId, 'script']
    const cycle = this.cycleMinutes(agentId) * MINUTE
    let next: { item: string; at: number } | null = null
    const view = this.egdb.view()
    const queue = assignedTo(view, agentId)
    const held = queue.map((a) => a.item)
    for (const { item: itemId, given } of queue) {
      const mark = this.markOn(agentId, itemId)
      // Changed by someone else since it last ran on it (not the app itself): due at once, whatever its cycle.
      const changed = mark ? changesTo(view, itemId).filter((c) => !self.includes(c.author) && c.author !== 'system' && after(c, mark)) : []
      const at = !mark || (after(given, mark) && !self.includes(given.author))
        ? given.timestamp
        : mark.again
          ? mark.at
          : changed.length
            ? Math.min(...changed.map((c) => c.timestamp))
            : cycle
              ? mark.at + cycle
              : null
      if (at !== null && (!next || at < next.at)) next = { item: itemId, at }
      // The first that is due now is the one: the longest held go first.
      if (at !== null && at <= this.now()) return { item: itemId, at }
    }
    const woken = this.woken.get(agentId)
    if (woken !== undefined && held.length) return { item: held[0], at: woken }
    return next
  }

  /**
   * Starts a bot's run, if it is due and not running: on one item, with what is new in it since the bot last ran on it
   * (or, for an item its session has not seen, its whole history). Its session is its own: resumed if it has one,
   * otherwise new.
   */
  claim(agentId: string): { agent: Agent; items: PromptItem[]; resume: boolean; handoff: string | null; recap: boolean } | null {
    const agent = this.agent(agentId)
    if (!agent || agent.deleted || this.running.has(agentId)) return null
    const due = this.due(agentId)
    if (!due || due.at > this.now()) return null
    const itemId = due.item
    // Idle past `bots.idle_minutes` since its last run ended, it starts afresh: resuming would re-read the whole session uncached.
    const last = this.lastRuns.get(agentId)
    const idle = Number(this.settings.get('bots.idle_minutes', IDLE_MINUTES)) * MINUTE
    if (agent.sessionId !== null && last?.endedAt && this.now() - last.endedAt > idle) this.setParam(agentId, 'session_id', null, `bot:${agentId}`)
    const seen = this.seen(agentId)
    const self = `bot:${agentId}`
    const mark: Mark = this.markOn(agentId, itemId) ?? { pos: { seq: 0, settled: true }, at: 0 }
    const own = itemId === agentId
    const first = !own && !seen.includes(itemId)
    // What is new: what was added since its mark, less what it did itself.
    const added = this.addedIn(itemId)
    const news = (e: ItemInfo) => { const s = added.get(e.id); return !!s && after(s, mark) && s.author !== self }
    const children = this.children(itemId).filter((e) => first || news(e))
    // What is pinned to it: all of it the first time, then what was pinned since it last ran on it. Each at its focus
    // (a topic showing its notes, with its tree), but a chat as its pill: its history is long, and get_item reads it.
    const pins = own
      ? []
      : (this.egdb.view().get(itemId)?.links[key(['pins', 'outbound'])] ?? [])
          .map((l) => ({ id: l.destination, at: l.event?.timestamp ?? Number(l.sort ?? 0) }))
          .filter((p) => first || p.at >= mark.at)
          .flatMap((p) => {
            const info = this.info(p.id)
            return info ? [{ info, text: this.view(p.id, focusKind(info) === 'chat' ? 'pill' : 'focus')! }] : []
          })
    const resume = this.agentParams(agentId).session_id != null
    // A fresh session hears the handoff its last one left, once.
    const handoff = !resume && typeof this.agentParams(agentId).handoff === 'string' ? String(this.agentParams(agentId).handoff) : null
    if (!resume) {
      this.setParam(agentId, 'session_id', randomUUID(), `bot:${agentId}`)
      this.sessionSeen.set(agentId, [])
      if (handoff !== null) this.setParam(agentId, 'handoff', null, `bot:${agentId}`)
    }
    this.woken.delete(agentId)
    return { agent: this.agent(agentId)!, items: [{ item: this.must(itemId), children, first: !resume || first, own, pins }], resume, handoff, recap: !resume }
  }

  /**
   * What a bot has been doing, for a fresh session: what it wrote lately, and what was given to it or taken from it,
   * the newest first, each thing named beside its id. Null if there is nothing.
   */
  async recap(agentId: string, limit = 40): Promise<string | null> {
    const actor = `bot:${agentId}`
    const [did, given] = await Promise.all([
      this.store.log({ authors: [actor], limit: limit * 2 }),
      this.store.log({ entities: [agentId], keys: ['assignees', 'assigned_to'], limit }),
    ])
    const name = (id: string | null): string => {
      const r = id ? this.row(id) : undefined
      if (!id || !r) return String(id)
      if (r.type === 'user') return `@${this.actorName(id)}`
      if ((r.type === 'topic' && (this.owner(id) || this.assignees(id).length)) || r.type === 'bot' || r.type === 'script') return `"${this.title(id, r.params)}" [${id}]`
      return `a ${r.type} [${id}]${r.parent_id ? ` in ${name(r.parent_id)}` : ''}`
    }
    const brief = (v: unknown) => {
      const t = (typeof v === 'string' ? v : JSON.stringify(v)).replace(/\s+/g, ' ')
      return t.length > 120 ? `${t.slice(0, 120)}…` : t
    }
    const when = (at: number) => new Date(at).toISOString().slice(0, 16).replace('T', ' ')
    // Its own bookkeeping, and the type a new item is made with, say nothing.
    const wrote = did
      .filter((e) => !(e.entity === agentId && OWN_KEYS.has(e.key)) && e.key !== 'type' && !(e.kind === 'link' && ['contains', 'comments', 'notes', 'owns'].includes(e.key)))
      .slice(0, limit)
      .map((e) =>
        e.kind === 'link'
          ? e.key === 'assignees' || e.key === 'assigned_to'
            ? `- ${when(e.at)} ${e.removed ? 'took' : 'assigned'} ${name(e.entity)} ${e.removed ? 'off' : 'to'} ${name(e.other)}`
            : `- ${when(e.at)} ${e.removed ? 'unlinked' : 'linked'} ${name(e.entity)} → ${name(e.other)} (${e.key})`
          : `- ${when(e.at)} ${e.value === null ? `cleared ${e.key} on` : `set ${e.key} on`} ${name(e.entity)}${e.value === null ? '' : `: ${brief(e.value)}`}`,
      )
    const got = given
      .filter((e) => e.other === agentId && e.by !== actor)
      .map((e) => `- ${when(e.at)} ${this.actorName(e.by)} ${e.removed ? 'took' : 'gave you'} ${name(e.entity)}`)
    if (!wrote.length && !got.length) return null
    return [
      got.length ? `Topics given to you or taken from you, newest first:\n${got.join('\n')}` : '',
      wrote.length ? `What you did lately, newest first:\n${wrote.join('\n')}` : '',
    ].filter(Boolean).join('\n\n')
  }

  /**
   * What a bot's session has seen: the items in its runs since the session began. In memory only, so it is not in the
   * store's history: after a restart a resumed session is told an item's whole history again, the first time.
   */
  private seen(agentId: string): string[] {
    return this.agentParams(agentId).session_id ? (this.sessionSeen.get(agentId) ?? []) : []
  }

  /** When, and by whom, each item in an item (its comments and notes) was put there: the event of its link, from egdb. */
  private addedIn(itemId: string): Map<string, Stamp> {
    const record = this.egdb.view().get(itemId)
    const out = new Map<string, Stamp>()
    for (const via of ['comments', 'notes'] as const)
      for (const l of record?.links[`${via}\u0000outbound`] ?? []) out.set(l.destination, l.event ?? { seq: 0, timestamp: l.sort, author: '' })
    return out
  }

  /** Whether a person added something in an item after `mark`. */
  private heardFrom(itemId: string, mark: Mark): boolean {
    return [...this.addedIn(itemId).values()].some((s) => after(s, mark) && this.isUser(s.author))
  }

  /**
   * Marks that a bot or script ran on an item (null: as if it never had): what comes after is new to it, and it is not
   * due there again for its cycle. In memory only (not the store's history), for the items it still holds; a store an
   * older build wrote has `last_seen` values, read once as it loads.
   */
  private setMark(agentId: string, itemId: string, mark: Mark | null): void {
    const marks = this.marks.get(agentId) ?? new Map<string, Mark>()
    if (mark) marks.set(itemId, mark)
    else marks.delete(itemId)
    this.marks.set(agentId, marks)
    const held = new Set(this.assignedTo(agentId))
    for (const k of marks.keys()) if (!held.has(k) && k !== itemId) marks.delete(k)
  }

  /** A run begins: the bot's last run (in memory) says so, and what comes after now in its item is new to it. */
  startRun(agentId: string, itemIds: string[]): string {
    const id = randomUUID()
    const at = this.now()
    const mark = this.markNow(at)
    this.running.set(agentId, { id, agentId, itemIds, startedAt: at, assigned: new Set(), before: { mark: this.markOn(agentId, itemIds[0]) ?? undefined, seen: this.seen(agentId) }, mark })
    for (const itemId of itemIds) this.setMark(agentId, itemId, mark)
    const lastRun: LastRun = { id, startedAt: at, endedAt: null, items: itemIds, costUsd: null, turns: null, error: null, output: null }
    this.lastRuns.set(agentId, lastRun)
    const seen = this.seen(agentId)
    const unseen = itemIds.filter((i) => i !== agentId && !seen.includes(i))
    if (unseen.length) this.sessionSeen.set(agentId, [...seen, ...unseen])
    this.emit('change')
    return id
  }

  /** Until when each provider's bots wait out a usage limit: the runner runs none of them till then. In memory only. */
  private paused = new Map<string, number>()

  pause(provider: string, until: number): void {
    this.paused.set(provider, Math.max(until, this.paused.get(provider) ?? 0))
    this.emit('change')
  }

  pausedUntil(provider: string): number | null {
    const until = this.paused.get(provider)
    return until && until > this.now() ? until : null
  }

  /** Until when the runner waits for the internet (BotRunner sets it, backing off): no bot runs till then. In memory only. */
  private offline: number | null = null

  setOffline(until: number | null): void {
    this.offline = until
    this.emit('change')
  }

  offlineUntil(): number | null {
    return this.offline !== null && this.offline > this.now() ? this.offline : null
  }

  /** A run still going: its bot and its tasks; or null. */
  activeRun(runId: string): { agentId: string; itemIds: string[] } | null {
    const run = [...this.running.values()].find((r) => r.id === runId)
    return run ? { agentId: run.agentId, itemIds: run.itemIds } : null
  }

  /**
   * A run is over. The bot's last run (in memory) says how it went. Its output's updates are applied, task by task: a note, the
   * items to add, who has it, closing. Then each task it had that it said nothing of who has goes back to its owner
   * (`settle`). If the run failed, each task it has says so, and goes back to its owner.
   */
  async endRun(
    runId: string,
    end: { exitCode: number | null; structured?: unknown; output?: string; costUsd?: number; turns?: number; error?: string; limited?: boolean },
  ): Promise<void> {
    const run = [...this.running.values()].find((r) => r.id === runId)
    if (!run) return
    const agentId = run.agentId
    const actor = `bot:${agentId}`
    this.running.delete(agentId)
    const last = this.lastRuns.get(agentId)
    if (last) this.lastRuns.set(agentId, { ...last, endedAt: this.now(), costUsd: end.costUsd ?? null, turns: end.turns ?? null, error: end.error ?? null, output: end.output?.slice(0, 4000) ?? null })

    let error = end.error ?? null
    let updates: BotUpdate[] = []
    let handoff: string | null = null
    if (!error) {
      try {
        const out = z
          .object({
            updates: z
              .array(
                z.object({
                  item: z.string(),
                  message: z.string().optional(),
                  items: z.array(z.object({ type: z.string(), params: z.record(z.unknown()), ref: z.string().optional(), pin: z.boolean().optional() })).optional(),
                  // The old name (from when items were called items).
                  events: z.array(z.object({ type: z.string(), params: z.record(z.unknown()), ref: z.string().optional(), pin: z.boolean().optional() })).optional(),
                  assign: z.array(z.string()).optional(),
                  close: z.boolean().optional(),
                }),
              )
              .optional(),
            handoff: z.string().optional(),
          })
          .parse(end.structured ?? {})
        updates = (out.updates ?? []).map(({ events, ...u }) => ({ ...u, items: [...(u.items ?? []), ...(events ?? [])] })) as BotUpdate[]
        handoff = out.handoff?.trim() || null
        for (const u of updates) if (!this.row(u.item)) throw new Error(`No item ${u.item}.`)
      } catch (e) {
        error = `The bot's output was not usable: ${(e as Error).message}`
      }
    }
    const closing: string[] = []
    // A bot deleted while it ran: what it returns doesn't land.
    if (this.isClosed(agentId)) {
      this.emit('change')
      return
    }
    // What came before the run started has landed, so what is new since is known.
    await run.mark.ready
    this.store.batch(() => {
      // A failure is said in each task the bot has, which go back to their owners.
      const failed = (itemId: string, why: string) => {
        if (this.isClosed(itemId) || !this.assignees(itemId).includes(agentId)) return
        this.add(itemId, [{ type: 'topic', params: { text: `@${this.agentName(agentId)} failed: ${why}` } }], 'system')
        this.handBack(itemId, agentId, runId)
      }
      // Stopped by a usage limit, the run never really happened: the bot keeps its tasks, and what was new stays new, for
      // when the runner lets it run again.
      if (error && end.limited) {
        for (const itemId of run.itemIds) this.setMark(agentId, itemId, run.before.mark ?? null)
        this.sessionSeen.set(agentId, run.before.seen)
        return
      }
      if (error) {
        for (const itemId of run.itemIds) failed(itemId, error)
        return
      }
      const broken = new Set<string>()
      // What a person said in a task while the run went on, or someone else giving the bot it again then, the run did
      // not see: a run's update can't hand that task away from the bot. The bot keeps it (beside whoever the update gave
      // it to), and wakes again for it. What the run itself did (its own assign calls) is not news to it.
      const mark = run.mark
      const givenAgain = (itemId: string) => {
        const given = assignedTo(this.egdb.view(), agentId).find((a) => a.item === itemId)?.given
        return !!given && given.author !== actor && after(given, mark)
      }
      const heard = (itemId: string) => givenAgain(itemId) || this.heardFrom(itemId, mark)
      for (const u of updates) {
        if (!this.row(u.item)) continue
        try {
          // Each update is checked on its own: one that is wrong fails only its task.
          // What it adds goes in first, so it can give the task to a script or bot it makes in the same update, by name.
          const specs: ItemSpec[] = [...(u.message ? [{ type: 'topic' as const, params: { text: u.message } }] : []), ...this.prepare(u.items ?? [], 'bot')]
          if (specs.length) this.add(u.item, specs, actor)
          const to = u.assign ? new Set(u.assign.map((a) => this.resolveAssignee(a))) : null
          if (to && !to.has(agentId) && !u.close && heard(u.item)) {
            to.add(agentId)
            this.setMark(agentId, u.item, { ...mark, again: true })
          }
          if (to) {
            const now = this.assignees(u.item)
            for (const a of to) if (!now.includes(a)) this.setAssignee(u.item, a, true, actor, runId)
            for (const a of now) if (!to.has(a)) this.setAssignee(u.item, a, false, actor, runId)
          }
          if (u.close && this.row(u.item)?.type === 'topic') closing.push(u.item)
        } catch (e) {
          broken.add(u.item)
          failed(u.item, `its update could not be applied: ${(e as Error).message}`)
        }
      }
      // A task it said who has is settled; the rest are settled here.
      const said = new Set([...updates.filter((u) => u.assign).map((u) => u.item), ...broken])
      for (const itemId of run.itemIds) if (!closing.includes(itemId) && !said.has(itemId) && this.row(itemId) && !this.isClosed(itemId)) this.settle(itemId, run)
    })
    // Done for now: its next run starts a fresh session (with the handoff said once), rather than carrying this one on.
    if (handoff && !error && !this.isClosed(agentId)) {
      this.setParam(agentId, 'handoff', handoff, actor)
      this.setParam(agentId, 'session_id', null, actor)
      this.sessionSeen.set(agentId, [])
    }
    for (const itemId of closing) await this.close(itemId, { actor })
    this.emit('change')
    await this.idle()
  }

  /**
   * After a run: a task the bot still has goes back to its owner, unless the run changed who has it, or it is waiting
   * on something the bot added that is not a person (it wakes again for that), or something new came in while it ran.
   */
  private settle(itemId: string, run: Run): void {
    const agentId = run.agentId
    if (!this.assignees(itemId).includes(agentId) || run.assigned.has(itemId)) return
    const { blockers } = this.must(itemId)
    if (blockers.some((b) => b.createdBy === `bot:${agentId}`)) return
    // A person wrote in it while it ran: the run did not see that, so the bot keeps it, and is due on it again.
    if (this.heardFrom(itemId, run.mark)) return void this.setMark(agentId, itemId, { ...run.mark, again: true })
    this.handBack(itemId, agentId, run.id)
  }

  /** Takes a task off a bot; if that leaves it with nobody, it goes to its owner, if it has one. */
  private handBack(itemId: string, agentId: string, runId: string | null, actor = `bot:${agentId}`): void {
    this.setAssignee(itemId, agentId, false, actor, runId)
    const owner = this.owner(itemId)
    if (!this.assignees(itemId).length && owner && owner !== agentId && this.holder(owner) === owner) this.setAssignee(itemId, owner, true, actor, runId)
  }

  // ---- actions ----

  /** The one way into an action, from MCP, a script or the UI: checked, then run. */
  async callAction(called: string, given: Record<string, unknown>, ctx: ActionContext): Promise<unknown> {
    // Old names and parameters (from when items were called items) are taken as the new.
    const { name, args } = current(called, given ?? {})
    const action = this.actions.find((a) => a.name === name)
    if (!action) throw new Error(`No action ${name}.`)
    const parsed = z.object(action.input).safeParse(args ?? {})
    if (!parsed.success) throw new Error(`Bad arguments for ${name}: ${parsed.error.issues.map((i) => `${i.path.join('.')}: ${i.message}`).join('; ')}`)
    return action.run(parsed.data, ctx)
  }

  // ---- items ----

  /** Checks items and expands them as their types say, without touching the store. An older build's `task` and `note` are topics. */
  prepare(specs: ItemSpec[], author: Author): ItemSpec[] {
    return specs.flatMap((given) => {
      const s = { ...given, ...asTopic(given) } as ItemSpec
      const type = this.type(String(s?.type))
      // Values are kept as given: a type's params are advice (for the docs and the bots), not a check.
      let params = { ...(s.params && typeof s.params === 'object' ? s.params : {}) } as Record<string, unknown>
      if (s.type === 'file') params = this.files.prepare(params)
      // Who a new topic goes to, as ids.
      if (s.type === 'topic' && Array.isArray(params.assignees)) params.assignees = (params.assignees as unknown[]).map((a) => this.resolveAssignee(String(a)))
      // Prepared now, so a bad one fails the whole list; added in the topic as it is.
      for (const k of ['comments', 'notes'] as const) if (s.type === 'topic' && Array.isArray(params[k])) params[k] = this.prepare(params[k] as ItemSpec[], author)
      const expanded = type.expand ? type.expand(params, author) : [{ type: s.type, params }]
      // An id of its own: a person's (the app's), never a bot's.
      const id = s.id && author === 'human' ? String(s.id) : undefined
      return expanded.map((e, i) => ({
        type: e.type as ItemSpec['type'],
        params: e.params,
        ref: i === 0 ? (s.ref ?? e.ref) : e.ref,
        ...(i === 0 && s.pin ? { pin: true } : {}),
        ...(i === 0 && s.bare ? { bare: true } : {}),
        ...(i === 0 && id ? { id } : {}),
      }))
    })
  }

  /**
   * Adds items, already prepared, in a topic (its comments, or its notes with `via`) or a bot's or script's own chat
   * (or, for what may, in none). A topic's first comments and notes are
   * added in it, and its `assignees` assigned; neither is kept in its values. A topic whose key is already taken is left
   * out. A topic, bot or script is owned by whoever made it if a person, else by the owner of what it is in, else by the
   * owner of the bot that made it. Answers the ids added.
   */
  add(parentId: string | null, specs: ItemSpec[], createdBy: string, via: Via = 'comments'): string[] {
    return this.store.batch(() => this.addNow(parentId, specs, createdBy, parentId, via))
  }

  /** Adds one plain item with an id of its own choosing (a URL), in no item. */
  private addAs(id: string, spec: ItemSpec, createdBy: string): void {
    const at = this.now()
    this.store.insertItem({
      id, parent_id: null, via: null, seq: this.store.nextSeq(null), type: spec.type, params: this.prepare([spec], 'human')[0].params, created_by: createdBy, created_at: at,
      cancelled: false, data: null, memo: null, next_check_at: null, last_error: null, runs: 0, added_n: 0,
    })
  }

  private addNow(parentId: string | null, specs: ItemSpec[], createdBy: string, pinTo = parentId, via: Via = 'comments'): string[] {
    // A detached topic sits in no topic, wherever it is added (and is pinned there, if it says so).
    // So does anything else added with `pin` that may sit in none (a link, a file, a Slack message): it is pinned, not said.
    const detached = parentId ? specs.filter((s) => (s.type === 'topic' && s.params.detached) || (s.pin && s.type !== 'topic')) : []
    if (detached.length) return [...this.addNow(parentId, specs.filter((s) => !detached.includes(s)), createdBy, pinTo, via), ...this.addNow(null, detached, createdBy, parentId)]
    const keyed = (s: ItemSpec) => s.type === 'topic' && s.params.key && this.rowsOf('topic').some((r) => r.params.key === s.params.key)
    // One with an id that is taken was added already (the same change, sent again).
    // So was a person whose username is taken.
    specs = specs.filter((s) => !keyed(s) && !(s.id && this.row(s.id)) && !(s.type === 'user' && this.row(String(s.params.username))))
    const ids: string[] = []
    const seq = this.store.nextSeq(parentId)
    const at = this.now()
    specs.forEach((spec, i) => {
      const type = this.type(spec.type)
      // A person's id is their username.
      const id = spec.type === 'user' ? String(spec.params.username) : (spec.id ?? randomUUID())
      ids.push(id)
      const { assignees, comments, notes, detached: _d, ...params } = spec.params
      const topic = spec.type === 'topic'
      this.store.insertItem({
        id, parent_id: parentId, via: parentId ? via : null, seq: seq + i, type: spec.type, params, created_by: createdBy, created_at: at,
        cancelled: false, data: null, memo: null, next_check_at: null, last_error: null, runs: 0, added_n: 0,
      })
      // A topic given to someone as it is made is a task: owned (by whoever is to close it out) and theirs to action.
      // Anything else a person or a bot may own (a bot, a script) is owned as it is made. A topic given to nobody (a
      // comment, a note) is owned by nobody.
      const given = topic && Array.isArray(assignees) && assignees.length && !spec.bare ? (assignees as string[]) : []
      if (!spec.bare && (topic ? given.length > 0 : OWNED.includes(spec.type))) {
        const owner = this.ownerFor(createdBy, parentId)
        if (owner) this.store.setOwner(id, owner, createdBy, at)
      }
      if (topic) {
        if (Array.isArray(comments) && comments.length) this.addNow(id, comments as ItemSpec[], createdBy, id, 'comments')
        if (Array.isArray(notes) && notes.length) this.addNow(id, notes as ItemSpec[], createdBy, id, 'notes')
        for (const a of given) this.setAssignee(id, a, true, createdBy)
      }
      // A task made in another topic's comments is pinned to it (a subtask), as is anything added with `pin`.
      if (pinTo && (spec.pin || (given.length > 0 && via === 'comments' && this.row(pinTo)?.type === 'topic'))) this.store.pin(pinTo, id, createdBy, at)
    })
    // Whatever a topic's text links to is pulled in, as an item whose id is its URL (a Slack message or channel, or a
    // link), in no topic: made the first time, so `[url]()` (or the URL itself) opens it. It shows in no chat; pin it
    // where it is wanted.
    for (const spec of specs.filter((s) => s.type === 'topic'))
      for (const url of urlsIn(String(spec.params.text ?? ''))) if (!this.row(url)) this.addAs(url, pulledIn(url, at), createdBy)
    // New waits are checked at once.
    if (specs.some((s) => s.type === 'script')) queueMicrotask(() => void this.checkDue())
    this.emit('change')
    return ids
  }

  /**
   * Runs a script now, once: its play button, or its card in an item's right pane. A person's press runs it as them.
   * `item` is what it runs on (left out: the first topic it holds) and `focus` the item on screen.
   */
  async runNow(itemId: string, actor = this.me(), given: { item?: string | null; focus?: string | null } = {}): Promise<void> {
    const r = this.row(itemId)
    if (r?.type !== 'script') throw new Error('There is nothing to run.')
    this.pressed.set(itemId, actor)
    const error = await this.runScriptItem(itemId, given)
    if (error) throw new Error(error)
  }

  /** An item as a script is given it (`item`, `focus`): its id, type, title, values, owner, who has it and where it sits. */
  private scriptItem(id: string | null | undefined): Record<string, unknown> | null {
    const r = id ? this.row(id) : null
    if (!r) return null
    return { id: r.id, type: r.type, title: this.title(r.id, r.params), values: r.params, owner: this.owner(r.id), assignees: this.assignees(r.id), parentId: r.parent_id, closed: this.isClosed(r.id) }
  }

  /** Writes one param of an item: for the app's own bookkeeping, such as a bot's session and last run. */
  private setParam(itemId: string, key: string, value: unknown, by: string): void {
    this.store.setParams(itemId, { ...this.row(itemId)!.params, [key]: value }, by, this.now())
  }

  // ---- people ----

  /**
   * A new task: a topic in `parentId` or in none, with comments to start it off, given to `assignees` (else to whoever
   * made it, a person) and so owned.
   */
  async create(
    title: string,
    opts: { parentId?: string | null; key?: string; specs?: ItemSpec[]; assignees?: string[]; actor?: string; author?: Author; id?: string } = {},
  ): Promise<string | null> {
    const author = opts.author ?? 'human'
    // Made already (the same change sent again): it is that one.
    if (opts.id && this.row(opts.id)) return opts.id
    const maker = author === 'bot' ? 'bot' : (opts.actor ?? this.me())
    const assignees = opts.assignees?.length ? opts.assignees : this.isUser(maker) ? [maker] : []
    const params = { text: title, ...(opts.key ? { key: opts.key } : {}), ...(opts.specs ? { comments: opts.specs } : {}), ...(assignees.length ? { assignees } : {}) }
    const [spec] = this.prepare([{ type: 'topic', params, ...(opts.id ? { id: opts.id } : {}) }], author)
    const [id] = this.add(opts.parentId ?? null, [spec], maker)
    await this.idle()
    return id ?? null
  }

  /**
   * The chat input: `text` through a preset, as `actor`. Whoever (a bot or a person) is `[id]()`-referred to in the
   * text is assigned the item, as is whoever an `assign:<id>` preset names; then the sender is taken off it. In a bot's
   * own chat, the bot is, when nobody else is. Assigning a bot that has the item already assigns it again, which makes it
   * due there again.
   */
  async send(itemId: string, presetId: string, text: string, actor = this.me(), commentId?: string): Promise<void> {
    // Sent already (the phone sends again what it can't tell landed): nothing more.
    if (commentId && this.row(commentId)) return
    const assignTo = presetId.startsWith('assign:') ? presetId.slice('assign:'.length) : null
    const preset = this.presets.find((p) => p.id === (assignTo ? 'note' : presetId))
    if (!preset) throw new Error(`No preset ${presetId}.`)
    this.must(itemId)
    const live = (id: string) => this.holder(id) === id
    const named = [...new Set([...(assignTo ? [this.resolveAssignee(assignTo)] : []), ...refsIn(text).filter(live)])].filter((id) => id !== actor)
    // Written in a bot's own chat, it goes to the bot (as any item goes to whoever is named in what is sent).
    const own = this.row(itemId)?.type === 'bot' ? [itemId] : []
    const to = named.length ? named : own
    const specs = this.prepare(preset.build(text), 'human')
    if (commentId && specs.length) specs[0] = { ...specs[0], id: commentId }
    if (!specs.length && !to.length) throw new Error('Nothing to send.')
    this.store.batch(() => {
      if (specs.length) this.add(itemId, specs, actor)
      for (const a of to) this.setAssignee(itemId, a, true, actor)
      // Handing it on takes it off whoever sent it.
      if (to.length) this.setAssignee(itemId, actor, false, actor)
    })
    await this.idle()
  }

  /**
   * Adds items in a topic, its comments (or its notes, with `via`), or topics and the like in none: from a person, or from
   * an agent through MCP (author 'bot', so its rules apply).
   */
  async addItems(parentId: string | null, specs: ItemSpec[], actor = this.me(), author: Author = 'human', via: Via = 'comments'): Promise<string[]> {
    // A bot's or a script's own chat takes topics too, and any other item holds what is put in it.
    if (parentId && !this.row(parentId)) throw new Error(`No item ${parentId}.`)
    const ids = this.add(parentId, this.prepare(specs, author), actor, via)
    // A script is run from inside a task's queue, so waiting for the queues to empty would wait for itself.
    if (actor !== 'script') await this.idle()
    return ids
  }

  /**
   * Raw egdb ops, as the window and agents write: the one way to change items (`/egdb/write`, and the `write` tool).
   * Each op is checked and applied through the store, so the engine and egdb stay the same:
   * - `set` on an entity no item has, with a `type`: a new item, of that id, with the batch's other values for it, in
   *   the item its `comments` or `notes` link in the batch comes from (else in none). Its id is a new UUID, or a web
   *   address for the item of that address (a link, a Slack message…: what a paste makes).
   * - `set` on an item: its value (`open`, a param), or its `type`; never a state key (`state`, a bot's own state).
   * - links: `comments`/`notes` (where it sits: added, it moves there; removed, it sits in none), `assignees`, `owns`
   *   (one owner: a new one takes it from the last), `pins`. `sort: 'removed'` takes one off.
   * Settings entities are nothing special (settings are in a file of their own, not the store). Answers the ids made.
   */
  async write(ops: Op[], actor = this.me()): Promise<string[]> {
    return (await this.writeLanding(ops, actor)).made
  }

  /** As `write`, and where it landed in egdb once it has: one batch of the actor's, which `undo` can name (else null). */
  async writeLanding(ops: Op[], actor = this.me()): Promise<{ made: string[]; landed: Landed | null }> {
    const isSet = (o: Op): o is Extract<Op, { set: unknown }> => 'set' in o
    const touched = (o: Op) => (isSet(o) ? [o.set.entity] : [o.link.source, o.link.destination])
    for (const o of ops) {
      if (touched(o).some((e) => typeof e !== 'string' || !e)) throw new Error('An op names its entities.')
      if (isSet(o) && STATE_KEYS.has(o.set.key) && o.set.key !== 'type') throw new Error(`${o.set.key} can't be written.`)
    }
    // What the batch makes: an entity no item has, given a type here.
    const made = new Map<string, { type: string; params: Record<string, unknown>; parent: string | null; via: Via }>()
    for (const o of ops) if (isSet(o) && o.set.key === 'type' && o.set.value !== null && !this.row(o.set.entity)) made.set(o.set.entity, { type: String(o.set.value), params: {}, parent: null, via: 'comments' })
    const rest: Op[] = []
    for (const o of ops) {
      if (isSet(o) && made.has(o.set.entity)) {
        if (o.set.key !== 'type' && o.set.value !== null) made.get(o.set.entity)!.params[o.set.key] = o.set.value
      } else if (!isSet(o) && made.has(o.link.destination) && (o.link.link_type === 'comments' || o.link.link_type === 'notes') && o.link.sort !== 'removed') {
        Object.assign(made.get(o.link.destination)!, { parent: o.link.source, via: o.link.link_type })
      } else rest.push(o)
    }
    // A link of a type the app doesn't read (any may be written) may point anywhere.
    for (const o of rest) if (isSet(o) || KNOWN_LINKS.includes(o.link.link_type)) for (const e of touched(o)) if (!this.row(e) && !made.has(e) && !this.holder(e) && !this.itemTypes.some((t) => t.type === e)) throw new Error(`No item ${e}.`)
    const ids: string[] = []
    const at = () => this.now()
    const { landed } = this.store.landing(() => this.store.batch(() => {
      for (const [id, m] of made) {
        if (m.parent && !this.row(m.parent) && !made.has(m.parent)) throw new Error(`No item ${m.parent}.`)
        // An item whose id is its address (a link, a Slack message…), as a paste or a pulled-in URL makes it.
        if (/^https?:\/\//.test(id)) {
          this.addAs(id, { type: m.type as ItemSpec['type'], params: m.params }, actor)
          if (m.parent) this.store.move(id, m.parent, m.via, actor, at())
          ids.push(id)
          continue
        }
        // A note is only its values, as the notes view makes them: nobody owns it or is given it, open or not.
        ids.push(...this.addNow(m.parent, this.prepare([{ type: m.type as ItemSpec['type'], params: m.params, id, ...(m.parent && m.via === 'notes' ? { bare: true } : {}) }], 'human'), actor, null, m.via))
      }
      for (const o of rest) {
        if (isSet(o)) {
          const { entity: id, key, value } = o.set
          const row = this.row(id)!
          if (key === 'type' && value === null) this.store.archive(id, actor, at())
          else if (key === 'type') this.store.setType(id, String(value), actor, at())
          else if (key === 'open') this.store.setOpen(id, value === true || value === false ? value : null, actor, at())
          else if (JSON.stringify(row.params[key] ?? null) !== JSON.stringify(value ?? null)) {
            const params = { ...row.params, [key]: value }
            if (value === null) delete params[key]
            this.store.setParams(id, params, actor, at())
          }
          continue
        }
        const { source, destination, link_type: type, sort } = o.link
        const off = sort === 'removed'
        if (type === 'comments' || type === 'notes') {
          const row = this.row(destination)!
          if (!off) this.store.move(destination, source, type, actor, at())
          else if (row.parent_id === source) this.store.move(destination, null, type, actor, at())
        } else if (type === 'assignees') this.setAssignee(source, off ? destination : this.resolveAssignee(destination), !off, actor)
        else if (type === 'owns') {
          if (!off) this.store.setOwner(destination, source, actor, at())
          else if (this.owner(destination) === source) this.store.setOwner(destination, null, actor, at())
        } else if (type !== 'pins') this.store.rawLink(source, destination, type, off, actor, at())
        else if (off) this.store.unpin(source, destination, actor, at())
        else if (source !== destination) this.store.pin(source, destination, actor, at())
      }
    }))
    this.emit('change')
    if (actor !== 'script') await this.idle()
    return { made: ids, landed: await landed }
  }

  /**
   * Undoes the actor's newest change, if it is the one that landed at `seq` (`writeLanding`): egdb takes its events off
   * (only the actor's own, from its last five minutes), and what it touched is read back into memory as egdb now has it.
   * Null: nothing to undo (too old). Refused (thrown) when that is not their newest, or a later change replaced it.
   */
  async undo(seq: number, actor = this.me()): Promise<[number, number] | null> {
    const undone = await this.store.undo(actor, seq)
    if (!undone) return null
    this.store.reload(undone.entities, (type) => !['widget', 'process', 'search', 'approval'].includes(type))
    this.emit('change')
    return undone.removed
  }

  // ---- files ----

  private fileParams(itemId: string): Record<string, unknown> {
    const r = this.row(itemId)
    if (r?.type !== 'file') throw new Error(`${itemId} is not a file.`)
    return r.params
  }

  /** A person's upload: kept with the source, as a file item in the task (`paste`). */
  async uploadFile(parentId: string, name: string, base64: string, actor = this.me()): Promise<string> {
    return this.paste({ into: parentId }, { file: { name, base64 } }, actor)
  }

  /**
   * Something a person pasted (or dropped), made the item it looks like (`inferPasted`, the one place that says what a
   * paste is) and put where it was pasted: in an item's comments or notes, pinned to an item, an item pinned to it, or
   * in none (a file pasted into a text box, which refers to it). A web address that has its item already is that item;
   * put in an item while it is in another, it is said there instead, as a topic of the address. Answers the item's id.
   */
  async paste(target: PasteTarget, pasted: Pasted, actor = this.me()): Promise<string> {
    const got = inferPasted('file' in pasted ? { file: this.keepFile(pasted.file.name, pasted.file.base64) } : { text: pasted.text }, this.now())
    const spec: ItemSpec = { type: got.type as ItemSpec['type'], params: got.params }
    const into = 'into' in target ? target.into : null
    const via = ('into' in target && target.via) || 'comments'
    if (into && !this.row(into)) throw new Error(`No item ${into}.`)
    const id = this.store.batch(() => {
      if (!got.id) return this.addNow(into, this.prepare([spec], 'human'), actor, into, via)[0]
      if (!this.row(got.id)) this.addAs(got.id, spec, actor)
      if (!into) return got.id
      if (this.row(got.id)!.parent_id) return this.addNow(into, this.prepare([{ type: 'topic', params: { text: got.id } }], 'human'), actor, into, via)[0]
      this.store.move(got.id, into, via, actor, this.now())
      return got.id
    })
    if ('pinTo' in target) this.store.pin(target.pinTo, id, actor, this.now())
    if ('pinIn' in target) this.store.pin(id, target.pinIn, actor, this.now())
    this.emit('change')
    await this.idle()
    return id
  }

  /** Keeps a file's bytes with the source: its name, hash and size, as a file item's values take them (a paste the window writes itself). */
  keepFile(name: string, base64: string): { name: string; hash: string; size: number } {
    const bytes = Buffer.from(base64, 'base64')
    return { name: name || 'file', hash: this.files.keep(bytes), size: bytes.length }
  }

  /** A file item's bytes, for the window to show: base64, with its name and type. */
  fileData(itemId: string): { name: string; mime: string; base64: string } {
    const p = this.fileParams(itemId)
    return { name: String(p.name), mime: String(p.mime), base64: this.files.read(p).toString('base64') }
  }

  /** A file item as text, with whether it can be edited (a file here, not a kept copy), how big it is and if it is gone. */
  fileText(itemId: string): { text: string | null; editable: boolean; path: string | null; size: number | null; missing: boolean } {
    const p = this.fileParams(itemId)
    const { size, missing } = this.files.stat(p)
    const text = !missing && isText(String(p.name), String(p.mime)) ? this.files.read(p).toString('utf8') : null
    return { text, editable: !p.hash && !!p.path && !missing, path: p.path ? String(p.path) : null, size, missing }
  }

  /** Writes a person's edit over the file a file item refers to. */
  saveFileText(itemId: string, text: string): void {
    this.files.saveText(this.fileParams(itemId), text)
    this.emit('change')
  }

  /** The old name for `close`: ends a blocker without it happening, closes a topic, deletes a bot. */
  async cancel(itemId: string, actor = this.me()): Promise<void> {
    return this.close(itemId, { actor })
  }

  /**
   * Once, for a store from before tasks were what someone owns: an older build made whoever wrote a topic its owner, so
   * every comment and note was owned. Takes the owner off each topic that was no task then (never given a status, its
   * `open`, and nobody has it), so only tasks are owned. And an older build's close was `open: false`, and could leave
   * its owner and assignees on: each topic closed so (one not in a tree of notes, where `open: false` is a ticked box)
   * has them taken off, so it stays done. The lists stay as they were. Answers how many
   * of each. A person's.
   */
  async disownComments(actor = this.me()): Promise<{ comments: number; closed: number }> {
    const topics = this.rowsOf('topic')
    const comments = topics.filter((r) => typeof r.params.open !== 'boolean' && this.owner(r.id) && !this.assignees(r.id).length)
    const closed = topics.filter((r) => r.params.open === false && r.via !== 'notes' && (this.owner(r.id) || this.assignees(r.id).length))
    this.store.batch(() => {
      for (const r of comments) this.store.setOwner(r.id, null, actor, this.now())
      for (const r of closed) {
        for (const a of this.assignees(r.id)) this.store.setAssigned(r.id, a, false, actor, this.now())
        if (this.owner(r.id)) this.store.setOwner(r.id, null, actor, this.now())
      }
    })
    this.emit('change')
    return { comments: comments.length, closed: closed.length }
  }

  /**
   * Opens a done item again: owned by and assigned to whoever reopened it (a topic becomes their task again; anything
   * else closed is `open: true` again). Who had it before is in the log, not brought back. A person's action: agents
   * aren't given it as a tool.
   */
  async reopen(itemId: string, actor = this.me()): Promise<void> {
    const row = this.row(itemId)
    if (!row) throw new Error(`No item ${itemId}.`)
    if (!this.done(itemId)) return
    this.store.batch(() => {
      if (row.type !== 'topic' && row.params.open === false) this.store.setOpen(itemId, true, actor, this.now())
      if (this.isUser(actor)) {
        if (this.owner(itemId) !== actor) this.store.setOwner(itemId, actor, actor, this.now())
        if (!this.assignees(itemId).includes(actor)) this.setAssignee(itemId, actor, true, actor)
      }
    })
    this.emit('change')
    if (actor !== 'script') await this.idle()
  }

  /**
   * Pins items to an item (`pins` links), or unpins them: what is pinned to an item is what is useful in actioning it
   * (subtasks, pull requests, files, links); followed backwards, where an item is referenced.
   */
  async pin(itemId: string, itemIds: string[], on = true, actor = this.me()): Promise<void> {
    if (!this.row(itemId)) throw new Error(`No item ${itemId}.`)
    for (const id of itemIds) if (on && !this.row(id)) throw new Error(`No item ${id}.`)
    this.store.batch(() => {
      for (const id of itemIds) on ? this.store.pin(itemId, id, actor, this.now()) : this.store.unpin(itemId, id, actor, this.now())
    })
    this.emit('change')
  }

  /**
   * Moves an item into another (null: into none), into its notes unless `via` says its comments: the notes view's move
   * and link, and taking a note out of its parent. Who made it, and when, stay.
   */
  async moveItem(itemId: string, to: string | null, actor = this.me(), via: Via = 'notes'): Promise<void> {
    this.store.batch(() => this.store.move(itemId, to, via, actor, this.now()))
    this.emit('change')
  }

  /**
   * A set of notes: a topic titled `title` that shows its notes, in no item, pinned to `pinTo` (if given). Its notes are
   * the topics in its notes (`notes` links), however deep: the notes view draws them as a tree. Answers its id.
   */
  newNotes(title: string, pinTo: string | null, actor = this.me()): string {
    if (pinTo && !this.row(pinTo)) throw new Error(`No item ${pinTo}.`)
    return this.store.batch(() => {
      const [id] = this.addNow(null, [{ type: 'topic', params: { text: title, display: 'notes' } }], actor)
      if (pinTo) this.store.pin(pinTo, id, actor, this.now())
      this.emit('change')
      return id
    })
  }

  /** An item at a size, as text (views.ts): for a bot unless told, with ids and counts; an id no item has, as what it looks like. */
  view(id: string, size: Size, opts: { ids?: boolean; counts?: boolean; offset?: number; limit?: number } = {}): string | null {
    const read = { info: (i: string) => this.info(i) ?? this.inferredInfo(i), children: (i: string) => this.children(i), notes: (i: string) => this.notes(i) }
    return viewText(read, id, size, { ids: true, counts: true, who: this.who(), ...opts })
  }

  /**
   * An id no item has, as the item it looks like (`inferType`: a URL a Slack message, a pull request, a link), made up
   * for showing and not kept; null if it looks like nothing.
   */
  inferredInfo(id: string): ItemInfo | null {
    if (this.row(id)) return null
    const got = inferType(id)
    if (!got || !this.typeOrNull(got.type)) return null
    const at = this.now()
    return this.toInfo({
      id, parent_id: null, via: null, seq: 0, type: got.type, params: got.params, created_by: 'system', created_at: at,
      cancelled: false, data: null, memo: null, next_check_at: null, last_error: null, runs: 0, added_n: 0,
    })
  }

  /**
   * Sets an item's type to what it looks like (`inferType`, from its id and values), with the params that type needs
   * (what it has wins): the debug view's correction. An id no item has is made the item it looks like.
   */
  async setInferredType(id: string, actor = this.me()): Promise<void> {
    const row = this.row(id)
    const got = inferType(id, row?.params ?? {})
    if (!got || !this.typeOrNull(got.type)) throw new Error(`${id} looks like no type.`)
    const params = this.prepare([{ type: got.type as ItemSpec['type'], params: got.params }], 'human')[0].params
    this.store.batch(() => {
      if (!row) return this.addAs(id, { type: got.type as ItemSpec['type'], params }, actor)
      this.store.setType(id, got.type, actor, this.now())
      this.store.setParams(id, params, actor, this.now())
    })
    this.emit('change')
  }

  /** Who did something, as a bot is told: a name, and whether a person said it. */
  who(): Who {
    return { name: (a) => this.actorName(a), person: (a) => this.isUser(a) || a === 'mcp' }
  }

  /**
   * Closes any item, and that is all it does: its owner and its assignees are taken off it (a topic is then no task:
   * done); anything but a topic is also `open: false` (a topic's `open` is only its checkbox in the notes). Nothing in
   * it, nothing it holds and nobody's work is touched beyond that: a closed bot or script has no owner, so nothing runs
   * it (one running now is stopped).
   */
  async close(itemId: string, opts: { actor?: string } = {}): Promise<void> {
    const actor = opts.actor ?? this.me()
    const row = this.row(itemId)
    if (!row) throw new Error(`No item ${itemId}.`)
    if (this.done(itemId)) return
    this.store.batch(() => {
      for (const a of this.assignees(itemId)) this.setAssignee(itemId, a, false, actor)
      if (this.owner(itemId)) this.store.setOwner(itemId, null, actor, this.now())
      if (row.type !== 'topic') this.store.setOpen(itemId, false, actor, this.now())
    })
    if (row.type === 'bot' && this.running.has(itemId)) this.onCancel(itemId)
    this.emit('change')
    if (actor !== 'script') await this.idle() // a script waiting on its own queue would wait for itself
  }

  // ---- the loop ----

  /** One turn of the central loop: every blocker check that is due. */
  async tick(): Promise<void> {
    await this.checkDue()
  }

  /**
   * Runs every script the loop runs (`runnableScripts`: owned from the person signed in, through bots) that is due
   * (`due`, as bots are), at most `scripts.max_running` (MAX_SCRIPTS) at once, those due longest first.
   */
  async checkDue(): Promise<void> {
    const now = this.now()
    const runnable = this.runnableScripts()
    const open = this.rowsOf('script').filter((r) => !this.ended(r) && runnable.has(r.id))
    for (const r of open) r.next_check_at = this.due(r.id)?.at ?? null
    // Due at the same time: the one given its item first goes first.
    const view = this.egdb.view()
    const given = (id: string) => {
      const g = assignedTo(view, id)[0]?.given
      return g ? seqOf(g) : Infinity
    }
    const due = open
      .filter((r) => r.next_check_at !== null && r.next_check_at <= now && !this.checking.has(r.id))
      .sort((a, b) => a.next_check_at! - b.next_check_at! || given(a.id) - given(b.id))
    const room = Math.max(0, Number(this.settings.get('scripts.max_running', MAX_SCRIPTS)) - this.checking.size)
    await Promise.all(due.slice(0, room).map((r) => this.runScriptItem(r.id)))
  }

  /**
   * Runs a script once: its source, given the script itself (its values, state and runs), the one topic it is due on (or,
   * pressed, the first it holds), and the tools; then what it returned. Pressed by a person, it acts as them. A
   * script never ends on its own: a run that throws is said in its chat (once, till the error changes) and it carries on,
   * on its cycle. Answers the run's error, if any.
   */
  private runScriptItem(id: string, given: { item?: string | null; focus?: string | null } = {}): Promise<string | null> {
    this.checking.add(id)
    return this.serial(id, async () => {
      const row = this.row(id)
      if (!row || this.ended(row)) return null
      const pressedBy = this.pressed.get(id) ?? null
      this.pressed.delete(id)
      const pressed = !!pressedBy && this.isUser(pressedBy)
      const author: Author = pressed ? 'human' : 'bot'
      const actor = pressed ? pressedBy! : 'script'
      const woke = this.now()
      const due = this.due(id)
      // Pressed on an item, it runs on that; else on the topic it is due on (pressed: the first it holds), marked as seen.
      const topic = given.item ?? (due && (pressed || due.at <= woke) ? due.item : pressed ? (this.assignedTo(id)[0] ?? null) : null)
      if (topic && !given.item) this.setMark(id, topic, this.markNow(woke))
      const { source, last_wake: _w, last_seen: _s, ...own } = row.params
      const context = {
        ...own,
        id,
        name: own.name ?? own.description ?? null,
        runs: row.runs,
        state: row.memo ?? null,
        topics: topic ? [{ id: topic, title: this.get(topic)?.title ?? topic }] : [],
        now: new Date(woke).toISOString(),
        trigger: pressed ? 'press' : 'wake',
      }
      let error: string | null = null
      try {
        const ran = await runScript(String(source ?? ''), context, (name, args) => this.callAction(name, args, { engine: this, author, actor, itemId: row.parent_id ?? id, runId: null }), {
          item: this.scriptItem(topic),
          focus: this.scriptItem(given.focus),
        })
        const parsed = scriptResult.safeParse(ran.value)
        if (!parsed.success) throw new Error(`It returned ${JSON.stringify(ran.value)?.slice(0, 200)}, not { messages?, assign?, state? }.`)
        const r = parsed.data ?? {}
        for (const m of r.messages ?? []) await this.addItems(m.item ?? row.parent_id ?? id, [{ type: 'topic', params: { text: m.text } }], 'script', author)
        for (const a of r.assign ?? []) {
          const to = new Set(a.to.map((x) => (x === id ? x : this.resolveAssignee(x))))
          const now = this.assignees(a.item)
          for (const x of to) if (!now.includes(x)) await this.assign(a.item, x, true, 'script')
          for (const x of now) if (!to.has(x)) await this.assign(a.item, x, false, 'script')
        }
        if ('state' in r) this.store.setState(id, r.state, this.now())
      } catch (e) {
        error = (e as Error).message
      }
      row.runs++
      // By `script`, so saying it is not something happening to it (which would wake it again).
      if (error && error !== row.last_error) await this.addItems(row.parent_id ?? id, [{ type: 'topic', params: { text: `${this.title(id, row.params)} failed: ${error}` } }], 'script', author)
      row.last_error = error
      row.next_check_at = this.due(id)?.at ?? null
      this.emit('change')
      return error
    }).finally(() => this.checking.delete(id))
  }

}
