// The store: an egdb server, read and written through egdb-client's `Egdb`
// (its cache). `loadStore` loads everything into that cache; `EgdbSink` is how
// the engine reads it (`view`) and writes it (`put`, as ops, in order); and
// `startEgdb` runs an egdb-server of the backend's own on a file.

import type { LogEntry, LogQuery } from '../shared/types'
import { spawn, type ChildProcess } from 'node:child_process'
import { existsSync } from 'node:fs'
import { resolve } from 'node:path'
import { Egdb, EgdbClient, groupKey, UNDO_WINDOW_MS, type EntityRecord, type EntityView, type LinkPair, type Op, type WriteResult } from 'egdb-client'
import { legacyValues } from '../shared/legacy'
import { ITEM_TYPES } from './itemTypes'
import { ROOT, type Inspection, type Landed, type LinkView, type Via } from './store'

/** The kinds of entity that are not items. */
// `wf.custom_action`: an older build's custom actions, which are no more (scripts owned by a type do their job); skipped.
const OWN_TYPES = ['wf.root', 'wf.setting', 'wf.custom_action']
/** The links an item may have, as the loader and the debug view read them (`contains` and `assigned_to`: an older build's). */
const LINK_TYPES = ['comments', 'notes', 'pins', 'assignees', 'owns', 'contains', 'assigned_to'] as const
/** The setting that says up to when an older build's links have been read into this build's (`migrate`). */
const MIGRATED = 'migration.links_until'
/** Bytes per request, about: egdb-server takes requests of 2 MB at most, so `Egdb` sends a big change in several. */
const MAX_BYTES = 1_000_000

/**
 * The branch the store lives on: this id, the same in every source (each source is an egdb file of its own), made the
 * first time. egdb's branches have no names: the id is how it is found again. Other branches (data stores, forks) sit
 * beside it.
 */
export const STORE_BRANCH = '5e1d29bd-f4fb-407d-977f-71ffd751c9b5'
/** What a source made before branches had ids of their own called its branch: that branch is kept, as it is. */
const OLDER_NAME = 'workflows'

/** The store's branch: `STORE_BRANCH`, or an older source's (named `workflows`), or else made now as `STORE_BRANCH`. */
export async function storeBranch(client: EgdbClient): Promise<string> {
  const all = await client.branches()
  if (all.some((b) => b.id === STORE_BRANCH)) return STORE_BRANCH
  const older = all.find((b) => b.name === OLDER_NAME && !b.archived)
  return older?.id ?? (await client.createBranch(STORE_BRANCH, []))
}

/** Bytes an op may be at most: egdb-server takes requests of 2 MB at most, so one bigger can never land. */
const MAX_OP_BYTES = 1_900_000

/** The link groups the backend's `Egdb` holds for every item: this build's links, both ways; an older build's, outbound (read in once: `migrate`). */
export const LOADED_GROUPS = [
  ...(['comments', 'notes', 'pins', 'assignees', 'owns'] as const).flatMap((t) => [[t, 'outbound'], [t, 'inbound']] as const),
  ['contains', 'outbound'],
  ['assigned_to', 'outbound'],
] as const satisfies readonly LinkPair[]

/** A write made while a `batch` runs: its ops and author, and what egdb answers for the write it was joined into. */
interface Put {
  ops: Op[]
  author: string
  sent: Promise<WriteResult | null>
}

/**
 * The engine's way to the store: egdb-client's `Egdb` (its cache, which shows each write at once, then the server). It
 * reads it (`view`) and writes it as ops (`put`), sent in order (`ordered`), a big one split (`maxBytes`), and what a
 * `batch` writes together (egdb's `batch`). A write that fails is sent again, after a while, until it lands; an op too
 * big for egdb on its own is left out, and said so.
 */
export class EgdbSink {
  /** Writes not landed yet, retries included. */
  private pending = new Set<Promise<unknown>>()
  /** The last write that failed, while its ops wait to go again. */
  error: string | null = null
  /** The highest seq a write of this sink has landed at. */
  private landedSeq = 0
  /** The seq the newest write so far lands at, once it has (writes go in order, so the ones before it have landed too). */
  private tail: Promise<number> = Promise.resolve(0)
  /** The batches written lately (undo's window), by their first seq: their ops, so an undo knows what it touched. */
  private recent = new Map<number, { ops: Op[]; author: string; wrote: number }>()

  /** While a `batch` runs: what it has written, so that it knows where each joined write lands. */
  private puts: Put[] | null = null
  /** While `landing` runs: where each of its writes will have landed. */
  private landings: Promise<Landed | null>[] | null = null

  constructor(
    readonly egdb: Egdb,
    private onError: (message: string) => void = (m) => console.error(m),
    /** An older build's settings, as they were in the store (`wf.setting`): settings.ts copies them into its file once. */
    readonly settings: ReadonlyMap<string, unknown> = new Map(),
  ) {}

  /** The store as the engine reads it: egdb's cache, with what is written and not landed yet (a running `batch`'s too). */
  view(): EntityView {
    return this.egdb.view()
  }

  /** Writes ops as `author` at `at`: with the rest of the `batch` running, or else as a batch of its own. */
  put(ops: Op[], author: string, at: number): void {
    const kept = this.fitting(ops)
    if (!kept.length) return
    if (!this.puts) return void this.batch(() => this.put(kept, author, at))
    this.puts.push({ ops: kept, author, sent: this.send(kept, author, at) })
  }

  /**
   * Runs `fn`, writing what it wrote together (egdb's `batch`): what one author wrote in a row goes as one write (at the
   * first's time), so an undo takes it off whole. What it writes reads back at once, within it too.
   */
  batch<T>(fn: () => T): T {
    if (this.puts) return fn()
    const puts: Put[] = (this.puts = [])
    try {
      return this.egdb.batch(fn)
    } finally {
      this.puts = null
      const runs: Put[][] = []
      for (const p of puts) {
        const last = runs.at(-1)
        if (last && last[0].author === p.author) last.push(p)
        else runs.push([p])
      }
      for (const run of runs) this.landed(run)
    }
  }

  /**
   * Runs `fn` (which writes through `batch`), and answers what it answers with where its write landed in egdb: one
   * batch, which an undo can name; null when it wrote nothing, or more than one batch (another author's too).
   */
  landing<T>(fn: () => T): { value: T; landed: Promise<Landed | null> } {
    const outer = this.landings
    this.landings = []
    const mine = this.landings
    let value: T
    try {
      value = fn()
    } finally {
      this.landings = outer
    }
    const landed = Promise.all(mine).then((all) => (all.length === 1 ? all[0] : null))
    return { value, landed }
  }

  /** Sends ops to egdb as they are, as a batch of their own (or with the `batch` running); `put` is the engine's way. */
  write(ops: Op[], author: string, at: number): Promise<Landed | null> {
    const kept = this.fitting(ops)
    if (!kept.length) return Promise.resolve(null)
    if (this.puts) {
      this.put(kept, author, at)
      return this.puts.at(-1)!.sent.then(() => null)
    }
    const { landed } = this.landing(() => this.put(kept, author, at))
    return landed
  }

  /** The ops egdb can take: one too big on its own is left out, and said so. */
  private fitting(ops: Op[]): Op[] {
    return ops.filter((o) => {
      const bytes = Buffer.byteLength(JSON.stringify(o))
      if (bytes <= MAX_OP_BYTES) return true
      this.onError(`Left out an op too big for egdb (${bytes} bytes): ${JSON.stringify(o).slice(0, 200)}`)
      return false
    })
  }

  /** Where a run of one author's writes, joined into one by egdb's `batch`, lands: kept for undo, and told to `landing`. */
  private landed(run: Put[]): void {
    const ops = run.flatMap((p) => p.ops)
    // Split into several batches: no one batch is it, so an undo can't name it.
    const split = Buffer.byteLength(JSON.stringify(ops)) > MAX_BYTES
    const all = Promise.all(run.map((p) => p.sent))
    this.tail = all.then((wrote) => (this.landedSeq = Math.max(this.landedSeq, ...wrote.map((w) => w?.last_seq ?? 0))))
    const landed = all.then((wrote) => {
      const w = wrote[0]
      // Each part went as the one joined write, unless one failed and was sent again on its own.
      if (!w || w.first_seq > w.last_seq || split || wrote.some((x) => x?.first_seq !== w.first_seq)) return null
      this.remember(w.first_seq, ops, run[0].author)
      return { first: w.first_seq, last: w.last_seq, timestamp: w.timestamp }
    })
    this.pending.add(landed)
    void landed.finally(() => this.pending.delete(landed))
    this.landings?.push(landed)
  }

  private async send(ops: Op[], author: string, at: number): Promise<WriteResult | null> {
    let wait = 250
    for (;;) {
      try {
        const wrote = await this.egdb.write(ops, { author, timestamp: at })
        this.error = null
        return wrote
      } catch (e) {
        this.error = `Could not write to egdb: ${(e as Error).message}`
        this.onError(this.error)
        await new Promise((r) => setTimeout(r, wait))
        wait = Math.min(wait * 2, 10_000)
      }
    }
  }

  /**
   * Where the branch stands now, as far as this backend knows (what it has written, and what the feed has brought), and
   * where it will stand once what it has written so far has landed: what comes after is newer than now.
   */
  position(): { seq: number; landed: Promise<number> } {
    const seq = () => Math.max(this.landedSeq, this.egdb.store.get(this.egdb.headAtom) ?? 0)
    return { seq: seq(), landed: this.tail.then(seq, seq) }
  }

  async flush(): Promise<void> {
    while (this.pending.size) await Promise.allSettled([...this.pending])
  }

  /** Keeps a batch's ops for undo's window, and forgets those older. */
  private remember(first: number, ops: Op[], author: string): void {
    const now = Date.now()
    for (const [seq, b] of this.recent) if (now - b.wrote > UNDO_WINDOW_MS) this.recent.delete(seq)
    this.recent.set(first, { ops: [...ops], author, wrote: now })
  }

  /**
   * Takes `author`'s newest batch off egdb, if it is the one starting at `seq` (egdb refuses otherwise, and when it is
   * older than its undo window), and reads each entity it touched into the cache again. Answers the seqs it took off;
   * null: nothing to undo. Only a batch written since the backend started can be: its ops say what it touched.
   */
  async undo(author: string, seq: number): Promise<[number, number] | null> {
    await this.flush()
    const batch = this.recent.get(seq)
    if (!batch || batch.author !== author) throw new Error('That change was not written by this backend lately, so it cannot be undone here.')
    const { client, branch } = this.egdb
    const outcome = await client.undo(branch, author, seq)
    if (!outcome) return null
    this.recent.delete(seq)
    const ids = [...new Set(batch.ops.flatMap((o) => ('set' in o ? [o.set.entity] : [o.link.source, o.link.destination])))]
    // egdb's cache reads them again, as egdb now holds them, with who made each.
    await this.egdb.load(ids, LOADED_GROUPS)
    await this.egdb.loadSetBy({ keys: ['type'], entities: ids })
    return outcome.removed
  }

  async log(query: LogQuery): Promise<LogEntry[]> {
    // What was written just now is in it.
    await this.flush()
    const limit = query.limit ?? 200
    // One read of egdb's log: values and links together, the newest first.
    const { events } = await this.egdb.client.log(this.egdb.branch, { ...query, limit })
    return events.map((c) =>
      c.kind === 'value'
        ? { at: c.event.timestamp, by: c.event.author, kind: 'value' as const, entity: c.entity, key: c.key, value: c.value, other: null, removed: false }
        : { at: c.event.timestamp, by: c.event.author, kind: 'link' as const, entity: c.source, key: c.link_type, value: null, other: c.destination, removed: c.sort === null },
    )
  }

  async inspect(id: string): Promise<Inspection> {
    // What was written just now is in it.
    await this.flush()
    const { client, branch } = this.egdb
    const values = (await client.values(branch, [id]))[id] ?? {}
    const set = (await setBy(client, branch, null, [id])).get(id) ?? {}
    const groups = LINK_TYPES.flatMap((t) => [[t, 'outbound'], [t, 'inbound']] as const)
    const got = (await client.linksIncludingArchived(branch, [id], groups))[id] ?? []
    const links: LinkView[] = got.flatMap((g) =>
      g.links.map((l) => ({
        type: g.link_type,
        direction: g.direction,
        other: g.direction === 'outbound' ? l.destination : l.source,
        sort: l.sort ?? null,
        at: l.event?.timestamp ?? null,
        by: l.event?.author ?? null,
      })),
    )
    return { id, values, set, links, createdAt: set.type?.at ?? null, createdBy: set.type?.by ?? null }
  }
}

/**
 * Who set each value now held, and when: the newest event per entity and key in egdb's log (a cleared value left out),
 * for `keys` (or all) of `entities` (or all).
 */
async function setBy(client: EgdbClient, branch: string, keys: string[] | null, entities?: string[]): Promise<Map<string, Record<string, { at: number; by: string }>>> {
  const { events } = await client.log(branch, { kind: 'values', ...(keys && { keys }), ...(entities && { entities }) })
  const out = new Map<string, Record<string, { at: number; by: string }>>()
  const seen = new Set<string>()
  for (const c of events) {
    if (c.kind !== 'value' || seen.has(`${c.entity}\0${c.key}`)) continue
    seen.add(`${c.entity}\0${c.key}`)
    if (c.value === null) continue
    const keys = out.get(c.entity) ?? {}
    keys[c.key] = { at: c.event.timestamp, by: c.event.author }
    out.set(c.entity, keys)
  }
  return out
}

interface Placed {
  parent: string
  via: Via
  seq: number
  at: number
  by: string
}

/**
 * The store, loaded from egdb into the backend's `Egdb`: every item, with its links (`LOADED_GROUPS`) and who made it,
 * and each item type's `owns` links (the scripts a type owns). A source written by an earlier build (its items' params
 * in one value) is refused: start a new one.
 *
 * An older build's links are read into this build's as it loads, by adding links and never rewriting any (so the older
 * build reads the source as it was; see `migrate`).
 */
export async function loadStore(
  client: EgdbClient,
  onError?: (message: string) => void,
  now: () => number = Date.now,
): Promise<{ sink: EgdbSink }> {
  const branch = await storeBranch(client)
  // egdb's cache, in the backend: everything is loaded into it now, and every write goes through it.
  const egdb = new Egdb({ client, branch, author: 'system', ordered: true, readBack: false, maxBytes: MAX_BYTES, onError: (e) => onError?.(`egdb: ${(e as Error)?.message ?? e}`) })
  const stored = new Map<string, Record<string, unknown>>()
  const settings: [string, unknown][] = []
  const itemIds = await egdb.loadAll({ and: [{ not_null: { key: 'type' } }, { not: { in: { key: 'type', values: OWN_TYPES } } }] }, LOADED_GROUPS)
  const settingIds = await egdb.loadAll({ eq: { key: 'type', value: 'wf.setting' } })
  await egdb.load([ROOT], LOADED_GROUPS)
  const view = egdb.view()
  for (const id of itemIds) {
    const x = view.get(id)?.values ?? {}
    if ('params' in x && 'created_by' in x) throw new Error('This source was made by an earlier build of the app, which kept items differently: start a new source.')
    stored.set(id, x)
  }
  for (const id of settingIds) {
    const x = view.get(id)?.values ?? {}
    try {
      settings.push([String(x.key), JSON.parse(String(x.value))])
    } catch {
      // A setting that does not read is left out, as if it were never set.
    }
  }
  const sink = new EgdbSink(egdb, onError, new Map(settings))
  const at = now()
  const migratedUntil = Number(settings.find(([k]) => k === MIGRATED)?.[1] ?? 0)

  // Every link from an item (or the root): where each item sits, what is pinned to it, who has it and who owns it; and
  // an older build's links, newer than the last time they were read in.
  const placed = new Map<string, Placed>()
  const pinned: { from: string; id: string; at: number; by: string }[] = []
  const assigned: { item: string; to: string; at: number; by: string }[] = []
  const owners: { item: string; owner: string; at: number; by: string }[] = []
  const old = { contains: new Map<string, (Placed & { sort: number })[]>(), assigned: [] as { item: string; to: string; at: number; by: string }[] }
  let newest = migratedUntil
  for (const id of [ROOT, ...stored.keys()]) {
    const record = view.get(id)
    for (const linkType of LINK_TYPES)
      for (const l of record?.links[groupKey(linkType, 'outbound')] ?? []) {
        const meta = { at: l.event?.timestamp ?? 0, by: l.event?.author ?? 'system' }
        // Assignments, pins and ownership are sorted by when they were made: that is their time (a write's own time can't go back).
        const when = typeof l.sort === 'number' ? l.sort : meta.at
        if (linkType === 'comments' || linkType === 'notes') {
          const p = { parent: l.source, via: linkType as Via, seq: Number(l.sort ?? 0), ...meta }
          const had = placed.get(l.destination)
          if (!had || had.at > p.at) placed.set(l.destination, p)
        } else if (linkType === 'pins') pinned.push({ from: l.source, id: l.destination, at: when, by: meta.by })
        else if (linkType === 'assignees') assigned.push({ item: l.source, to: l.destination, at: when, by: meta.by })
        else if (linkType === 'owns') owners.push({ item: l.destination, owner: l.source, at: when, by: meta.by })
        else if (meta.at > migratedUntil) {
          // An older build's, not read in yet.
          newest = Math.max(newest, meta.at)
          if (linkType === 'contains') {
            const list = old.contains.get(l.destination) ?? []
            list.push({ parent: l.source, via: 'comments', seq: Number(l.sort ?? 0), sort: Number(l.sort ?? 0), ...meta })
            old.contains.set(l.destination, list)
          } else old.assigned.push({ item: l.source, to: l.destination, at: when, by: meta.by })
        }
      }
  }
  const migrating = old.contains.size > 0 || old.assigned.length > 0
  if (migrating) migrate({ stored, placed, pinned, assigned, owners, old, sink, at })

  // Who made each item, and when (who set its `type`), into the cache (`set`), where the shared model reads it.
  await egdb.loadSetBy({ keys: ['type'] })
  // The scripts each item type owns (`typeScripts`): a type's name is an entity with no values, so loadAll misses it.
  const types = new Set([...ITEM_TYPES.map((t) => t.type), ...[...stored.values()].map((x) => String(x.type))])
  await egdb.load([...types], [['owns', 'outbound']])
  // Read in up to the newest of them (egdb's own times, which a clock behind can't trust): the next load reads only what an
  // older build adds after.
  if (migrating) {
    const e = `setting:${MIGRATED}`
    void sink.write([
      { set: { entity: e, key: 'type', value: 'wf.setting' } },
      { set: { entity: e, key: 'key', value: MIGRATED } },
      { set: { entity: e, key: 'value', value: JSON.stringify(newest) } },
    ], 'system', at)
  }
  return { sink }
}

/**
 * Reads an older build's links into this build's, adding links and rewriting nothing: an item an older build put in a
 * task (its first `contains` link) is put in its comments, or in its notes if the parent was a note; a later `contains`
 * (an older build's pin) is a pin; an `assigned_to` link is an `assignees` link; and each task still open, bot and
 * script the older build made is owned by its owner as that build saw it (whoever made it if a person, else the owner of
 * what it sits in, else the owner of the bot that made it): a task is what someone owns, so a note or a done task is not. Each link is written as whoever wrote the original, sorted by its time.
 */
function migrate(m: {
  stored: Map<string, Record<string, unknown>>
  placed: Map<string, Placed>
  pinned: { from: string; id: string; at: number; by: string }[]
  assigned: { item: string; to: string; at: number; by: string }[]
  owners: { item: string; owner: string; at: number; by: string }[]
  old: { contains: Map<string, (Placed & { sort: number })[]>; assigned: { item: string; to: string; at: number; by: string }[] }
  sink: EgdbSink
  at: number
}): void {
  const { stored, placed, pinned, assigned, owners, old, sink, at } = m
  const ops = new Map<string, Op[]>()
  const write = (by: string, op: Op) => ops.set(by, [...(ops.get(by) ?? []), op])
  const typeOf = (id: string) => String(stored.get(id)?.type ?? '')
  const pins = new Set(pinned.map((p) => `${p.from} ${p.id}`))
  const given = new Set(assigned.map((a) => `${a.item} ${a.to}`))
  const ownerMap = new Map(owners.map((o) => [o.item, o.owner]))
  const isPerson = (id: string) => typeOf(id) === 'user'
  const made = new Map<string, { parent: string | null; at: number; by: string }>()
  for (const [id, links] of old.contains) {
    if (!stored.has(id)) continue
    const sorted = [...links].sort((a, b) => a.at - b.at || a.seq - b.seq)
    const pin = (p: Placed) => {
      if (p.parent === ROOT || !stored.has(p.parent) || pins.has(`${p.parent} ${id}`)) return
      pins.add(`${p.parent} ${id}`)
      pinned.push({ from: p.parent, id, at: p.at, by: p.by })
      write(p.by, { link: { source: p.parent, destination: id, link_type: 'pins', sort: { explicit: p.at } } })
    }
    // The first places it, unless this build placed it already: then every one from elsewhere is a pin.
    const where = placed.get(id)
    if (where) {
      for (const p of sorted) if (p.parent !== where.parent) pin(p)
      continue
    }
    const [first, ...later] = sorted
    made.set(id, { parent: first.parent === ROOT ? null : first.parent, at: first.at, by: first.by })
    if (first.parent !== ROOT && stored.has(first.parent)) {
      const via: Via = typeOf(first.parent) === 'note' ? 'notes' : 'comments'
      placed.set(id, { parent: first.parent, via, seq: first.seq, at: first.at, by: first.by })
      write(first.by, { link: { source: first.parent, destination: id, link_type: via, sort: { explicit: first.seq } } })
    }
    for (const p of later) pin(p)
  }
  for (const a of old.assigned) {
    if (!stored.has(a.item) || given.has(`${a.item} ${a.to}`)) continue
    given.add(`${a.item} ${a.to}`)
    assigned.push(a)
    write(a.by, { link: { source: a.item, destination: a.to, link_type: 'assignees', sort: { explicit: a.at } } })
  }
  // Owners, as the older build worked them out.
  const ownerOf = (id: string, depth = 0): string | null => {
    const own = ownerMap.get(id)
    if (own) return own
    const mk = made.get(id)
    if (!mk || depth > 50) return null
    if (isPerson(mk.by)) return mk.by
    if (mk.parent) return ownerOf(mk.parent, depth + 1)
    const bot = /^bot:(.+)$/.exec(mk.by)?.[1]
    return bot ? ownerOf(bot, depth + 1) : null
  }
  for (const id of made.keys()) {
    const x = stored.get(id) ?? {}
    const doneTask = typeOf(id) === 'task' && legacyValues(x).open === false
    if (ownerMap.has(id) || !['task', 'bot', 'script'].includes(typeOf(id)) || doneTask) continue
    const owner = ownerOf(id)
    if (!owner) continue
    owners.push({ item: id, owner, at: made.get(id)!.at, by: 'system' })
    ownerMap.set(id, owner)
    write('system', { link: { source: owner, destination: id, link_type: 'owns', sort: { explicit: made.get(id)!.at } } })
  }
  for (const [by, list] of ops) sink.write(list, by, at)
}

/** Where to find an egdb-server binary: EGDB_SERVER, else the repository's release build, else the PATH. */
export function egdbServerPath(): string {
  if (process.env.EGDB_SERVER) return process.env.EGDB_SERVER
  // From src/engine (tsx) or out/main (the build): the repository's egdb is a few folders up.
  for (const up of ['../../../../egdb', '../../../egdb', '../../egdb']) {
    const built = resolve(__dirname, up, 'target/release/egdb-server')
    if (existsSync(built)) return built
  }
  return 'egdb-server'
}

export interface EgdbProcess {
  url: string
  child: ChildProcess
  stop: () => void
}

/** Runs an egdb-server on `file`, on a free loopback port, behind a token, and answers once it listens. */
export function startEgdb(file: string, token: string, bin = egdbServerPath()): Promise<EgdbProcess> {
  return new Promise((done, fail) => {
    const child = spawn(bin, [file, '--addr', '127.0.0.1:0'], { env: { ...process.env, EGDB_TOKEN: token }, stdio: ['ignore', 'pipe', 'pipe'] })
    let out = ''
    let err = ''
    const timer = setTimeout(() => fail(new Error(`egdb-server did not start: ${err || out}`)), 15_000)
    child.on('error', (e) => {
      clearTimeout(timer)
      fail(new Error(`Could not run ${bin}: ${e.message}. Build it with \`npm run egdb:build\`, or set EGDB_SERVER.`))
    })
    child.on('exit', (code) => {
      clearTimeout(timer)
      fail(new Error(`egdb-server stopped (${code}): ${err.trim() || out.trim()}`))
    })
    child.stderr.setEncoding('utf8').on('data', (c: string) => (err += c))
    child.stdout.setEncoding('utf8').on('data', (c: string) => {
      out += c
      const m = /listening on (http:\/\/[^\s]+)/.exec(out)
      if (!m) return
      clearTimeout(timer)
      done({ url: m[1], child, stop: () => child.kill('SIGINT') })
    })
  })
}

/** An egdb-server on `file`, and the store in it. */
export async function openStore(file: string, token: string, onError?: (message: string) => void) {
  const egdb = await startEgdb(file, token)
  const client = new EgdbClient({ url: egdb.url, token })
  try {
    const { sink } = await loadStore(client, onError)
    // egdb's cache follows the change feed: what is written elsewhere reaches it too (a new entity, whole).
    const unfollow = sink.egdb.follow({ loadNew: LOADED_GROUPS })
    const stop = egdb.stop
    return { sink, client, egdb: { ...egdb, stop: () => (unfollow(), stop()) } }
  } catch (e) {
    egdb.stop()
    throw e
  }
}
