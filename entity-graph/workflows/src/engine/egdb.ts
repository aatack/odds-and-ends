// The store's home: an egdb server, read and written through egdb-client's
// `Egdb` (its cache). `loadStore` loads everything into that cache and builds
// the store from it; `EgdbSink` writes the store's changes through it, in
// order; and `startEgdb` runs an egdb-server of the backend's own on a file.

import type { LogEntry, LogQuery } from '../shared/types'
import { spawn, type ChildProcess } from 'node:child_process'
import { existsSync } from 'node:fs'
import { resolve } from 'node:path'
import { Egdb, EgdbClient, groupKey, UNDO_WINDOW_MS, type LinkPair, type Op, type WriteResult } from 'egdb-client'
import {
  itemFromValues, legacyValues, ROOT, Store, type ItemRow, type Inspection, type Landed, type LinkView, type Reloaded, type Sink, type Undone, type Via,
} from './store'

const BRANCH_NAME = 'workflows'
/** The kinds of entity that are not items. */
// `wf.custom_action`: an older build's custom actions, which are no more (scripts owned by a type do their job); skipped.
const OWN_TYPES = ['wf.root', 'wf.setting', 'wf.custom_action']
/** The links an item may have, as the loader and the debug view read them (`contains` and `assigned_to`: an older build's). */
const LINK_TYPES = ['comments', 'notes', 'pins', 'assignees', 'owns', 'contains', 'assigned_to'] as const
/** The setting that says up to when an older build's links have been read into this build's (`migrate`). */
const MIGRATED = 'migration.links_until'
/** Bytes per request, about: egdb-server takes requests of 2 MB at most, so `Egdb` sends a big change in several. */
const MAX_BYTES = 1_000_000

/** The branch the store lives on: made the first time. */
export async function storeBranch(client: EgdbClient): Promise<string> {
  const found = (await client.branches()).find((b) => b.name === BRANCH_NAME && !b.archived)
  return found?.id ?? (await client.createBranch(BRANCH_NAME, []))
}

/** Bytes an op may be at most: egdb-server takes requests of 2 MB at most, so one bigger can never land. */
const MAX_OP_BYTES = 1_900_000

/** The link groups the backend's `Egdb` holds for every item: this build's links, both ways; an older build's, outbound (read in once: `migrate`). */
export const LOADED_GROUPS = [
  ...(['comments', 'notes', 'pins', 'assignees', 'owns'] as const).flatMap((t) => [[t, 'outbound'], [t, 'inbound']] as const),
  ['contains', 'outbound'],
  ['assigned_to', 'outbound'],
] as const satisfies readonly LinkPair[]

/** The link types an undo reads back, for each entity it touched (this build's: an older build's are read in on load). */
const RELOAD_LINKS = ['comments', 'notes', 'pins', 'assignees', 'owns'] as const

/**
 * Where the store's changes go: egdb-client's `Egdb` (its cache, which shows each write at once, then the server), with
 * writes sent in order (`ordered`) and a big one split (`maxBytes`). A write that fails is sent again, after a while,
 * until it lands; an op too big for egdb on its own is left out, and said so.
 */
export class EgdbSink implements Sink {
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

  constructor(
    readonly egdb: Egdb,
    private onError: (message: string) => void = (m) => console.error(m),
  ) {}

  write(inOps: Op[], author: string, at: number): Promise<Landed | null> {
    const ops = inOps.filter((o) => {
      const bytes = Buffer.byteLength(JSON.stringify(o))
      if (bytes <= MAX_OP_BYTES) return true
      this.onError(`Left out an op too big for egdb (${bytes} bytes): ${JSON.stringify(o).slice(0, 200)}`)
      return false
    })
    if (!ops.length) return Promise.resolve(null)
    // Split into several batches: no one batch is it, so an undo can't name it.
    const split = Buffer.byteLength(JSON.stringify(ops)) > MAX_BYTES
    const sent = this.send(ops, author, at)
    this.tail = sent.then((wrote) => (this.landedSeq = Math.max(this.landedSeq, wrote?.last_seq ?? 0)))
    const landed = sent.then((wrote) => {
      if (!wrote || wrote.first_seq > wrote.last_seq || split) return null
      this.remember(wrote.first_seq, ops, author)
      return { first: wrote.first_seq, last: wrote.last_seq, timestamp: wrote.timestamp }
    })
    this.pending.add(landed)
    void landed.finally(() => this.pending.delete(landed))
    return landed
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
   * older than its undo window), and reads back each entity it touched as egdb now holds it. Null: nothing to undo.
   * Only a batch written since the backend started can be: its ops say what it touched.
   */
  async undo(author: string, seq: number): Promise<Undone | null> {
    await this.flush()
    const batch = this.recent.get(seq)
    if (!batch || batch.author !== author) throw new Error('That change was not written by this backend lately, so it cannot be undone here.')
    const { client, branch } = this.egdb
    const outcome = await client.undo(branch, author, seq)
    if (!outcome) return null
    this.recent.delete(seq)
    const ids = [...new Set(batch.ops.flatMap((o) => ('set' in o ? [o.set.entity] : [o.link.source, o.link.destination])))]
    const groups = RELOAD_LINKS.flatMap((t) => [[t, 'outbound'], [t, 'inbound']] as const)
    const [values, events, links] = await Promise.all([
      client.values(branch, ids),
      setBy(client, branch, ['type'], ids),
      client.linksIncludingArchived(branch, ids, groups),
      // egdb's cache reads them again too.
      this.egdb.load(ids, LOADED_GROUPS),
    ])
    const entities = new Map<string, Reloaded>()
    for (const id of ids) {
      const x = values[id] ?? {}
      const keys = events.get(id) ?? {}
      const r: Reloaded = { values: x, made: keys.type, placed: null, pins: [], assignees: [], owner: null }
      for (const g of links[id] ?? [])
        for (const l of g.links) {
          const m = { at: l.event?.timestamp ?? 0, by: l.event?.author ?? 'system' }
          const when = typeof l.sort === 'number' ? l.sort : m.at
          if ((g.link_type === 'comments' || g.link_type === 'notes') && g.direction === 'inbound') {
            if (!r.placed || r.placed.at > m.at) r.placed = { parent: l.source, via: g.link_type, seq: Number(l.sort ?? 0), ...m }
          } else if (g.link_type === 'pins' && g.direction === 'outbound') r.pins.push({ id: l.destination, at: when, by: m.by })
          else if (g.link_type === 'assignees' && g.direction === 'outbound') r.assignees.push({ to: l.destination, at: when, by: m.by })
          else if (g.link_type === 'owns' && g.direction === 'inbound') r.owner = { owner: l.source, at: when, by: m.by }
        }
      entities.set(id, r)
    }
    return { removed: outcome.removed, entities }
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
 * A store read back from egdb, which writes its changes there from now on. A source written by an earlier build
 * (its items' params in one value) is refused: start a new one.
 *
 * An older build's links are read into this build's as it loads, by adding links and never rewriting any (so the older
 * build reads the source as it was; see `migrate`).
 */
export async function loadStore(
  client: EgdbClient,
  onError?: (message: string) => void,
  /** Whether an item type is known: what is not (a type since removed) is left out. */
  known: (type: string) => boolean = () => true,
  now: () => number = Date.now,
): Promise<{ store: Store; sink: EgdbSink }> {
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
  const sink = new EgdbSink(egdb, onError)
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

  // Who made each item, and when: who set its `type`.
  const made = new Map<string, { at: number; by: string }>()
  // Into the cache too (`set`), where the shared model reads it.
  await egdb.loadSetBy({ keys: ['type'] })
  for (const id of stored.keys()) {
    const e = egdb.view().get(id)?.set?.type
    if (e) made.set(id, { at: e.timestamp, by: e.author })
  }
  const rows: ItemRow[] = []
  for (const [id, raw] of stored) {
    const x = legacyValues(raw)
    if (!known(String(x.type))) continue
    const p = placed.get(id)
    const m = made.get(id) ?? { at: p?.at ?? 0, by: p?.by ?? 'system' }
    rows.push(itemFromValues(id, x, { parent: p && stored.has(p.parent) ? p.parent : null, via: p?.via ?? null, seq: p?.seq ?? 0, at: m.at, by: m.by }))
  }
  const store = new Store(sink)
  const kept = new Set(rows.map((r) => r.id))
  store.restore({
    items: rows,
    settings,
    assigned: assigned.filter((a) => kept.has(a.item)),
    pinned: pinned.filter((p) => kept.has(p.from) && kept.has(p.id)),
    owners: owners.filter((o) => kept.has(o.item)),
  })
  // Read in up to the newest of them (egdb's own times, which a clock behind can't trust): the next load reads only what an
  // older build adds after.
  if (migrating) store.setSetting(MIGRATED, newest)
  return { store, sink }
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
export async function openStore(file: string, token: string, onError?: (message: string) => void, known?: (type: string) => boolean) {
  const egdb = await startEgdb(file, token)
  const client = new EgdbClient({ url: egdb.url, token })
  try {
    const { store, sink } = await loadStore(client, onError, known)
    // egdb's cache follows the change feed: what is written elsewhere reaches it too (a new entity, whole).
    const unfollow = sink.egdb.follow({ loadNew: LOADED_GROUPS })
    const stop = egdb.stop
    return { store, sink, client, egdb: { ...egdb, stop: () => (unfollow(), stop()) } }
  } catch (e) {
    egdb.stop()
    throw e
  }
}
