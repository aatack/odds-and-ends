// `Egdb`: one branch of one server, as seen from the browser. It holds the
// entity cache in a Jotai atom, loads into it, and writes through it. The
// React hooks are thin readers of what is here; nothing in this file needs
// React.

import { atom, createStore, type Atom, type PrimitiveAtom } from 'jotai/vanilla'
import {
  applyChanges,
  applyOps,
  emptyCache,
  entitiesOf,
  groupKey,
  groupsOf,
  inverseOf,
  linkTestOf,
  loadedFromWalk,
  mergeLoaded,
  pinTimestamps,
  viewOf,
  type CacheState,
  type EntityRecord,
  type EntityView,
  type GroupKey,
  type Loaded,
  type PendingWrite,
} from './cache.js'
import type { EgdbClient } from './client.js'
import { compareText, matches } from './filter.js'
import {
  UNDO_WINDOW_MS,
  type BranchId,
  type Direction,
  type EntityId,
  type EventCursor,
  type EventPage,
  type EventRef,
  type Change,
  type Filter,
  type FindQuery,
  type LinkPair,
  type Op,
  type Path,
  type UndoOutcome,
  type Value,
  type ValueChange,
  type Values,
  type WriteResult,
} from './types.js'
import { pathKey, TreeStepper, type WalkQuery } from './walk.js'

export type JotaiStore = ReturnType<typeof createStore>

export interface EgdbOptions {
  client: EgdbClient
  branch: BranchId
  /** Who writes: the `author` of every batch. */
  author: string
  /** The Jotai store to keep the atoms in. Default: a new one. */
  store?: JotaiStore
  /** Entities a level of a preload walk. Default 200. */
  preloadSteps?: number
  /** Levels of a preload walk. Default 4. */
  preloadDepth?: number
  /** Called with every failed load or write (a write's promise rejects too). */
  onError?: (error: unknown) => void
  /**
   * Send each write only after the one before it has landed (or failed), so
   * that writes reach the server in the order they were made. Default false:
   * writes go at once, and two may land out of order.
   */
  ordered?: boolean
  /**
   * Bytes of ops (as JSON) per request, about. A larger write goes as several
   * batches, one after another (egdb-server takes requests of 2 MB at most).
   * Default 1 000 000.
   */
  maxBytes?: number
  /**
   * After a write lands, read its entities back from the server (values and
   * loaded link groups), so the cache holds what the server made of it
   * (middleware may change a write). Default true. With false, the write's
   * ops go into the cache as they are, at the server's timestamp: for a
   * client that follows the feed and needs no extra reads. An undo still
   * reads back.
   */
  readBack?: boolean
}

/** Options of one `Egdb.write`. */
export interface WriteOptions {
  /** Who writes this batch. Default: the `author` the `Egdb` was made with. */
  author?: string
  /** The batch's time (ms), as egdb's `timestamp`. Default: the server's clock. */
  timestamp?: number
}

/** A write made inside `Egdb.batch`: shown at once, sent when the outermost `batch` returns. */
interface Held {
  ops: Op[]
  author: string
  /** The `timestamp` option, if given. */
  timestamp: number | undefined
  /** In `pending` from the start, so reads in the same `batch` see it. */
  pending: PendingWrite
  /** What puts back what it replaced, taken before it was shown. */
  inverse: Op[]
  resolve: (result: WriteResult) => void
  reject: (error: unknown) => void
}

/** One of this client's batches, as undo and redo keep it. */
interface Batch {
  ops: Op[]
  author: string
  /** Ops that put back what the batch replaced, as far as the cache knew: undo shows them at once. */
  inverse: Op[]
  /** The local clock when it was written. */
  at: number
  /** Settles with the server's answer (its seqs and timestamp), or rejects if the write failed. */
  sent: Promise<WriteResult>
  /** The server's answer to each request, when the write was split (else one). */
  parts: Promise<Sent[]>
}

/** The server's answer to one request of a write, and how many of the write's ops it held. */
type Sent = WriteResult & { ops: number }

/** One `useFind` query's results so far. */
export interface FindState {
  ids: EntityId[]
  next: string | null
  done: boolean
  loading: boolean
  error?: unknown
  /** The write counter when the first page was asked for. */
  since: number
}

export class Egdb {
  readonly client: EgdbClient
  readonly branch: BranchId
  readonly author: string
  readonly store: JotaiStore
  /** The whole cache: confirmed records and pending writes. */
  readonly cacheAtom: PrimitiveAtom<CacheState>
  /** The cache as reads see it: confirmed records with pending writes on top. */
  readonly viewAtom: Atom<EntityView>
  /** The results of each find query, by query key. */
  readonly findsAtom: PrimitiveAtom<ReadonlyMap<string, FindState>>
  /** The last load or write that failed. */
  readonly errorAtom: PrimitiveAtom<unknown>
  /** How many of this client's batches can be undone and redone. */
  readonly undoAtom: PrimitiveAtom<{ undo: number; redo: number }>
  /** The change feed's cursor (`follow`): the last seq applied, or null while not following. `useEvents` reads again as it moves. */
  readonly headAtom: PrimitiveAtom<number | null>

  private readonly preloadSteps: number
  private readonly preloadDepth: number
  private readonly ordered: boolean
  private readonly maxBytes: number
  private readonly readsBack: boolean
  /** With `ordered`: settles when the last write sent has landed or failed. */
  private sending: Promise<unknown> = Promise.resolve()
  private readonly onError?: (error: unknown) => void
  private writes = 0
  /** Per entity, the write counter of the last confirmed write to it. */
  private readonly stamps = new Map<EntityId, number>()
  private readonly preloads = new Map<string, 'running' | 'done'>()
  private queued: { ids: Set<EntityId>; groups: Map<GroupKey, LinkPair> } | null = null
  private pendingId = 0
  /** Inside `batch`: how deep, and the writes held until the outermost one returns. */
  private batchDepth = 0
  private held: Held[] = []
  /** This client's batches that undo can reach, oldest first, from the moment they are written. */
  private done: Batch[] = []
  /** Batches that undo took off, newest last: redo sends them again. */
  private undone: Batch[] = []
  /** Writes not yet confirmed: an undo waits for the ones before it, so it removes the right batch. */
  private inflight = new Set<Promise<unknown>>()
  /** The undos sent to the server, in order: a write waits for them, so it cannot land before them. */
  private undoing: Promise<unknown> = Promise.resolve()

  constructor(options: EgdbOptions) {
    this.client = options.client
    this.branch = options.branch
    this.author = options.author
    this.store = options.store ?? createStore()
    this.preloadSteps = options.preloadSteps ?? 200
    this.preloadDepth = options.preloadDepth ?? 4
    this.onError = options.onError
    this.ordered = options.ordered ?? false
    this.maxBytes = options.maxBytes ?? 1_000_000
    this.readsBack = options.readBack ?? true
    this.cacheAtom = atom<CacheState>(emptyCache)
    this.viewAtom = atom((get) => viewOf(get(this.cacheAtom)))
    this.findsAtom = atom<ReadonlyMap<string, FindState>>(new Map())
    this.errorAtom = atom<unknown>(undefined)
    this.undoAtom = atom({ undo: 0, redo: 0 })
    this.headAtom = atom<number | null>(null)
  }

  /** The cache as reads see it now. */
  view(): EntityView {
    return this.store.get(this.viewAtom)
  }

  private fail(error: unknown) {
    this.store.set(this.errorAtom, error)
    this.onError?.(error)
  }

  /** Merge a load that started at write counter `since`: skip what a later write changed. */
  private merge(loaded: Loaded, since: number) {
    const skip = (id: EntityId) => (this.stamps.get(id) ?? 0) > since
    this.store.set(this.cacheAtom, (state) => ({ ...state, base: mergeLoaded(state.base, loaded, skip) }))
  }

  // --- loading ---------------------------------------------------------------

  /**
   * Load what comes after (or before) a walk's node into the cache: a server
   * walk whose first frontier is `from`'s last entity and then the siblings
   * after it (before it, backward) of each entity on the path, nearest first:
   * `preloadSteps` entities wide a level (ten times that with an `include`
   * filter, which hides most rows), `preloadDepth` levels deep, with the
   * query's follow map and collapsed rows. The browser does the path-ordered
   * walk itself from the cache. One call per (path, direction, query) until a write lands.
   */
  async preloadWalk(root: Path, query: WalkQuery, from: Path, direction: 'forward' | 'backward') {
    // `include` only picks rows; a preload loads the same entities with or without it.
    const key = JSON.stringify([pathKey(root), queryKey({ ...query, include: undefined, includeAncestors: undefined }), pathKey(from), direction])
    if (this.preloads.has(key)) return
    this.preloads.set(key, 'running')
    const since = this.writes
    try {
      const width = query.include ? this.preloadSteps * 10 : this.preloadSteps
      const walk = await this.client.walk(this.branch, {
        start: frontierOf(this.view(), root, query, from, direction, width),
        links: query.follow,
        width,
        depth: this.preloadDepth,
        collapse: (query.collapsed ?? []).map((p) => p[p.length - 1]!),
      })
      this.merge(loadedFromWalk(walk), since)
      // The linked entities that the walk did not reach (past its depth, or
      // cut by its width) are not loaded: load their values, so that the
      // browser can show them and follow their links.
      const view = this.view()
      const unknown = new Set<EntityId>()
      for (const groups of Object.values(walk.links)) {
        for (const group of groups) {
          for (const link of group.links) {
            const other = group.direction === 'outbound' ? link.destination : link.source
            if (!view.get(other)?.values) unknown.add(other)
          }
        }
      }
      if (unknown.size > 0) await this.load([...unknown])
      if (this.preloads.get(key) === 'running') this.preloads.set(key, 'done')
    } catch (error) {
      this.preloads.delete(key)
      this.fail(error)
    }
  }

  /**
   * Load entities' values (and, with `groups`, those link groups) into the
   * cache. Calls in the same tick share one request. What the cache already
   * has (an entity's values and every group asked for, or one made here) is
   * not read again: the change feed and this client's writes keep it current,
   * so with nothing lacking this answers at once. `force` reads them all again
   * (after something changed the server the feed does not show, e.g. an undo
   * made elsewhere).
   */
  load(ids: readonly EntityId[], groups: readonly LinkPair[] = [], options: { force?: boolean } = {}): Promise<void> {
    if (!options.force) {
      const view = this.view()
      const keys = groups.map(([type, direction]) => groupKey(type, direction))
      ids = ids.filter((id) => {
        const record = view.get(id)
        return !record || record.values === undefined || (!record.local && keys.some((k) => !record.links[k]))
      })
      if (ids.length === 0) return Promise.resolve()
    }
    if (!this.queued) {
      const queued = { ids: new Set<EntityId>(), groups: new Map<GroupKey, LinkPair>() }
      this.queued = queued
      this.flush = Promise.resolve().then(async () => {
        this.queued = null
        await this.fetch([...queued.ids], [...queued.groups.values()])
      })
    }
    for (const id of ids) this.queued.ids.add(id)
    for (const pair of groups) this.queued.groups.set(pair.join('\u0000'), pair)
    return this.flush
  }
  private flush: Promise<void> = Promise.resolve()

  private async fetch(ids: EntityId[], groups: LinkPair[]) {
    if (ids.length === 0) return
    const since = this.writes
    try {
      const [values, links] = await Promise.all([
        this.client.values(this.branch, ids),
        groups.length > 0 ? this.client.links(this.branch, ids, groups) : undefined,
      ])
      this.merge({ values, links }, since)
    } catch (error) {
      this.fail(error)
    }
  }

  /**
   * One page of entities that `filter` matches, read from the server: `find`
   * narrows to entities with a value the filter needs (see `findQueryOf`),
   * then their values (and the link groups `groups` and a `has_link` read)
   * are loaded and the filter is checked here. A page may hold fewer matches
   * than `limit`, or none; `next` is null on the last.
   */
  private async findPage(
    filter: Filter,
    after: EntityId | null,
    limit: number,
    groups: readonly LinkPair[] = [],
    batch = 500,
  ): Promise<{ ids: EntityId[]; next: EntityId | null }> {
    const since = this.writes
    const page = await this.client.find(this.branch, findQueryOf(filter), after, limit)
    const pairs = new Map<string, LinkPair>()
    for (const pair of [...groups, ...hasLinksOf(filter)]) pairs.set(pair.join('\u0000'), pair)
    const values: Record<EntityId, Values> = {}
    const links: NonNullable<Loaded['links']> = {}
    for (const ids of chunks(page.ids, batch)) {
      const [v, l] = await Promise.all([
        this.client.values(this.branch, ids),
        pairs.size > 0 ? this.client.links(this.branch, ids, [...pairs.values()]) : undefined,
      ])
      Object.assign(values, v)
      if (l) Object.assign(links, l)
    }
    this.merge({ values, ...(pairs.size > 0 && { links }) }, since)
    const ids = page.ids.filter((id) => {
      const groupsOf = links[id] ?? []
      const test = (type: string, direction: Direction) =>
        groupsOf.some((g) => g.link_type === type && g.direction === direction && g.links.length > 0)
      return matches(filter, id, values[id] ?? {}, test)
    })
    return { ids, next: page.next }
  }

  /**
   * Load every entity that `filter` matches into the cache: its values and,
   * with `groups`, those link groups. Pages through `find`, reading values
   * and links in batches of `batch` ids. Answers the ids, in the order they
   * were first written.
   */
  async loadAll(filter: Filter, groups: readonly LinkPair[] = [], options: { pageSize?: number; batch?: number } = {}): Promise<EntityId[]> {
    const ids: EntityId[] = []
    try {
      let after: EntityId | null = null
      do {
        const page: { ids: EntityId[]; next: EntityId | null } = await this.findPage(filter, after, options.pageSize ?? 2000, groups, options.batch)
        ids.push(...page.ids)
        after = page.next
      } while (after)
    } catch (error) {
      this.fail(error)
      throw error
    }
    return ids
  }

  /**
   * Read who set each value, and when, from the branch's value events, into the loaded
   * records' `set`: for `keys` (all when left out) of `entities` (every one
   * when left out), the newest event per key. Only records with loaded values
   * take them, and an event never replaces a newer one already there.
   */
  async loadSetBy(options: { keys?: readonly string[]; entities?: readonly EntityId[]; pageSize?: number } = {}): Promise<void> {
    const limit = options.pageSize ?? 10_000
    const batches = options.entities ? chunks(options.entities, 500) : [undefined]
    try {
      for (const entities of batches) {
        const newest = new Map<EntityId, Map<string, { event: EventRef; cleared: boolean }>>()
        let after: EventCursor | null = null
        do {
          const page: EventPage<ValueChange> = await this.client.valueEvents(this.branch, {
            limit,
            after,
            latest: true,
            ...(options.keys && { keys: [...options.keys] }),
            ...(entities && { entities: [...entities] }),
          })
          for (const e of page.events) {
            const keys = newest.get(e.entity) ?? new Map()
            keys.set(e.key, { event: e.event, cleared: e.value === null })
            newest.set(e.entity, keys)
          }
          after = page.next
        } while (after)
        this.store.set(this.cacheAtom, (state) => {
          const base = new Map(state.base)
          for (const [id, keys] of newest) {
            const record = base.get(id)
            if (!record?.values) continue
            const set: Record<string, EventRef> = { ...record.set }
            for (const [key, { event, cleared }] of keys) {
              if ((set[key]?.seq ?? 0) > event.seq) continue
              if (cleared || !(key in record.values)) delete set[key]
              else set[key] = event
            }
            base.set(id, { ...record, set })
          }
          return { ...state, base }
        })
      }
    } catch (error) {
      this.fail(error)
      throw error
    }
  }

  /**
   * The loaded entities that `filter` matches, as the server's `find` would
   * give them from what the cache holds (pending writes included), by id (the cache doesn't know
   * the order they were first written). No request is made: what is not loaded is not found.
   * A `has_link` reads the loaded link groups; an entity whose group isn't
   * loaded is not found unless the rest of the filter decides.
   */
  findLoaded(filter: Filter): EntityId[] {
    const state = this.store.get(this.cacheAtom)
    const view = this.view()
    // Candidates: from an index of `base` when the filter pins a key's value, else all of `base`; plus
    // what the pending writes touch. Each is checked against the view below.
    const ids = new Set<EntityId>(candidatesOf(state.base, filter) ?? state.base.keys())
    for (const write of state.pending) for (const id of entitiesOf(write.ops)) ids.add(id)
    const rows: { id: EntityId; values: Values }[] = []
    for (const id of ids) {
      const record = view.get(id)
      const values = record?.values
      if (!record || !values) continue
      if (matches(filter, id, values, linkTestOf(record))) rows.push({ id, values })
    }
    rows.sort((a, b) => compareText(a.id, b.id))
    return rows.map((r) => r.id)
  }

  // --- writing ---------------------------------------------------------------

  /**
   * Write a batch. It shows in every view at once; the promise settles when
   * the server has it. If the server refuses it, it leaves the views again.
   */
  write(ops: Op | readonly Op[], options: WriteOptions = {}): Promise<WriteResult> {
    const batch = Array.isArray(ops) ? [...ops] : [ops as Op]
    // A new change makes the undone batches stale.
    this.undone = []
    const author = options.author ?? this.author
    if (this.batchDepth > 0) return this.hold(batch, author, options.timestamp)
    return this.track(this.send(batch, undefined, author, options.timestamp))
  }

  /**
   * Run `fn` (synchronous) and send the writes it makes together when it
   * returns or throws. Each write shows in `view()`, `findLoaded` and the
   * hooks at once, so later reads in `fn` see it. Consecutive writes by the
   * same author are joined into one write, with the first one's timestamp
   * (split by `maxBytes` as usual), so one undo takes it off whole. Each
   * write's promise settles with the result of the write it was joined into.
   * A `batch` inside another joins the outer one. Answers what `fn` answers.
   */
  batch<T>(fn: () => T): T {
    this.batchDepth++
    try {
      return fn()
    } finally {
      if (--this.batchDepth === 0) this.sendHeld()
    }
  }

  /** A write inside `batch`: shown now, sent by `sendHeld`. */
  private hold(ops: Op[], author: string, timestamp: number | undefined): Promise<WriteResult> {
    const inverse = inverseOf(this.view(), ops)
    const pending: PendingWrite = { id: ++this.pendingId, ops, timestamp: timestamp ?? Date.now(), author, branch: this.branch }
    this.store.set(this.cacheAtom, (state) => ({ ...state, pending: [...state.pending, pending] }))
    return new Promise<WriteResult>((resolve, reject) => {
      this.held.push({ ops, author, timestamp, pending, inverse, resolve, reject })
    })
  }

  /** Send the held writes: one write per run of the same author, each in place of its parts in `pending`. */
  private sendHeld() {
    const held = this.held
    this.held = []
    if (held.length === 0) return
    const runs: Held[][] = []
    for (const h of held) {
      const last = runs[runs.length - 1]
      if (last && last[0]!.author === h.author) last.push(h)
      else runs.push([h])
    }
    const joined = runs.map((run) => {
      const first = run[0]!
      const ops = run.flatMap((h) => h.ops)
      const pending: PendingWrite = { ...first.pending, id: ++this.pendingId, ops }
      // Undo shows the inverses in order: the last write's first, so the first write's old state wins.
      const inverse = [...run].reverse().flatMap((h) => h.inverse)
      return { run, ops, pending, inverse }
    })
    // Swap the parts for the joined writes in one step, keeping their place.
    const parts = new Set(held.map((h) => h.pending))
    this.store.set(this.cacheAtom, (state) => {
      const rest = state.pending.filter((p) => !parts.has(p))
      return { ...state, pending: [...rest, ...joined.map((j) => j.pending)] }
    })
    for (const { run, ops, pending, inverse } of joined) {
      const first = run[0]!
      const sent = this.track(this.send(ops, undefined, first.author, first.timestamp, { pending, inverse }))
      for (const h of run) sent.then(h.resolve, h.reject)
    }
  }

  private track<T>(promise: Promise<T>): Promise<T> {
    this.inflight.add(promise)
    const forget = () => this.inflight.delete(promise)
    promise.then(forget, forget)
    this.syncUndo()
    return promise
  }

  private syncUndo() {
    this.store.set(this.undoAtom, { undo: this.done.length, redo: this.undone.length })
  }

  /**
   * Show `batch` at once and send it. `wire` gives the ops to send, when they
   * differ from the ones shown (a redo's links, fixed at the server's time).
   */
  private async send(
    batch: Op[],
    wire: () => Promise<Op[]> = async () => batch,
    author: string = this.author,
    timestamp?: number,
    /** A write `batch` held: already in `pending`, with its inverse taken before it was shown. */
    shown?: { pending: PendingWrite; inverse: Op[] },
  ): Promise<WriteResult> {
    const pending: PendingWrite = shown?.pending ?? { id: ++this.pendingId, ops: batch, timestamp: timestamp ?? Date.now(), author, branch: this.branch }
    const drop = (state: CacheState) => state.pending.filter((p) => p !== pending)
    const inverse = shown?.inverse ?? inverseOf(this.view(), batch)
    if (!shown) this.store.set(this.cacheAtom, (state) => ({ ...state, pending: [...state.pending, pending] }))
    // After the undos already asked for: they must reach the server first. With
    // `ordered`, after the writes already sent too.
    const before = this.ordered ? Promise.all([this.undoing, this.sending]) : this.undoing
    const parts = before.then(async () => {
      const out: Sent[] = []
      // A big write goes as several batches, in order.
      for (const ops of splitOps(await wire(), this.maxBytes)) {
        const result = await this.client.write({ branch: this.branch, author, ops, ...(timestamp !== undefined && { timestamp }) })
        out.push({ ...result, ops: ops.length })
      }
      return out
    })
    if (this.ordered) this.sending = parts.catch(() => undefined)
    const sent = parts.then((all) => joinResults(all.map(({ ops: _, ...result }) => result)))
    const entry: Batch = { ops: batch, author, inverse, at: Date.now(), sent, parts }
    // Undoable at once: an undo before the server answers waits for the answer.
    this.prune()
    this.done.push(entry)
    this.syncUndo()
    const forget = () => {
      const at = this.done.indexOf(entry)
      if (at >= 0) this.done.splice(at, 1)
      this.syncUndo()
    }
    let result: WriteResult
    try {
      result = await sent
    } catch (error) {
      forget()
      this.store.set(this.cacheAtom, (state) => ({ ...state, pending: drop(state) }))
      this.fail(error)
      throw error
    }
    // No events of its own (the server wrote it some other way): nothing to undo.
    if (result.first_seq > result.last_seq) forget()
    if (this.readsBack) await this.readBack(batch, () => drop, pending.timestamp)
    else this.settle(batch, drop, author, await parts)
    return result
  }

  /** Forget the batches that undo can no longer reach (older than the server's undo window). */
  private prune() {
    const now = Date.now()
    const fresh = (b: Batch) => now - b.at < UNDO_WINDOW_MS
    if (this.done.length > 0 && !fresh(this.done[0]!)) this.done = this.done.filter(fresh)
  }

  /** A landed write, with no read back: its ops go into the confirmed cache at the server's time. */
  private settle(batch: Op[], drop: (state: CacheState) => readonly PendingWrite[], author: string, parts: Sent[]) {
    const since = ++this.writes
    for (const id of entitiesOf(batch)) this.stamps.set(id, since)
    this.preloads.clear()
    this.store.set(this.cacheAtom, (state) => {
      let base: ReadonlyMap<EntityId, EntityRecord> = state.base
      let at = 0
      for (const part of parts) {
        const ops = batch.slice(at, at + part.ops)
        at += part.ops
        // One event per op, in order; unless middleware changed the batch, when they can't be matched.
        const matched = part.last_seq - part.first_seq + 1 === ops.length
        const eventOf = (i: number): EventRef | null =>
          matched ? { branch: this.branch, seq: part.first_seq + i, timestamp: part.timestamp, author } : null
        base = applyOps(base, ops, part.timestamp, eventOf)
      }
      return { base, pending: drop(state) }
    })
  }

  /**
   * After the server changed the entities of `batch`: read them again and
   * merge them in, applying `update` to the pending list in the same step.
   */
  private async readBack(
    batch: Op[],
    update: () => (state: CacheState) => readonly PendingWrite[],
    timestamp?: number,
  ) {
    // Loads that started before now may hold the old state of these entities.
    const since = ++this.writes
    const ids = entitiesOf(batch)
    for (const id of ids) this.stamps.set(id, since)
    this.preloads.clear()
    const drop = update()
    // Read back what the server made of it (middleware may have changed it),
    // then swap the guess for the answer in one update, so nothing flickers.
    try {
      const pairs = this.knownGroups(ids, batch)
      const [values, links] = await Promise.all([
        this.client.values(this.branch, ids),
        pairs.length > 0 ? this.client.links(this.branch, ids, pairs) : undefined,
      ])
      const skip = (id: EntityId) => (this.stamps.get(id) ?? 0) > since
      this.store.set(this.cacheAtom, (state) => ({
        base: mergeLoaded(state.base, { values, links }, skip),
        pending: drop(state),
      }))
    } catch (error) {
      // The write is in; keep the guess as the cache's state.
      this.store.set(this.cacheAtom, (state) => ({
        base: timestamp === undefined ? state.base : applyOps(state.base, batch, timestamp),
        pending: drop(state),
      }))
      this.fail(error)
    }
  }

  /** The link groups worth reading back after a write: the ones it touched and the ones loaded. */
  private knownGroups(ids: EntityId[], ops: Op[]): LinkPair[] {
    const keys = new Set<GroupKey>()
    for (const set of groupsOf(ops).values()) for (const key of set) keys.add(key)
    const base = this.store.get(this.cacheAtom).base
    for (const id of ids) for (const key of Object.keys(base.get(id)?.links ?? {})) keys.add(key)
    return [...keys].map((key) => {
      const [linkType, direction] = key.split('\u0000') as [string, Direction]
      return [linkType, direction] as const
    })
  }

  /**
   * Undo this client's newest batch. It is optimistic: the views show what the
   * batch replaced (as the cache knew it when the batch was written) at once,
   * and `redo` can send it again at once. Then, after the writes before it,
   * the server removes that batch, named by its first seq, so a newer batch of
   * the same author from elsewhere is never removed instead. If the server
   * refuses, the batch shows again and the promise rejects. `null`: nothing to
   * undo (none, too old, or a write that never landed).
   */
  undo(options: { author?: string } = {}): Promise<UndoOutcome | null> {
    const author = options.author ?? this.author
    let index = this.done.length - 1
    while (index >= 0 && this.done[index]!.author !== author) index--
    const entry = this.done[index]
    // The server would refuse it; don't show an undo that cannot happen.
    if (!entry || Date.now() - entry.at >= UNDO_WINDOW_MS) return Promise.resolve(null)
    this.done.splice(index, 1)
    this.undone.push(entry)
    this.syncUndo()
    const overlay: PendingWrite = { id: ++this.pendingId, ops: entry.inverse, timestamp: Date.now() }
    const drop = (state: CacheState) => state.pending.filter((p) => p !== overlay)
    this.store.set(this.cacheAtom, (state) => ({ ...state, pending: [...state.pending, overlay] }))
    const unshow = () => this.store.set(this.cacheAtom, (state) => ({ ...state, pending: drop(state) }))
    const notUndone = () => {
      const at = this.undone.indexOf(entry)
      if (at >= 0) this.undone.splice(at, 1)
      this.syncUndo()
    }
    const before = [...this.inflight]
    const run = this.undoing.then(async () => {
      let parts: WriteResult[]
      try {
        parts = (await entry.parts).filter((r) => r.first_seq <= r.last_seq)
      } catch {
        // It never landed; its own failure already took it off the views.
        notUndone()
        unshow()
        return null
      }
      if (parts.length === 0) {
        notUndone()
        unshow()
        return null
      }
      await Promise.allSettled(before)
      let outcome: UndoOutcome | null = null
      try {
        // A split write: its batches, newest first (egdb undoes only an author's newest).
        for (const part of [...parts].reverse()) {
          const one = await this.client.undo(this.branch, entry.author, part.first_seq)
          if (!one) {
            if (outcome) throw new Error('Only part of a split write could be undone')
            break
          }
          outcome = outcome
            ? {
                removed: [Math.min(outcome.removed[0], one.removed[0]), Math.max(outcome.removed[1], one.removed[1])],
                events: outcome.events + one.events,
                restored: outcome.restored + one.restored,
              }
            : one
        }
      } catch (error) {
        if (outcome) {
          // Some of it is off the server: read back what is there now.
          notUndone()
          await this.readBack(entry.ops, () => drop)
          this.fail(error)
          throw error
        }
        notUndone()
        unshow()
        // Back in its place among the batches undo can reach.
        const at = this.done.findIndex((d) => d.at > entry.at)
        this.done.splice(at < 0 ? this.done.length : at, 0, entry)
        this.syncUndo()
        this.fail(error)
        throw error
      }
      if (!outcome) {
        // Too old for the server after all: nothing changed.
        notUndone()
        unshow()
        return null
      }
      await this.readBack(entry.ops, () => drop)
      return outcome
    })
    this.undoing = run.catch(() => undefined)
    return run
  }

  /**
   * Send the newest undone batch again, as a new write (optimistic, like any
   * write). Its `timestamp` links keep the sort the server gave them, so they
   * go back to their places.
   */
  redo(): Promise<WriteResult> | undefined {
    const entry = this.undone.pop()
    if (!entry) return undefined
    this.syncUndo()
    const sent = this.send(
      pinTimestamps(entry.ops, entry.at),
      async () => pinTimestamps(entry.ops, (await entry.sent).timestamp),
      entry.author,
    )
    // Refused: it can be redone again later.
    sent.catch(() => {
      this.undone.push(entry)
      this.syncUndo()
    })
    return this.track(sent)
  }

  /** Forget what preloads have done and read every cached entity again. */
  async refresh() {
    this.preloads.clear()
    const since = ++this.writes
    const base = this.store.get(this.cacheAtom).base
    const ids = [...base.keys()]
    for (const id of ids) this.stamps.set(id, since)
    const keys = new Set<GroupKey>()
    for (const record of base.values()) for (const key of Object.keys(record.links)) keys.add(key)
    const pairs = [...keys].map((key) => key.split('\u0000') as unknown as LinkPair)
    if (ids.length === 0) return
    try {
      const [values, links] = await Promise.all([
        this.client.values(this.branch, ids),
        pairs.length > 0 ? this.client.links(this.branch, ids, pairs) : undefined,
      ])
      this.merge({ values, links }, since)
      this.store.set(this.findsAtom, new Map())
    } catch (error) {
      this.fail(error)
    }
  }

  // --- the change feed ---------------------------------------------------------

  /**
   * Follow the branch's change feed: hold `/head` open past the last seq seen, then read the value and link events
   * after it, and apply each to what is loaded (values of loaded entities, loaded link groups), so writes from
   * elsewhere show with no reads. Events on what is not loaded are passed over: a later load brings them. Entities
   * it changes count as written (`writtenSince`), so cached finds re-check them and older loads in flight don't undo
   * them. A head behind the cursor (an undo) reads everything held again. Network errors retry, backing off.
   * Answers how to stop.
   */
  follow(options: { wait?: number; limit?: number; loadNew?: readonly LinkPair[] } = {}): () => void {
    let stopped = false
    const wait = options.wait ?? 25_000
    const limit = options.limit ?? 1000
    const run = async () => {
      let failures = 0
      let cursor = this.store.get(this.headAtom)
      while (!stopped) {
        try {
          if (cursor === null) {
            cursor = await this.client.head(this.branch)
            this.store.set(this.headAtom, cursor)
            continue
          }
          const head = await this.client.head(this.branch, cursor, wait)
          if (stopped) return
          failures = 0
          if (head < cursor) {
            cursor = head
            await this.refresh()
          } else if (head > cursor) {
            const events = await this.changesAfter(cursor, head, limit)
            if (stopped) return
            const since = ++this.writes
            this.preloads.clear()
            let fresh: EntityId[] = []
            this.store.set(this.cacheAtom, (state) => {
              const { base, touched } = applyChanges(state.base, events)
              for (const id of touched) this.stamps.set(id, since)
              if (options.loadNew) {
                // Values of entities not loaded: load them whole (a new entity,
                // made elsewhere). The stamp makes older loads of them stand down.
                const unknown = new Set<EntityId>()
                for (const e of events) if (e.kind === 'value' && !base.get(e.entity)?.values) unknown.add(e.entity)
                for (const id of unknown) this.stamps.set(id, since)
                fresh = [...unknown]
              }
              return { ...state, base }
            })
            if (fresh.length > 0) void this.load(fresh, options.loadNew ?? [])
            cursor = head
          }
          this.store.set(this.headAtom, cursor)
        } catch (error) {
          if (stopped) return
          failures++
          if (failures === 1) this.fail(error)
          await new Promise((r) => setTimeout(r, [1000, 2000, 5000, 10_000][Math.min(failures - 1, 3)]))
        }
      }
    }
    void run()
    return () => {
      stopped = true
    }
  }

  /** The branch's own value and link events in (after, upTo], in seq order. */
  private async changesAfter(after: number, upTo: number, limit: number): Promise<Change[]> {
    const scope = { ranges: [{ branch: this.branch, min: after + 1, max: upTo }] }
    const read = async <T extends Change>(page: (after: EventCursor | null) => Promise<EventPage<T>>) => {
      const out: T[] = []
      let cursor: EventCursor | null = null
      do {
        const p: EventPage<T> = await page(cursor)
        out.push(...p.events)
        cursor = p.next
      } while (cursor)
      return out
    }
    const [values, links] = await Promise.all([
      read((a) => this.client.valueEvents(scope, { limit, after: a })),
      read((a) => this.client.linkEvents(scope, { limit, after: a })),
    ])
    return [...values, ...links].sort((a, b) => a.event.seq - b.event.seq)
  }

  // --- find --------------------------------------------------------------------

  /** The write counter now: a find compares it with the stamps to find local changes. */
  get counter(): number {
    return this.writes
  }

  /** Entities written since counter `since`, confirmed or pending. */
  writtenSince(since: number): Set<EntityId> {
    const out = new Set<EntityId>()
    for (const [id, stamp] of this.stamps) if (stamp > since) out.add(id)
    for (const pending of this.store.get(this.cacheAtom).pending) for (const id of entitiesOf(pending.ops)) out.add(id)
    return out
  }

  /** Make sure the find query `key` has at least `want` rows, or has them all. */
  async findMore(key: string, filter: Filter, options: FindQueryOptions, want: number) {
    for (;;) {
      const state = this.store.get(this.findsAtom).get(key)
      if (state && (state.loading || state.done || state.ids.length >= want || state.error)) return
      const since = state?.since ?? this.writes
      const update = (patch: Partial<FindState>) =>
        this.store.set(this.findsAtom, (all) => {
          const next = new Map(all)
          const now = next.get(key) ?? { ids: [], next: null, done: false, loading: false, since }
          next.set(key, { ...now, ...patch })
          return next
        })
      update({ loading: true })
      try {
        const page = await this.findPage(filter, state?.next ?? null, options.pageSize ?? 200)
        update({
          ids: [...(state?.ids ?? []), ...page.ids],
          next: page.next,
          done: page.next === null,
          loading: false,
        })
      } catch (error) {
        update({ loading: false, error })
        this.fail(error)
        return
      }
    }
  }

  /** Drop a find query's results, so that the next read asks the server again. */
  resetFind(key: string) {
    this.store.set(this.findsAtom, (all) => {
      const next = new Map(all)
      next.delete(key)
      return next
    })
  }
}

export interface FindQueryOptions {
  /** Entities per request to the server. Default 200. */
  pageSize?: number
}

/**
 * A preload's first frontier: `from`'s last entity, then, from the bottom of
 * the path up, the siblings after (before, backward, nearest first) each
 * entity on it, as the cache knows them; at most `width`.
 */
function frontierOf(view: EntityView, root: Path, query: WalkQuery, from: Path, direction: 'forward' | 'backward', width: number): EntityId[] {
  const stepper = new TreeStepper(view, root, query)
  const out = [from[from.length - 1]!]
  for (let i = from.length - 1; i >= root.length && out.length < width; i--) {
    const kids = stepper.children(from.slice(0, i)).kids
    const at = kids.indexOf(from[i]!)
    if (at < 0) continue
    out.push(...(direction === 'forward' ? kids.slice(at + 1) : kids.slice(0, at).reverse()))
  }
  return out.slice(0, width)
}

/**
 * What the server's `find` can narrow `filter` to: entities with an event
 * setting one of these keys to one of its options (any value for none). Only
 * equality and presence narrow; `{}` reads every entity. Always a superset of
 * the matches: the filter itself is checked after.
 */
export function findQueryOf(filter: Filter): FindQuery {
  return { values: narrow(filter) ?? {} }
}

function narrow(filter: Filter): Record<string, Value[]> | null {
  if ('eq' in filter) return filter.eq.value === null ? null : { [filter.eq.key]: [filter.eq.value] }
  if ('in' in filter) return filter.in.values.includes(null) ? null : { [filter.in.key]: [...filter.in.values] }
  if ('not_null' in filter) return { [filter.not_null.key]: [] }
  for (const op of ['lt', 'le', 'gt', 'ge', 'contains', 'contains_ignore_case', 'prefix'] as const) {
    if (op in filter) return { [(filter as unknown as Record<typeof op, { key: string }>)[op].key]: [] }
  }
  if ('and' in filter) {
    // Any one part narrows; the one with fewest options is likely the rarest.
    const parts = filter.and.map(narrow).filter((p): p is Record<string, Value[]> => p !== null)
    const size = (p: Record<string, Value[]>) => {
      const all = Object.values(p)
      return all.some((o) => o.length === 0) ? Infinity : all.reduce((n, o) => n + o.length, 0)
    }
    return parts.sort((a, b) => size(a) - size(b))[0] ?? null
  }
  if ('or' in filter) {
    const out: Record<string, Value[]> = {}
    for (const part of filter.or) {
      const p = narrow(part)
      if (p === null) return null
      for (const [key, options] of Object.entries(p)) {
        const had = out[key]
        out[key] = had === undefined ? [...options] : had.length === 0 || options.length === 0 ? [] : [...had, ...options]
      }
    }
    return out
  }
  return null
}

/** The link groups a filter's `has_link`s read. */
function hasLinksOf(filter: Filter): LinkPair[] {
  if ('has_link' in filter) return [[filter.has_link.link_type, filter.has_link.direction]]
  if ('and' in filter) return filter.and.flatMap(hasLinksOf)
  if ('or' in filter) return filter.or.flatMap(hasLinksOf)
  if ('not' in filter) return hasLinksOf(filter.not)
  return []
}

/** A stable key for a walk query: the same query gives the same key. */
export function queryKey(query: WalkQuery): string {
  return stableJson([
    query.follow,
    query.descend ?? null,
    query.include ?? null,
    (query.collapsed ?? []).map(pathKey).sort(),
    ...(query.includeAncestors ? [true] : []),
  ])
}

/** JSON with object keys sorted, so that equal values give equal strings. */
/** Per `base` (the cache's confirmed part, replaced on every change): per key, the entities by value. */
const valueIndexes = new WeakMap<ReadonlyMap<EntityId, EntityRecord>, Map<string, Map<string, EntityId[]>>>()

/** The entities of `base` whose value of `key` is one of `values` (deep equality, as `eq`). */
function lookup(base: ReadonlyMap<EntityId, EntityRecord>, key: string, values: readonly Value[]): EntityId[] {
  let byKey = valueIndexes.get(base)
  if (!byKey) valueIndexes.set(base, (byKey = new Map()))
  let index = byKey.get(key)
  if (!index) {
    // Built once per key for each `base`: a scan, then each lookup is a get.
    index = new Map()
    for (const [id, record] of base) {
      const value = record.values?.[key]
      if (value === undefined || value === null) continue
      const k = indexKey(value)
      const list = index.get(k)
      if (list) list.push(id)
      else index.set(k, [id])
    }
    byKey.set(key, index)
  }
  return values.flatMap((v) => index!.get(indexKey(v)) ?? [])
}

/** A value as an index key: cheap for text, numbers and booleans; JSON with sorted keys otherwise. */
function indexKey(value: Value): string {
  switch (typeof value) {
    case 'string':
      return 's' + value
    case 'number':
      return 'n' + value
    case 'boolean':
      return value ? 'T' : 'F'
    default:
      return 'j' + stableJson(value)
  }
}

/**
 * The entities of `base` that may match `filter`, from a value index, when the filter pins a key to
 * some values (`eq`, `in`, or such a part of an `and`); `null` when it doesn't.
 */
function candidatesOf(base: ReadonlyMap<EntityId, EntityRecord>, filter: Filter): EntityId[] | null {
  if ('eq' in filter) return filter.eq.value === null ? null : lookup(base, filter.eq.key, [filter.eq.value])
  if ('in' in filter) return filter.in.values.some((v) => v === null) ? null : lookup(base, filter.in.key, filter.in.values)
  if ('and' in filter) {
    for (const part of filter.and) {
      const found = candidatesOf(base, part)
      if (found) return found
    }
  }
  return null
}

export function stableJson(value: unknown): string {
  return JSON.stringify(value, (_, v) =>
    v && typeof v === 'object' && !Array.isArray(v)
      ? Object.fromEntries(Object.entries(v).sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0)))
      : v,
  )
}

/** Ops in runs of at most about `maxBytes` of JSON each (a bigger op goes alone), in order. */
export function splitOps(ops: readonly Op[], maxBytes: number): Op[][] {
  const encoder = new TextEncoder()
  const out: Op[][] = []
  let run: Op[] = []
  let bytes = 0
  for (const op of ops) {
    const size = encoder.encode(JSON.stringify(op)).length
    if (run.length > 0 && bytes + size > maxBytes) {
      out.push(run)
      run = []
      bytes = 0
    }
    run.push(op)
    bytes += size
  }
  if (run.length > 0 || out.length === 0) out.push(run)
  return out
}

/** One answer for a write sent as several batches: from the first seq written to the last. */
function joinResults(parts: WriteResult[]): WriteResult {
  const landed = parts.filter((r) => r.first_seq <= r.last_seq)
  if (landed.length === 0) return parts[parts.length - 1]!
  return { ...landed[0]!, last_seq: landed[landed.length - 1]!.last_seq }
}

/** `items` in runs of `size`. */
function chunks<T>(items: readonly T[], size: number): T[][] {
  const out: T[][] = []
  for (let i = 0; i < items.length; i += size) out.push(items.slice(i, i + size))
  return out
}

