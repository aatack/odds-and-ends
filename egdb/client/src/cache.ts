// The entity cache as plain data: what the browser knows of each entity, and
// the pure functions that change it. `Egdb` (store.ts) keeps one of these in a
// Jotai atom.
//
// The cache has two parts:
//
// - `base`: what the server said, entity by entity.
// - `pending`: writes sent to the server and not yet confirmed.
//
// Reads go through a view: `base` with the pending writes applied on top. A
// write therefore shows at once, and a write that the server refuses goes away
// again with no extra work: its entry leaves `pending`.

import { matches } from './filter.js'
import type {
  Change,
  Direction,
  EntityId,
  EventRef,
  Filter,
  Follow,
  FollowRule,
  LinkGroup,
  Op,
  Values,
  WalkCache,
} from './types.js'

export const TYPE_KEY = 'type'

/** A link group's key in `EntityRecord.links`: link type and direction. */
export type GroupKey = string

export function groupKey(linkType: string, direction: Direction): GroupKey {
  return `${linkType}\u0000${direction}`
}

/** A link as the cache keeps it. `event` is null while a local write is unconfirmed. */
export interface CachedLink {
  source: EntityId
  destination: EntityId
  link_type: string
  sort: number
  event: EventRef | null
}

export interface EntityRecord {
  readonly id: EntityId
  /** All non-null values; `undefined` while they are not loaded. */
  readonly values?: Values
  /** The link groups that are loaded, sorted. An absent group is not loaded. */
  readonly links: Readonly<Record<GroupKey, readonly CachedLink[]>>
  /**
   * Made by a local write to an entity that the cache did not know: a new
   * entity, as far as the browser can tell. Its absent link groups count as
   * empty rather than not loaded.
   */
  readonly local?: boolean
}

export interface PendingWrite {
  readonly id: number
  readonly ops: readonly Op[]
  /** The local clock when the write was made: the sort of `timestamp` links. */
  readonly timestamp: number
}

export interface CacheState {
  readonly base: ReadonlyMap<EntityId, EntityRecord>
  readonly pending: readonly PendingWrite[]
}

export const emptyCache: CacheState = { base: new Map(), pending: [] }

/** A read-only view of the cache: `base` with the pending writes on top. */
export interface EntityView {
  get(id: EntityId): EntityRecord | undefined
}

export function viewOf(state: CacheState): EntityView {
  if (state.pending.length === 0) return state.base
  const overlay = new Map<EntityId, EntityRecord>()
  const read = (id: EntityId) => overlay.get(id) ?? state.base.get(id)
  for (const write of state.pending) {
    for (const op of write.ops) applyOp(read, (r) => overlay.set(r.id, r), op, write.timestamp)
  }
  return { get: read }
}

/** Whether a record's entity is visible through links: it has a type. */
export function isTyped(values: Values): boolean {
  return values[TYPE_KEY] !== undefined && values[TYPE_KEY] !== null
}

/** The entities that a batch of ops writes to. */
export function entitiesOf(ops: readonly Op[]): EntityId[] {
  const ids = new Set<EntityId>()
  for (const op of ops) {
    if ('set' in op) ids.add(op.set.entity)
    else {
      ids.add(op.link.source)
      ids.add(op.link.destination)
    }
  }
  return [...ids]
}

/** The link groups that a batch of ops writes to, per entity. */
export function groupsOf(ops: readonly Op[]): Map<EntityId, Set<GroupKey>> {
  const out = new Map<EntityId, Set<GroupKey>>()
  const add = (id: EntityId, key: GroupKey) => {
    if (!out.has(id)) out.set(id, new Set())
    out.get(id)!.add(key)
  }
  for (const op of ops) {
    if ('link' in op) {
      add(op.link.source, groupKey(op.link.link_type, 'outbound'))
      add(op.link.destination, groupKey(op.link.link_type, 'inbound'))
    }
  }
  return out
}

function blank(id: EntityId): EntityRecord {
  return { id, values: {}, links: {}, local: true }
}

/**
 * Apply one op to the records that `read` gives, passing each changed record
 * to `write`. This is the optimistic half of a write: it does what the server
 * will do, as far as the cache can know it.
 */
export function applyOp(
  read: (id: EntityId) => EntityRecord | undefined,
  write: (record: EntityRecord) => void,
  op: Op,
  now: number,
): void {
  if ('set' in op) {
    const { entity, key, value } = op.set
    const record = read(entity) ?? blank(entity)
    // Values that are not loaded stay so: one key is not all of them.
    if (!record.values) return
    const values = { ...record.values }
    if (value === null) delete values[key]
    else values[key] = value
    write({ ...record, values })
    return
  }
  const { source, destination, link_type, sort = 'timestamp' } = op.link
  const key = sort === 'removed' ? null : sort === 'timestamp' ? now : sort.explicit
  const link: CachedLink = { source, destination, link_type, sort: key ?? 0, event: null }
  for (const [id, direction, other] of [
    [source, 'outbound', destination],
    [destination, 'inbound', source],
  ] as const) {
    // An entity the cache does not know, or a group it has not loaded: a
    // later load brings the server's version.
    const record = read(id)
    if (!record) continue
    const group = groupKey(link_type, direction)
    const links = record.links[group] ?? (record.local ? [] : undefined)
    if (!links) continue
    const rest = links.filter((l) => otherEnd(l, direction) !== other)
    const next = key === null ? rest : sortLinks([...rest, link], direction)
    write({ ...record, links: { ...record.links, [group]: next } })
  }
}

export function otherEnd(link: CachedLink, direction: Direction): EntityId {
  return direction === 'outbound' ? link.destination : link.source
}

/** The server's link order: ascending sort key, then the other entity's ID. */
export function sortLinks(links: CachedLink[], direction: Direction): CachedLink[] {
  return links.sort((a, b) => {
    if (a.sort !== b.sort) return a.sort - b.sort
    const x = otherEnd(a, direction)
    const y = otherEnd(b, direction)
    return x < y ? -1 : x > y ? 1 : 0
  })
}

/**
 * Ops that put back what `ops` replace, as far as `view` knows it: the
 * optimistic half of an undo. A value goes back to what it was (null if it was
 * absent); a link goes back to its sort key, or is removed if it was not there.
 * A target the view has not loaded is left out: the read after the undo brings
 * the server's state. Take it before the batch is applied.
 */
export function inverseOf(view: EntityView, ops: readonly Op[]): Op[] {
  const seen = new Set<string>()
  const out: Op[] = []
  for (const op of ops) {
    if ('set' in op) {
      const { entity, key } = op.set
      const target = JSON.stringify(['v', entity, key])
      if (seen.has(target)) continue
      seen.add(target)
      const record = view.get(entity)
      // An entity the cache does not know is new as far as the write shows it.
      if (record && !record.values) continue
      out.push({ set: { entity, key, value: record?.values?.[key] ?? null } })
      continue
    }
    const { source, destination, link_type } = op.link
    const target = JSON.stringify(['l', source, destination, link_type])
    if (seen.has(target)) continue
    seen.add(target)
    let known = false
    let sort: number | null = null
    for (const [id, direction, other] of [
      [source, 'outbound', destination],
      [destination, 'inbound', source],
    ] as const) {
      const record = view.get(id)
      const links = record?.links[groupKey(link_type, direction)] ?? (record?.local ? [] : undefined)
      if (!links) continue
      known = true
      const link = links.find((l) => otherEnd(l, direction) === other)
      if (link) sort = link.sort
      break
    }
    if (!known) continue
    out.push({ link: { source, destination, link_type, sort: sort === null ? 'removed' : { explicit: sort } } })
  }
  return out
}

/**
 * The same ops with each `timestamp` sort fixed at `timestamp`, so that a
 * batch sent again puts its links back where they were, not at the end.
 */
export function pinTimestamps(ops: readonly Op[], timestamp: number): Op[] {
  return ops.map((op) =>
    'link' in op && (op.link.sort ?? 'timestamp') === 'timestamp'
      ? { link: { ...op.link, sort: { explicit: timestamp } } }
      : op,
  )
}

/** Apply a batch of ops to `base` directly (used when a write is confirmed but cannot be read back). */
export function applyOps(base: ReadonlyMap<EntityId, EntityRecord>, ops: readonly Op[], now: number) {
  const next = new Map(base)
  for (const op of ops) applyOp((id) => next.get(id), (r) => next.set(r.id, r), op, now)
  return next
}

/**
 * Apply events from the change feed to `base`: only to what is loaded. A value
 * lands on an entity whose values are loaded; a link, on each end whose group
 * is loaded. Answers the new base and the entities it changed.
 */
export function applyChanges(
  base: ReadonlyMap<EntityId, EntityRecord>,
  changes: readonly Change[],
): { base: Map<EntityId, EntityRecord>; touched: Set<EntityId> } {
  const next = new Map(base)
  const touched = new Set<EntityId>()
  for (const change of changes) {
    if (change.kind === 'value') {
      const record = next.get(change.entity)
      if (!record?.values) continue
      const values = { ...record.values }
      if (change.value === null) delete values[change.key]
      else values[change.key] = change.value
      next.set(record.id, { ...record, values })
      touched.add(record.id)
      continue
    }
    const { source, destination, link_type, sort, event } = change
    for (const [id, direction, other] of [
      [source, 'outbound', destination],
      [destination, 'inbound', source],
    ] as const) {
      const record = next.get(id)
      const group = groupKey(link_type, direction)
      const links = record?.links[group]
      if (!record || !links) continue
      const rest = links.filter((l) => otherEnd(l, direction) !== other)
      // The server shows a link only to an entity with a type: one known to have none stays out.
      const far = next.get(other)?.values
      const hidden = far !== undefined && !isTyped(far)
      const kept = sort === null || hidden ? rest : sortLinks([...rest, { source, destination, link_type, sort, event }], direction)
      next.set(id, { ...record, links: { ...record.links, [group]: kept } })
      touched.add(id)
    }
  }
  return { base: next, touched }
}

// --- merging what the server says ------------------------------------------

/** What a load brings: values and link groups per entity, either part optional. */
export interface Loaded {
  values?: Record<EntityId, Values>
  links?: Record<EntityId, readonly LinkGroup[]>
}

export function loadedFromWalk(cache: WalkCache): Loaded {
  const values: Record<EntityId, Values> = {}
  for (const [id, node] of Object.entries(cache.nodes)) values[id] = node.values
  return { values, links: cache.links }
}

/**
 * Merge a load into `base`. `skip(id)` leaves an entity out: one that a write
 * changed after the load started, so that an old answer cannot hide it.
 */
export function mergeLoaded(
  base: ReadonlyMap<EntityId, EntityRecord>,
  loaded: Loaded,
  skip: (id: EntityId) => boolean = () => false,
): Map<EntityId, EntityRecord> {
  const next = new Map(base)
  for (const [id, values] of Object.entries(loaded.values ?? {})) {
    if (skip(id)) continue
    const record = next.get(id)
    next.set(id, { id, values, links: record?.links ?? {} })
  }
  for (const [id, groups] of Object.entries(loaded.links ?? {})) {
    if (skip(id)) continue
    const record = next.get(id) ?? { id, links: {} }
    const links = { ...record.links }
    for (const group of groups) {
      links[groupKey(group.link_type, group.direction)] = group.links
    }
    next.set(id, { ...record, links, local: undefined })
  }
  return next
}

// --- reading -----------------------------------------------------------------

/** The follow key whose rules apply to every typed entity, after those of its own type. */
export const WILDCARD = '*'

/**
 * The follow rules of an entity, from its type: its own type's, then the
 * `WILDCARD` ones. An untyped entity follows nothing.
 */
export function rulesOf(follow: Follow, values: Values): readonly FollowRule[] {
  const type = values[TYPE_KEY]
  if (type === undefined || type === null) return []
  const wild = follow[WILDCARD] ?? []
  if (typeof type !== 'string' || type === WILDCARD) return wild
  const own = follow[type] ?? []
  return wild.length === 0 ? own : own.length === 0 ? wild : [...own, ...wild]
}

/** Whether a node passes an optional filter. */
export function passes(filter: Filter | undefined, id: EntityId, values: Values): boolean {
  return !filter || matches(filter, id, values)
}
