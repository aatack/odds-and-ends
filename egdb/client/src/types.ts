// The JSON shapes of the egdb HTTP API (see API.md in the crate). Names follow
// the wire format, so they are snake_case where the server's are.

/** A stored value. `null` in a write clears the key; reads never return it. */
export type Value = null | boolean | number | string | Json[] | { [key: string]: Json }
export type Json = null | boolean | number | string | Json[] | { [key: string]: Json }

/** All the (non-null) values of one entity. */
export type Values = Record<string, Value>

export type BranchId = string
export type EntityId = string

/** A path through the graph: the first ID is the start, the last is the node. */
export type Path = readonly EntityId[]

export type Direction = 'outbound' | 'inbound'

/** `[link_type, direction]`. */
export type LinkPair = readonly [linkType: string, direction: Direction]

/** `[link_type, direction]`: follow these links, to entities of any type. */
export type FollowRule = readonly [linkType: string, direction: Direction]

/**
 * Which links a walk follows out of an entity, keyed by that entity's `type`.
 * The rules under `'*'` apply to every entity, typed or not, after its own type's.
 */
export type Follow = Readonly<Record<string, readonly FollowRule[]>>

/** How a link sorts: by the time it was written (default), by a number, or removed. */
export type Sort = 'timestamp' | { explicit: number } | 'removed'

export interface EventRef {
  branch: BranchId
  seq: number
  timestamp: number
  author: string
}

/** What a read covers: a branch now, a branch at a time (Unix ms), or explicit ranges (later wins). */
export type Scope = { branch: BranchId; at?: number } | { ranges: Range[] }

export interface Range {
  branch: BranchId
  min?: number
  max?: number
}

/** One value event; `value` null is a clear. */
export interface ValueChange {
  kind: 'value'
  entity: EntityId
  key: string
  value: Value
  event: EventRef
}

/** One link event; `sort` null is a removal. */
export interface LinkChange {
  kind: 'link'
  source: EntityId
  destination: EntityId
  link_type: string
  sort: number | null
  event: EventRef
}

export type Change = ValueChange | LinkChange

/** `seq`: by range, then seq; `seq_desc`: the reverse; `entity`: by entity (links: the source), whole entities a page. */
export type EventOrder = 'seq' | 'seq_desc' | 'entity'

/** Where a page of events ends: pass it back as `after`. */
export type EventCursor = { range: number; seq: number } | { entity: EntityId }

interface EventQuery {
  /** At least 1. */
  limit: number
  order?: EventOrder
  after?: EventCursor | null
  /** Only the newest event per target in each range. */
  latest?: boolean
  authors?: string[]
}

export interface ValueEventsQuery extends EventQuery {
  entities?: EntityId[]
  keys?: string[]
  /** Exact matches. */
  values?: Value[]
}

export interface LinkEventsQuery extends EventQuery {
  sources?: EntityId[]
  destinations?: EntityId[]
  link_types?: string[]
}

export interface EventPage<T> {
  events: T[]
  next: EventCursor | null
}

export interface Link {
  source: EntityId
  destination: EntityId
  link_type: string
  sort: number
  event: EventRef
}

export interface LinkGroup {
  link_type: string
  direction: Direction
  links: Link[]
}

// --- writes -----------------------------------------------------------------

export type Op =
  | { set: { entity: EntityId; key: string; value: Value } }
  | { link: { source: EntityId; destination: EntityId; link_type: string; sort?: Sort } }

export interface WriteBatch {
  branch: BranchId
  author: string
  timestamp?: number
  ops: Op[]
}

export interface WriteResult {
  branch: BranchId
  first_seq: number
  last_seq: number
  timestamp: number
}

/** How long the server lets a batch be undone (`UNDO_WINDOW_MS` on the server). */
export const UNDO_WINDOW_MS = 5 * 60 * 1000

export interface UndoOutcome {
  removed: [number, number]
  events: number
  restored: number
}

// --- find -------------------------------------------------------------------

export type Filter =
  | { eq: { key: string; value: Value } }
  | { ne: { key: string; value: Value } }
  | { lt: { key: string; value: number | string } }
  | { le: { key: string; value: number | string } }
  | { gt: { key: string; value: number | string } }
  | { ge: { key: string; value: number | string } }
  | { contains: { key: string; value: string } }
  | { contains_ignore_case: { key: string; value: string } }
  | { prefix: { key: string; value: string } }
  | { in: { key: string; values: Value[] } }
  | { is_null: { key: string } }
  | { not_null: { key: string } }
  | { and: Filter[] }
  | { or: Filter[] }
  | { not: Filter }
  /**
   * At least one live link of this type in this direction, to an entity with
   * a type (a link that `links` returns). Only `find` reads links: a walk's
   * `descend` and `include` refuse it.
   */
  | { has_link: { link_type: string; direction: Direction } }

/**
 * What the server's `find` looks for: entities with an event setting one of the keys to one of its options (any value
 * for empty options). With `confirm`, only current matches of every key.
 */
export interface FindQuery {
  values: Record<string, Value[]>
  authors?: string[]
  confirm?: boolean
}

export interface FindPage {
  ids: EntityId[]
  next: EntityId | null
}

// --- walk -------------------------------------------------------------------

export interface WalkRequest {
  /** The first frontier, in order (cut to `width`). */
  start: EntityId[]
  links: Follow
  /** The most entities expanded a round. */
  width: number
  /** The most rounds. */
  depth: number
  /** Reached but not expanded. */
  collapse?: EntityId[]
  /** The values returned; every key when left out. */
  keys?: string[]
}

/** The values of every entity a walk reached, and the followed links of each it expanded. */
export interface WalkResult {
  values: Record<EntityId, Values>
  links: Record<EntityId, LinkGroup[]>
}

// --- prove ------------------------------------------------------------------

export interface ProveRequest {
  start: EntityId
  target: EntityId
  links: Follow
  max_depth: number
}

// --- branches ---------------------------------------------------------------

export interface SeqRange {
  start: number
  end?: number | null
}

export interface ParentRef {
  branch: BranchId
  range: SeqRange
}

export interface BranchInfo {
  id: BranchId
  /** An older build's label: empty for a branch made now (branches have no names; the id finds one). */
  name: string
  archived: boolean
  head: number
  parents: ParentRef[]
  created_at: number
}

export type ErrorKind =
  | 'invalid'
  | 'rejected'
  | 'unauthorized'
  | 'unknown_branch'
  | 'branch_archived'
  | 'undo_refused'
  | 'schema'
  | 'corrupt'
  | 'internal'
  | 'not_implemented'
