// React hooks over `Egdb`. Each hook reads the cache synchronously and always
// returns something to draw; asking for data that is not there is what starts
// the load. See PARADIGM.md for the walk and its anchor.

import { useAtomValue } from 'jotai/react'
import { createContext, useCallback, useContext, useEffect, useLayoutEffect, useMemo, useRef, useState, type ReactNode } from 'react'
import type { EntityRecord, EntityView } from '../cache.js'
import { localize, rowsOf, type FindRowView } from '../find.js'
import { WalkList, type WalkGap, type WalkListOptions } from '../list.js'
import { op } from '../ops.js'
import { stableJson, queryKey, type CacheUse, type Egdb, type FindQueryOptions } from '../store.js'
import type { Change, EntityId, Filter, Follow, LinkPair, LogFilter, Op, Path, Sort, Value, WriteResult } from '../types.js'
import { computeWindow, countBefore, pathKey, type TreeRow, type WalkQuery } from '../walk.js'

export type { FindRowView } from '../find.js'

const EgdbContext = createContext<Egdb | null>(null)

export function EgdbProvider({ egdb, children }: { egdb: Egdb; children?: ReactNode }) {
  return <EgdbContext.Provider value={egdb}>{children}</EgdbContext.Provider>
}

export function useEgdb(): Egdb {
  const egdb = useContext(EgdbContext)
  if (!egdb) throw new Error('egdb hooks need an <EgdbProvider>')
  return egdb
}

/** The cache as reads see it: confirmed data with pending writes on top. */
export function useEntityView(): EntityView {
  const egdb = useEgdb()
  return useAtomValue(egdb.viewAtom, { store: egdb.store })
}

/** Tells `Egdb.discardUnused` what the calling hook reads, as of its last render. */
function useCacheUse(egdb: Egdb, use: CacheUse) {
  const latest = useRef(use)
  useLayoutEffect(() => {
    latest.current = use
  })
  useEffect(() => egdb.use((view, find) => latest.current(view, find)), [egdb])
}

// --- entities ----------------------------------------------------------------

/**
 * One entity from the cache, loading it if it is not there. `groups` are link
 * groups to load with it.
 */
export function useEntity(id: EntityId, groups: readonly LinkPair[] = []): EntityRecord & { status: 'ready' | 'loading' } {
  const egdb = useEgdb()
  const record = useEntityView().get(id)
  const missing = !record?.values || groups.some(([t, d]) => !record.links[`${t}\u0000${d}`] && !record.local)
  const groupsKey = JSON.stringify(groups)
  useEffect(() => {
    if (missing) void egdb.load([id], groups)
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [egdb, id, missing, groupsKey])
  useCacheUse(egdb, (v) => void v.get(id))
  return { ...(record ?? { id, links: {} }), status: record?.values ? 'ready' : 'loading' }
}

// --- writes ------------------------------------------------------------------

export interface Writer {
  /** Write a batch. It shows at once; the promise settles when the server has it. */
  write(ops: Op | readonly Op[]): Promise<WriteResult>
  set(entity: EntityId, key: string, value: Value): Promise<WriteResult>
  link(source: EntityId, destination: EntityId, linkType: string, sort?: Sort): Promise<WriteResult>
  unlink(source: EntityId, destination: EntityId, linkType: string): Promise<WriteResult>
  archive(entity: EntityId): Promise<WriteResult>
  /** Undo this client's newest batch (optimistic: it shows at once); `null` when there is none. */
  undo(): ReturnType<Egdb['undo']>
  /** Send the newest undone batch again (optimistic); `undefined` when there is none. */
  redo(): ReturnType<Egdb['redo']>
}

export function useWrite(): Writer {
  const egdb = useEgdb()
  return useMemo(
    () => ({
      write: (ops) => egdb.write(ops),
      set: (entity, key, value) => egdb.write(op.set(entity, key, value)),
      link: (source, destination, linkType, sort) => egdb.write(op.link(source, destination, linkType, sort)),
      unlink: (source, destination, linkType) => egdb.write(op.unlink(source, destination, linkType)),
      archive: (entity) => egdb.write(op.archive(entity)),
      undo: () => egdb.undo(),
      redo: () => egdb.redo(),
    }),
    [egdb],
  )
}

/** How many of this client's batches can be undone and redone (`useWrite`'s undo and redo). */
export function useUndo(): { undo: number; redo: number } {
  const egdb = useEgdb()
  return useAtomValue(egdb.undoAtom, { store: egdb.store })
}

/** One `useLog` read: its events, and whether a read is under way. */
export interface UseLogResult {
  events: Change[]
  loading: boolean
  error?: unknown
}

/**
 * The log (`/log`): every event the branch sees that `filter` keeps, the newest first. Read again when the filter
 * changes, and, while `Egdb.follow` runs, each time the feed moves on.
 */
export function useLog(filter: LogFilter = {}): UseLogResult {
  const egdb = useEgdb()
  const head = useAtomValue(egdb.headAtom, { store: egdb.store })
  const key = stableJson(filter)
  const [state, setState] = useState<UseLogResult>({ events: [], loading: true })
  useEffect(() => {
    let live = true
    setState((s) => ({ ...s, loading: true }))
    egdb.client.log(egdb.branch, JSON.parse(key) as LogFilter).then(
      (log) => live && setState({ events: log.events, loading: false }),
      (error: unknown) => live && setState((s) => ({ ...s, loading: false, error })),
    )
    return () => {
      live = false
    }
  }, [egdb, key, head])
  return state
}

// --- walk --------------------------------------------------------------------

export interface UseWalkParams {
  /** The walk's root path. Rows are its last entity and that entity's subtree. */
  root: Path
  /** Which links to follow out of an entity, by its type. */
  follow: Follow
  /** A node is a row only when it matches. */
  include?: Filter
  /**
   * Also show a node that `include` refuses when a node below it matches, so
   * each match shows with the path to it. `TreeRow.matched` tells them apart.
   */
  includeAncestors?: boolean
  /** The walk goes below a node only when it matches. */
  descend?: Filter
  /** Rows not to go below (folded rows), by path. */
  collapsed?: readonly Path[]
  /** Without `range`: how many rows from the top. Default 500. */
  limit?: number

  // For a virtualized table:

  /**
   * The rows on screen, by absolute index (`end` exclusive). With it, rows
   * are counted from an anchor near the screen, so only the rows near the
   * screen are calculated, however far down the table is. See PARADIGM.md.
   */
  range?: { start: number; end: number }
  /** Rows to calculate past each end of the range. Default 20. */
  overscan?: number
  /** The calculated window grows and moves in steps of this many rows. Default 50. */
  chunk?: number
  /**
   * Rows to add past the last known row while the end is not known, so the
   * user can scroll on. The count never goes down until the end is known.
   * Default 200.
   */
  buffer?: number
  /** How far (in rows) the range may move from the anchor before the anchor moves to it. Default 100. */
  reanchorAfter?: number
  /** The anchor to start at. Default: the root, as row 0. */
  initialAnchor?: { path: Path; index: number }
  /**
   * When more rows than this turn up above row 0 (for example when a filter
   * that showed a few rows is cleared), or they cannot all be counted yet,
   * the walk goes back to the top: the anchor becomes the root at row 0, and
   * `onShift` asks the table to scroll there. Default 1000.
   */
  maxShift?: number
  /**
   * Every index moved by `shift`: rows were found or lost above the anchor
   * (scroll by `shift` rows in the same frame to keep the view still), or
   * the walk went back to the top (`maxShift`; then this scrolls to row 0).
   */
  onShift?: (shift: number) => void
  /** Rows past each end of the window to check for missing data. Default 50. */
  lookahead?: number
  /**
   * Load nothing by itself: the rows end where the cache first lacks data
   * (`more`), and `loadMore` loads the next stretch. Default false.
   */
  manual?: boolean
  /**
   * With `manual`: call `loadMore` with this many nodes whenever the calculated rows (and `lookahead`) reach the end
   * of the data, one load at a time. A load that gets no further is not repeated (`stalled`). Default: never.
   */
  autoLoad?: number
}

export interface UseWalkResult {
  /** The calculated rows, in order, from absolute index `first`. */
  rows: TreeRow[]
  first: number
  /** The row at an absolute index, if it is calculated. */
  rowAt(index: number): TreeRow | undefined
  /** Rows for a virtualizer: the rows known so far plus a margin, until the walk ends. */
  count: number
  /** The walk has no rows after the last of `rows`. */
  atEnd: boolean
  /** Some row is loading, or has children loading. With `manual`: a `loadMore` is under way. */
  loading: boolean
  /** With `manual`: whether the rows end, after or before the calculated ones, because the data past there is not loaded. */
  more: { forward: boolean; backward: boolean }
  /** With `autoLoad`: the last load got no further (it failed, say). `loadMore` tries again; so does scrolling away and back. */
  stalled: boolean
  /**
   * Load `steps` nodes of the walk (default `preloadSteps`, and 10 times that with `include`) from where the rows
   * end. Does nothing when `more` is false that way.
   */
  loadMore(steps?: number, direction?: 'forward' | 'backward'): Promise<void>
  /** The anchor path (as it resolves now) and its absolute index. */
  anchor: EntityId[]
  anchorIndex: number
  /** Move the anchor: `path` will be row `index`. For "reveal this row". */
  reanchor(path: Path, index: number): void
}

/**
 * A walk of the tree under `root`, calculated from the cache on every render,
 * so writes, folding and filter changes show at once. Missing data shows as
 * loading rows and is preloaded in batches.
 *
 * Plain use, `useWalk({ root, follow })`, gives the first `limit` rows. Give
 * `range` (the rows on screen) for a virtualized table of any size.
 */
export function useWalk(params: UseWalkParams): UseWalkResult {
  const egdb = useEgdb()
  const view = useEntityView()
  const { root, follow, include, includeAncestors, descend, collapsed, range, onShift } = params
  const virtual = range !== undefined
  const overscan = virtual ? (params.overscan ?? 20) : 0
  const chunk = virtual ? Math.max(1, params.chunk ?? 50) : 1
  const reanchorAfter = params.reanchorAfter ?? 100
  const lookahead = params.lookahead ?? 50
  const buffer = params.buffer ?? 200
  const maxShift = params.maxShift ?? 1000
  const manual = params.manual ?? false
  const visible = range ?? { start: 0, end: params.limit ?? 500 }

  const query: WalkQuery = { follow, include, includeAncestors, descend, collapsed }
  const key = queryKey(query)
  const rootKey = pathKey(root)
  const [state, setState] = useState(() => ({
    rootKey,
    anchor: [...(params.initialAnchor?.path ?? root)],
    anchorIndex: params.initialAnchor?.index ?? 0,
  }))
  // A new root starts again at its top.
  let current = state.rootKey === rootKey ? state : { rootKey, anchor: [...root], anchorIndex: 0 }
  // A new query (filter, folding) unrolls from the first row on screen, so
  // the table shows the new rows of the same place in the tree.
  const last = useRef<{ key: string; rows: TreeRow[]; first: number } | null>(null)
  if (virtual && last.current && last.current.key !== key) {
    const top = last.current.rows[visible.start - last.current.first]
    if (top && (top.key !== pathKey(current.anchor) || current.anchorIndex !== visible.start)) {
      current = { ...current, anchor: top.path, anchorIndex: visible.start }
    }
  }
  if (current !== state) setState(current)
  const { anchor, anchorIndex } = current
  const anchorKey = pathKey(anchor)
  // `exact`: with `manual`, the view and query for which `count` is where the rows end.
  const high = useRef<{ rootKey: string; count: number; exact?: { view: EntityView; key: string } }>({ rootKey, count: 0 })
  if (high.current.rootKey !== rootKey) high.current = { rootKey, count: 0 }

  // The window, relative to the anchor, in whole chunks: scrolling inside a
  // chunk asks for the same window, so nothing is calculated again.
  const from = Math.floor((visible.start - overscan - anchorIndex) / chunk) * chunk
  const to = Math.ceil((visible.end + overscan - anchorIndex) / chunk) * chunk
  const request = {
    root,
    anchor,
    query,
    offset: from,
    limit: Math.max(0, to - from),
    lookahead,
    // A manual scan goes as far as what was loaded for it.
    ...(manual && { stopAtMissing: true, maxSteps: Infinity }),
  }
  const window = useMemo(
    () => computeWindow(view, request),
    // The keys stand for root, anchor and query, which are often new objects with the same content.
    // eslint-disable-next-line react-hooks/exhaustive-deps
    [view, rootKey, anchorKey, key, from, to, lookahead, manual],
  )

  // Calculated again only when the cache is discarded: it reads just what this window needs.
  useCacheUse(egdb, (v) => void computeWindow(v, request))

  // Preload where the cache lacks data.
  const forward = window.missing.forward
  const backward = window.missing.backward
  const forwardKey = forward ? pathKey(forward) : null
  const backwardKey = backward ? pathKey(backward) : null
  useEffect(() => {
    if (manual) return
    if (forward) void egdb.preloadWalk(root, query, forward, 'forward')
    if (backward) void egdb.preloadWalk(root, query, backward, 'backward')
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [egdb, rootKey, key, forwardKey, backwardKey, manual])
  const [asked, setAsked] = useState(0)
  const loadMore = async (steps?: number, direction: 'forward' | 'backward' = 'forward') => {
    const start = window.missing[direction]
    if (!start) return
    setAsked((n) => n + 1)
    try {
      await egdb.preloadWalk(root, query, start, direction, steps ?? egdb.stepsFor(query))
    } finally {
      setAsked((n) => n - 1)
    }
  }
  const autoLoad = manual ? params.autoLoad : undefined
  // Where the last load by itself started, each way, while the data still ends there.
  const tried = useRef<{ forward: string | null; backward: string | null }>({ forward: null, backward: null })
  const gaps = {
    forward: forwardKey === null ? null : JSON.stringify([rootKey, key, forwardKey]),
    backward: backwardKey === null ? null : JSON.stringify([rootKey, key, backwardKey]),
  }
  useEffect(() => {
    const directions = ['forward', 'backward'] as const
    for (const d of directions) if (!autoLoad || tried.current[d] !== gaps[d]) tried.current[d] = null
    if (!autoLoad || asked > 0) return
    const direction = directions.find((d) => gaps[d] !== null && tried.current[d] === null)
    if (!direction) return
    tried.current[direction] = gaps[direction]
    void loadMore(autoLoad, direction)
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [egdb, autoLoad, asked, gaps.forward, gaps.backward])
  const stalled =
    !!autoLoad &&
    asked === 0 &&
    ((gaps.forward !== null && tried.current.forward === gaps.forward) ||
      (gaps.backward !== null && tried.current.backward === gaps.backward))

  const first = anchorIndex + window.first
  const known = window.rows.length > 0
  last.current = { key, rows: window.rows, first }

  // A manual walk with no rows at all: count from the top again, where the table now is.
  const none = manual && virtual && window.counted.before + window.counted.after === 0 && (anchorIndex === 0 || window.atStart)
  useLayoutEffect(() => {
    if (none && anchorIndex !== 0) setState({ rootKey, anchor: [...root], anchorIndex: 0 })
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [none, anchorIndex])

  // Rows above index 0, or a gap above the first row of the tree: move every
  // index so that the tree's first row is row 0.
  // Rows above index 0: count all the rows above the anchor, so that one
  // shift is enough (a shift per window could repeat past React's limit).
  // Too many (or uncountable) rows above: go back to the top instead.
  const { shift, reset } = useMemo(() => {
    if (!known) return { shift: 0, reset: false }
    if (first < 0) {
      const above = countBefore(view, { root, anchor, query })
      if (!above.complete || above.count - anchorIndex > maxShift) return { shift: -visible.start, reset: true }
      return { shift: above.count - anchorIndex, reset: false }
    }
    return { shift: window.atStart && first > 0 ? -first : 0, reset: false }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [known, first, window, anchorIndex, maxShift])
  // The range that was on screen when the table was asked to scroll: until
  // the table reports a new range, the old one is stale and must not move the anchor.
  const stale = useRef<number | null>(null)
  if (stale.current !== null && stale.current !== visible.start) stale.current = null
  useLayoutEffect(() => {
    if (reset) {
      setState({ rootKey, anchor: [...root], anchorIndex: 0 })
      high.current = { rootKey, count: 0 }
    } else if (shift !== 0) {
      setState((s) => ({ ...s, anchorIndex: s.anchorIndex + shift }))
      high.current.count += shift
    } else return
    if (shift !== 0) {
      stale.current = visible.start
      pending.current += shift
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [shift, reset, anchorIndex])
  // Ask the table to scroll one commit later, when its height already has
  // the renumbered rows: a scroll past the old height would be cut short.
  const pending = useRef(0)
  useLayoutEffect(() => {
    if (pending.current === 0 || shift !== 0 || reset) return
    const by = pending.current
    pending.current = 0
    onShift?.(by)
  })

  // The screen has moved far from the anchor: move the anchor to the screen.
  const target =
    virtual && stale.current === null && Math.abs(visible.start - anchorIndex) > reanchorAfter
      ? window.rows[visible.start - first]
      : undefined
  useEffect(() => {
    if (shift !== 0 || reset || !target) return
    setState((s) => ({ ...s, anchor: target.path, anchorIndex: visible.start }))
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [shift, reset, target?.key, visible.start])

  // Without a range, the rows are exactly [0, limit).
  const rows = useMemo(
    () => (virtual ? window.rows : window.rows.slice(Math.max(0, -first), visible.end - first)),
    // eslint-disable-next-line react-hooks/exhaustive-deps
    [window, virtual, first, visible.end],
  )
  const rowsFirst = virtual ? first : Math.max(0, first)
  const end = rowsFirst + rows.length
  const atEnd = window.atEnd && end >= first + window.rows.length
  // The count only grows until the end is known, so the scroll bar does not
  // jump as the window moves, and a new query does not clamp the scroll.
  // While the end is not known, it grows in whole steps of `buffer` rows.
  let count = atEnd || !virtual ? end : Math.ceil((Math.max(end, visible.end) + buffer) / buffer) * buffer
  if (virtual && !atEnd) count = Math.max(count, high.current.count)
  if (manual && virtual) {
    // Where the rows end is known once the calculation reaches it, and until the data or the query changes.
    const ended = to > 0 && (window.atEnd || !!forward)
    const { exact } = high.current
    if (ended) {
      count = none ? 0 : anchorIndex + window.counted.after
      high.current.exact = { view, key }
    } else if (exact?.view === view && exact.key === key) count = high.current.count
    else high.current.exact = undefined
  }
  high.current.count = count
  const rowAt = useCallback((index: number) => rows[index - rowsFirst], [rows, rowsFirst])
  const reanchor = useCallback(
    (path: Path, index: number) => setState((s) => ({ ...s, anchor: [...path], anchorIndex: index })),
    [],
  )
  const loading = manual ? asked > 0 : rows.some((row) => row.status === 'loading' || row.childrenLoading)
  return {
    rows,
    first: rowsFirst,
    rowAt,
    count: Math.max(0, count),
    atEnd,
    loading,
    more: { forward: manual && !!forward, backward: manual && !!backward },
    stalled,
    loadMore,
    anchor: window.anchor,
    anchorIndex,
    reanchor,
  }
}

// --- walk, as a list ----------------------------------------------------------

export interface UseWalkListParams extends WalkListOptions {
  /** The walk's root path. Rows are its last entity and that entity's subtree. */
  root: Path
  follow: Follow
  /** A node is a row only when it matches. A new one starts again at the top; taking it off keeps the first row's place. */
  include?: Filter
  /** The walk goes below a node only when it matches. */
  descend?: Filter
  /** Rows not to go below (folded rows), by path. */
  collapsed?: readonly Path[]
  /** Rows in the window (on screen). Default 100. */
  size?: number
  /** Rows to give past each end of the window. Default 50. */
  margin?: number
  /** `auto` loads when the rows near the window reach the end of the data; `manual` only when `load` is called. Default `auto`. */
  load?: 'auto' | 'manual'
  /** Entities that one load asks for. Default: `preloadSteps`, and 10 times that with `include`. */
  chunk?: number
  /**
   * Every index moved by `by`, as rows came or went above the window: scroll by as many rows, in the same frame. The
   * window's first row is now `top`.
   */
  onShift?: (by: number, top: number) => void
}

/**
 * What is past the rows known: `more` of the walk, not worked out yet; data that is not loaded (`missing`), or is on
 * its way (`loading`), or that the last load did not bring (`failed`); or nothing (`end`).
 */
export type WalkEdge = 'more' | 'missing' | 'loading' | 'failed' | 'end'

export interface UseWalkListResult {
  /** The rows in the window and its margins, in order, from index `start`. */
  rows: TreeRow[]
  start: number
  rowAt(index: number): TreeRow | undefined
  /** Rows known so far. */
  count: number
  before: WalkEdge
  after: WalkEdge
  /** Move the window by this many rows: down, or up when negative. */
  move(by: number): void
  /** Make row `index` the window's first. */
  moveTo(index: number): void
  /** Load the next `chunk` entities where the data ends. */
  load(edge: 'before' | 'after'): Promise<void>
  /** What the list holds besides its rows: checkpoints, and ids of entities that the walk passed over. */
  size: { checkpoints: number; passed: number }
}

/** Rows past the window's margins that are worked out too, so that a load starts before they are needed. */
const LOOKAHEAD = 50

/**
 * A walk of the tree under `root`, as a window that moves over the list of its rows. The list is kept (`WalkList`), so
 * a change costs only the steps it touches, also where a filter leaves few rows among many entities.
 */
export function useWalkList(params: UseWalkListParams): UseWalkListResult {
  const egdb = useEgdb()
  const view = useEntityView()
  const { root, follow, include, descend, onShift, checkpointEvery, maxPassed } = params
  const collapsed = params.collapsed ?? []
  const size = params.size ?? 100
  const above = (params.margin ?? 50) + LOOKAHEAD
  const below = size + above
  const auto = (params.load ?? 'auto') === 'auto'
  const [, render] = useState(0)

  const rootKey = pathKey(root)
  const includeKey = stableJson(include ?? null)
  const key = JSON.stringify([rootKey, queryKey({ follow, descend, include }), checkpointEvery, maxPassed])
  const held = useRef<{ key: string; rootKey: string; includeKey: string; list: WalkList } | null>(null)
  if (held.current?.key !== key) {
    const old = held.current
    // A new search starts at the top. Otherwise, the first row on screen keeps its place.
    const stays = old && old.rootKey === rootKey && (!include || old.includeKey === includeKey) && old.list.top > 0
    const anchor = stays ? old.list.path(old.list.top) : undefined
    const list = new WalkList(root, { follow, descend, include }, { checkpointEvery, maxPassed }, anchor)
    if (old) list.shift = old.list.shift - old.list.top
    held.current = { key, rootKey, includeKey, list }
  }
  const list = held.current!.list
  list.refresh(view, collapsed, above, below)

  // In whole blocks, so that most scrolling gives the same rows.
  const start = Math.max(0, Math.floor((list.top - above + LOOKAHEAD) / 50) * 50)
  const end = Math.ceil((list.top + below - LOOKAHEAD) / 50) * 50
  // eslint-disable-next-line react-hooks/exhaustive-deps
  const rows = useMemo(() => list.rows(start, end), [list, list.version, start, end])

  // Discarding also forgets the rows far from the window, as the cache then lacks them.
  useCacheUse(egdb, (v) => {
    for (const id of list.trim(above, below)) v.get(id)
  })

  // The index the table last had before a shift: until it has scrolled, it may still report it.
  const stale = useRef<number | null>(null)
  useLayoutEffect(() => {
    if (list.shift === 0) return
    const by = list.shift
    list.shift = 0
    stale.current = list.top - by
    onShift?.(by, list.top)
  })

  // Loading. `tried`: where the last load started, while the data still ends there.
  const query: WalkQuery = { follow, include, descend, collapsed }
  const loadKey = JSON.stringify([rootKey, queryKey(query)])
  const keyOf = (gap: WalkGap | 'more' | 'end') =>
    typeof gap === 'string' ? null : JSON.stringify([loadKey, gap.direction, gap.at])
  const edges = { after: list.after, before: list.before }
  const keys = { after: keyOf(edges.after), before: keyOf(edges.before) }
  const [busy, setBusy] = useState<string | null>(null)
  const tried = useRef<{ after: string | null; before: string | null }>({ after: null, before: null })
  const loadEdge = async (edge: 'before' | 'after') => {
    const gap = edges[edge]
    if (typeof gap === 'string' || busy !== null) return
    setBusy(keys[edge])
    try {
      await egdb.preloadWalk(root, query, gap.at, gap.direction, params.chunk ?? egdb.stepsFor(query))
    } finally {
      tried.current[edge] = keys[edge]
      setBusy(null)
    }
  }
  const near = {
    after: list.count < list.top + below,
    before: typeof edges.before !== 'string' && (edges.before.direction === 'forward' || list.top < above),
  }
  useEffect(() => {
    for (const edge of ['after', 'before'] as const) if (tried.current[edge] !== keys[edge]) tried.current[edge] = null
    if (!auto || busy !== null) return
    const edge = (['after', 'before'] as const).find((e) => keys[e] !== null && near[e] && tried.current[e] === null)
    if (edge) void loadEdge(edge)
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [egdb, auto, busy, keys.after, keys.before, near.after, near.before])
  const edgeOf = (edge: 'before' | 'after'): WalkEdge => {
    const gap = edges[edge]
    if (typeof gap === 'string') return gap
    return busy === keys[edge] ? 'loading' : tried.current[edge] === keys[edge] ? 'failed' : 'missing'
  }

  const go = (index: number) => {
    const top = list.top
    list.moveTo(index)
    if (list.top !== top) render((n) => n + 1)
  }
  return {
    rows,
    start,
    rowAt: (index) => rows[index - start],
    count: list.count,
    before: edgeOf('before'),
    after: edgeOf('after'),
    move: (by) => go(list.top + by),
    moveTo: (index) => {
      if (index === stale.current) return
      stale.current = null
      go(index)
    },
    load: loadEdge,
    size: list.size,
  }
}

// --- find --------------------------------------------------------------------

export interface UseFindParams extends FindQueryOptions {
  filter: Filter
  /** First row wanted. Default 0. */
  offset?: number
  /** Rows wanted. Default 100. Pages are fetched until `offset + limit` rows are in. */
  limit?: number
  /**
   * Show what the cache already finds (`Egdb.findLoaded`) before the server
   * answers, and past the last row it has given so far. Default true.
   */
  fromCache?: boolean
}

export interface UseFindResult {
  rows: FindRowView[]
  /** Rows known so far (all of them once `done`). */
  total: number
  /** The server has no more rows. */
  done: boolean
  loading: boolean
  error?: unknown
  /** Forget the results and ask the server again. */
  refresh(): void
}

/**
 * Rows [offset, offset + limit) of entities that match `filter`. What the
 * cache already holds shows at once; the server then gives the list, and
 * fills in what the cache lacks. Values come from the cache, so edits show at
 * once, and an entity written here moves in or out of the list as soon as it
 * is written.
 */
export function useFind(params: UseFindParams): UseFindResult {
  const egdb = useEgdb()
  const view = useEntityView()
  const finds = useAtomValue(egdb.findsAtom, { store: egdb.store })
  const { filter, order, include_archived, scan_limit, pageSize, fromCache = true } = params
  const offset = params.offset ?? 0
  const limit = params.limit ?? 100
  const key = stableJson([filter, order ?? null, include_archived ?? false, scan_limit ?? null])
  const state = finds.get(key)
  const want = offset + limit
  useEffect(() => {
    void egdb.findMore(key, filter, { order, include_archived, scan_limit, pageSize }, want)
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [egdb, key, want, state?.ids.length, state?.loading])
  const ids = useMemo(() => {
    const loaded = fromCache ? egdb.findLoaded(filter, { order, include_archived }) : []
    if (!state) return loaded
    return localize(view, {
      ids: state.ids,
      done: state.done,
      filter,
      order,
      includeArchived: include_archived,
      written: egdb.writtenSince(state.since),
      loaded,
    })
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [view, state, key, fromCache])
  const rows = useMemo(() => rowsOf(view, ids.slice(offset, offset + limit)), [view, ids, offset, limit])
  useCacheUse(egdb, (v, find) => {
    find(key)
    for (const row of rows) v.get(row.id)
  })
  const refresh = useCallback(() => egdb.resetFind(key), [egdb, key])
  return {
    rows,
    total: ids.length,
    done: state?.done ?? false,
    loading: state?.loading ?? true,
    error: state?.error,
    refresh,
  }
}
