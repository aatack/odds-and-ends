// A walk kept as a list of paths. Where `computeWindow` walks the cache again
// on every change, a `WalkList` keeps the paths it has found and, for each, what
// it read to get to the next one. A change to an entity thus only costs the
// steps that read it. See PARADIGM.md, "The walk as a list".

import type { EntityView } from './cache.js'
import type { EntityId, Path } from './types.js'
import { pathKey, TreeStepper, type TreeRow, type WalkQuery } from './walk.js'

/** One path of the walk that the list keeps, and what is known of the step after it. */
export interface WalkEntry {
  readonly path: EntityId[]
  readonly key: string
  /** `false`: a checkpoint, a path that `include` refuses, kept only so that a scan can start from it. */
  isRow: boolean
  /**
   * The step to the entry after this one:
   * - `known`: that entry does come next;
   * - `stale`: to be worked out (again);
   * - `missing`: the cache lacks what it needs (`at`);
   * - `end`: nothing comes next.
   */
  next: 'known' | 'stale' | 'missing' | 'end'
  /** The entities the step was worked out from: when one changes, it is `stale`. */
  reads: EntityId[]
  /** How many of `reads` are entities the step passed over (not on a path that the list keeps). */
  passed: number
  /** With `missing`: the path to load from. */
  at?: EntityId[]
}

export interface WalkListOptions {
  /** The most entities a scan passes over before it leaves a checkpoint. Default 25. */
  checkpointEvery?: number
  /**
   * The most ids of passed-over entities to keep, over the whole list. While they are kept, a change that makes one
   * of them match shows at once. Past the limit the steps keep only what is on their own paths, so such a change
   * shows only when the step is worked out again for another reason. 0 keeps none. Default 20 000.
   */
  maxPassed?: number
}

/** Where the cache lacks data: load from `at`, in `direction`. */
export interface WalkGap {
  at: EntityId[]
  direction: 'forward' | 'backward'
}

interface Scan {
  /** What comes after the scanned entry, up to where the scan stopped. */
  found: WalkEntry[]
  /** It met a path that the list already had, at this index. */
  met?: number
}

const last = (path: Path): EntityId => path[path.length - 1]!

/** Scans that one `refresh` may chain while rows turn up above the screen; only a guard. */
const MAX_PASSES = 50

export class WalkList {
  /**
   * In reading order. The first is not a path of the tree: it stands for the place before `anchor`, and its step
   * leads there.
   */
  private entries: WalkEntry[]
  /** The path that the list starts from. */
  private anchor: EntityId[]
  /** The step up from `anchor`. */
  private above: { next: 'stale' | 'missing' | 'end'; reads: EntityId[]; at?: EntityId[] }
  private view: EntityView | null = null
  private stepper!: TreeStepper
  private collapsed = new Set<string>()
  /** Every row kept, and those of them that show: up to the first gap past `top`. */
  private all: WalkEntry[] = []
  private shown = 0
  private gapAfter: WalkGap | null = null
  private gapAbove: WalkGap | null = null
  private passed = 0
  private readonly every: number
  private readonly maxPassed: number

  /** The index of the first row on screen. It stays on its row when rows come or go above it. */
  top = 0
  /** How far `top` has moved by itself since this was last set to 0. */
  shift = 0
  /** Changes whenever the rows do. */
  version = 0

  constructor(
    readonly root: Path,
    private readonly query: Omit<WalkQuery, 'collapsed' | 'includeAncestors'>,
    options: WalkListOptions = {},
    anchor: Path = root,
  ) {
    this.every = Math.max(1, options.checkpointEvery ?? 25)
    this.maxPassed = Math.max(0, options.maxPassed ?? 20_000)
    this.anchor = [...anchor]
    this.entries = [entry([], false)]
    this.above = { next: this.anchor.length > root.length ? 'stale' : 'end', reads: [] }
  }

  // --- reading the list --------------------------------------------------------

  /** Rows that show. */
  get count(): number {
    return this.shown
  }

  /** Where the rows end for lack of data. */
  get after(): WalkGap | 'more' | 'end' {
    return this.gapAfter ?? (this.entries[this.entries.length - 1]!.next === 'end' ? 'end' : 'more')
  }

  /** Where data lacks above the screen. */
  get before(): WalkGap | 'more' | 'end' {
    if (this.gapAbove) return this.gapAbove
    if (this.above.next === 'missing') return { at: this.above.at!, direction: 'backward' }
    return this.above.next === 'end' ? 'end' : 'more'
  }

  /** What the list holds, to see its size. */
  get size(): { checkpoints: number; passed: number } {
    return { checkpoints: this.entries.length - 1 - this.all.length, passed: this.passed }
  }

  path(index: number): EntityId[] | undefined {
    return index < this.shown ? this.all[index]?.path : undefined
  }

  rows(from: number, to: number): TreeRow[] {
    return this.all.slice(Math.max(0, from), Math.max(0, Math.min(to, this.shown))).map((e) => this.stepper.row(e.path))
  }

  // --- keeping it right --------------------------------------------------------

  /**
   * Bring the list up to date with the cache and the folded rows, so that it has `below` rows from `top` on and
   * `above` before it, or ends where the tree or the data does. Scans only the steps that changed.
   */
  refresh(view: EntityView, collapsed: readonly Path[], above: number, below: number): void {
    this.markChanges(view, collapsed)
    // At the very top of the tree, what turns up above the first row shows.
    const pinned = this.top === 0 && this.above.next === 'end'
    for (let pass = 0; pass < MAX_PASSES; pass++) {
      // Not before the step to the anchor is known, or its row would not be there to keep in place.
      const up = this.entries[0]!.next !== 'stale' && this.above.next === 'stale' && this.top < above && this.extendUp(above - this.top)
      if (!this.scanStale(this.top + below) && !up) break
      this.collect(pinned)
    }
  }

  /** Mark the steps that read something that is not as it was. */
  private markChanges(view: EntityView, collapsed: readonly Path[]) {
    const keys = new Map(collapsed.map((path) => [pathKey(path), path]))
    const folds = new Set<EntityId>()
    for (const [key, path] of keys) if (!this.collapsed.has(key)) folds.add(last(path))
    for (const key of this.collapsed) if (!keys.has(key)) folds.add(key.slice(key.lastIndexOf('\u0000') + 1))
    const old = this.view
    if (view === old && folds.size === 0) return
    this.view = view
    this.collapsed = new Set(keys.keys())
    this.stepper = new TreeStepper(view, this.root, { ...this.query, collapsed })
    this.version++
    if (!old) return
    const was = old.peek ?? old.get
    const is = view.peek ?? view.get
    const changed = (id: EntityId) => folds.has(id) || (view !== old && was.call(old, id) !== is.call(view, id))
    for (const e of this.entries) if (e.next !== 'stale' && e.reads.some(changed)) e.next = 'stale'
    if (this.above.next === 'missing' && this.above.reads.some(changed)) this.above.next = 'stale'
  }

  /** Work out the stale steps before row `want`. Answers whether there were any. */
  private scanStale(want: number): boolean {
    let old = this.entries
    let index: Map<string, number> | undefined
    const out: WalkEntry[] = []
    let rows = 0
    let any = false
    for (let i = 0; i < old.length; ) {
      const e = old[i]!
      out.push(e)
      if (e.isRow) rows++
      i++
      if (e.next !== 'stale' || rows >= want) continue
      any = true
      index ??= new Map(old.map((x, at) => [x.key, at]))
      const { found, met } = this.scan(e, old, i, index, want - rows)
      for (const f of found) {
        out.push(f)
        if (f.isRow) rows++
      }
      const end = out[out.length - 1]!
      if (met !== undefined || end.next === 'end') {
        const to = met ?? old.length
        for (; i < to; i++) this.passed -= old[i]!.passed
      } else if (end.next === 'missing' && i < old.length) {
        // What the list had past the gap may still be right, but nothing leads to it now: keep what is in the tree.
        old = this.inTree(old.slice(i))
        i = 0
        index = undefined
      }
    }
    if (any) this.entries = out
    return any
  }

  private inTree(entries: WalkEntry[]): WalkEntry[] {
    const kept: WalkEntry[] = []
    let dropped = false
    for (const e of entries) {
      const resolved = this.stepper.resolve(e.path)
      if (resolved.blocked || resolved.path.length !== e.path.length) {
        this.passed -= e.passed
        dropped = true
        continue
      }
      const before = kept[kept.length - 1]
      if (dropped && before?.next === 'known') before.next = 'stale'
      dropped = false
      e.isRow = this.stepper.matches(e.path)
      kept.push(e)
    }
    const end = kept[kept.length - 1]
    if (dropped && end?.next === 'known') end.next = 'stale'
    return kept
  }

  /**
   * Walk on from `from` until a path that `old` has (from index `after` on), the end of the tree, the end of the
   * data, or `want` rows.
   */
  private scan(from: WalkEntry, old: readonly WalkEntry[], after: number, index: ReadonlyMap<string, number>, want: number): Scan {
    const found: WalkEntry[] = []
    let current = from
    let reads = new Set<EntityId>()
    let path = from.path
    let passed = 0
    for (;;) {
      const step = path.length === 0 ? this.enter(reads) : this.step(path, reads)
      if (!Array.isArray(step)) {
        this.close(current, reads, step ? 'missing' : 'end', step?.missing)
        return { found }
      }
      path = step
      reads.add(last(path))
      if (!this.view!.get(last(path))?.values) {
        this.close(current, reads, 'missing', path)
        return { found }
      }
      const key = pathKey(path)
      const isRow = this.stepper.matches(path)
      const at = index.get(key)
      if (at !== undefined && at >= after) {
        old[at]!.isRow = isRow
        this.close(current, reads, 'known', path)
        return { found, met: at }
      }
      if (!isRow && ++passed < this.every && reads.size < 2 * this.every) continue
      this.close(current, reads, 'known', path)
      current = entry(path, isRow, key)
      found.push(current)
      reads = new Set()
      passed = 0
      if (isRow && --want <= 0) return { found }
    }
  }

  /** The step into the list: to the anchor, or the nearest path above it that is still in the tree. */
  private enter(reads: Set<EntityId>): EntityId[] | { missing: EntityId[] } {
    for (const id of this.anchor.slice(this.root.length - 1)) reads.add(id)
    const { path, blocked } = this.stepper.resolve(this.anchor)
    if (blocked) return { missing: blocked }
    if (path.length < this.anchor.length) {
      this.anchor = path
      this.above = { next: path.length > this.root.length ? 'stale' : 'end', reads: [] }
    }
    return path
  }

  /** As `TreeStepper.next`, noting in `reads` the entities it depends on. */
  private step(path: EntityId[], reads: Set<EntityId>): EntityId[] | null | { missing: EntityId[] } {
    const note = (skipped: Map<number, EntityId[]> | undefined, index: number) => {
      for (const id of skipped?.get(index) ?? []) {
        if (reads.size >= 2 * this.every) return
        reads.add(id)
      }
    }
    reads.add(last(path))
    const below = this.stepper.children(path)
    if (below.missing) return { missing: path }
    note(below.skipped, 0)
    if (below.kids.length > 0) return [...path, below.kids[0]!]
    for (let i = path.length - 1; i >= this.root.length; i--) {
      const parent = path.slice(0, i)
      reads.add(last(parent))
      const siblings = this.stepper.children(parent)
      if (siblings.missing) return { missing: path }
      const at = siblings.kids.indexOf(path[i]!)
      if (at < 0) continue
      note(siblings.skipped, at + 1)
      if (at + 1 < siblings.kids.length) return [...parent, siblings.kids[at + 1]!]
    }
    return null
  }

  /** Set what a scan found of the step after `e`, which leads to `to` (or, when `missing`, stops there). */
  private close(e: WalkEntry, reads: Set<EntityId>, next: WalkEntry['next'], to?: EntityId[]) {
    this.passed -= e.passed
    const needed = new Set([...e.path, ...(to ?? [])])
    let kept = [...reads]
    const own = kept.filter((id) => needed.has(id))
    let passed = kept.length - own.length
    if (this.passed + passed > this.maxPassed) {
      kept = own
      passed = 0
    }
    this.passed += passed
    e.next = next
    e.reads = kept
    e.passed = passed
    e.at = next === 'missing' ? to : undefined
  }

  /** Move the anchor up by `rows` rows, or to where the tree or the data ends. Answers whether it moved. */
  private extendUp(rows: number): boolean {
    const resolved = this.stepper.resolve(this.anchor)
    // The way down to the anchor is not loaded: `enter` says so.
    if (resolved.blocked) return false
    let path = resolved.path
    const stop = (at: EntityId[], lacks: EntityId) => void (this.above = { next: 'missing', reads: [lacks], at })
    for (;;) {
      const previous = this.stepper.previous(path)
      if (previous === null) {
        this.above = { next: 'end', reads: [] }
        break
      }
      if ('blocked' in previous) {
        stop(path, last(previous.blocked))
        break
      }
      if (previous.incomplete || this.stepper.lacks(previous.path)) {
        stop(path, last(previous.path))
        break
      }
      path = previous.path
      if (this.stepper.matches(path) && --rows <= 0) break
    }
    if (pathKey(path) === pathKey(this.anchor)) return false
    this.anchor = path
    this.entries[0]!.next = 'stale'
    return true
  }

  /** Count the rows again after the entries changed, and keep `top` on its row. */
  private collect(pinned = false) {
    const old = this.all
    this.all = this.entries.filter((e) => e.isRow)
    this.version++
    const from = this.top
    const key = old[from]?.key
    if (key !== undefined && this.all[from]?.key !== key && !pinned) {
      const at = new Map(this.all.map((e, i) => [e.key, i]))
      let to = at.get(key)
      // The row is gone: what now follows the nearest row above it that is still there takes its place.
      for (let i = from - 1; to === undefined && i >= 0; i--) {
        const above = at.get(old[i]!.key)
        if (above !== undefined) to = above + 1
      }
      this.top = to ?? 0
    }
    this.top = Math.max(0, Math.min(this.top, this.all.length - 1))
    this.shift += this.top - from
    this.findGaps()
  }

  /** The rows end at the first gap past the top of the screen; one above it does not hide the rows. */
  private findGaps() {
    this.gapAfter = null
    this.gapAbove = null
    this.shown = this.all.length
    let rows = 0
    for (const e of this.entries) {
      if (e.isRow) rows++
      if (e.next !== 'missing') continue
      const gap: WalkGap = { at: e.at!, direction: 'forward' }
      if (rows <= this.top && this.top > 0 && rows < this.all.length) {
        this.gapAbove = gap
        continue
      }
      this.gapAfter = gap
      this.shown = rows
      break
    }
  }

  /** Make row `index` the first on screen. */
  moveTo(index: number): void {
    const top = Math.max(0, Math.min(index, this.shown - 1))
    if (top === this.top) return
    this.top = top
    const shown = this.shown
    this.findGaps()
    if (this.shown !== shown) this.version++
  }

  /**
   * Forget all but the rows from `above` before `top` to `below` after it (and what lies between them), so that the
   * list needs no more than that from the cache. Answers the ids it does need.
   */
  trim(above: number, below: number): Set<EntityId> {
    const from = this.top - above
    const to = this.top + below
    const kept: WalkEntry[] = []
    let rows = 0
    let end = this.entries.length
    for (let i = 1; i < this.entries.length; i++) {
      const e = this.entries[i]!
      if (e.isRow && rows++ >= to) {
        end = i
        break
      }
      if (from <= 0 || rows > from) kept.push(e)
    }
    const start = this.entries[0]!
    if (from > 0 && kept.length > 0) {
      this.anchor = [...kept[0]!.path]
      this.above = { next: this.anchor.length > this.root.length ? 'stale' : 'end', reads: [] }
      start.next = 'known'
      start.reads = this.anchor.slice(this.root.length - 1)
      start.passed = 0
      start.at = undefined
    }
    const tail = kept[kept.length - 1]
    if (end < this.entries.length && tail) {
      tail.next = 'stale'
      tail.reads = []
      tail.passed = 0
    }
    this.entries = [start, ...kept]
    this.passed = this.entries.reduce((n, e) => n + e.passed, 0)
    this.collect()
    const ids = new Set<EntityId>([...this.anchor, ...this.above.reads])
    for (const e of this.entries) for (const id of [...e.path, ...e.reads]) ids.add(id)
    // Whether a row can be folded depends on its children.
    for (const e of this.all) for (const id of this.stepper.children(e.path).all ?? []) ids.add(id)
    return ids
  }
}

function entry(path: EntityId[], isRow: boolean, key = pathKey(path)): WalkEntry {
  return { path, key, isRow, next: 'stale', reads: [], passed: 0 }
}
