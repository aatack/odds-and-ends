// Find results, kept up to date with local writes. The server gives a list of
// IDs; the browser then corrects it for what it has written since: a row whose
// values no longer match goes, and a written entity that now matches comes in
// at its place in the order. So a find, too, answers a write at once.

import { isTyped, linkTestOf, type EntityView } from './cache.js'
import { compareText, decide } from './filter.js'
import type { EntityId, Filter, FindOrder, Value } from './types.js'

export interface FindRowView {
  id: EntityId
  /** `undefined` while the values are loading. */
  values: Record<string, Value> | undefined
  status: 'ready' | 'loading'
}

export interface LocalizeInput {
  ids: readonly EntityId[]
  done: boolean
  filter: Filter
  order?: FindOrder
  includeArchived?: boolean
  /** Entities written locally since the query was asked. */
  written: ReadonlySet<EntityId>
  /**
   * What the cache finds for the same query (`Egdb.findLoaded`), if wanted.
   * Those the server hasn't reached yet (all of them, before its first page;
   * after it, those past the last row it gave) show at their place in the
   * order. Where the server has answered, its answer stands, except for
   * entities written here.
   */
  loaded?: readonly EntityId[]
}

export function localize(view: EntityView, input: LocalizeInput): EntityId[] {
  const { ids, done, filter, order = 'entity_id', includeArchived = false, written, loaded = [] } = input
  // `undefined`: the cache can't tell (values, or a link group that a
  // `has_link` reads, not loaded), so the server's answer stands: a listed
  // row stays and an unlisted one stays out.
  const ok = (id: EntityId) => {
    const record = view.get(id)
    const values = record?.values
    if (!record || !values) return undefined
    if (!includeArchived && !isTyped(values)) return false
    return decide(filter, id, values, linkTestOf(view, record))
  }
  const out = ids.filter((id) => !written.has(id) || ok(id) !== false)
  if (written.size === 0 && loaded.length === 0) return out
  const listed = new Set(ids)
  const fromCache = new Set(loaded)
  const compare = comparer(view, order)
  const last = ids[ids.length - 1]
  const seen = new Set<EntityId>()
  const added: EntityId[] = []
  for (const id of [...written, ...loaded]) {
    if (seen.has(id)) continue
    seen.add(id)
    if (listed.has(id) || ok(id) !== true) continue
    // Past the last row fetched, it belongs to a page not read yet: it shows
    // now only if the cache's own find has it, and the server gives it later
    // anyway. Before that row, the server has said no, so only a local write
    // brings it in.
    const ahead = !done && (order === 'insertion' || last === undefined || compare(id, last) > 0)
    if (ahead ? !fromCache.has(id) : !written.has(id)) continue
    added.push(id)
  }
  if (order === 'insertion') return [...out, ...added]
  // Each goes before the first listed row that sorts after it. In order, so that one pass places them all:
  // there can be as many as the cache has entities, and this runs on every change to the cache.
  added.sort(compare)
  const merged: EntityId[] = []
  let at = 0
  for (const id of added) {
    while (at < out.length && compare(id, out[at]!) >= 0) merged.push(out[at++]!)
    merged.push(id)
  }
  while (at < out.length) merged.push(out[at++]!)
  return merged
}

/** The server's order on IDs, as far as the browser can know it. */
function comparer(view: EntityView, order: FindOrder): (a: EntityId, b: EntityId) => number {
  if (order === 'entity_id' || order === 'insertion') return compareText
  const [key, sign] = 'value_asc' in order ? [order.value_asc, 1] : [order.value_desc, -1]
  return (a, b) => {
    const x = view.get(a)?.values?.[key]
    const y = view.get(b)?.values?.[key]
    return sign * (compareValues(x, y) || compareText(a, b))
  }
}

/** Numbers (booleans as 0 and 1) before text (JSON as its text). */
function compareValues(a: Value | undefined, b: Value | undefined): number {
  const rank = (v: Value | undefined) =>
    typeof v === 'number' || typeof v === 'boolean' ? 0 : v === undefined || v === null ? 2 : 1
  const ra = rank(a)
  const rb = rank(b)
  if (ra !== rb) return ra - rb
  if (ra === 0) return Number(a) - Number(b)
  if (ra === 1) {
    const text = (v: Value | undefined) => (typeof v === 'string' ? v : JSON.stringify(v))
    return compareText(text(a), text(b))
  }
  return 0
}

export function rowsOf(view: EntityView, ids: readonly EntityId[]): FindRowView[] {
  return ids.map((id) => {
    const values = view.get(id)?.values
    return { id, values, status: values ? 'ready' : 'loading' }
  })
}
