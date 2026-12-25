// Find results, kept up to date with local writes. The server gives a list of
// IDs; the browser then corrects it for what it has written since: a row whose
// values no longer match goes, and a written entity that now matches comes in
// at the end. So a find, too, answers a write at once.

import { linkTestOf, type EntityView } from './cache.js'
import { decide } from './filter.js'
import type { EntityId, Filter, Value } from './types.js'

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
  /** Entities written locally since the query was asked. */
  written: ReadonlySet<EntityId>
  /**
   * What the cache finds for the same query (`Egdb.findLoaded`), if wanted.
   * Before the server's last page, those it hasn't listed show at the end.
   * Where the server has answered, its answer stands, except for entities
   * written here.
   */
  loaded?: readonly EntityId[]
}

/**
 * The server lists entities in the order they were first written, which the
 * browser can't know, so an entity that comes in locally goes at the end.
 */
export function localize(view: EntityView, input: LocalizeInput): EntityId[] {
  const { ids, done, filter, written, loaded = [] } = input
  // `undefined`: the cache can't tell (values, or a link group that a
  // `has_link` reads, not loaded), so the server's answer stands.
  const ok = (id: EntityId) => {
    const record = view.get(id)
    const values = record?.values
    if (!record || !values) return undefined
    return decide(filter, id, values, linkTestOf(record))
  }
  const out = ids.filter((id) => !written.has(id) || ok(id) !== false)
  const listed = new Set(ids)
  const fromCache = new Set(loaded)
  for (const id of new Set([...written, ...loaded])) {
    if (listed.has(id) || ok(id) !== true) continue
    // Before the last page, an unlisted entity may be on a page not read yet;
    // after it, the server has said no, so only a local write brings it in.
    if (!done ? !fromCache.has(id) : !written.has(id)) continue
    out.push(id)
  }
  return out
}

export function rowsOf(view: EntityView, ids: readonly EntityId[]): FindRowView[] {
  return ids.map((id) => {
    const values = view.get(id)?.values
    return { id, values, status: values ? 'ready' : 'loading' }
  })
}
