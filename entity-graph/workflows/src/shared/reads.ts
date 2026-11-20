// Reads that run once (not as a component renders): each loads what it needs into an egdb-client cache with egdb's own
// functions (`load`, `preloadWalk`), then works it out from the cache with egdb's walk and the shared model. For the
// window (its `Egdb`) and the backend alike.

import { computeWindow, pathKey, WILDCARD, type Egdb, type EntityView, type WalkQuery } from 'egdb-client'
import type { ItemInfo } from './types'
import { ended, GROUPS, infoOf, key, others } from './model'

/** The walk down a tree of notes: `notes` links out of any item. */
export const NOTES_FOLLOW = { [WILDCARD]: [['notes', 'outbound', null]] } as const

/**
 * A tree's notes as a reader for its text (shared/text.ts), read with egdb's walk: the walk is loaded into the cache
 * (`preloadWalk`, as `useWalk` does), with what each row shows (`load`), then read from it. For copying a topic's
 * focus as text, outside React.
 */
export async function loadNotes(egdb: Egdb, root: string): Promise<{ notes: (id: string) => ItemInfo[] }> {
  const query: WalkQuery = { follow: NOTES_FOLLOW }
  let last = ''
  for (let round = 0; round < 50; round++) {
    const view = egdb.view()
    const w = computeWindow(view, { root: [root], query, offset: 0, limit: 20_000, lookahead: 0, maxSteps: 1_000_000 })
    const lacking = w.rows.map((r) => r.id).filter((id) => {
      const record = view.get(id)
      return !record?.values || (!record.local && GROUPS.some((g) => !record.links[key(g)]))
    })
    const now = `${w.missing.forward ? pathKey(w.missing.forward) : ''}|${lacking.join(',')}`
    if (now === '|' || now === last) break
    last = now
    if (w.missing.forward) await egdb.preloadWalk([root], query, w.missing.forward, 'forward')
    if (lacking.length) await egdb.load(lacking, GROUPS)
  }
  const view = egdb.view()
  return { notes: (id) => others(view, id, ['notes', 'outbound']).flatMap((k) => infoOf(view, k) ?? []) }
}

/**
 * The scripts the loop runs, from a cache that holds them (the backend's, which holds everything): those `me` owns, or a
 * bot they own does, or a bot that bot owns, and so on. egdb's walk along `owns`, into people and bots only; a script
 * under an ended bot, or ended itself, is not run.
 */
export function runnableScripts(view: EntityView, me: string): Set<string> {
  const query: WalkQuery = { follow: { [WILDCARD]: [['owns', 'outbound', null]] }, descend: { in: { key: 'type', values: ['user', 'bot'] } } }
  const { rows } = computeWindow(view, { root: [me], query, offset: 0, limit: 100_000, lookahead: 0, maxSteps: 1_000_000 })
  const live = (id: string) => !!view.get(id)?.values?.type && !ended(view.get(id)?.values)
  return new Set(rows.filter((r) => r.values?.type === 'script' && r.path.every(live)).map((r) => r.id))
}
