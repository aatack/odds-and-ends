// Items as the lists read them (`Item`), read from the window's egdb as it renders: the shared model's `itemOf` over
// `useEntityView()`, loading what it lacks (`itemNeeds`) with egdb's `load`. And the finder's own lists, from egdb too:
// what is pinned to someone (their `pins` links) and what was taken off them (egdb's log of `assignees` links).

import { useEgdb, useEntityView, useFind, useLog } from 'egdb-client/react'
import { useEffect, useMemo, useRef } from 'react'
import { GROUPS, infoOf, itemNeeds, itemOf, others } from '../../../shared/model'
import { byTouched, isListed, LISTED, unassignedFrom, unassignedLog } from '../../../shared/reads'
import type { BackendOverview, Item, Overview } from '../../../shared/types'
import { withRuntime } from './detail'

/**
 * Who made these items, and when (who set each one's `type`: `set.type`), for those loaded without it: a plain load
 * brings values without their events, so they are read once from egdb's log (`loadSetBy`). Each id is asked for once.
 */
export function useMadeBy(ids: readonly string[]): void {
  const egdb = useEgdb()
  const view = useEntityView()
  const asked = useRef(new Set<string>())
  const lacking = ids.filter((id) => !asked.current.has(id) && view.get(id)?.values?.type !== undefined && !view.get(id)?.set?.type)
  const key = lacking.join(',')
  useEffect(() => {
    if (!key) return
    const entities = key.split(',')
    for (const id of entities) asked.current.add(id)
    void egdb.loadSetBy({ keys: ['type'], entities }).catch(() => {})
  }, [egdb, key])
}

/** These items (those that are items, in the order given), loaded as needed; the bot on each from the overview. */
export function useItemsOf(ids: readonly string[], viewer: string, overview: BackendOverview | null): Item[] {
  const egdb = useEgdb()
  const view = useEntityView()
  const needs = itemNeeds(view, ids)
  const needKey = needs.join(',')
  useEffect(() => {
    if (needs.length) void egdb.load(needs, GROUPS)
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [egdb, needKey])
  const idKey = ids.join(',')
  useMadeBy(useMemo(() => [...ids, ...ids.flatMap((id) => others(view, id, ['comments', 'outbound']))], [view, idKey]))
  return useMemo(
    () => (idKey ? idKey.split(',') : []).flatMap((id) => itemOf(view, id, viewer, (i) => withRuntime(infoOf(view, i), overview), overview?.running?.[id] ?? null) ?? []),
    [view, idKey, viewer, overview],
  )
}

/**
 * What the finder shows for whoever it is for (any of `who`): what is pinned to them, and what was assigned to them
 * and no longer is, the latest first, at most `limit`. Not a topic an older build closed (`open: false` outside a
 * tree of notes): its leftover assignees were taken off it all at once, which is no news.
 */
export function useFinderItems(who: readonly string[], viewer: string, overview: BackendOverview | null, on = true, limit = 16): { pinned: Item[]; unassigned: Item[] } {
  const egdb = useEgdb()
  const view = useEntityView()
  const whoKey = on ? who.join(',') : ''
  const lacking = (whoKey ? whoKey.split(',') : []).filter((w) => !view.get(w)?.links['pins\u0000outbound'])
  useEffect(() => {
    if (lacking.length) void egdb.load(lacking, [['pins', 'outbound']])
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [egdb, lacking.join(',')])
  const pinnedIds = useMemo(() => [...new Set((whoKey ? whoKey.split(',') : []).flatMap((w) => others(view, w, ['pins', 'outbound'])))], [view, whoKey])
  // Off: a read that matches nothing (an empty list of entities would be no filter at all).
  const log = useLog(unassignedLog(whoKey ? whoKey.split(',') : ['\u0000none']))
  const takenIds = useMemo(() => (whoKey ? unassignedFrom(log.events, whoKey.split(','), limit * 2) : []), [log.events, whoKey, limit])
  const pinned = useItemsOf(pinnedIds, viewer, overview)
  const taken = useItemsOf(takenIds, viewer, overview)
  const unassigned = useMemo(
    () =>
      taken
        .filter((i) => {
          const info = infoOf(view, i.id)
          return !(info?.type === 'topic' && info.params.open === false && info.via !== 'notes')
        })
        .slice(0, limit),
    [taken, view, limit],
  )
  return { pinned, unassigned }
}

/** The most the lists hold. */
const LISTED_LIMIT = 5000

/**
 * What the lists show (shared/reads.ts `LISTED`), from egdb's `find`: every item someone has or owns, the most recently
 * touched first, as the lists read them. A change made here moves an item in or out at once (egdb's `localize`); one
 * made elsewhere, on an item this window hasn't loaded, shows when `changed` next ticks (the backend says something
 * changed), which asks egdb again. What was listed stays shown while it does.
 */
export function useListed(viewer: string, overview: BackendOverview | null, changed: number): Item[] {
  const view = useEntityView()
  const found = useFind({ filter: LISTED, limit: LISTED_LIMIT, pageSize: 1000 })
  const { refresh } = found
  const asked = useRef(changed)
  useEffect(() => {
    if (asked.current === changed) return
    asked.current = changed
    refresh()
  }, [changed, refresh])
  const held = useRef<string[]>([])
  if (found.done || found.rows.length) held.current = found.rows.map((r) => r.id)
  const idKey = held.current.filter((id) => isListed(view, id)).join(',')
  const ids = useMemo(() => (idKey ? idKey.split(',') : []), [idKey])
  const items = useItemsOf(ids, viewer, overview)
  return useMemo(() => [...items].sort(byTouched), [items])
}

/** The backend's overview with the lists, read from egdb (`useListed`). */
export function useOverview(backend: BackendOverview, changed: number): Overview {
  const items = useListed(backend.me.id, backend, changed)
  return useMemo(() => ({ ...backend, items }), [backend, items])
}
