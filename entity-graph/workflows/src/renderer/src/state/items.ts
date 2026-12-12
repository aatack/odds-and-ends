// Items as the lists read them (`Item`), read from the window's egdb as it renders: the shared model's `itemOf` over
// `useEntityView()`, loading what it lacks (`itemNeeds`) with egdb's `load`. And the finder's own lists, from egdb too:
// what is pinned to someone (their `pins` links) and what was taken off them (egdb's log of `assignees` links).

import { useEgdb, useEntityView, useFind, useLog } from 'egdb-client/react'
import { useEffect, useMemo, useRef } from 'react'
import type { Filter, LinkPair } from 'egdb-client'
import { GROUPS, inferredInfoOf, infoOf, itemNeeds, itemOf, key, others } from '../../../shared/model'
import { agentOf, byMade, recentAssigneesIn, scriptOwnerOf, userOf } from '../../../shared/overview'
import { byTouched, LISTED, unassignedFrom, unassignedLog } from '../../../shared/reads'
import type { BackendOverview, Item, ItemInfo, Overview } from '../../../shared/types'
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
/** `inferred`: an id no item has (a URL) is shown as the item it looks like (`inferredInfoOf`), as Find with AI's are. */
export function useItemsOf(ids: readonly string[], viewer: string, overview: BackendOverview | null, inferred = false): Item[] {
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
    () => (idKey ? idKey.split(',') : []).flatMap((id) => itemOf(view, id, viewer, (i) => withRuntime(infoOf(view, i) ?? (inferred ? (inferredInfoOf(i) ?? undefined) : undefined), overview), overview?.running?.[id] ?? null) ?? []),
    [view, idKey, viewer, overview, inferred],
  )
}

/**
 * What the finder shows for whoever it is for (any of `who`): what is pinned to them, and what was assigned to them
 * and no longer is, the latest first, at most `limit`.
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
  const unassigned = useMemo(() => taken.slice(0, limit), [taken, limit])
  return { pinned, unassigned }
}

/** The most the lists hold. */
const LISTED_LIMIT = 5000

/**
 * The ids egdb's `find` matches, from the window's egdb. A change made here moves an id in or out at once (egdb's
 * `localize`); one made elsewhere, on an item this window hasn't loaded, shows when `changed` next ticks (the backend
 * says something changed), which asks egdb again. What was found stays shown while it does.
 */
function useFound(filter: Filter, changed: number, limit = LISTED_LIMIT): string[] {
  const found = useFind({ filter, limit, pageSize: 1000 })
  const { refresh } = found
  const asked = useRef(changed)
  useEffect(() => {
    if (asked.current === changed) return
    asked.current = changed
    refresh()
  }, [changed, refresh])
  const held = useRef<string[]>([])
  if (found.done || found.rows.length) held.current = found.rows.map((r) => r.id)
  const idKey = held.current.join(',')
  return useMemo(() => (idKey ? idKey.split(',') : []), [idKey])
}

/**
 * What the lists show (shared/reads.ts `LISTED`), from egdb's `find`: every item someone has or owns, the most recently
 * touched first, as the lists read them.
 */
export function useListed(viewer: string, overview: BackendOverview | null, changed: number): Item[] {
  const items = useItemsOf(useFound(LISTED, changed), viewer, overview)
  return useMemo(() => [...items].sort(byTouched), [items])
}

const ofTypeOwned = (type: string): Filter => ({ and: [{ eq: { key: 'type', value: type } }, { has_link: { link_type: 'owns', direction: 'inbound' } }] })
/** The bots someone owns (only those run), the people, and the scripts someone owns. */
const BOTS = ofTypeOwned('bot')
const USERS: Filter = { eq: { key: 'type', value: 'user' } }
const SCRIPTS = ofTypeOwned('script')
/** What a bot's or script's entry reads besides an item's own: what is assigned to it. */
const HOLDER_GROUPS: LinkPair[] = [...GROUPS, ['assignees', 'inbound']]

/**
 * The backend's overview (only what its memory holds) with what egdb holds, read from the window's egdb: the bots,
 * people and scripts (shared/overview.ts), whoever the person signed in gave things to lately, and the lists
 * (`useListed`).
 */
export function useOverview(backend: BackendOverview, changed: number): Overview {
  const egdb = useEgdb()
  const view = useEntityView()
  const me = backend.me.id
  const items = useListed(me, backend, changed)
  const botIds = useFound(BOTS, changed)
  const userIds = useFound(USERS, changed)
  const scriptIds = useFound(SCRIPTS, changed)
  const all = useMemo(() => [...botIds, ...userIds, ...scriptIds], [botIds, userIds, scriptIds])
  const lacking = [...new Set([...itemNeeds(view, all), ...[...botIds, ...scriptIds].filter((id) => !view.get(id)?.links[key(['assignees', 'inbound'])])])]
  const lackKey = lacking.join(',')
  useEffect(() => {
    if (lackKey) void egdb.load(lackKey.split(','), HOLDER_GROUPS)
  }, [egdb, lackKey])
  useMadeBy(all)
  const overview = useMemo((): Overview => {
    const bots = botIds.flatMap((id) => agentOf(view, id, backend.botRuns?.[id]) ?? []).sort(byMade)
    const users = userIds.flatMap((id) => infoOf(view, id) ?? []).sort(byMade).flatMap((r) => userOf(view, r.id) ?? [])
    const checking = new Set(backend.checking ?? [])
    const scripts = scriptIds.flatMap((id) => scriptOwnerOf(view, id, backend.scriptRuns?.[id]?.nextCheckAt ?? null, checking.has(id)) ?? [])
    const given = items.filter((i) => i.assignees.length).map((i) => i.id)
    return {
      ...backend,
      me: (me && userOf(view, me)) || backend.me,
      bots, users, scripts, recentAssignees: recentAssigneesIn(view, given, me), items,
    }
  }, [view, backend, me, botIds, userIds, scriptIds, items])
  return overview
}

/**
 * The scripts each of these item types owns (`set_owner` to the type's name), from the window's egdb: each type's
 * `owns` links out (a type's name is an entity with no values), then the scripts, as the shared model reads them.
 */
export function useTypeScripts(types: readonly string[], overview: BackendOverview | null): Record<string, ItemInfo[]> {
  const egdb = useEgdb()
  const view = useEntityView()
  const typeKey = types.join(',')
  useEffect(() => {
    if (typeKey) void egdb.load(typeKey.split(','), [['owns', 'outbound']])
  }, [egdb, typeKey])
  const owned = useMemo(() => [...new Set((typeKey ? typeKey.split(',') : []).flatMap((t) => others(view, t, ['owns', 'outbound'])))], [view, typeKey])
  const needs = itemNeeds(view, owned)
  const needKey = needs.join(',')
  useEffect(() => {
    if (needKey) void egdb.load(needKey.split(','), GROUPS)
  }, [egdb, needKey])
  useMadeBy(owned)
  return useMemo(
    () =>
      Object.fromEntries(
        (typeKey ? typeKey.split(',') : []).map((t) => [
          t,
          others(view, t, ['owns', 'outbound']).flatMap((id) => {
            const info = withRuntime(infoOf(view, id), overview)
            return info?.type === 'script' ? [info] : []
          }),
        ]),
      ),
    [view, typeKey, overview],
  )
}
