import { groupKey, type LinkPair } from 'egdb-client'
import { useEgdb, useEntity } from 'egdb-client/react'
import { useAtom, useAtomValue } from 'jotai'
import { useCallback, useEffect, useMemo, useRef, useState, useSyncExternalStore } from 'react'
import type { Catalog, WorkflowsAPI } from '../../shared/types'
import { browserApi, inBrowser } from './phone'
import { Cache, withOptimism } from './state/cache'
import { useItemDetail } from './state/detail'
import { useItemsOf, useOverview } from './state/items'
import { loadItems } from '../../shared/reads'
import { GROUPS, others } from '../../shared/model'
import { forwardAtom, HISTORY_LIMIT, sameView, nextOrderAtom, VIEWED_LATELY_MS, viewedAtAtom, viewedAtom, viewsAtom, type View } from './views'

declare global {
  interface Window {
    workflows: WorkflowsAPI
  }
}

let raw: WorkflowsAPI | null = null
let wrapped: WorkflowsAPI | null = null
const rawApi = (): WorkflowsAPI => (raw ??= window.workflows ?? browserApi())
/** What the app shows, kept between draws (state/cache.ts); on the phone, across reloads too. */
/** How the view on screen last changed (`<html data-nav>`): a theme with motion moves the new view to match. */
const navigated = (how: 'open' | 'back' | 'forward') => {
  if (typeof document !== 'undefined') document.documentElement.dataset.nav = how
}

export const cache = new Cache(rawApi, inBrowser ? localStorage : null)
/**
 * The app's calls: the preload's in the app's window; in a browser (the phone), straight to the backend (phone.ts).
 * Its common changes are drawn at once, before the backend answers (`withOptimism`).
 */
export const api = (): WorkflowsAPI => (wrapped ??= withOptimism(rawApi(), cache))

const CATALOG_KEY = 'workflows.catalog'

/** What Next reads of the person signed in: what is assigned to them (`assignees` links into them). */
const ASSIGNED: LinkPair[] = [['assignees', 'inbound']]

/** Everything the app shows, kept in step with the main process. */
export function useWorkflows() {
  const shown = useSyncExternalStore(cache.subscribe, cache.get)
  // Each time the backend says something changed: the lists ask egdb again for what this window hasn't loaded.
  const [changed, setChanged] = useState(0)
  const overview = useOverview(useMemo(() => shown.overview ?? cache.overview(), [shown.overview]), changed)
  const [views, setViews] = useAtom(viewsAtom)
  const [forwards, setForwards] = useAtom(forwardAtom)
  const view = views[views.length - 1] ?? null
  // Home (the items view, or nothing on the stack) is the person signed in: their item, as any other is shown.
  const selected = view && 'id' in view ? view.id : overview.me.id || null
  // Read from the window's egdb as it renders (state/detail.ts): changes made here show at once.
  const egdb = useEgdb()
  const { detail: loaded, loading } = useItemDetail(selected ?? null, overview.me.id || egdb.author, shown.overview)
  // EXCEPTION to drawing at once whatever the cache has, loaded or not (approved by aatack in topic 42f1c387; listed in
  // docs/special-rules.md): while the next item loads, the last one stays drawn. Blanking to "Loading…" for a few
  // frames, then drawing the item, flickered on going back and forth. `loading` still says so. Don't copy this elsewhere.
  const last = useRef<typeof loaded>(null)
  if (loaded) last.current = loaded
  if (!selected) last.current = null
  const detail = loaded ?? (loading ? last.current : null)
  const [error, setError] = useState<string | null>(null)
  const [empty, setEmpty] = useState(false)
  // The catalog (types and presets) hardly changes: on the phone the kept one is drawn with at once.
  const [catalog, setCatalog] = useState<Catalog | null>(() => {
    try {
      return inBrowser ? (JSON.parse(localStorage.getItem(CATALOG_KEY) ?? 'null') as Catalog | null) : null
    } catch {
      return null
    }
  })
  useEffect(
    () =>
      void api()
        .catalog()
        .then((c) => {
          setCatalog(c)
          if (inBrowser) localStorage.setItem(CATALOG_KEY, JSON.stringify(c))
        }, () => {}),
    [],
  )

  // A change made here that the backend refused: it is taken off the screen, and this says why.
  useEffect(() => cache.onError(setError), [])
  // Listened to once: each change refreshes what is here (the item on screen with it).
  useEffect(() => {
    void cache.refresh()
    return api().onChange(() => {
      setChanged((n) => n + 1)
      void cache.refresh()
    })
  }, [])
  // On the phone, the items in the person's lists are loaded into egdb's cache ahead, so opening one is instant.
  const ahead = useMemo(
    () => (inBrowser ? overview.items.filter((i) => (i.withYou || i.assignees.includes(overview.me.id) || i.owner === overview.me.id)).slice(0, 40).map((i) => i.id) : []),
    [overview],
  )
  useEffect(() => {
    if (ahead.length) void egdb.load(ahead, GROUPS)
  }, [egdb, ahead.join(',')])

  /** Runs a change, showing what went wrong if it fails. */
  const act = useCallback(async (fn: () => Promise<unknown>) => {
    setError(null)
    try {
      await fn()
    } catch (e) {
      setError((e as Error).message.replace(/^Error invoking remote method '\w+': (Error: )?/, ''))
    }
  }, [])

  const [viewedAt, setViewedAt] = useAtom(viewedAtAtom)
  const nextOrder = useAtomValue(nextOrderAtom)
  /**
   * The history is two stacks, each kept to `HISTORY_LIMIT`: the views opened (the top on screen), and those Back took
   * off. Opening a view puts it on top and clears what Back took off; Back moves the top view onto the other stack;
   * Forward moves it back. Nothing else changes either.
   */
  const open = useCallback(
    (v: View) => {
      setError(null)
      setEmpty(false)
      // Opening the view already on screen opens nothing new.
      if (!sameView(views[views.length - 1], v)) navigated('open')
      if (!sameView(views[views.length - 1], v)) setViews([...views, v].slice(-HISTORY_LIMIT))
      setForwards([])
    },
    [views, setViews, setForwards],
  )

  /** Takes the top view off the stack, keeping it for Forward. */
  const back = useCallback(() => {
    if (!views.length) return
    navigated('back')
    setViews(views.slice(0, -1))
    setForwards([...forwards, views[views.length - 1]].slice(-HISTORY_LIMIT))
  }, [views, setViews, forwards, setForwards])

  /** Puts the view Back last took off on top of the stack again. */
  const forward = useCallback(() => {
    if (!forwards.length) return
    navigated('forward')
    setViews([...views, forwards[forwards.length - 1]].slice(-HISTORY_LIMIT))
    setForwards(forwards.slice(0, -1))
  }, [views, setViews, forwards, setForwards])

  // What was opened here in the last half hour, and when: Next passes over it, unless someone has changed it since.
  const viewedLately = useCallback(() => {
    const since = Date.now() - VIEWED_LATELY_MS
    return Object.fromEntries(Object.entries(viewedAt).filter(([, at]) => at > since))
  }, [viewedAt])

  // What is assigned to the person signed in, as the window's egdb has it: kept loaded (their `assignees` links, and
  // those items as the lists read them), and up to date by its change feed. The person signed in, known before the overview is.
  const me = egdb.author
  const mine = useEntity(me, ASSIGNED)
  const assignedIds = useMemo(() => (mine.links[groupKey('assignees', 'inbound')] ?? []).map((l) => l.source), [mine])
  useItemsOf(assignedIds, me, shown.overview)

  /**
   * Next: the next item assigned to the human that they have not looked at in the last half hour, or that someone else
   * has changed since they did (as a bot passes over what it ran on lately), never the one on screen. None, and the list says nothing needs them.
   * The last given first, or the first given with the menu's "Next opens: Oldest" (`nextOrderAtom`), read from the window's egdb (loaded first, if it isn't yet), so it opens at once.
   */
  const next = useCallback(async () => {
    const viewed = viewedLately()
    if (!egdb.view().get(me)?.links[groupKey('assignees', 'inbound')]) await egdb.load([me], ASSIGNED)
    const given = egdb.view().get(me)?.links[groupKey('assignees', 'inbound')] ?? []
    const items = new Map((await loadItems(egdb, given.map((l) => l.source), me)).map((i) => [i.id, i]))
    const view = egdb.view()
    // Changed by someone else since it was viewed here: given again, or something said in it, by anyone but me.
    const changed = (id: string, by: { author: string; timestamp: number } | null) =>
      (!!by && by.author !== me && by.timestamp > viewed[id]) ||
      others(view, id, ['comments', 'outbound']).some((c) => {
        const made = view.get(c)?.set?.type
        return !!made && made.author !== me && made.timestamp > viewed[id]
      })
    const id =
      (nextOrder === 'oldest' ? [...given] : [...given].reverse()).find((l) => {
        // Done, or waiting on something, or not an item: not their turn.
        if (!items.get(l.source)?.withYou) return false
        if (l.source === selected) return false
        return !(l.source in viewed) || changed(l.source, l.event ?? null)
      })?.source ?? null
    if (id) open({ kind: 'event', id })
    else setEmpty(true)
  }, [selected, open, viewedLately, egdb, me, nextOrder])

  // What the finder reads as recent: what was viewed here, and who there is.
  const [viewed, setViewed] = useAtom(viewedAtom)
  const recent = useMemo(() => ({ me: overview.me.id, viewed, users: overview.users, bots: overview.bots }), [overview.me.id, viewed, overview.users, overview.bots])
  const markViewed = useCallback(
    (id: string) => {
      setViewed((v) => [id, ...v.filter((x) => x !== id)].slice(0, 50))
      setViewedAt((v) => {
        // Kept only while it still counts as lately.
        const since = Date.now() - VIEWED_LATELY_MS
        return { ...Object.fromEntries(Object.entries(v).filter(([, at]) => at > since)), [id]: Date.now() }
      })
    },
    [setViewed, setViewedAt],
  )
  // Every item on screen is viewed, whichever view shows it (its chat, its notes, its focus): Next passes over it.
  const shownId = view?.kind === 'event' ? view.id : null
  useEffect(() => {
    if (shownId) markViewed(shownId)
  }, [shownId, markViewed])

  return { recent, markViewed, overview, view, views, detail, loading, unsent: shown.unsent, offline: shown.offline, catalog, selected, open, back, forward, canForward: forwards.length > 0, next, act, error, empty }
}
