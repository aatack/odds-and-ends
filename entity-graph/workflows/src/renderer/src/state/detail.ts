// An item with what its views need (`ItemInfoDetail`), read from the window's egdb as it renders: the shared model's
// `detailOf` over `useEntityView()`, loading what it lacks (`detailNeeds`) with egdb's `load`. Changes made here show at
// once (egdb's pending writes), and anyone else's as the change feed brings them. Only what the backend keeps in memory
// (the bot running on an item, a script's runs) comes from the overview, laid over.

import { useEgdb, useEntityView } from 'egdb-client/react'
import { useEffect, useMemo } from 'react'
import { detailNeeds, detailOf, inferredDetailOf, infoOf, others } from '../../../shared/model'
import { useMadeBy } from './items'
import type { BackendOverview, ItemInfo, ItemInfoDetail } from '../../../shared/types'

/** What the overview says only the backend knows, laid over an item read from egdb. */
export function withRuntime(info: ItemInfo | undefined, overview: BackendOverview | null): ItemInfo | undefined {
  const r = info && overview?.scriptRuns?.[info.id]
  return r ? { ...info!, ...r } : info
}

/** An item's details: null while loading (`loading`), or for an id no item has that looks like nothing. */
export function useItemDetail(id: string | null, viewer: string, overview: BackendOverview | null): { detail: ItemInfoDetail | null; loading: boolean } {
  const egdb = useEgdb()
  const view = useEntityView()
  const needs = id ? detailNeeds(view, id) : []
  const needKey = JSON.stringify(needs)
  useEffect(() => {
    for (const n of needs) void egdb.load(n.ids, n.groups)
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [egdb, needKey])
  const loading = !!id && needs.some((n) => n.ids.includes(id))
  // Who made it and what is in its chat, and when, which a plain load doesn't bring.
  useMadeBy(useMemo(() => (id ? [id, ...others(view, id, ['comments', 'outbound'])] : []), [view, id]))
  const detail = useMemo(() => {
    if (!id || loading) return null
    const d = detailOf(view, id, viewer, (i) => withRuntime(infoOf(view, i), overview), overview?.running?.[id] ?? null)
    return d ?? inferredDetailOf(id)
  }, [view, id, viewer, overview, loading])
  return { detail, loading }
}
