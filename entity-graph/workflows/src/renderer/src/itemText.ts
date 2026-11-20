// An item as text (shared/text.ts, as bots read it), worked out here from the window's egdb: to copy it without asking
// the backend. What the cache lacks is loaded first, with egdb's own reads.

import type { ItemInfoDetail, Overview } from '../../shared/types'
import { viewText, type Reader, type Size } from '../../shared/text'
import { nameOf } from './people'
import { loadDetail, loadNotes } from '../../shared/reads'
import { infoOf } from '../../shared/model'
import type { Egdb } from 'egdb-client'

/** How many messages, rows or values a focus copied from the window shows: far more than a bot's default, to export. */
export const COPY_LIMIT = 2500

export async function itemText(egdb: Egdb, id: string, size: Size, overview: Overview, opts: { counts?: boolean } = {}): Promise<string | null> {
  // Each item read with egdb's own loads into the window's cache (shared/reads.ts `loadDetail`).
  const details = new Map<string, ItemInfoDetail>()
  const known = (i: string) => details.get(i) ?? null
  const fetch = async (i: string) => {
    const d = known(i) ?? (await loadDetail(egdb, i, overview.me.id || egdb.author))
    if (d) details.set(i, d)
    return d
  }
  const root = await fetch(id)
  if (!root) return null
  // A topic's tree, read with egdb's walk into the window's cache (the notes view's own read): for its focus, shown
  // whichever view it opens on.
  const tree = size === 'focus' && root.info.type === 'topic' ? await loadNotes(egdb, id) : null
  const read: Reader = {
    info: (i) => known(i)?.info ?? infoOf(egdb.view(), i) ?? null,
    children: (i) => known(i)?.item?.children ?? [],
    notes: (i) => tree?.notes(i) ?? [],
  }
  const who = { name: (a: string) => nameOf(overview, a.replace(/^bot:/, '')), person: (a: string) => overview.users.some((u) => u.id === a) }
  return viewText(read, id, size, { ids: false, who, limit: COPY_LIMIT, ...opts })
}
