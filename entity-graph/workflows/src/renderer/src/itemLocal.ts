import { useAtom } from 'jotai'
import { atomWithStorage, createJSONStorage } from 'jotai/utils'
import { useCallback } from 'react'
import { displayOf, type Display } from '../../shared/views'
import type { ItemKind } from '../../shared/types'

// What this window keeps of each item for itself, by id, in local storage (the window's own state, not the store's):
// for now, the view it was last shown in. An entry not touched in `KEEP_MS` is swept out as the window starts; an
// item gone from the store leaves its entry till then, which is fine.

type Local = {
  /** When it was last changed. */
  at: number
  /** The view picked here (`c`, `n`, Shift+C/N, the header's menu). */
  display?: Display
  /** The item's own `display` when it was picked: once that changes (a bot sets it), the item's wins again. */
  over?: unknown
}

const KEEP_MS = 30 * 24 * 60 * 60 * 1000
const KEY = 'workflows.itemLocal'

/** The entries, without those older than `KEEP_MS`. */
const swept = (all: Record<string, Local>): Record<string, Local> => {
  const now = Date.now()
  return Object.fromEntries(Object.entries(all).filter(([, l]) => now - (l?.at ?? 0) < KEEP_MS))
}

const storage = createJSONStorage<Record<string, Local>>(() => localStorage)
const kept = (() => {
  try {
    const all = swept(JSON.parse(localStorage.getItem(KEY) ?? '{}'))
    localStorage.setItem(KEY, JSON.stringify(all))
  } catch {
    // Unreadable: started afresh below.
  }
  return atomWithStorage<Record<string, Local>>(KEY, {}, storage, { getOnInit: true })
})()

type Shown = { id: string; type: ItemKind; params: Record<string, unknown> }

/** The view an item is shown in here, and how to change it: picked here, unless the item's own has changed since. */
export function useLocalDisplay(item: Shown | null): [Display | null, (display: Display) => void] {
  const [all, setAll] = useAtom(kept)
  const mine = item ? all[item.id] : undefined
  const shown = !item ? null : mine?.display && mine.over === item.params.display ? mine.display : displayOf(item)
  const pick = useCallback(
    (display: Display) => {
      if (!item) return
      setAll((a) => ({ ...a, [item.id]: { ...a[item.id], at: Date.now(), display, over: item.params.display } }))
    },
    // eslint-disable-next-line react-hooks/exhaustive-deps
    [item?.id, item?.params.display, setAll],
  )
  return [shown, pick]
}

/** Sets the view an item is shown in here, from outside its view (the item menu's Open as). */
export function useSetLocalDisplay(): (item: { id: string; params: Record<string, unknown> }, display: Display) => void {
  const [, setAll] = useAtom(kept)
  return useCallback(
    (item, display) => setAll((a) => ({ ...a, [item.id]: { ...a[item.id], at: Date.now(), display, over: item.params.display } })),
    [setAll],
  )
}
