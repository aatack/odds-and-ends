import type { Egdb } from 'egdb-client'
import { useSyncExternalStore } from 'react'
import type { Draft } from './answers'
import { DAY, dayOf } from './dates'
import { last, layerOf, parent, reachable, setNow, startOf, tree } from './model'

export type Look = 'graph' | 'cols'

/** What the page shows. `actions.ts` changes it and calls `draw`. */
export const ui = {
  look: (localStorage.getItem('look') === 'graph' ? 'graph' : 'cols') as Look,
  /** The path of the open item, from the top. */
  focus: '',
  /** The path that was asked for: an item that hasn't started on the chosen day comes back with its day. */
  wish: '',
  /** The first day with an event, today, and the chosen day. */
  first: 0,
  today: dayOf(Date.now()),
  day: dayOf(Date.now()),
  /** Items opened in place in the graph. */
  open: new Set<string>(),
  /** The chosen row of each column. */
  cursor: new Map<string, string>(),
  /** Whether the graph was moved by hand. */
  roamed: false,
  dialing: false,
  /** A column to scroll to its chosen row. */
  seek: null as string | null,
  /** A decision whose form takes the keyboard when it shows. */
  asking: null as string | null,
  toast: null as { text: string; undo?: () => void } | null,
  drafts: new Map<string, Draft>(),
  /** Which page of this tab's history is on screen, and the last one. */
  page: 0,
  pages: 0,
  /** How the last change should show. */
  how: {} as DrawOptions,
}
export const db = { current: null as unknown as Egdb }

export interface DrawOptions {
  /** Move the graph to the open item. */
  move?: boolean
  quick?: boolean
  /** A card that stays where it is on the screen. */
  anchor?: string
}

let version = 0
const listeners = new Set<() => void>()
const subscribe = (listener: () => void) => {
  listeners.add(listener)
  return () => listeners.delete(listener)
}
/** Only `App` uses this: one change draws the page once, from the top. */
export const useVersion = () => useSyncExternalStore(subscribe, () => version)

/** Shows what has changed in `ui` or in the tree. */
export function draw(options: DrawOptions = {}) {
  setDays()
  const { root } = tree()
  while (ui.focus !== root && !reachable(ui.focus)) ui.focus = parent(ui.focus) || root
  if (ui.look === 'cols') for (let p = ui.focus; p !== root; p = parent(p)) ui.cursor.set(parent(p), last(p))
  ui.how = options
  version++
  listeners.forEach((listener) => listener())
}

export const isLive = () => ui.day === ui.today
/** Keeps the days in step with the clock and the data. A live page stays live after midnight. */
export function setDays() {
  const live = isLive()
  ui.today = dayOf(Date.now())
  if (live) ui.day = ui.today
  const { root, items } = tree()
  ui.first = Math.min(ui.today - 30, items.has(root) ? dayOf(startOf(root)) : ui.today)
  setNow(isLive() ? Infinity : (ui.day + 1) * DAY)
}
export const within = (day: number) => Math.min(ui.today, Math.max(ui.first, day))
export const draftOf = (id: string) => {
  const draft = ui.drafts.get(id) ?? { on: null, picks: [] }
  ui.drafts.set(id, draft)
  return draft
}
/** The row that is chosen in a column. */
export const chosen = (path: string) => {
  const { order } = layerOf(last(path))
  const id = ui.cursor.get(path)
  return id && order.includes(id) ? id : order[0]
}
export const still = matchMedia('(prefers-reduced-motion: reduce)').matches
