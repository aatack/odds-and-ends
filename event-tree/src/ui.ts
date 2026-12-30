import type { Draft } from './answers'
import type { Db } from './db'
import { DAY, dayOf } from './dates'
import { setNow, startOf, tree } from './model'

export type Look = 'graph' | 'cols'

/** What the page shows. Views read it, and `main` changes it and draws again. */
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
  toast: null as { text: string; undo?: () => void } | null,
  drafts: new Map<string, Draft>(),
}
export const db = { current: null as unknown as Db }

export interface DrawOptions {
  /** Move the graph to the open item. */
  move?: boolean
  quick?: boolean
  /** A card that stays where it is on the screen. */
  anchor?: string
}
/** What the views can ask for. `main` fills it in. */
export const act = {} as {
  draw(options?: DrawOptions): void
  go(path: string): void
  setDay(day: number): void
  openDial(on: boolean): void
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

export const $ = <T extends Element = HTMLElement>(selector: string, from: ParentNode = document) => from.querySelector<T>(selector)!
export const still = matchMedia('(prefers-reduced-motion: reduce)').matches
