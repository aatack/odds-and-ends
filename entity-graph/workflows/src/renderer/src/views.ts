// What the content pane shows: a stack of views, kept in local storage so it
// survives a reload. Opening a view puts it on top; Back takes it off.

import { atom, useAtom } from 'jotai'
import { atomWithStorage, createJSONStorage } from 'jotai/utils'

/**
 * A view. `items` is every item, to filter, open or add to: what shows when the
 * stack is empty. `item` shows one item as its type is shown (an item as its
 * chat, anything else as its details); `debug` shows its whole state as JSON.
 * `integrations` and `mcp` are the app's settings pages; `types` the item types and their actions. `bots` lists the
 * bots (each opens as an `item`: its settings, runs and own chat). More kinds of view go here.
 */
export type View = (
  /** The person signed in's assignments (their item, on its Assignments view): also what an empty stack shows. */
  | { kind: 'items' }
  /** Home: how the app works (the paradigm the bots are given), as a person reads it. */
  | { kind: 'home' }
  // 'event' is the old word for an item, kept: the stack is in local storage.
  | { kind: 'event'; id: string }
  | { kind: 'debug'; id: string }
  | { kind: 'integrations' }
  | { kind: 'mcp' }
  | { kind: 'phone' }
  | { kind: 'types' }
  | { kind: 'bots' }
  /** The edit log: of one item, given its id; else of everything. */
  | { kind: 'log'; id?: string }
) & {
  /** What its inbox's search line had, and what Find with AI found there: back as it was when Back returns to it. */
  find?: KeptFind
}

export type KeptFind = { text: string; found?: string[] }

// Storage can throw (a private window, cleared site data): then the stack just isn't kept.
const storage = createJSONStorage<View[]>(() => {
  try {
    return localStorage
  } catch {
    return sessionStorage
  }
})

export const viewsAtom = atomWithStorage<View[]>('workflows.views', [], storage, { getOnInit: true })

/**
 * The views Back took off, the most recent last: Forward puts them back on, as a
 * browser's history does. Going anywhere new clears it.
 */
export const forwardAtom = atomWithStorage<View[]>('workflows.forward', [], storage, { getOnInit: true })

/** How many views the stack, and what Back took off, keep: the oldest go first. */
export const HISTORY_LIMIT = 250

/** A view as a key: its kind and item, not what it keeps (`find`), and where it is on the stack. */
export const viewKeyOf = (views: View[]): string => {
  const v = views[views.length - 1]
  return v ? `${views.length}:${v.kind}:${'id' in v ? v.id : ''}` : 'home'
}

/** What home (nothing on the stack) keeps of its search line: the views keep theirs in themselves. */
const homeFindAtom = atomWithStorage<KeptFind | null>('workflows.homeFind', null, createJSONStorage(() => localStorage), { getOnInit: true })

/** What the view on screen keeps of its search line, and how to keep more. */
export function useKeptFind(): [KeptFind | undefined, (k: KeptFind) => void] {
  const [views, setViews] = useAtom(viewsAtom)
  const [home, setHome] = useAtom(homeFindAtom)
  const kept = views.length ? views[views.length - 1].find : (home ?? undefined)
  const keep = (k: KeptFind) => {
    if (!views.length) return setHome(k)
    setViews((vs) => (vs.length ? [...vs.slice(0, -1), { ...vs[vs.length - 1], find: k }] : vs))
  }
  return [kept, keep]
}

/** Two views are the same view: the same kind, of the same item. */
export const sameView = (a: View | undefined, b: View): boolean =>
  !!a && a.kind === b.kind && ('id' in a ? a.id : null) === ('id' in b ? b.id : null) 

/** Bumped to put the cursor in the items view's search line (Ctrl+L, when that view is already showing). */
export const searchFocusAtom = atom(0)

/**
 * The right-click menu on an item, while it is open: where, and for which item; and, if what was pressed can be edited
 * where it is (a comment in a chat, a note in a tree), how to start editing it there (the menu's Edit).
 */
/**
 * The item menu, open at a point on an item. `edit`: its Edit, where it was pressed. `move`: Move to and Put in it, where
 * a tree can pick the other end (the notes view): `into` true moves the item into what is picked next, false puts what
 * is picked next into it.
 */
/** Where an item was shown, when the menu was opened on it: in the comments or notes of `parent`. */
export type Shown = { parent: string; via: 'notes' | 'comments' }
export const menuAtom = atom<{ x: number; y: number; id: string; edit?: () => void; move?: (into: boolean) => void; from?: Shown } | null>(null)

/** The task whose title is being renamed in its view's header, as the item menu's Rename asks. */
export const renameAtom = atom<string | null>(null)

/**
 * What is typed in each item's chat input and not yet sent, by item id: kept so
 * that going to another view mid-sentence loses nothing. Sending clears it.
 */
export const draftsAtom = atomWithStorage<Record<string, string>>('workflows.drafts', {}, createJSONStorage(() => localStorage), {
  getOnInit: true,
})

/** The drafts without the empty ones, or the same object when there are none to drop. */
export const withoutEmpty = (drafts: Record<string, string>): Record<string, string> =>
  Object.values(drafts).every((t) => t.trim())
    ? drafts
    : Object.fromEntries(Object.entries(drafts).filter(([, t]) => t.trim()))

/** Ctrl+F's phrase in the view on screen, while its find line is open; null while it is closed. */
export const findAtom = atom<string | null>(null)

/** Bumped to put the cursor in the find line (Ctrl+F, when it is already open). */
export const findFocusAtom = atom(0)

/** The tasks the person here has had on screen lately, the most recent first: the finder's "Recently viewed". Kept here, not in the store. */
export const viewedAtom = atomWithStorage<string[]>('workflows.viewed', [], createJSONStorage(() => localStorage), { getOnInit: true })


/** When each task was last opened here (kept across reloads): Next passes over those seen in the last `VIEWED_LATELY_MS`. */
export const viewedAtAtom = atomWithStorage<Record<string, number>>('workflows.viewedAt', {}, createJSONStorage(() => localStorage), { getOnInit: true })
export const VIEWED_LATELY_MS = 30 * 60 * 1000

/** Which of the person's items Next opens first: the last given (the default) or the first. Only this window's; bots keep their own order. */
export const NEXT_ORDERS = [
  { id: 'newest', name: 'Newest' },
  { id: 'oldest', name: 'Oldest' },
] as const
export type NextOrder = (typeof NEXT_ORDERS)[number]['id']
export const nextOrderAtom = atomWithStorage<NextOrder>('workflows.nextOrder', 'newest', createJSONStorage(() => localStorage), { getOnInit: true })

/**
 * An item's other view, opened from a chat's or a tree's margin: over the page, its top left at the right of the icon
 * pressed (`button`; beneath its row, `anchor`, on a phone), as a comment thread opens beside a document: it has the
 * keys and the wheel while open; pressing outside it, or its icon again, closes it.
 */
export const previewAtom = atom<{ id: string; as: 'comments' | 'notes' | 'pins'; anchor: HTMLElement; button: HTMLElement } | null>(null)
