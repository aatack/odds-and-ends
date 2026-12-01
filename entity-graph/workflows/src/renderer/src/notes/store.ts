// The notes view's tree, read from egdb-client's cache (egdb.ts): each note's values and its links (its notes, in
// order; what it sits in; how many comments; who has it), loaded as the tree is opened and kept up to date by the
// change feed. A change is egdb ops, written through the cache: it shows at once, the engine checks and applies it
// (`/egdb/write`), and the cache reads back what it made of it. A note made here has its id chosen here, so there is
// nothing to swap once the backend has it.

import { useEffect, useMemo, useSyncExternalStore } from 'react'
import { op, type Egdb, type EntityView, type Filter, type Op, type Value } from 'egdb-client'
import { useEgdb, useEntityView, useWalk } from 'egdb-client/react'
import type { ItemInfo } from '../../../shared/types'
import { GROUPS, infoOf, key, others } from '../../../shared/model'
import { NOTES_FOLLOW } from '../../../shared/reads'
import { uuid } from '../state/cache'

let error: string | null = null
const listeners = new Set<() => void>()
const emit = () => {
  for (const l of listeners) l()
}
/** The egdb of the tree on screen: what the changes below write through. */
let active: Egdb | null = null

/** Ids are chosen here, so they are what the backend has: nothing to resolve. Kept for the view's paths. */
export const resolve = (id: string): string => id

/** Writes ops through the cache (shown at once); a refusal takes them off and says why. */
function write(ops: Op[]): void {
  if (!active || !ops.length) return
  error = null
  emit()
  active.write(ops).catch((e: unknown) => {
    error = (e as Error).message
    emit()
  })
}

/** Makes a note in another, shown at once: answers its id. */
export function createNote(parent: string, params: Record<string, unknown>): string {
  const id = uuid()
  const values = Object.entries(params).filter(([, v]) => v !== undefined && v !== null)
  write([op.set(id, 'type', 'topic'), ...values.map(([k, v]) => op.set(id, k, v as Value)), op.link(parent, id, 'notes')])
  return id
}

/** Sets one value on an item (null clears it). */
export const setNoteValue = (id: string, key: string, value: unknown) => write([op.set(id, key, (value ?? null) as Value)])

/** Sets a note's checkbox (true unticked, false ticked, null none) and nothing else: its owner and who has it stay as they are. */
export const setNoteOpen = (id: string, value: boolean | null) => write([op.set(id, 'open', value)])

/**
 * Moves an item out of `from`'s notes (the note it is shown under here; null: none) into `to`'s (null: into none).
 * Anywhere else it sits, it stays: an item may sit in any number of places.
 */
export function moveNote(id: string, from: string | null, to: string | null): void {
  if (from === to) return
  write([...(from ? [op.unlink(from, id, 'notes')] : []), ...(to ? [op.link(to, id, 'notes')] : [])])
}

/** Puts an item in `to`'s notes too, leaving it wherever else it sits. */
export const linkNote = (id: string, to: string): void => write([op.link(to, id, 'notes')])

/** Says something went wrong, as a failed change does. */
export const notesError = (message: string) => {
  error = message
  emit()
}

export const clearNotesError = () => {
  error = null
  emit()
}

/** The tree as it is to be shown: what is loaded, with the changes not yet answered laid over it. */
export interface NotesTree {
  info: (id: string) => ItemInfo | undefined
  kids: (id: string) => string[]
}

const subscribe = (l: () => void) => {
  listeners.add(l)
  return () => void listeners.delete(l)
}

/** A row of the tree on screen: one path from the root, with the item at its end. */
export type NotesRow = { key: string; id: string; path: string[]; depth: number; info: ItemInfo; hasKids: boolean; collapsed: boolean }
/** What the tree is narrowed to: words to find, headings only, unticked boxes only. */
export type NotesFilters = { find: string; sectionsOnly: boolean; openOnly: boolean }

/** The values a row's words are found in (`describe`'s). */
const WORDS = ['text', 'title', 'name', 'username', 'url', 'path']

/**
 * The tree from `root`, as it is to be shown, by egdb's walk (`useWalk`): depth first, along `notes` links out of any
 * item, each item once along a path. Folded paths hide what is in them, unless something is being looked for: then
 * every row that matches is kept, with the rows it sits in. Sections only keeps the headings; open only keeps the
 * unticked boxes, and walks no further into a ticked one. Until the root is loaded, it is `seed`.
 */
export function useNotes(root: string, seed: ItemInfo, folded: readonly (readonly string[])[], f: NotesFilters): { tree: NotesTree; rows: NotesRow[]; error: string | null } {
  const egdb = useEgdb()
  active = egdb
  const view = useEntityView()
  const phrase = f.find.trim()
  const filtering = !!phrase || f.sectionsOnly || f.openOnly
  const include: Filter | undefined = filtering
    ? {
        and: [
          ...(phrase ? [{ or: WORDS.map((k) => ({ contains_ignore_case: { key: k, value: phrase } })) }] : []),
          ...(f.sectionsOnly ? [{ eq: { key: 'section', value: true } }] : []),
          ...(f.openOnly ? [{ eq: { key: 'open', value: true } }] : []),
        ],
      }
    : undefined
  const walked = useWalk({
    root: [root],
    follow: NOTES_FOLLOW,
    include,
    includeAncestors: filtering,
    descend: f.openOnly ? { not: { eq: { key: 'open', value: false } } } : undefined,
    collapsed: filtering ? [] : folded,
    limit: 20_000,
  })
  const { tree, rows, missing } = useMemo(() => {
    const tree: NotesTree = { info: (id) => infoOf(view, id) ?? (id === root ? seed : undefined), kids: (id) => others(view, id, ['notes', 'outbound']) }
    const rows: NotesRow[] = []
    for (const r of walked.rows) {
      const info = tree.info(r.id)
      if (info) rows.push({ key: r.key, id: r.id, path: r.path, depth: r.depth, info, hasKids: !!r.hasChildren, collapsed: r.collapsed && !!r.hasChildren })
    }
    // The root always heads the tree, even when nothing in it matches.
    if (rows[0]?.id !== root) rows.unshift({ key: root, id: root, path: [root], depth: 0, info: tree.info(root)!, hasKids: tree.kids(root).length > 0, collapsed: false })
    // What a row shows beyond its walk (who owns or has it, what it sits in, its counts) is loaded for the rows walked.
    const missing = rows.map((r) => r.id).filter((id) => {
      const record = view.get(id)
      return !record?.values || (!record.local && GROUPS.some((g) => !record.links[key(g)]))
    })
    return { tree, rows, missing }
    // The seed only stands in until the root is loaded.
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [view, root, walked.rows])
  const missingKey = missing.join(',')
  useEffect(() => {
    if (missing.length) void egdb.load(missing, GROUPS)
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [egdb, missingKey])
  const err = useSyncExternalStore(subscribe, () => error)
  return { tree, rows, error: err }
}

