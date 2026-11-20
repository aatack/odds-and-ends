// The notes view's tree, read from egdb-client's cache (egdb.ts): each note's values and its links (its notes, in
// order; what it sits in; how many comments; who has it), loaded as the tree is opened and kept up to date by the
// change feed. A change is egdb ops, written through the cache: it shows at once, the engine checks and applies it
// (`/egdb/write`), and the cache reads back what it made of it. A note made here has its id chosen here, so there is
// nothing to swap once the backend has it.

import { useEffect, useMemo, useSyncExternalStore } from 'react'
import { computeWindow, op, pathKey, WILDCARD, type WalkQuery, type Egdb, type EntityView, type Filter, type LinkPair, type Op, type Value } from 'egdb-client'
import { useEgdb, useEntityView, useWalk } from 'egdb-client/react'
import type { ItemInfo, ItemKind } from '../../../shared/types'
import { legacyValues } from '../../../shared/legacy'
import { uuid } from '../state/cache'

/** The link groups each item in a tree is read with. */
const GROUPS: LinkPair[] = [
  ['notes', 'outbound'],
  ['comments', 'outbound'],
  ['assignees', 'outbound'],
  ['notes', 'inbound'],
  ['comments', 'inbound'],
  ['owns', 'inbound'],
  ['pins', 'outbound'],
  ['pins', 'inbound'],
]
const key = ([t, d]: LinkPair) => `${t}\u0000${d}`
/** The values an item's params leave out: how it stands, not what it was given (as engine/store.ts's STATE_KEYS). */
const STATE_KEYS = new Set(['type', 'cancelled', 'data', 'state', 'reactions'])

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

/** Sets a note's status (open, closed, or none: null) and nothing else: its owner and who has it stay as they are. */
export const setNoteOpen = (id: string, value: boolean | null) => write([op.set(id, 'open', value)])

/** Moves an item into another's notes (null: into none), out of wherever it sits now. */
export function moveNote(id: string, to: string | null): void {
  const at = active && placeOf(active.view(), id)
  if (at?.parent === to && at?.via === 'notes') return
  write([...(at ? [op.unlink(at.parent, id, at.via)] : []), ...(to ? [op.link(to, id, 'notes')] : [])])
}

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

/** What an item sits in, by which link: its notes or its comments. */
function placeOf(view: EntityView, id: string): { parent: string; via: 'notes' | 'comments' } | null {
  const links = view.get(id)?.links ?? {}
  for (const via of ['notes', 'comments'] as const) {
    const l = links[key([via, 'inbound'])]?.[0]
    if (l) return { parent: l.source, via }
  }
  return null
}

const others = (view: EntityView, id: string, pair: LinkPair) =>
  (view.get(id)?.links[key(pair)] ?? []).map((l) => (pair[1] === 'outbound' ? l.destination : l.source))

/** One line saying what an item is: a topic's text; anything else its title or name, as its type's `describe` mostly does. */
function describe(type: string, p: Record<string, unknown>): string {
  if (type === 'topic') return String(p.text ?? '')
  return String(p.title || p.name || p.username || p.url || p.path || p.text || type)
}

/** An item as the view reads it, from its record; undefined while its values aren't loaded. */
function infoOf(view: EntityView, id: string): ItemInfo | undefined {
  const raw = view.get(id)?.values
  if (!raw?.type) return undefined
  const x = legacyValues(raw as Record<string, unknown>)
  const params = Object.fromEntries(Object.entries(x).filter(([k]) => !STATE_KEYS.has(k)))
  const type = String(x.type) as ItemKind
  const place = placeOf(view, id)
  // Made when (and by whom) it was put where it sits.
  const made = place && view.get(id)?.links[key([place.via, 'inbound'])]?.[0]?.event
  const owner = others(view, id, ['owns', 'inbound'])[0] ?? null
  const assignees = others(view, id, ['assignees', 'outbound'])
  // Done as the engine says (`done`): a topic nobody owns or has; anything else closed.
  const closed = type === 'topic' ? !owner && !assignees.length : x.open === false
  const summary = describe(type, params)
  return {
    id, parentId: place?.parent ?? null, via: place?.via ?? null, owner, type, params,
    createdBy: made?.author ?? '', createdAt: made?.timestamp ?? 0, closed,
    cancelled: false, data: null, actor: made?.author ?? '', summary, message: type === 'topic' ? summary : null,
    nextCheckAt: null, lastError: null, runs: 0, pins: others(view, id, ['pins', 'outbound']), pinnedIn: others(view, id, ['pins', 'inbound']),
    comments: others(view, id, ['comments', 'outbound']).length, notes: others(view, id, ['notes', 'outbound']).length,
    assignees,
  }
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
const FOLLOW = { [WILDCARD]: [['notes', 'outbound', null]] } as const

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
    follow: FOLLOW,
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

/**
 * A tree's notes as a reader for its text (shared/text.ts), read with egdb's walk: the walk is loaded into the cache
 * (`preloadWalk`, as `useWalk` does), with what each row shows (`load`), then read from it. For copying a topic's
 * focus as text, outside React.
 */
export async function loadNotes(egdb: Egdb, root: string): Promise<{ notes: (id: string) => ItemInfo[] }> {
  const query: WalkQuery = { follow: FOLLOW }
  let last = ''
  for (let round = 0; round < 50; round++) {
    const view = egdb.view()
    const w = computeWindow(view, { root: [root], query, offset: 0, limit: 20_000, lookahead: 0, maxSteps: 1_000_000 })
    const lacking = w.rows.map((r) => r.id).filter((id) => {
      const record = view.get(id)
      return !record?.values || (!record.local && GROUPS.some((g) => !record.links[key(g)]))
    })
    const now = `${w.missing.forward ? pathKey(w.missing.forward) : ''}|${lacking.join(',')}`
    if (now === '|' || now === last) break
    last = now
    if (w.missing.forward) await egdb.preloadWalk([root], query, w.missing.forward, 'forward')
    if (lacking.length) await egdb.load(lacking, GROUPS)
  }
  const view = egdb.view()
  return { notes: (id) => others(view, id, ['notes', 'outbound']).flatMap((k) => infoOf(view, k) ?? []) }
}
