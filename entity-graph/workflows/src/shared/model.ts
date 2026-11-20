// What an item is, worked out from egdb's record of it (its values and its link groups): one meaning for the window
// and the backend, each reading the record with egdb-client (a hook's `useEntityView()`, or `egdb.view()` once loaded).
// Pure: nothing here reads or loads anything.

import type { EntityView, LinkPair } from 'egdb-client'
import type { ItemInfo, ItemKind } from './types'
import { legacyValues } from './legacy'

/** The link groups each item in a tree is read with. */
export const GROUPS: LinkPair[] = [
  ['notes', 'outbound'],
  ['comments', 'outbound'],
  ['assignees', 'outbound'],
  ['notes', 'inbound'],
  ['comments', 'inbound'],
  ['owns', 'inbound'],
  ['pins', 'outbound'],
  ['pins', 'inbound'],
]
export const key = ([t, d]: LinkPair) => `${t}\u0000${d}`
/** The values an item's params leave out: how it stands, not what it was given (as engine/store.ts's STATE_KEYS). */
export const STATE_KEYS = new Set(['type', 'cancelled', 'data', 'state'])
/** Entities that are no item: the app's own (`wf.*`), and an older build's leftovers (widgets, processes, searches, approvals). */
export const notAnItem = (type: string) => type.startsWith('wf.') || ['widget', 'process', 'search', 'approval'].includes(type)

/** What an item sits in, by which link: its notes or its comments. */
export function placeOf(view: EntityView, id: string): { parent: string; via: 'notes' | 'comments' } | null {
  const links = view.get(id)?.links ?? {}
  for (const via of ['notes', 'comments'] as const) {
    const l = links[key([via, 'inbound'])]?.[0]
    if (l) return { parent: l.source, via }
  }
  return null
}

/**
 * The items at the other end of an item's links of a kind, in egdb's order: by sort key, and links with the same key in
 * the order they landed (egdb's seq; one not landed yet after those that have), as the server's id order can't say.
 */
export const others = (view: EntityView, id: string, pair: LinkPair) => {
  const links = view.get(id)?.links[key(pair)] ?? []
  const seq = (i: number) => (links[i].event?.seq || Infinity)
  return links
    .map((_, i) => i)
    .sort((a, b) => (links[a].sort === links[b].sort ? seq(a) - seq(b) || a - b : a - b))
    .map((i) => (pair[1] === 'outbound' ? links[i].destination : links[i].source))
}

/** Whether an item other than a topic is closed (`open: false`): it never runs, and lists leave it out. A topic's `open` is only a checkbox. */
export function ended(values: Record<string, unknown> | undefined): boolean {
  return !!values && values.type !== 'topic' && values.open === false
}

/** One line saying what an item is: a topic's text; anything else its title or name, as its type's `describe` mostly does. */
export function describe(type: string, p: Record<string, unknown>): string {
  if (type === 'topic') return String(p.text ?? '')
  return String(p.title || p.name || p.username || p.url || p.path || p.text || type)
}

/** An item as the view reads it, from its record; undefined while its values aren't loaded. */
export function infoOf(view: EntityView, id: string): ItemInfo | undefined {
  const raw = view.get(id)?.values
  if (!raw?.type) return undefined
  const x = legacyValues(raw as Record<string, unknown>)
  const params = Object.fromEntries(Object.entries(x).filter(([k]) => !STATE_KEYS.has(k)))
  const type = String(x.type) as ItemKind
  const place = placeOf(view, id)
  // Made by whoever set its type, when (`set`: egdb's `loadSetBy`, a write or the feed); else when it was put where it sits.
  const made = view.get(id)?.set?.type ?? (place ? view.get(id)?.links[key([place.via, 'inbound'])]?.[0]?.event : null)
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
