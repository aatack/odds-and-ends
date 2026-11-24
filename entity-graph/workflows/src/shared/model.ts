// What an item is, worked out from egdb's record of it (its values and its link groups): one meaning for the window
// and the backend, each reading the record with egdb-client (a hook's `useEntityView()`, or `egdb.view()` once loaded).
// Pure: nothing here reads or loads anything.

import type { EntityView, LinkPair } from 'egdb-client'
import type { Item, ItemInfo, ItemInfoDetail, ItemKind } from './types'
import { KINDS, kindOf } from './kinds'
import { inferType } from './infer'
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
/** The values an item's params leave out: how it stands, not what it was given. */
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

/**
 * Whether an item other than a topic is closed (`open: false`): it never runs, and lists leave it out. A topic's `open` is
 * only a checkbox. Read through `legacyValues`, so a bot or script an older build ended (`resolved`) is closed here too.
 */
export function ended(values: Record<string, unknown> | undefined): boolean {
  if (!values) return false
  const x = legacyValues(values)
  return x.type !== 'topic' && x.open === false
}

/** An item as the view reads it, from its record: undefined while its values aren't loaded, or for an entity that is no item (`notAnItem`). */
export function infoOf(view: EntityView, id: string): ItemInfo | undefined {
  const raw = view.get(id)?.values
  if (!raw?.type || notAnItem(String(raw.type))) return undefined
  const x = legacyValues(raw as Record<string, unknown>)
  const params = Object.fromEntries(Object.entries(x).filter(([k]) => !STATE_KEYS.has(k)))
  const type = String(x.type) as ItemKind
  const kind = kindOf(type)
  const topic = type === 'topic'
  const place = placeOf(view, id)
  // Made by whoever set its type, when (`set`: egdb's `loadSetBy`, a write or the feed); else when it was put where it sits.
  const made = view.get(id)?.set?.type ?? (place ? view.get(id)?.links[key([place.via, 'inbound'])]?.[0]?.event : null)
  const owner = others(view, id, ['owns', 'inbound'])[0] ?? null
  const assignees = others(view, id, ['assignees', 'outbound'])
  // Done as the engine says (`done`): a topic nobody owns or has; anything else closed.
  const closed = topic ? !owner && !assignees.length : x.open === false
  const cancelled = !topic && x.cancelled === true
  const data = topic ? null : x.data && typeof x.data === 'object' && !Array.isArray(x.data) ? (x.data as Record<string, unknown>) : null
  // A bot is its name (its id, without one).
  const summary = type === 'bot' ? String(params.name ?? id) : kind.describe(params)
  const message = topic ? summary : kind.blocking && !data && !cancelled ? null : cancelled ? `Cancelled: ${summary}` : kind.said ? kind.said(params, data ?? {}) : summary
  return {
    id, parentId: place?.parent ?? null, via: place?.via ?? null, owner, type, params,
    createdBy: made?.author ?? '', createdAt: made?.timestamp ?? 0, closed,
    cancelled, data, actor: made?.author ?? '', summary, message,
    nextCheckAt: null, lastError: null, runs: 0, pins: others(view, id, ['pins', 'outbound']), pinnedIn: others(view, id, ['pins', 'inbound']),
    comments: others(view, id, ['comments', 'outbound']).length, notes: others(view, id, ['notes', 'outbound']).length,
    assignees,
  }
}

/** An item's name: a topic's first line, a bot's name, a script's name; anything else as its type describes it. */
export function titleOf(info: Pick<ItemInfo, 'id' | 'type' | 'params'>): string {
  const p = info.params
  if (info.type === 'bot') return String(p.name ?? info.id)
  if (info.type === 'script') return String(p.name ?? p.description ?? 'Script')
  if (info.type === 'topic') return String(p.text ?? '').split('\n')[0]
  return kindOf(info.type).describe(p).split('\n')[0]
}

/** How an item is read, item by item: `infoOf` by default; the backend adds what it keeps in memory (a script's runs). */
export type InfoReader = (id: string) => ItemInfo | undefined | null

/**
 * An item as the lists read it, from egdb's cache: what blocks it (its open blockers' comments), who has it, and when it
 * was last touched. `withYou` for `viewer`; `bot` is the bot running on it now, which only the backend knows.
 */
export function itemOf(view: EntityView, id: string, viewer: string, info: InfoReader = (i) => infoOf(view, i), bot: string | null = null): Item | null {
  const it = info(id)
  if (!it) return null
  const kids = others(view, id, ['comments', 'outbound']).flatMap((k) => info(k) ?? [])
  // Neither a script nor a topic sits in another as a dependency: a topic waits on something by being assigned to it.
  const blockers = kids.filter((k) => !ended(view.get(k.id)?.values) && k.type !== 'script' && kindOf(k.type).blocking)
  const given = (view.get(id)?.links[key(['assignees', 'outbound'])] ?? []).map((l) => l.event?.timestamp ?? Number(l.sort ?? 0))
  const touched = Math.max(it.createdAt, ...kids.map((k) => k.createdAt), ...given)
  const closed = it.closed
  return {
    id,
    type: it.type,
    title: titleOf(it),
    parentId: it.parentId,
    open: it.type === 'topic' ? (typeof it.params.open === 'boolean' ? it.params.open : null) : !closed,
    closed,
    owner: it.owner,
    blockers,
    assignees: it.assignees ?? [],
    withYou: !closed && !!it.assignees?.includes(viewer) && blockers.length === 0,
    bot,
    since: touched,
    createdAt: it.createdAt,
    ...(typeof it.params.display === 'string' ? { display: it.params.display } : {}),
  }
}

/**
 * What `itemOf` needs for these items that the cache lacks: each item, and what sits in its chat (its blockers), with the
 * groups they are read with (`GROUPS`). Empty once everything is there.
 */
export function itemNeeds(view: EntityView, ids: readonly string[]): string[] {
  const lacks = (e: string) => {
    const r = view.get(e)
    return !r || r.values === undefined || (!r.local && GROUPS.some((g) => !r.links[key(g)]))
  }
  const out = new Set(ids.filter(lacks))
  for (const id of ids) if (!out.has(id)) for (const k of others(view, id, ['comments', 'outbound'])) if (lacks(k)) out.add(k)
  return [...out]
}

/** The link groups an item's details read the type's name with: the scripts it owns. */
export const TYPE_GROUPS: LinkPair[] = [['owns', 'outbound']]

/**
 * Any item with what its views need (`ItemInfoDetail`), from egdb's cache: it, the item it sits in, its chat, its pins
 * both ways, and the scripts its type owns (an `owns` link from the type's name). Null while it isn't loaded, or for an
 * id no item has. `bot` as for `itemOf`.
 */
export function detailOf(view: EntityView, id: string, viewer: string, info: InfoReader = (i) => infoOf(view, i), bot: string | null = null): ItemInfoDetail | null {
  const it = info(id)
  if (!it) return null
  const item = itemOf(view, id, viewer, info, bot)
  const parent = it.parentId ? info(it.parentId) : null
  const infos = (ids: string[]) => ids.flatMap((i) => info(i) ?? [])
  const typeScripts = others(view, it.type, ['owns', 'outbound']).flatMap((s) => {
    const x = info(s)
    return x?.type === 'script' && !ended(view.get(s)?.values) ? [x] : []
  })
  return {
    info: it,
    parent: parent ? { id: parent.id, title: titleOf(parent) } : null,
    pins: infos(it.pins),
    pinnedIn: infos(it.pinnedIn),
    item: item && { item, parent: parent ? { id: parent.id, title: titleOf(parent) } : null, children: others(view, id, ['comments', 'outbound']).flatMap((k) => info(k) ?? []) },
    typeScripts,
  }
}

/**
 * What `detailOf` needs that the cache lacks, as loads to make: each entity with the groups it is read with (`GROUPS`),
 * and the type's name with `TYPE_GROUPS`. Empty once everything is there (an entity with no values is there: none).
 */
export function detailNeeds(view: EntityView, id: string): { ids: string[]; groups: LinkPair[] }[] {
  const lacks = (e: string, groups: LinkPair[]) => {
    const r = view.get(e)
    return !r || r.values === undefined || (!r.local && groups.some((g) => !r.links[key(g)]))
  }
  if (lacks(id, GROUPS)) return [{ ids: [id], groups: GROUPS }]
  const it = infoOf(view, id)
  if (!it) return []
  const around = [...new Set([...(it.parentId ? [it.parentId] : []), ...it.pins, ...it.pinnedIn, ...others(view, id, ['comments', 'outbound'])])]
  const out: { ids: string[]; groups: LinkPair[] }[] = []
  const missing = around.filter((e) => lacks(e, GROUPS))
  if (missing.length) out.push({ ids: missing, groups: GROUPS })
  if (lacks(it.type, TYPE_GROUPS)) out.push({ ids: [it.type], groups: TYPE_GROUPS })
  else {
    const scripts = others(view, it.type, ['owns', 'outbound']).filter((e) => lacks(e, GROUPS))
    if (scripts.length) out.push({ ids: scripts, groups: GROUPS })
  }
  return out
}

/** An id no item has, as the item it looks like (`inferType`: a URL a Slack message, a pull request, a link), made up for showing; null if it looks like nothing. */
export function inferredInfoOf(id: string, at = Date.now()): ItemInfo | null {
  const got = inferType(id)
  if (!got || !(got.type in KINDS)) return null
  const kind = kindOf(got.type)
  const summary = kind.describe(got.params)
  return {
    id, parentId: null, via: null, owner: null, type: got.type as ItemKind, params: got.params, createdBy: 'system', createdAt: at, closed: false,
    cancelled: false, data: null, actor: 'system', summary, message: kind.blocking ? null : kind.said ? kind.said(got.params, {}) : summary,
    nextCheckAt: null, lastError: null, runs: 0, pins: [], pinnedIn: [], comments: 0, notes: 0, assignees: [],
  }
}

/** An id no item has, with what its views need: only itself, as it looks (`inferredInfoOf`). */
export function inferredDetailOf(id: string): ItemInfoDetail | null {
  const info = inferredInfoOf(id)
  return info && { info, parent: null, pins: [], pinnedIn: [], item: null, typeScripts: [] }
}
