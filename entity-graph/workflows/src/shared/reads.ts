// Reads that run once (not as a component renders): each loads what it needs into an egdb-client cache with egdb's own
// functions (`load`, `preloadWalk`), then works it out from the cache with egdb's walk and the shared model. For the
// window (its `Egdb`) and the backend alike.

import { computeWindow, pathKey, WILDCARD, type Change, type LogFilter, type Egdb, type Filter, type EntityView, type EventRef, type WalkQuery } from 'egdb-client'
import type { Item, ItemInfo, ItemInfoDetail } from './types'
import { detailNeeds, detailOf, GROUPS, inferredDetailOf, infoOf, itemNeeds, itemOf, key, others } from './model'

/** The walk down a tree of notes: `notes` links out of any item. */
export const NOTES_FOLLOW = { [WILDCARD]: [['notes', 'outbound', null]] } as const

/**
 * A tree's notes as a reader for its text (shared/text.ts), read with egdb's walk: the walk is loaded into the cache
 * (`preloadWalk`, as `useWalk` does), with what each row shows (`load`), then read from it. For copying a topic's
 * focus as text, outside React.
 */
export async function loadNotes(egdb: Egdb, root: string): Promise<{ notes: (id: string) => ItemInfo[] }> {
  const query: WalkQuery = { follow: NOTES_FOLLOW }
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

/**
 * The scripts the loop runs, from a cache that holds them (the backend's, which holds everything): those `me` owns, or a
 * bot they own does, or a bot that bot owns, and so on. egdb's walk along `owns`, into people and bots only: a bot or
 * script nobody owns is never reached.
 */
export function runnableScripts(view: EntityView, me: string): Set<string> {
  const query: WalkQuery = { follow: { [WILDCARD]: [['owns', 'outbound', null]] }, descend: { in: { key: 'type', values: ['user', 'bot'] } } }
  const { rows } = computeWindow(view, { root: [me], query, offset: 0, limit: 100_000, lookahead: 0, maxSteps: 1_000_000 })
  const live = (id: string) => !!view.get(id)?.values?.type
  return new Set(rows.filter((r) => r.values?.type === 'script' && r.path.every(live)).map((r) => r.id))
}

/** A link's or value's event, as the cache holds it: a pending write's has seq 0 (it lands after everything landed so far). */
export type Stamp = Pick<EventRef, 'seq' | 'timestamp' | 'author'>

/** Where a stamp falls in the branch's order: a pending one after everything that has landed. */
export const seqOf = (s: Stamp) => (s.seq === 0 ? Infinity : s.seq)

/**
 * The items assigned to someone (their `assignees` links, inbound), with the event that gave each: the longest held
 * first (by time, then the branch's order, then id). Only items that are there (an item someone has is never done).
 */
export function assignedTo(view: EntityView, who: string): { item: string; given: Stamp }[] {
  const links = view.get(who)?.links[key(['assignees', 'inbound'])] ?? []
  return links
    .filter((l) => !!view.get(l.source)?.values?.type)
    .map((l) => ({ item: l.source, given: l.event ?? { seq: 0, timestamp: l.sort, author: '' } }))
    .sort((a, b) => a.given.timestamp - b.given.timestamp || seqOf(a.given) - seqOf(b.given) || (a.item < b.item ? -1 : a.item > b.item ? 1 : 0))
}

/**
 * Every change the cache knows of to an item, or to what sits in it: who set each of its values, each link out of it,
 * and who set each value of an item in its comments or notes. Values loaded rather than written or followed carry no
 * event (see egdb's `loadSetBy`), and a removed link leaves none.
 */
export function changesTo(view: EntityView, id: string): Stamp[] {
  const record = view.get(id)
  if (!record) return []
  const out: Stamp[] = Object.values(record.set ?? {})
  for (const [group, links] of Object.entries(record.links)) {
    if (!group.endsWith('\u0000outbound')) continue
    for (const l of links ?? []) if (l.event) out.push(l.event)
  }
  for (const child of [...others(view, id, ['comments', 'outbound']), ...others(view, id, ['notes', 'outbound'])]) out.push(...Object.values(view.get(child)?.set ?? {}))
  return out
}

/** The items of a type the cache holds, by id. */
/**
 * Every id egdb's `find` gives for `filter`, page by page, from the server: for an async caller (AGENTS.md, "Read the
 * store only through egdb's primitives"). A sync caller inside a batch uses `findLoaded`, which sees pending writes.
 */
export async function findIds(egdb: Pick<Egdb, 'client' | 'branch'>, filter: Filter, pageSize = 1000): Promise<string[]> {
  const ids: string[] = []
  let cursor: string | null = null
  do {
    const page = await egdb.client.find(egdb.branch, filter, { limit: pageSize, cursor, values: false })
    ids.push(...page.rows.map((r) => r.id))
    cursor = page.next
  } while (cursor)
  return ids
}

export const ofType = (egdb: Egdb, type: string): string[] => egdb.findLoaded({ eq: { key: 'type', value: type } })

/**
 * Any item with what its views need (the shared model's `detailOf`), loaded into the cache first with egdb's `load`
 * (`detailNeeds`); an id no item has, as what it looks like. For a one-off read outside React (`useItemDetail` is the hook).
 */
export async function loadDetail(egdb: Egdb, id: string, viewer: string): Promise<ItemInfoDetail | null> {
  for (let round = 0; round < 10; round++) {
    const needs = detailNeeds(egdb.view(), id)
    if (!needs.length) break
    await Promise.all(needs.map((n) => egdb.load(n.ids, n.groups)))
  }
  return detailOf(egdb.view(), id, viewer) ?? inferredDetailOf(id)
}

/** Items as the lists read them (the shared model's `itemOf`), loaded into the cache first (`itemNeeds`); those that aren't items are left out. */
export async function loadItems(egdb: Egdb, ids: readonly string[], viewer: string): Promise<Item[]> {
  for (let round = 0; round < 5; round++) {
    const needs = itemNeeds(egdb.view(), ids)
    if (!needs.length) break
    await egdb.load(needs, GROUPS)
  }
  const view = egdb.view()
  return ids.flatMap((id) => itemOf(view, id, viewer) ?? [])
}

/**
 * The items taken off any of `who` (an `assignees` link to them removed), the latest taken off first, each once, at most
 * `limit`, from egdb's log of those links (`Change`s, newest first). Whether or not they have it again since.
 */
export function unassignedFrom(events: readonly Change[], who: readonly string[], limit: number): string[] {
  const ids: string[] = []
  for (const e of events) {
    if (ids.length >= limit) break
    if (e.kind !== 'link' || e.sort !== null || e.link_type !== 'assignees' || !who.includes(e.destination) || ids.includes(e.source)) continue
    ids.push(e.source)
  }
  return ids
}

/** egdb's log read `unassignedFrom` reads: the removed `assignees` links into any of `who`. */
export const unassignedLog = (who: readonly string[]): LogFilter => ({ entities: [...who], keys: ['assignees'], kind: 'links', removed: true, limit: 5000 })

/** What the lists show, as egdb's `find` asks for it: anything someone owns or has. No value is read. */
export const LISTED: Filter = {
  or: [{ has_link: { link_type: 'assignees', direction: 'outbound' } }, { has_link: { link_type: 'owns', direction: 'inbound' } }],
}

/** The lists' order: the most recently touched first, so what is moving stays on top. */
export const byTouched = (a: Item, b: Item) => b.since - a.since
