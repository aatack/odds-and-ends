// Every item as text, at the sizes it is drawn at: what would appear in each view, for passing to a model, and what the
// window's default pills and cards draw (sizes.tsx). A pill is its short title; a card, whatever text it holds; a focus,
// its default view as text (a chat as its messages, a tree of notes as nested bullets, anything else as its values).
// `ids` adds each item's id, for a reader that will refer to them (a bot); a person's window leaves them out. `counts`
// says, after each row of a focus, what it holds that the focus leaves out (`[2 comments, 1 pin]`), so a reader knows
// what to open.

import type { ItemInfo } from './types'
import { focusKind } from './views'
import { walk, type Graph } from './walk'
import type { Values } from 'egdb-client'

/** The longest a pill's title runs before it is cut, with an ellipsis. */
export const PILL_MAX = 60
/** How many messages, rows or values a focus shows when not told. */
export const FOCUS_LIMIT = 100

/** Who did something, for a card: their name, and whether they are a person (whose words go to a bot as they are). */
export interface Who {
  name: (actor: string) => string
  person: (actor: string) => boolean
}

/** What a focus reads: an item, its comments and its notes, oldest first. The engine is one. */
export interface Reader {
  info(id: string): ItemInfo | null
  children(id: string): ItemInfo[]
  notes(id: string): ItemInfo[]
}

export type TextOptions = { ids?: boolean; who?: Who }
export type FocusOptions = TextOptions & { offset?: number; limit?: number; counts?: boolean }

const plural = (n: number, one: string) => `${n} ${one}${n === 1 ? '' : 's'}`

/**
 * What an item holds that a focus leaves out, as ` [1 comment, 1 pin]`: its comments in a tree of notes (which walks
 * its notes), its notes in a chat (which shows only its text); with its pins either way. Nothing if it holds neither.
 */
export function countsText(i: ItemInfo, of: 'comments' | 'notes'): string {
  const n = (of === 'comments' ? i.comments : i.notes) ?? 0
  const parts = [...(n ? [plural(n, of.slice(0, -1))] : []), ...(i.pins.length ? [plural(i.pins.length, 'pin')] : [])]
  return parts.length ? ` [${parts.join(', ')}]` : ''
}

const cut = (s: string, n: number): string => (s.length > n ? `${s.slice(0, n - 1).trimEnd()}…` : s)

/** An item's short title: its first line, cut to `PILL_MAX` with an ellipsis. With `ids`, its type before and its id after. */
export function pillText(i: ItemInfo, { ids = false }: TextOptions = {}): string {
  const title = cut(i.summary.split('\n')[0].trim(), PILL_MAX)
  return ids ? `[${i.type}] ${title} (${i.id})` : title
}

/** An item's checkbox, by its `open`: `[ ]` unticked, `[x]` ticked, nothing for none. */
const mark = (i: ItemInfo): string => (i.params.open === true ? '[ ] ' : i.params.open === false ? '[x] ' : '')

/**
 * Whatever text an item holds, all of it, and nothing else: a topic's text (every paragraph), after its status mark;
 * anything else what it says (its message once it has one, else its summary). With `ids`, its id after.
 */
export function cardText(e: ItemInfo, { ids = false }: { ids?: boolean } = {}): string {
  const text = e.type === 'topic' ? `${mark(e)}${String(e.params.text ?? '')}` : (e.message ?? e.summary)
  return ids ? `${text} (${e.id})` : text
}

/** Lines with their ids in a column on the left, as wide as the widest. */
const withIds = (rows: { id: string; text: string }[]): string[] => {
  const w = Math.max(0, ...rows.map((r) => r.id.length))
  return rows.map((r) => `${r.id.padEnd(w)}  ${r.text}`)
}

/**
 * An item's default view as text, under its pill (a topic: all its text). A chat: only its messages' cards (one with none but notes: its notes), the latest `limit` (`offset` skips that
 * many of the latest first), each after who wrote it given `who`; a tree of notes: nested bullets, the first `limit` rows (`offset` skips that many from the
 * top), walking into topics' notes; anything else: its values. What is left out is said, with the offset to ask for
 * it. With `ids`, each item's id in a column on the left; with `counts`, what each row holds that it leaves out.
 */
export function focusText(read: Reader, id: string, opts: FocusOptions = {}): string | null {
  const info = read.info(id)
  if (!info) return null
  const { ids = false, who, offset = 0, limit = FOCUS_LIMIT, counts = false } = opts
  const held = (i: ItemInfo, of: 'comments' | 'notes') => (counts ? countsText(i, of) : '')
  const body: string[] = []
  // A tree of notes, or a chat, never both: a chat with no messages but notes reads as its notes (nested bullets).
  const viewKind = focusKind(info)
  const kind = viewKind === 'chat' && !read.children(id).length && read.notes(id).length ? 'notes' : viewKind
  // Its notes: every row, depth first, oldest first: a topic's text on one line, anything else as its pill.
  const rows: { id: string; text: string }[] = []
  // egdb's walk (shared/walk.ts): along each path an item shows once (an item moved inside itself makes a loop); an
  // item in two places shows in both.
  const infos = new Map<string, ItemInfo>([[id, info]])
  const notesOf = (p: string) => {
    const ks = read.notes(p)
    for (const k of ks) infos.set(k.id, k)
    return ks.map((k) => k.id)
  }
  const graph: Graph = {
    values: (i) => {
      const x = infos.get(i) ?? read.info(i)
      return x ? ({ ...x.params, type: x.type } as Values) : undefined
    },
    out: (i) => notesOf(i),
  }
  for (const r of walk(graph, id, { follow: ['notes'] }).slice(1)) {
    const k = infos.get(r.id)!
    const line = `${k.params.section === true ? '# ' : ''}${mark(k)}${k.type === 'topic' ? String(k.params.text ?? '').replace(/\n+/g, ' ') : pillText(k, { ids })}`
    rows.push({ id: k.id, text: `${'  '.repeat(r.depth - 1)}- ${line}${held(k, 'comments')}` })
  }
  if (kind === 'notes') {
    const shown = rows.slice(offset, offset + limit)
    if (offset > 0) body.push(`... ${Math.min(offset, rows.length)} rows above, left out (offset 0 for them)`)
    body.push(...(ids ? withIds(shown) : shown.map((r) => r.text)))
    if (offset + limit < rows.length) body.push(`... ${rows.length - offset - limit} more rows below (offset ${offset + limit} for them)`)
  } else if (kind === 'chat') {
    // Only its messages: its notes are left out (counted on its first line, with `counts`).
    const all = read.children(id)
    const end = Math.max(0, all.length - offset)
    const start = Math.max(0, end - limit)
    // Each message after who wrote it, given `who`.
    const shown = all.slice(start, end).map((e) => ({ id: e.id, text: `${who ? `${who.name(e.createdBy)}: ` : ''}${cardText(e)}${held(e, 'notes')}` }))
    if (start > 0) body.push(`... ${start} earlier messages, left out (offset ${offset + (end - start)} for them)`)
    body.push(...(ids ? withIds(shown) : shown.map((r) => r.text)))
    if (offset > 0) body.push(`... ${all.length - end} later messages, left out (offset 0 for them)`)
  } else {
    const values = Object.entries(info.params)
    for (const [k, v] of values.slice(offset, offset + limit)) body.push(`${k}: ${(typeof v === 'string' ? v : JSON.stringify(v)).replace(/\n+/g, ' ').slice(0, 300)}`)
    if (offset + limit < values.length) body.push(`... ${values.length - offset - limit} more values (offset ${offset + limit} for them)`)
    // A script's focus shows its notes beside its source: how it should work, written by a person to write it from.
    if (info.type === 'script' && rows.length) body.push('notes:', ...(ids ? withIds(rows.slice(0, limit)) : rows.slice(0, limit).map((r) => r.text)))
  }
  // A topic heads it with all its text (a long message is not cut to its pill); anything else with its pill.
  // With `counts`, it says what of its own the view leaves out: a chat's notes, a tree's comments.
  const own = kind === 'chat' ? held(info, 'notes') : kind === 'notes' ? held(info, 'comments') : ''
  const head = (info.type === 'topic' ? (ids ? `[topic] ${cardText(info)} (${info.id})` : cardText(info)) : pillText(info, { ids })) + own
  return [head, ...body].join('\n')
}

export type Size = 'pill' | 'card' | 'focus'

/** An item at a size, as text; null if there is no such item. The engine's for bots, and the window's own (to copy). */
export function viewText(read: Reader, id: string, size: Size, opts: FocusOptions = {}): string | null {
  if (size === 'focus') return focusText(read, id, opts)
  const info = read.info(id)
  return !info ? null : size === 'pill' ? pillText(info, opts) : cardText(info, opts)
}
