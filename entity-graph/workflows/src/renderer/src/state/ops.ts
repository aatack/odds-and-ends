// The outbox's changes as egdb ops (the `write` tool's "Actions, as ops"), so they go through the window's egdb and
// are on its undo stack. Each is worked out from what is shown (the window's egdb, else the overview): the item's
// type, owner and assignees, as the engine would read them. Null: this one goes to the backend's own call as before
// (a bot or script closed or reopened, an owner that is an item type, an item not shown, a value only the engine sets).

import { op, type Egdb, type EntityView, type LinkPair, type Op, type Value } from 'egdb-client'
import { GROUPS, infoOf, key } from '../../../shared/model'
import { inferPasted } from '../../../shared/infer'
import { titleKey } from '../../../shared/views'
import type { Pasted, PasteTarget } from '../../../shared/types'
import { uuid, type Shown, type Write } from './cache'

/** How an item stands, not a value (engine STATE_KEYS): never written as ops. */
const NOT_WRITTEN = new Set(['type', 'cancelled', 'data', 'state'])

/** `[id]()` and `[label](id)`: whom a text refers to (engine `refsIn`). */
const refsIn = (text: string): string[] => [
  ...[...text.matchAll(/\[([\w.-]+)\]\(\)/g)].map((m) => m[1]),
  ...[...text.matchAll(/\[[^\]]*\]\(([\w.-]+)\)/g)].map((m) => m[1]),
]

interface Known {
  type: string
  owner: string | null
  assignees: string[]
  closed: boolean
  /** A topic's whole text, when its detail is here. */
  text: string | null
}

/** An item as shown: as the window's egdb has it (the shared model's `infoOf`), else what the overview says of it. */
function known(s: Shown, id: string, view: EntityView | null): Known | null {
  // Only once its links are loaded too: who owns it and has it are links.
  const r = view?.get(id)
  const d = view && r && (r.local || GROUPS.every((g) => r.links[key(g)])) ? infoOf(view, id) : undefined
  if (d) return { type: d.type, owner: d.owner, assignees: d.assignees ?? [], closed: d.closed, text: typeof d.params.text === 'string' ? d.params.text : null }
  const i = s.overview?.items.find((x) => x.id === id)
  return i ? { type: i.type, owner: i.owner, assignees: i.assignees, closed: i.closed, text: null } : null
}

/** Who may hold items (people, bots, scripts with tasks), as the overview lists them. */
const holders = (s: Shown) => new Set([...(s.overview?.users ?? []).map((u) => u.id), ...(s.overview?.bots ?? []).map((b) => b.id), ...(s.overview?.scripts ?? []).map((x) => x.id)])

/** A refusal the engine would give, said here rather than written. */
class Refused extends Error {}
export const isRefused = (e: unknown): boolean => e instanceof Refused

/** The ops for one change made here, or null to send it as the backend's own call. Throws what the engine would refuse. */
export function opsFor(w: Write, s: Shown, me: string, view: EntityView | null = null): Op[] | null {
  const a = w.args
  switch (w.method) {
    case 'send': {
      const [itemId, presetId, text, commentId] = a as [string, string, string, string]
      const item = known(s, itemId, view)
      if (!item || !me) return null
      const assignTo = presetId.startsWith('assign:') ? presetId.slice('assign:'.length) : null
      if (presetId !== 'note' && !assignTo) return null
      const live = holders(s)
      if (assignTo && !live.has(assignTo)) return null
      const named = [...new Set([...(assignTo ? [assignTo] : []), ...refsIn(text).filter((id) => live.has(id))])].filter((id) => id !== me)
      // Written in a bot's own chat, it goes to the bot.
      const to = named.length ? named : item.type === 'bot' ? [itemId] : []
      const said = text.trim()
      if (!said && !to.length) throw new Refused('Nothing to send.')
      return [
        ...(said ? [op.set(commentId, 'type', 'topic'), op.set(commentId, 'text', said), op.link(itemId, commentId, 'comments')] : []),
        ...to.map((x) => op.link(itemId, x, 'assignees')),
        // Handing it on takes it off whoever sent it.
        ...(to.length && item.assignees.includes(me) ? [op.unlink(itemId, me, 'assignees')] : []),
      ]
    }
    case 'create': {
      const [title, parentId, id] = a as [string, string | null, string]
      const parent = parentId ? known(s, parentId, view) : null
      if (!me || (parentId && !parent)) return null
      // Given to whoever made it, so theirs (assigning one nobody owns owns it); a task in a topic's chat is pinned there.
      return [
        op.set(id, 'type', 'topic'), op.set(id, 'text', title),
        ...(parentId ? [op.link(parentId, id, 'comments')] : []),
        op.link(id, me, 'assignees'),
        ...(parentId && parent?.type === 'topic' ? [op.link(parentId, id, 'pins')] : []),
      ]
    }
    case 'close': {
      const [id] = a as [string]
      const item = known(s, id, view)
      if (!item || item.type !== 'topic') return null
      return [...item.assignees.map((x) => op.unlink(id, x, 'assignees')), ...(item.owner ? [op.unlink(item.owner, id, 'owns')] : [])]
    }
    case 'reopen': {
      const [id] = a as [string]
      const item = known(s, id, view)
      if (!item || item.type !== 'topic' || !me) return null
      // Whoever reopens it has it.
      return [...(item.owner !== me ? [op.link(me, id, 'owns')] : []), ...(!item.assignees.includes(me) ? [op.link(id, me, 'assignees')] : [])]
    }
    case 'assign': {
      const [id, who, on] = a as [string, string, boolean]
      const item = known(s, id, view)
      if (!item || (on && !holders(s).has(who))) return null
      return [on ? op.link(id, who, 'assignees') : op.unlink(id, who, 'assignees')]
    }
    case 'setOwner': {
      const [id, owner] = a as [string, string | null]
      const item = known(s, id, view)
      // An item type owning a script is the engine's to check.
      if (!item || (owner !== null && !holders(s).has(owner))) return null
      if (owner === item.owner) return []
      return owner ? [op.link(owner, id, 'owns')] : item.owner ? [op.unlink(item.owner, id, 'owns')] : []
    }
    case 'rename': {
      const [id, title] = a as [string, string]
      const item = known(s, id, view)
      const t = title.trim()
      if (item && item.type !== 'topic') return [op.set(id, titleKey(item.type), t || null)]
      if (!item || item.text === null) return null
      const rest = item.text.split('\n').slice(1)
      if (!t || item.text.split('\n')[0].trim() === t) return []
      return [op.set(id, 'text', [t, ...rest].join('\n'))]
    }
    case 'setValue': {
      const [id, key, value] = a as [string, string, unknown]
      const item = known(s, id, view)
      // Anything but a topic is closed and reopened by `open`: the engine's.
      if (!item || NOT_WRITTEN.has(key) || (key === 'open' && item.type !== 'topic')) return null
      return [op.set(id, key, (value ?? null) as Value)]
    }
    case 'pin': {
      const [itemId, itemIds, on] = a as [string, string[], boolean]
      if (!known(s, itemId, view)) return null
      return itemIds.filter((x) => x !== itemId).map((x) => (on === false ? op.unlink(itemId, x, 'pins') : op.link(itemId, x, 'pins')))
    }
    default:
      return null
  }
}

/** What a pasted address's item is now, if it has one: whether it is there, and what it sits in. */
export interface Existing {
  exists: boolean
  sitsIn: string | null
}

/**
 * A paste as ops (engine `paste`): what was pasted made the item it looks like (`inferPasted`; a file kept already,
 * by its hash) and put where it was pasted. A web address that has its item already is that item; put in an item while
 * it sits in another, it is said there instead, as a topic of the address. Answers the item's id and the ops.
 */
export function pasteOps(
  target: PasteTarget,
  pasted: { text: string } | { file: { name: string; hash: string; size: number } },
  existing: Existing,
  newId: () => string,
  now = Date.now(),
): { id: string; ops: Op[] } {
  const got = inferPasted(pasted, now)
  const into = 'into' in target ? target.into : null
  const via = ('into' in target && target.via) || 'comments'
  const make = (id: string, type: string, params: Record<string, unknown>, parent: string | null): Op[] => [
    op.set(id, 'type', type),
    ...Object.entries(params).filter(([, v]) => v !== undefined && v !== null).map(([k, v]) => op.set(id, k, v as Value)),
    ...(parent ? [op.link(parent, id, via)] : []),
  ]
  let id: string
  let ops: Op[]
  if (!got.id) {
    id = newId()
    ops = make(id, got.type, got.params, into)
  } else if (into && existing.exists && existing.sitsIn) {
    id = newId()
    ops = make(id, 'topic', { text: got.id }, into)
  } else {
    id = got.id
    ops = existing.exists ? (into ? [op.link(into, id, via)] : []) : make(id, got.type, got.params, into)
  }
  if ('pinTo' in target) ops.push(op.link(target.pinTo, id, 'pins'))
  if ('pinIn' in target) ops.push(op.link(id, target.pinIn, 'pins'))
  return { id, ops }
}

const SITS_IN: LinkPair[] = [
  ['comments', 'inbound'],
  ['notes', 'inbound'],
]

/**
 * A paste written through `egdb` (`pasteOps`): a file's bytes kept first (`keepFile`, the backend's), a web address's
 * item read to see whether it is there and what it sits in. Answers the item's id.
 */
export async function pasteThrough(
  egdb: Egdb,
  target: PasteTarget,
  pasted: Pasted,
  keepFile: (name: string, base64: string) => Promise<{ name: string; hash: string; size: number }>,
): Promise<string> {
  const given = 'file' in pasted ? { file: await keepFile(pasted.file.name, pasted.file.base64) } : pasted
  const url = 'text' in given ? inferPasted(given).id : undefined
  let existing: Existing = { exists: false, sitsIn: null }
  if (url) {
    await egdb.load([url], SITS_IN)
    const r = egdb.view().get(url)
    existing = { exists: !!r?.values?.type, sitsIn: SITS_IN.map(([t, d]) => r?.links[`${t}\u0000${d}`]?.[0]?.source).find(Boolean) ?? null }
  }
  const { id, ops } = pasteOps(target, given, existing, uuid)
  if (ops.length) await egdb.write(ops)
  return id
}
