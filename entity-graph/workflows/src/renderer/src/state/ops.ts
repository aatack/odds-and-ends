// The outbox's changes as egdb ops (the `write` tool's "Actions, as ops"), so they go through the window's egdb and
// are on its undo stack. Each is worked out from the window's egdb: the item's
// type, owner and assignees, as the engine would read them (App loads the item first, shown or not). Null: this one
// goes to the backend's own call as before (an owner that is an item type, an item that is not there, a value only
// the engine sets). The window's other changes (new notes, a type's script, a bot's settings, an inferred type) are
// ops too, written with `egdb.write` where they are made.

import { op, type Egdb, type EntityView, type LinkPair, type Op, type Value } from 'egdb-client'
import { GROUPS, infoOf, key } from '../../../shared/model'
import { inferPasted, inferType, pulledIn, urlsIn } from '../../../shared/infer'
import { titleKey } from '../../../shared/views'
import type { Pasted, PasteTarget } from '../../../shared/types'
import { uuid, type Shown, type Write } from './cache'


/** `[id]()` and `[label](id)`: whom a text refers to (engine `refsIn`). */
const refsIn = (text: string): string[] => [
  ...[...text.matchAll(/\[([\w.-]+)\]\(\)/g)].map((m) => m[1]),
  ...[...text.matchAll(/\[[^\]]*\]\(([\w.-]+)\)/g)].map((m) => m[1]),
]

interface Known {
  type: string
  owner: string | null
  assignees: string[]
  /** A topic's whole text, when its detail is here. */
  text: string | null
}

/** An item as the window's egdb has it (the shared model's `infoOf`), once its links are loaded; else null. */
function known(_s: Shown, id: string, view: EntityView | null): Known | null {
  // Only once its links are loaded too: who owns it and has it are links.
  const r = view?.get(id)
  const d = view && r && (r.local || GROUPS.every((g) => r.links[key(g)])) ? infoOf(view, id) : undefined
  return d ? { type: d.type, owner: d.owner, assignees: d.assignees ?? [], text: typeof d.params.text === 'string' ? d.params.text : null } : null
}

/** The item types, as the window lists them from its catalog (`Cache.setHolders`). */
const listed = (s: Shown): ReadonlySet<string> => s.holders ?? new Set()

/** The types that hold items: a person, a bot, a script. */
const HOLDER_TYPES = new Set(['user', 'bot', 'script'])

/**
 * Whether an id may hold items, as the window's egdb has it (the outbox loads who a change names first: `loadsFor`):
 * a person, bot or script, or one the overview lists (an item type, which has no values of its own).
 */
const holds = (s: Shown, view: EntityView | null, id: string): boolean => listed(s).has(id) || HOLDER_TYPES.has(String(view?.get(id)?.values?.type ?? ''))

/** A refusal the engine would give, said here rather than written. */
class Refused extends Error {}
export const isRefused = (e: unknown): boolean => e instanceof Refused

/** The ops for one change made here, or null to send it as the backend's own call. Throws what the engine would refuse. */
export function opsFor(w: Write, s: Shown, me: string, view: EntityView | null = null): Op[] | null {
  const a = w.args
  switch (w.method) {
    case 'send': {
      const [itemId, presetId, text, commentId] = a as [string, string, string, string]
      // Any id, loaded or not (the outbox loads it first, so who has it is known when it is there).
      const item = known(s, itemId, view)
      if (!me) return null
      const assignTo = presetId.startsWith('assign:') ? presetId.slice('assign:'.length) : null
      if (presetId !== 'note' && !assignTo) return null
      const live = (id: string) => holds(s, view, id)
      if (assignTo && !live(assignTo)) return null
      // It goes to whoever is named in it, and to nobody else.
      const to = [...new Set([...(assignTo ? [assignTo] : []), ...refsIn(text).filter(live)])].filter((id) => id !== me)
      const said = text.trim()
      if (!said && !to.length) throw new Refused('Nothing to send.')
      return [
        ...(said ? [...pullIn(said, view), op.set(commentId, 'type', 'topic'), op.set(commentId, 'text', said), op.link(itemId, commentId, 'comments')] : []),
        ...to.map((x) => op.link(itemId, x, 'assignees')),
        // Handing it on takes it off whoever sent it.
        ...(to.length && item?.assignees.includes(me) ? [op.unlink(itemId, me, 'assignees')] : []),
      ]
    }
    case 'create': {
      const [title, parentId, id] = a as [string, string | null, string]
      const parent = parentId ? known(s, parentId, view) : null
      if (!me) return null
      // Given to whoever made it, so theirs (assigning one nobody owns owns it); a task in a topic's chat is pinned there.
      return [
        ...pullIn(title, view),
        op.set(id, 'type', 'topic'), op.set(id, 'text', title),
        ...(parentId ? [op.link(parentId, id, 'comments')] : []),
        op.link(id, me, 'assignees'),
        ...(parentId && parent?.type === 'topic' ? [op.link(parentId, id, 'pins')] : []),
      ]
    }
    case 'drop': {
      const [id] = a as [string]
      const item = known(s, id, view)
      // Dropping is only its owner and assignees off (AGENTS.md); the engine stops a bot's run when its owner goes.
      if (!item) return null
      return [...item.assignees.map((x) => op.unlink(id, x, 'assignees')), ...(item.owner ? [op.unlink(item.owner, id, 'owns')] : [])]
    }
    case 'assign': {
      const [id, who, on] = a as [string, string, boolean]
      const item = known(s, id, view)
      if (!item || (on && !holds(s, view, who))) return null
      return [on ? op.link(id, who, 'assignees') : op.unlink(id, who, 'assignees')]
    }
    case 'setOwner': {
      const [id, owner] = a as [string, string | null]
      const item = known(s, id, view)
      if (!item || (owner !== null && !holds(s, view, owner))) return null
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
      // Any key on any id, loaded or not, as it is: `open` is a checkbox in notes, `type` makes or archives the item.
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

/** The id an outbox change is about, to load before working out its ops: null when it is about none. */
export function subjectOf(w: Write): string | null {
  const id = w.method === 'create' ? w.args[1] : w.args[0]
  return typeof id === 'string' && id ? id : null
}

/**
 * What the outbox loads into the window's egdb before working out a change's ops: the item it is about, whoever it
 * names (who it is assigned or given to, or referred to in what it says), and the URLs in what it says.
 */
export function loadsFor(w: Write): string[] {
  const a = w.args
  const text = w.method === 'send' ? a[2] : w.method === 'create' ? a[0] : null
  const subject = subjectOf(w)
  const named = [
    ...(w.method === 'send' && typeof a[1] === 'string' && a[1].startsWith('assign:') ? [a[1].slice('assign:'.length)] : []),
    ...((w.method === 'assign' || w.method === 'setOwner') && typeof a[1] === 'string' ? [a[1]] : []),
    ...(typeof text === 'string' ? refsIn(text) : []),
  ]
  return [...new Set([...(subject ? [subject] : []), ...named, ...(typeof text === 'string' ? urlsIn(text) : [])])]
}

/**
 * The URLs in what is said, pulled in as their items before it is written (`pulledIn`): those that have none yet, as
 * the window's egdb has them (loaded first: `loadsFor`). With no view, none: what is there is not known.
 */
const pullIn = (text: string, view: EntityView | null): Op[] =>
  view
    ? pulledIn(text, (url) => !!view.get(url)?.values?.type).flatMap((p) => [
        op.set(p.id, 'type', p.type),
        ...Object.entries(p.params).filter(([, v]) => v !== undefined && v !== null).map(([k, v]) => op.set(p.id, k, v as Value)),
      ])
    : []

/** A set of notes (engine `newNotes`): a topic titled `title` that shows its notes, pinned to `pinTo` and pinning `pinIn`. */
export const newNotesOps = (id: string, title: string, pin: { pinTo?: string | null; pinIn?: string | null } = {}): Op[] => [
  op.set(id, 'type', 'topic'),
  op.set(id, 'text', title),
  op.set(id, 'display', 'notes'),
  ...(pin.pinTo ? [op.link(pin.pinTo, id, 'pins')] : []),
  ...(pin.pinIn ? [op.link(id, pin.pinIn, 'pins')] : []),
]

/** A new script owned by an item type (`set_owner` to its name), so it shows on that type's items. */
export const newTypeScriptOps = (id: string, type: string): Op[] => [
  op.set(id, 'type', 'script'),
  op.set(id, 'name', `New ${type} script`),
  op.set(id, 'source', 'return null'),
  op.link(type, id, 'owns'),
]

/** A bot's settings, as its page edits them (BotsPage's `BotDraft`). */
export type BotDraft = { name: string; instructions: string; provider: string; model: string; cycleMinutes?: number; folder?: string }

/** A bot's settings as its params (engine `saveAgent`): the model defaults, a folder or cycle only when given. */
export function botParams(d: BotDraft): Record<string, Value> {
  const cycle = d.cycleMinutes as unknown
  return {
    name: d.name.trim().replace(/^@/, ''),
    instructions: d.instructions,
    provider: d.provider || 'claude',
    model: d.model.trim() || 'opus',
    ...(d.folder?.trim() ? { folder: d.folder.trim() } : {}),
    ...(cycle !== undefined && String(cycle) !== '' && Number.isFinite(Number(cycle)) ? { cycle_minutes: Math.max(0, Number(cycle)) } : {}),
  }
}

/** A new bot (`before` null), or what changed of one's settings; saving them wakes it. */
export function botOps(id: string, draft: BotDraft, before: BotDraft | null): Op[] {
  const now = botParams(draft)
  if (!before) return [op.set(id, 'type', 'bot'), ...Object.entries(now).map(([k, v]) => op.set(id, k, v))]
  const was = botParams(before)
  return Object.entries(now).filter(([k, v]) => String(was[k] ?? '') !== String(v ?? '')).map(([k, v]) => op.set(id, k, v))
}

/**
 * An item made the type it looks like (engine `setInferredType`, `inferType`: from its id and values, what it has
 * wins); an id no item has is made that item. Null when it looks like nothing; none when it is that type already.
 */
export function inferredTypeOps(id: string, values: Record<string, unknown>): Op[] | null {
  const got = inferType(id, values)
  if (!got) return null
  if (values.type === got.type) return []
  return [
    op.set(id, 'type', got.type),
    ...Object.entries(got.params).filter(([k, v]) => v !== undefined && k !== 'type' && values[k] !== v).map(([k, v]) => op.set(id, k, v as Value)),
  ]
}

/** `inferredTypeOps` written through `egdb`, its values read first unless given. */
export async function setInferredType(egdb: Egdb, id: string, values?: Record<string, unknown>): Promise<void> {
  if (!values) {
    await egdb.load([id])
    values = (egdb.view().get(id)?.values ?? {}) as Record<string, unknown>
  }
  const ops = inferredTypeOps(id, values)
  if (!ops) throw new Error(`${id} looks like no type.`)
  if (ops.length) await egdb.write(ops)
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


/**
 * A paste written through `egdb` (`pasteOps`): a file's bytes kept first (`keepFile`, the backend's), a web address's
 * item read to see whether it is there and what it sits in. Answers the item's id.
 */
const SITS_IN: LinkPair[] = [
  ['comments', 'inbound'],
  ['notes', 'inbound'],
]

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
