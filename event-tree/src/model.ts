import { groupKey, type EntityRecord } from 'egdb-client'
import { inOrder, withoutLoops, type Line } from './order'

/** An item's description over time: each text applies from its time (ms) until the next one. */
export type Says = [at: number, text: string][]

export interface Next {
  who: string
  name: string
  text: string
}
/** One answer to a decision. `person`, `date`, `text`, `draft` and `pick` each ask for something more first. */
export interface Option {
  label: string
  button?: string
  /** What the answer becomes: the name and text of a new event. */
  event?: string
  person?: string
  date?: string
  text?: string
  draft?: string
  pick?: string[]
  /** The answer only sets the date it is expected by: the decision stays open. */
  keep?: boolean
  /** The decision that the answer leads to. */
  next?: Next
}
interface Node {
  id: string
  name: string
  says: Says
  at: number
  source?: string
  files: string[]
}
export interface Item extends Node {
  tool?: string
  who?: string
  kids: string[]
}
export interface Decision extends Node {
  who: string[]
  end?: number
  due?: number
  options: Option[]
}
export interface FileRef {
  id: string
  name: string
  url?: string
  number?: number
  /** The entity that holds the picture itself, loaded only when it is on screen. */
  blob?: string
  width?: number
  height?: number
}
export interface Model {
  root: string
  items: Map<string, Item>
  decisions: Map<string, Decision>
  files: Map<string, FileRef>
  people: string[]
  effects: Map<string, string[]>
  homes: Map<string, string[]>
}
export interface Layer {
  order: string[]
  /** Per row: whether a separator parts it from the row above, which did not cause it. */
  split: boolean[]
  arrows: { a: string; from: number; to: number[]; lane: number }[]
}

const text = (v: unknown) => (typeof v === 'string' ? v : undefined)
const number = (v: unknown) => (typeof v === 'number' ? v : undefined)
const list = <T>(v: unknown) => (Array.isArray(v) ? (v as T[]) : [])
/** IDs go into paths, addresses and attributes. */
const plain = (id: string) => /^[\w-]+$/.test(id)

export function modelOf(records: Iterable<EntityRecord>): Model {
  const model: Model = { root: '', items: new Map(), decisions: new Map(), files: new Map(), people: [], effects: new Map(), homes: new Map() }
  const all = [...records].filter((r) => r.values?.type && plain(r.id))
  const out = (r: EntityRecord, type: string) => (r.links[groupKey(type, 'outbound')] ?? []).map((l) => l.destination)
  for (const r of all) {
    const v = r.values!
    const name = text(v.name) ?? ''
    const at = number(v.at) ?? 0
    const says = list<Says[number]>(v.says)
    const node = { id: r.id, name, at, says: says.length ? says : ([[at, name]] as Says), source: text(v.source), files: out(r, 'file') }
    if (v.type === 'item') model.items.set(r.id, { ...node, tool: text(v.tool), who: text(v.who), kids: [] })
    else if (v.type === 'decision') model.decisions.set(r.id, { ...node, who: list<string>(v.who), end: number(v.end), due: number(v.due), options: list<Option>(v.options) })
    else if (v.type === 'file') model.files.set(r.id, { id: r.id, name, url: text(v.url), number: number(v.number), blob: text(v.blob), width: number(v.width), height: number(v.height) })
    else if (v.type === 'person') model.people.push(name)
    else if (v.type === 'app') model.root = text(v.root) ?? ''
  }
  model.people.sort((a, b) => a.localeCompare(b))
  const known = (id: string) => model.items.has(id) || model.decisions.has(id)
  const held: Line[] = []
  for (const r of all) {
    if (model.items.has(r.id)) for (const b of out(r, 'event')) if (known(b)) held.push({ a: r.id, b })
    if (known(r.id)) model.effects.set(r.id, out(r, 'effect').filter((b) => known(b) && b !== r.id))
  }
  // An item can't be inside itself
  for (const { a, b } of withoutLoops(held)) {
    model.items.get(a)!.kids.push(b)
    model.homes.set(b, [...(model.homes.get(b) ?? []), a])
  }
  return model
}

// ---- The tree on the chosen day. `now` is Infinity when the page is live

let model: Model = modelOf([])
let now = Infinity
const caches = { under: new Map<string, string[]>(), start: new Map<string, number>(), order: new Map<string, string[]>(), layer: new Map<string, Layer>() }

export const tree = () => model
export function setModel(next: Model) {
  model = next
  for (const cache of Object.values(caches)) cache.clear()
}
export function setNow(next: number) {
  if (next !== now) caches.layer.clear()
  now = next
}
const cached = <T>(cache: Map<string, T>, key: string, make: () => T): T => {
  if (!cache.has(key)) cache.set(key, make())
  return cache.get(key)!
}

export const last = (path: string) => path.split('/').at(-1)!
export const parent = (path: string) => path.split('/').slice(0, -1).join('/')
export const nodeOf = (id: string): Item | Decision => (model.items.get(id) ?? model.decisions.get(id))!
export const decision = (id: string) => model.decisions.get(id)
export const isGroup = (id: string) => !!model.items.get(id)?.kids.length

/** The single events and decisions inside an item, at any depth. */
export const under = (id: string): string[] =>
  cached(caches.under, id, () => (isGroup(id) ? [...new Set(model.items.get(id)!.kids.flatMap(under))] : [id]))
/** A group starts with its first event. */
export const startOf = (id: string): number =>
  cached(caches.start, id, () => (isGroup(id) ? Math.min(...under(id).map(startOf)) : nodeOf(id).at))
export const isOpen = (d: Decision) => d.at < now && !(d.end !== undefined && d.end < now)
export const shown = (id: string) => {
  const d = decision(id)
  return d ? isOpen(d) : model.items.has(id) && startOf(id) < now
}
export const textOf = (id: string) => {
  const { says } = nodeOf(id)
  return (says.findLast(([at]) => at < now) ?? says[0])[1]
}
export const openUnder = (id: string) => under(id).map(decision).filter((d): d is Decision => !!d && isOpen(d))
/** Whether a decision was ever needed in the item, up to the chosen day. */
export const everAsked = (id: string) => under(id).some((k) => (decision(k)?.at ?? Infinity) < now)
export const visible = (id: string) => (model.items.get(id)?.kids ?? []).filter(shown)

/** Every path from the top to an item. */
export function waysTo(id: string): string[] {
  if (id === model.root) return [id]
  return (model.homes.get(id) ?? []).filter(shown).flatMap((home) => waysTo(home).map((way) => `${way}/${id}`))
}
export function reachable(path: string) {
  const ids = path.split('/')
  return ids[0] === model.root && ids.slice(1).every((id, i) => visible(ids[i]).includes(id))
}

/** Lines join only the items of one layer. */
export function linksIn(ids: readonly string[]): Line[] {
  const here = new Set(ids)
  return withoutLoops(ids.flatMap((a) => (model.effects.get(a) ?? []).filter((b) => here.has(b)).map((b) => ({ a, b }))))
}

export function layerOf(id: string): Layer {
  return cached(caches.layer, id, () => {
    const ids = visible(id)
    const links = linksIn(ids)
    // A decision comes after the event that raised it at the same minute
    const order = cached(caches.order, ids.join(), () => inOrder(ids, links, (k) => startOf(k) + (decision(k) ? 1 : 0)))
    const follows = (a: string, b: string) => links.some((l) => l.a === a && l.b === b)
    const split = order.map((k, i) => i > 0 && !follows(order[i - 1], k))
    // One arrow for each cause, with a branch to every effect that isn't the next row. Arrows side by side get a lane each
    const arrows = order
      .map((a, from) => ({
        a,
        from,
        lane: 0,
        to: links.filter((l) => l.a === a && order.indexOf(l.b) !== from + 1).map((l) => order.indexOf(l.b)).sort((x, y) => x - y),
      }))
      .filter((r) => r.to.length)
      .sort((x, y) => x.to.at(-1)! - x.from - (y.to.at(-1)! - y.from))
    arrows.forEach((r, i) => {
      const near = arrows.slice(0, i).filter((o) => o.from < r.to.at(-1)! && r.from < o.to.at(-1)!).map((o) => o.lane)
      while (near.includes(r.lane)) r.lane++
    })
    return { order, split, arrows }
  })
}
