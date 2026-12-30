import type { Line } from './order'

export const CARD = 236
export const GROUP = 268
export const GAPX = 58
const GAPY = 26

/** A card or an open box. The layout fills in its place in the layer. */
export interface Box {
  id: string
  at: number
  w: number
  h: number
  group: boolean
  x: number
  y: number
  col: number
  /** The right edge of its column, where its lines may start to bend. */
  edge: number
}
/** The place that a line gets in a column it passes, so that it goes around the cards. */
export interface Ghost extends Omit<Box, 'id' | 'group'> {
  ghost: true
  span: number
}
export type Spot = Box | Ghost
export interface Wire extends Line {
  way: Spot[]
}
interface Part {
  nodes: Box[]
  ghosts: Ghost[]
  wires: Wire[]
  w: number
  h: number
}
export const isGhost = (s: Spot): s is Ghost => 'ghost' in s

/** The nearest places to the wanted ones that keep the order and the gaps. */
function settle(items: Spot[], want: number[]) {
  const blocks: { sum: number; count: number; from: number }[] = []
  let off = 0
  items.forEach((n, i) => {
    let b = { sum: want[i] - n.h / 2 - off, count: 1, from: i }
    off += n.h + GAPY
    while (blocks.length && blocks.at(-1)!.sum / blocks.at(-1)!.count > b.sum / b.count) {
      const p = blocks.pop()!
      b = { sum: p.sum + b.sum, count: p.count + b.count, from: p.from }
    }
    blocks.push(b)
  })
  off = 0
  let k = 0
  items.forEach((n, i) => {
    while (blocks[k + 1] && blocks[k + 1].from <= i) k++
    n.y = blocks[k].sum / blocks[k].count + off
    off += n.h + GAPY
  })
}

/** One chain of joined cards, in steps from cause to effect. */
function flow(nodes: Box[], links: Line[]): Part {
  const by = new Map(nodes.map((n) => [n.id, n]))
  const ins = (n: Box) => links.filter((l) => l.b === n.id).map((l) => by.get(l.a)!)
  const outs = (n: Box) => links.filter((l) => l.a === n.id).map((l) => by.get(l.b)!)
  const column = (n: Box): number => {
    if (n.col < 0) n.col = Math.max(-1, ...ins(n).map(column)) + 1
    return n.col
  }
  nodes.forEach(column)
  nodes.forEach((n) => {
    if (!ins(n).length && outs(n).length) n.col = Math.min(...outs(n).map((o) => o.col)) - 1
  })
  const cols: Spot[][] = Array.from({ length: Math.max(...nodes.map((n) => n.col)) + 1 }, () => [])
  nodes.sort((a, b) => a.at - b.at).forEach((n) => cols[n.col].push(n))
  const wires = links.map((l): Wire => {
    const a = by.get(l.a)!
    const b = by.get(l.b)!
    const way: Spot[] = [a]
    for (let col = a.col + 1; col < b.col; col++) {
      const ghost: Ghost = { ghost: true, w: 0, h: 6, x: 0, y: 0, col, at: a.at, edge: 0, span: 0 }
      cols[col].push(ghost)
      way.push(ghost)
    }
    way.push(b)
    return { ...l, way }
  })

  const near = new Map<Spot, { l: Spot[]; r: Spot[] }>()
  for (const { way } of wires) {
    way.forEach((n, i) => {
      const sides = near.get(n) ?? { l: [], r: [] }
      near.set(n, sides)
      if (i) sides.l.push(way[i - 1])
      if (way[i + 1]) sides.r.push(way[i + 1])
    })
  }
  const place = new Map<Spot, number>()
  const index = () => cols.forEach((c) => c.forEach((n, i) => place.set(n, (i + 0.5) / c.length)))
  index()
  const mean = (a: Spot[], f: (s: Spot) => number, or: number) => (a.length ? a.reduce((s, x) => s + f(x), 0) / a.length : or)
  const crossings = () => {
    let n = 0
    for (let c = 0; c < cols.length - 1; c++) {
      const ends: [number, number][] = []
      cols[c].forEach((a, i) => near.get(a)?.r.forEach((b) => ends.push([i, cols[c + 1].indexOf(b)])))
      for (const p of ends) for (const q of ends) if (p[0] < q[0] && p[1] > q[1]) n++
    }
    return n
  }
  let best = cols.map((c) => [...c])
  let least = crossings()
  for (let r = 0; r < 12 && least; r++) {
    const side = r % 2 ? 'r' : 'l'
    for (const c of r % 2 ? [...cols].reverse() : cols) {
      const w = new Map(c.map((n) => [n, mean(near.get(n)?.[side] ?? [], (x) => place.get(x)!, place.get(n)!)]))
      c.sort((a, b) => w.get(a)! - w.get(b)!)
      index()
    }
    const count = crossings()
    if (count < least) {
      least = count
      best = cols.map((c) => [...c])
    }
  }
  best.forEach((c, i) => (cols[i] = c))
  cols.forEach((c) => settle(c, c.map(() => 0)))
  const mid = (n: Spot) => n.y + n.h / 2
  for (let r = 0; r < 16; r++) {
    for (const c of r % 2 ? [...cols].reverse() : cols) {
      settle(c, c.map((n) => mean([...(near.get(n)?.l ?? []), ...(near.get(n)?.r ?? [])], mid, mid(n))))
    }
  }
  let x = 0
  for (const c of cols) {
    const w = Math.max(...c.map((n) => n.w))
    for (const n of c) {
      n.x = x + (isGhost(n) ? w / 2 : 0)
      n.edge = x + w
      if (isGhost(n)) n.span = w
    }
    x += w + GAPX
  }
  const flat = cols.flat()
  const top = Math.min(...flat.map((n) => n.y))
  flat.forEach((n) => (n.y -= top))
  return { nodes, wires, ghosts: flat.filter(isGhost), w: x - GAPX, h: Math.max(...flat.map((n) => n.y + n.h)) }
}

/** Places each chain in the highest free space, away from cards and lines. */
function pack(parts: Part[], max: number) {
  const taken: { x: number; y: number; w: number; h: number; card?: boolean }[] = []
  const spots: [number, number][] = []
  const free = (x: number, y: number, p: Part) =>
    taken.every((t) => x >= t.x + t.w + 30 || x + p.w <= t.x - 30 || y >= t.y + t.h + GAPY + 8 || y + p.h <= t.y - GAPY - 8)
  const up = (a: number, b: number) => a - b
  const find = (p: Part): [number, number] => {
    const xs = [...new Set([0, ...taken.filter((t) => t.card).map((t) => t.x)])].sort(up).concat(Math.max(0, ...taken.map((t) => t.x + t.w)) + GAPX)
    const ys = [...new Set([0, ...taken.map((t) => t.y + t.h + GAPY + 8)])].sort(up)
    for (const y of ys) for (const x of xs) if (x + p.w <= max && free(x, y, p)) return [x, y]
    return [0, ys.at(-1)!]
  }
  for (const p of parts) {
    const spot = find(p)
    spots.push(spot)
    for (const n of p.nodes) taken.push({ x: n.x + spot[0], y: n.y + spot[1], w: n.w, h: n.h + (n.group ? 8 : 0), card: true })
    for (const { way } of p.wires) {
      way.slice(1).forEach((q, i) => {
        const o = way[i]
        const y1 = o.y + o.h / 2
        const y2 = q.y + q.h / 2
        taken.push({ x: o.x + spot[0], y: Math.min(y1, y2) + spot[1], w: q.x + (isGhost(q) ? q.span : 0) / 2 - o.x, h: Math.abs(y1 - y2) })
      })
    }
  }
  return { spots, w: Math.max(...taken.map((t) => t.x + t.w)), h: Math.max(...taken.map((t) => t.y + t.h)) }
}

/** Lays out one layer: each chain in steps, and the chains packed under or beside each other. */
export function layer(nodes: Box[], links: Line[], wide: number): { w: number; h: number; wires: Wire[] } {
  const left = new Set(nodes)
  const parts: Part[] = []
  while (left.size) {
    const part = [left.values().next().value!]
    left.delete(part[0])
    for (const n of part) {
      for (const l of links) {
        const other = l.a === n.id ? l.b : l.b === n.id ? l.a : null
        const m = other && [...left].find((v) => v.id === other)
        if (!m) continue
        left.delete(m)
        part.push(m)
      }
    }
    parts.push(flow(part, links.filter((l) => part.some((n) => n.id === l.a))))
  }
  parts.sort((a, b) => Number(b.nodes.length > 1) - Number(a.nodes.length > 1) || a.nodes[0].at - b.nodes[0].at)
  // A wider layer is used only when it lets the text be larger on a laptop
  const packs = [wide, wide * 1.35, wide * 1.7].map((w) => pack(parts, Math.max(w, ...parts.map((p) => p.w))))
  const fit = (p: { w: number; h: number }) => Math.min(1180 / p.w, 500 / p.h, 1)
  const { spots } = packs.reduce((a, b) => (fit(b) > fit(a) * 1.05 ? b : a))
  const all = parts.flatMap((p, i) => {
    const spotsOf: Spot[] = [...p.nodes, ...p.ghosts]
    for (const n of spotsOf) {
      n.x += spots[i][0]
      n.edge += spots[i][0]
      n.y += spots[i][1]
    }
    return spotsOf
  })
  return { w: Math.max(...all.map((n) => n.x + n.w)), h: Math.max(...all.map((n) => n.y + n.h)), wires: parts.flatMap((p) => p.wires) }
}
