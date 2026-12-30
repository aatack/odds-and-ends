import { CARD, GAPX, GROUP, isGhost, layer, type Box } from './layout'
import { decision, last, linksIn, parent, startOf, tree } from './model'
import { still, ui, type DrawOptions } from './state'

// Places the graph's cards and moves them. React draws what is in each card,
// and this sets where it is: a new position on every frame would be too much
// to send through React.

const LEAF = 400
const FORM = 440
const PAD = 24
/** How long a move takes, in ms. */
export const MOVE = 560

export type Kind = 'box' | 'group' | 'leaf' | 'dec' | 'big' | 'big dec'
/** The width of each kind of card. A box is as wide as what is in it. */
export const WIDTHS = { group: GROUP, leaf: CARD, dec: CARD, big: LEAF, 'big dec': FORM }
export const isClosed = (kind: Kind) => kind === 'group' || kind === 'leaf' || kind === 'dec'

/** A card to draw, and those in it when it is open. */
export interface Spec {
  path: string
  kind: Kind
  depth: number
  kids: Spec[]
}
interface Card extends Spec {
  w: number
  h: number
  x: number
  y: number
  kids: Card[]
  wires: { key: string; way: (Point | string)[]; edge: number }[]
}
interface Point {
  x: number
  y: number
  span: number
}
interface Place {
  x: number
  y: number
  w: number
  h: number
  /** Opacity. */
  o: number
}
interface Drawn {
  el: HTMLElement
  now: Place
  from: Place
  to: Place
  fresh: boolean
  gone: boolean
}
interface Thread {
  g: SVGElement
  line: SVGElement
  tip: SVGElement
  way: (Point | string)[]
  edge: number
  o: number
  from: number
  to: number
}
interface Camera {
  x: number
  y: number
  w: number
}

function make(tag: string, cls: string, into: Element) {
  const el = document.createElementNS('http://www.w3.org/2000/svg', tag)
  el.setAttribute('class', cls)
  into.append(el)
  return el
}

/** `view` holds a `.stage`, which holds an `svg` for the lines and an element for each card. */
export function createCanvas(view: HTMLElement) {
  const stage = view.querySelector<HTMLElement>('.stage')!
  const svg = stage.querySelector('svg')!
  const drawn = new Map<string, Drawn>()
  const threads = new Map<string, Thread>()
  let target = new Map<string, Card>()
  let cam: Camera | null = null
  let aim: Camera = { x: 0, y: 0, w: 1 }
  let frame = 0
  let steering = false

  // ---- Layout: each open item is a box with its events inside

  function build(spec: Spec, els: Map<string, HTMLElement>): Card {
    const inner = els.get(spec.path)!.firstElementChild as HTMLElement
    if (spec.kind !== 'box') return { ...spec, w: WIDTHS[spec.kind], h: inner.offsetHeight, x: 0, y: 0, kids: [], wires: [] }
    const { path } = spec
    const kids = spec.kids.map((k) => build(k, els))
    const ids = kids.map((k) => last(k.path))
    const boxes = kids.map((c, i): Box => ({ id: ids[i], at: startOf(ids[i]) + (decision(ids[i]) ? 1 : 0), w: c.w, h: c.h, group: c.kind === 'group', x: 0, y: 0, col: -1, edge: 0 }))
    const l = boxes.length ? layer(boxes, linksIn(ids), path === tree().root ? 4 * GROUP + 3 * GAPX : 3 * CARD + 2 * GAPX) : { w: 300, h: 40, wires: [] }
    const w = Math.max(l.w, 520) + 2 * PAD
    inner.style.width = `${w}px`
    const head = inner.offsetHeight + 20
    const at = new Map(boxes.map((b) => [b.id, b]))
    kids.forEach((c, i) => {
      const b = at.get(ids[i])!
      c.x = b.x + PAD
      c.y = b.y + head
    })
    const wires = l.wires.map((wire) => ({
      key: `${path}/${wire.a}>${wire.b}`,
      edge: wire.way[0].edge + PAD,
      way: wire.way.map((s) => (isGhost(s) ? { x: s.x + PAD - s.span / 2, y: s.y + head + s.h / 2, span: s.span } : `${path}/${s.id}`)),
    }))
    return { ...spec, w, h: head + l.h + PAD + (kids.some((c) => c.kind === 'group') ? 10 : 0), x: 0, y: 0, kids, wires }
  }
  /** Turns places inside a box into places on the canvas. */
  function spread(card: Card, dx: number, dy: number) {
    card.x += dx
    card.y += dy
    target.set(card.path, card)
    for (const wire of card.wires) {
      wire.edge += card.x
      for (const p of wire.way) {
        if (typeof p === 'string') continue
        p.x += card.x
        p.y += card.y
      }
    }
    card.kids.forEach((c) => spread(c, card.x, card.y))
  }

  // ---- Drawing: everything moves from where it is to where it goes

  const room = () => ({ w: view.clientWidth, h: view.clientHeight - (ui.dialing ? 122 : 14) })

  function frameFor(path: string): Camera {
    const n = target.get(path)!
    const r = room()
    const small = n.kind !== 'box'
    const box = small ? target.get(parent(path))! : n
    const fit = Math.min((r.w - 96) / box.w, (r.h - 24) / box.h, 1.08)
    const k = small ? Math.min(Math.max(fit, 0.92), (r.h - 24) / n.h, 1.08) : Math.max(fit, 0.6)
    let x = n.x + n.w / 2 - r.w / 2 / k
    let y = n.y + n.h / 2 - r.h / 2 / k
    if (small) {
      // It stays inside the layer when that fits, so that the item keeps its context
      const slide = (want: number, from: number, size: number, span: number) =>
        size + 48 / k <= span ? from + size / 2 - span / 2 : Math.min(Math.max(want, from - 24 / k), from + size + 24 / k - span)
      x = slide(x, box.x, box.w, r.w / k)
      y = slide(y, box.y, box.h, r.h / k)
    } else {
      if (n.w * k > r.w - 48) x = n.x - 24 / k
      if (n.h * k > r.h - 12) y = n.y - 12 / k
    }
    return { x, y, w: r.w / k }
  }
  /** What was clicked stays where it is on the screen, and moves only as far as it must to be in view. */
  function hold(a: Card, b: Card): Camera {
    const r = room()
    const k = r.w / aim.w
    const edge = 16 / k
    const fit = (from: number, size: number, span: number, at: number) => (size + 2 * edge > span ? from - edge : Math.min(Math.max(at, from + size + edge - span), from - edge))
    return { x: fit(b.x, b.w, r.w / k, aim.x + b.x - a.x), y: fit(b.y, b.h, r.h / k, aim.y + b.y - a.y), w: aim.w }
  }
  function put(c: Camera) {
    const k = room().w / c.w
    stage.style.transform = `scale(${k}) translate(${-c.x}px,${-c.y}px)`
    view.style.backgroundSize = `${22 * k}px ${22 * k}px`
    view.style.backgroundPosition = `${-c.x * k}px ${-c.y * k}px`
  }
  function sideOf(p: Point | string, right: boolean) {
    if (typeof p !== 'string') return { x: p.x + (right ? p.span : 0), y: p.y }
    const c = drawn.get(p)!.now
    return { x: c.x + (right ? c.w : 0), y: c.y + c.h / 2 }
  }
  function curve(way: (Point | string)[], edge: number) {
    let d = ''
    let end = { x: 0, y: 0 }
    way.slice(1).forEach((p, i) => {
      const a = sideOf(way[i], true)
      const b = sideOf(p, false)
      const x = i ? a.x : Math.min(Math.max(a.x, edge), Math.max(b.x - 40, a.x))
      const bx = i === way.length - 2 ? b.x - 3 : b.x
      const m = Math.max((bx - x) / 2, 14)
      d += `${i ? 'L' : 'M'}${a.x} ${a.y}L${x} ${a.y}C${x + m} ${a.y} ${bx - m} ${b.y} ${bx} ${b.y}`
      end = { x: bx, y: b.y }
    })
    return { d, end }
  }
  function paint() {
    drawn.forEach(({ el, now }) => {
      el.style.transform = `translate(${now.x}px,${now.y}px)`
      el.style.width = `${now.w}px`
      el.style.height = `${now.h}px`
      el.style.opacity = String(now.o)
    })
    threads.forEach((t) => {
      const { d, end } = curve(t.way, t.edge)
      t.line.setAttribute('d', d)
      t.tip.setAttribute('d', `M${end.x - 5} ${end.y - 5}L${end.x} ${end.y}L${end.x - 5} ${end.y + 5}`)
      t.g.style.opacity = String(t.o)
    })
    if (cam) put(cam)
  }

  function settle(spec: Spec, { move = !ui.roamed, quick = false, anchor }: DrawOptions) {
    const { root } = tree()
    const old = anchor && target.get(anchor)
    const els = new Map([...stage.children].flatMap((el) => (el instanceof HTMLElement ? [[el.dataset.path!, el]] : [])))
    target = new Map()
    spread(build(spec, els), 0, 0)
    drawn.forEach((v, k) => els.get(k) !== v.el && drawn.delete(k))
    const was = new Map([...drawn].map(([k, v]) => [k, { ...v.now }]))
    const small = ui.focus !== root && target.get(ui.focus)!.kind === 'box'
    const dim = (k: string) => small && !(k === ui.focus || k.startsWith(`${ui.focus}/`) || ui.focus.startsWith(`${k}/`))
    const flat = new Map([...target].map(([k, n]): [string, Place] => [k, { x: n.x, y: n.y, w: n.w, h: n.h, o: dim(k) ? 0.45 : 1 }]))
    // Something new comes out of the card that it was in, and something that leaves goes back into it
    const around = (path: string, x: Map<string, Place>, y: Map<string, Place>) => {
      let q = parent(path)
      while (q && !(x.get(q) && y.get(q))) q = parent(q)
      return q ? ([x.get(q)!, y.get(q)!] as const) : null
    }
    const moved = (p: Place, [a, b]: readonly [Place, Place]) => ({ ...p, x: b.x + (p.x - a.x) * (b.w / a.w), y: b.y + (p.y - a.y) * (b.h / a.h), o: 0 })

    flat.forEach((to, k) => {
      let v = drawn.get(k)
      if (!v) {
        const out = around(k, flat, was)
        const now = out ? moved(to, out) : { ...to, o: 0 }
        v = { el: els.get(k)!, now, from: now, to, fresh: true, gone: false }
        drawn.set(k, v)
      }
      v.gone = v.el.inert = false
      v.to = to
    })
    drawn.forEach((v, k) => {
      if (target.has(k)) return
      const into = around(k, was, flat)
      v.gone = v.el.inert = true
      v.to = into ? { ...moved(v.now, into), w: v.now.w, h: v.now.h } : { ...v.now, o: 0 }
    })

    const wires = [...target.values()].flatMap((n) => n.wires)
    const keys = new Set(wires.map((w) => w.key))
    threads.forEach((t, k) => {
      if (keys.has(k)) return
      t.g.remove()
      threads.delete(k)
    })
    for (const { key, way, edge } of wires) {
      let t = threads.get(key)
      if (!t) {
        const g = make('g', '', svg)
        t = { g, line: make('path', 'wire', g), tip: make('path', 'tip', g), way, edge, o: 0, from: 0, to: 1 }
        threads.set(key, t)
      }
      t.way = way
      t.edge = edge
      t.from = t.o
      t.to = Math.min(flat.get(way[0] as string)!.o, flat.get(way.at(-1) as string)!.o)
    }

    const here = anchor && target.get(anchor)
    aim = move || !cam ? frameFor(ui.focus) : old && here ? hold(old, here) : { ...aim }
    steering = true
    const start = cam ? { ...cam } : { ...aim }
    drawn.forEach((v) => (v.from = { ...v.now }))
    cancelAnimationFrame(frame)
    const span = still || quick || !cam ? 0 : MOVE
    const t0 = performance.now()
    const step = () => {
      const p = span ? Math.min(Math.max((performance.now() - t0) / span, 0), 1) : 1
      const e = 1 - (1 - p) ** 3.2
      drawn.forEach((v) => {
        for (const i of ['x', 'y', 'w', 'h'] as const) v.now[i] = v.from[i] + (v.to[i] - v.from[i]) * e
        const fade = v.gone ? Math.min(p * 2.6, 1) : v.fresh ? Math.max((p - 0.25) / 0.75, 0) : e
        v.now.o = v.from.o + (v.to.o - v.from.o) * fade
        if (p === 1) v.fresh = false
      })
      threads.forEach((t) => (t.o = t.from + (t.to - t.from) * (t.from === 0 ? Math.max((p - 0.5) * 2, 0) : e)))
      if (steering) cam = { x: start.x + (aim.x - start.x) * e, y: start.y + (aim.y - start.y) * e, w: start.w + (aim.w - start.w) * e }
      paint()
      if (p < 1) frame = requestAnimationFrame(step)
      else drawn.forEach((v, k) => v.gone && drawn.delete(k))
    }
    step()
  }

  // ---- Drag or scroll to move. Pinch, or Ctrl and scroll, to zoom. Both move only the screen

  let grab: { x: number; y: number; cx: number; cy: number } | null = null
  let dragged = false

  function steer(x: number, y: number, w: number) {
    const root = target.get(tree().root)
    if (!root) return
    const r = room()
    const keep = (at: number, span: number, from: number, size: number) => Math.min(Math.max(at, from - span / 2), from + size - span / 2)
    steering = false
    ui.roamed = true
    cam = { x: keep(x, w, root.x, root.w), y: keep(y, (r.h * w) / r.w, root.y, root.h), w }
    aim = { ...cam }
    put(cam)
  }
  const onDown = (e: PointerEvent) => {
    dragged = false
    if (e.button || !cam || (e.target as Element).closest('textarea,select,input,a')) return
    grab = { x: e.clientX, y: e.clientY, cx: cam.x, cy: cam.y }
  }
  const onMove = (e: PointerEvent) => {
    if (!grab || !cam) return
    if (!dragged && Math.hypot(e.clientX - grab.x, e.clientY - grab.y) < 5) return
    dragged = true
    view.classList.add('drag')
    const k = room().w / cam.w
    steer(grab.cx - (e.clientX - grab.x) / k, grab.cy - (e.clientY - grab.y) / k, cam.w)
  }
  const onUp = () => {
    grab = null
    view.classList.remove('drag')
  }
  const onWheel = (e: WheelEvent) => {
    e.preventDefault()
    if (!cam) return
    const k = room().w / cam.w
    if (!e.ctrlKey && !e.metaKey) return steer(cam.x + e.deltaX / k, cam.y + e.deltaY / k, cam.w)
    const r = view.getBoundingClientRect()
    const zoom = Math.exp(Math.max(-40, Math.min(40, e.deltaY)) * 0.008)
    const next = Math.min(Math.max(k / zoom, 0.15), 2.5)
    steer(cam.x + (e.clientX - r.left) * (1 / k - 1 / next), cam.y + (e.clientY - r.top) * (1 / k - 1 / next), room().w / next)
  }
  view.addEventListener('pointerdown', onDown)
  view.addEventListener('wheel', onWheel, { passive: false })
  addEventListener('pointermove', onMove)
  addEventListener('pointerup', onUp)
  addEventListener('pointercancel', onUp)

  return {
    /** Moves the cards that React has just drawn to their places. */
    settle,
    /** Whether the last press was a drag, so that its click does nothing. */
    wasDragged: () => dragged,
    destroy() {
      cancelAnimationFrame(frame)
      view.removeEventListener('pointerdown', onDown)
      view.removeEventListener('wheel', onWheel)
      removeEventListener('pointermove', onMove)
      removeEventListener('pointerup', onUp)
      removeEventListener('pointercancel', onUp)
    },
  }
}
