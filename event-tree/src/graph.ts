import { dateText, timeText } from './dates'
import { alsoIn, askHtml, decisionOf, filesOf, icon, nameOf, pictureHtml, sinceText, sourceOf, sq, textOf, waitingFor, esc } from './html'
import { CARD, GAPX, GROUP, isGhost, layer, type Box } from './layout'
import { decision, everAsked, isGroup, last, linksIn, nodeOf, openUnder, parent, startOf, tree, visible, type Item } from './model'
import { $, act, still, ui, type DrawOptions } from './ui'

const LEAF = 400
const FORM = 440
const PAD = 24

type Kind = 'box' | 'group' | 'leaf' | 'dec' | 'big' | 'big dec'
interface Card {
  path: string
  kind: Kind
  html: string
  w: number
  h: number
  depth: number
  x: number
  y: number
  head: number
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
  html?: string
  w?: number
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

const view = $('#view')
const stage = $('#stage')
const svg = $<SVGElement>('#stage>svg')
const drawn = new Map<string, Drawn>()
const threads = new Map<string, Thread>()
let target = new Map<string, Card>()
let cam: Camera | null = null
let aim: Camera = { x: 0, y: 0, w: 1 }
let frame = 0
let steering = false

// ---- Cards

const button = (kind: string, path: string, name: string, d: string) => `<button class="sq ${kind}" data-${kind}="${path}" title="${name}" aria-label="${name}">${sq(d)}</button>`
const alone = (path: string) => button('alone', path, 'Open on its own', 'M11.500 3.500h5v5M8.500 16.500h-5v-5M16.500 3.500l-5 5M3.500 16.500l5-5')
const shut = (path: string) => button('shut', path, 'Collapse', 'M8.500 3.500v5h-5M11.500 16.500v-5h5M8.500 8.500l-5-5M11.500 11.500l5 5')
const titleHtml = (path: string) => (path === ui.focus ? `<h2>${nameOf(last(path))}</h2>` : '')
const wordsHtml = (id: string) => (decision(id) ? `<div class="text">${textOf(id)}</div>` : `<div class="row">${icon((nodeOf(id) as Item).tool ?? 'note')}<div class="text">${textOf(id)}</div></div>`)

function closedHtml(path: string) {
  const id = last(path)
  if (decision(id)) return wordsHtml(id)
  if (!isGroup(id)) return `${wordsHtml(id)}<div class="when">${dateText(nodeOf(id).at)}</div>`
  const who = [...new Set(openUnder(id).flatMap((d) => d.who))]
  const done = everAsked(id) ? `<div class="fin">${icon('done')}Done</div>` : ''
  const foot = who.length ? `<button class="wait" data-wait="${path}">Waiting for ${waitingFor(who)}</button>` : done
  return `<div class="text">${textOf(id)}</div>${foot}${alone(path)}`
}
function boxHtml(path: string) {
  const root = path === tree().root
  const also = root ? '' : alsoIn(path)
  const buttons = root ? '' : `${path === ui.focus ? '' : alone(path)}${shut(path)}`
  return `${titleHtml(path)}<div class="text">${textOf(last(path))}</div>${also && `<div class="links">${also}</div>`}${buttons}`
}
function openHtml(path: string) {
  const id = last(path)
  const d = decisionOf(path)
  const files = filesOf(id)
  const source = sourceOf(id)
  const links = [
    `<span>${d ? sinceText(d) : timeText(nodeOf(id).at)}</span>`,
    source ? `<a href="${source.url}" target="_blank" rel="noopener">${source.label}</a>` : '',
    ...files.filter((f) => f.number && f.url && f.url !== nodeOf(id).source && !d).map((f) => `<a href="${esc(f.url)}" target="_blank" rel="noopener">Change #${f.number}</a>`),
    alsoIn(path),
  ]
  const pictures = d ? '' : files.filter((f) => f.blob).map(pictureHtml).join('')
  return `${titleHtml(path)}${wordsHtml(id)}${d ? askHtml(d) : ''}<div class="links">${links.join('')}</div>${pictures}${shut(path)}`
}

const ruler = document.createElement('div')
ruler.style.cssText = 'position:absolute;visibility:hidden;left:-9999px;top:0'
document.body.append(ruler)
const heights = new Map<string, number>()
function heightOf(cls: string, html: string, width: number) {
  const key = `${cls}|${width}|${html}`
  const known = heights.get(key)
  if (known !== undefined) return known
  ruler.innerHTML = `<div class="${cls}" style="position:relative;width:${width}px"><div class="in" style="position:relative;width:${width}px">${html}</div></div>`
  const height = Math.ceil((ruler.firstElementChild as HTMLElement).offsetHeight)
  if (heights.size > 5000) heights.clear()
  heights.set(key, height)
  return height
}

// ---- Layout: each open item is a box with its events inside

const opened = (path: string) => path === tree().root || ui.focus === path || ui.focus.startsWith(`${path}/`) || ui.open.has(path)

function build(path: string, depth: number): Card {
  const id = path === tree().root ? path : last(path)
  const root = path === tree().root
  const card = (kind: Kind, html: string, w: number): Card => ({ path, kind, html, w, h: heightOf(`n c ${kind}`, html, w), depth, x: 0, y: 0, head: 0, kids: [], wires: [] })
  if ((isGroup(id) || root) && opened(path)) {
    const ids = visible(id)
    const kids = ids.map((k) => build(`${path}/${k}`, depth + 1))
    const boxes = kids.map((c, i): Box => ({ id: ids[i], at: startOf(ids[i]) + (decision(ids[i]) ? 1 : 0), w: c.w, h: c.h, group: c.kind === 'group', x: 0, y: 0, col: -1, edge: 0 }))
    const by = new Map(boxes.map((b) => [b.id, b]))
    const l = boxes.length ? layer(boxes, linksIn(ids), root ? 4 * GROUP + 3 * GAPX : 3 * CARD + 2 * GAPX) : { w: 300, h: 40, wires: [] }
    const html = boxHtml(path)
    const w = Math.max(l.w, 520) + 2 * PAD
    const head = heightOf('n box', html, w) + 20
    kids.forEach((c, i) => {
      const b = by.get(ids[i])!
      c.x = b.x + PAD
      c.y = b.y + head
    })
    const wires = l.wires.map((wire) => ({
      key: `${path}/${wire.a}>${wire.b}`,
      edge: wire.way[0].edge + PAD,
      way: wire.way.map((s) => (isGhost(s) ? { x: s.x + PAD - s.span / 2, y: s.y + head + s.h / 2, span: s.span } : `${path}/${s.id}`)),
    }))
    return { ...card('box', html, w), h: head + l.h + PAD + (kids.some((c) => c.kind === 'group') ? 10 : 0), head, kids, wires }
  }
  if (!isGroup(id) && opened(path)) return decision(id) ? card('big dec', openHtml(path), FORM) : card('big', openHtml(path), LEAF)
  const html = closedHtml(path)
  if (isGroup(id)) return card('group', html, GROUP)
  return card(decision(id) ? 'dec' : 'leaf', html, CARD)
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
function make(tag: string, cls: string, into: Element) {
  const el = document.createElementNS('http://www.w3.org/2000/svg', tag)
  el.setAttribute('class', cls)
  into.append(el)
  return el
}

export function drawGraph({ move = !ui.roamed, quick = false, anchor }: DrawOptions) {
  const { root } = tree()
  const old = anchor && target.get(anchor)
  target = new Map()
  spread(build(root, 0), 0, 0)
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

  target.forEach((n, k) => {
    const to = flat.get(k)!
    let v = drawn.get(k)
    if (!v) {
      const el = document.createElement('div')
      stage.append(el)
      const out = around(k, flat, was)
      const now = out ? moved(to, out) : { ...to, o: 0 }
      v = { el, now, from: now, to, fresh: true, gone: false }
      drawn.set(k, v)
    }
    v.gone = false
    v.to = to
    const behind = k !== ui.focus && ui.focus.startsWith(`${k}/`) ? 'behind' : ''
    v.el.className = n.kind === 'box' ? `n box ${n.depth % 2 ? '' : 'odd'} ${k === root ? 'root' : ''} ${behind}` : `n c ${n.kind}`
    if (v.html !== n.html || v.w !== n.w) {
      v.el.innerHTML = `<div class="in" style="width:${n.w}px">${n.html}</div>`
      v.html = n.html
      v.w = n.w
    }
    v.el.style.zIndex = String(n.depth * 2)
    v.el.style.pointerEvents = ''
    v.el.dataset.path = k
    if (k === root) v.el.removeAttribute('tabindex')
    else v.el.tabIndex = 0
    if (isClosed(n.kind)) v.el.setAttribute('role', 'button')
    else v.el.removeAttribute('role')
  })
  drawn.forEach((v, k) => {
    if (target.has(k)) return
    const into = around(k, was, flat)
    v.gone = true
    v.el.style.pointerEvents = 'none'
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
  svg.style.zIndex = '99'

  const here = anchor && target.get(anchor)
  aim = move || !cam ? frameFor(ui.focus) : old && here ? hold(old, here) : { ...aim }
  steering = true
  const start = cam ? { ...cam } : { ...aim }
  drawn.forEach((v) => (v.from = { ...v.now }))
  cancelAnimationFrame(frame)
  const span = still || quick || !cam ? 0 : 560
  const t0 = performance.now()
  const step = () => {
    const p = span ? Math.min(Math.max((performance.now() - t0) / span, 0), 1) : 1
    const e = 1 - (1 - p) ** 3.2
    drawn.forEach((v, k) => {
      for (const i of ['x', 'y', 'w', 'h'] as const) v.now[i] = v.from[i] + (v.to[i] - v.from[i]) * e
      const fade = v.gone ? Math.min(p * 2.6, 1) : v.fresh ? Math.max((p - 0.25) / 0.75, 0) : e
      v.now.o = v.from.o + (v.to.o - v.from.o) * fade
      if (p < 1) return
      v.fresh = false
      if (v.gone) {
        v.el.remove()
        drawn.delete(k)
      }
    })
    threads.forEach((t) => (t.o = t.from + (t.to - t.from) * (t.from === 0 ? Math.max((p - 0.5) * 2, 0) : e)))
    if (steering) cam = { x: start.x + (aim.x - start.x) * e, y: start.y + (aim.y - start.y) * e, w: start.w + (aim.w - start.w) * e }
    paint()
    if (p < 1) frame = requestAnimationFrame(step)
  }
  step()
}

// ---- Opening and closing in place

const isClosed = (kind: Kind) => kind === 'group' || kind === 'leaf' || kind === 'dec'

export function unfold(path: string) {
  ui.open.add(path)
  ui.toast = null
  ui.roamed = true
  act.draw({ anchor: path })
}
export function fold(path: string) {
  for (const p of [...ui.open]) if (p === path || p.startsWith(`${path}/`)) ui.open.delete(p)
  ui.toast = null
  if (`${ui.focus}/`.startsWith(`${path}/`)) return act.go(parent(path))
  ui.roamed = true
  act.draw({ anchor: path })
}
/** A click on a card opens it where it is, and a click on an open one closes it. The rest of the canvas does nothing. */
export function toggle(path: string) {
  const card = target.get(path)
  if (!card || path === tree().root) return
  if (isClosed(card.kind)) unfold(path)
  else fold(path)
}

// ---- Drag or scroll to move. Pinch, or Ctrl and scroll, to zoom. Both move only the screen

let grab: { x: number; y: number; cx: number; cy: number } | null = null
let dragged = false
/** Whether the last press was a drag, so that its click does nothing. */
export const wasDragged = () => dragged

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
view.addEventListener('pointerdown', (e) => {
  dragged = false
  if (e.button || !cam || (e.target as Element).closest('textarea,select,input,a')) return
  grab = { x: e.clientX, y: e.clientY, cx: cam.x, cy: cam.y }
})
addEventListener('pointermove', (e) => {
  if (!grab || !cam) return
  if (!dragged && Math.hypot(e.clientX - grab.x, e.clientY - grab.y) < 5) return
  dragged = true
  view.classList.add('drag')
  const k = room().w / cam.w
  steer(grab.cx - (e.clientX - grab.x) / k, grab.cy - (e.clientY - grab.y) / k, cam.w)
})
for (const type of ['pointerup', 'pointercancel'] as const) {
  addEventListener(type, () => {
    grab = null
    view.classList.remove('drag')
  })
}
view.addEventListener(
  'wheel',
  (e) => {
    e.preventDefault()
    if (!cam) return
    const k = room().w / cam.w
    if (!e.ctrlKey && !e.metaKey) return steer(cam.x + e.deltaX / k, cam.y + e.deltaY / k, cam.w)
    const r = view.getBoundingClientRect()
    const zoom = Math.exp(Math.max(-40, Math.min(40, e.deltaY)) * 0.008)
    const next = Math.min(Math.max(k / zoom, 0.15), 2.5)
    steer(cam.x + (e.clientX - r.left) * (1 / k - 1 / next), cam.y + (e.clientY - r.top) * (1 / k - 1 / next), room().w / next)
  },
  { passive: false },
)
