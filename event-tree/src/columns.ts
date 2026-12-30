import { dateText, timeText } from './dates'
import { alsoIn, askHtml, decisionOf, fileHtml, filesOf, nameOf, pictureHtml, refHtml, sinceText, sourceOf, sq, textOf } from './html'
import { decision, isGroup, last, layerOf, nodeOf, openUnder, parent, tree } from './model'
import { $, act, isLive, still, ui } from './ui'

// The open item is in the middle column, with its rows under it. Opening a
// row moves everything to the left and adds a column.

const LANE = 8
const strip = $('#strip')
const columns = new Map<string, HTMLElement>()
const sizer = new ResizeObserver(() => drawArrows())

export const chosen = (path: string) => {
  const { order } = layerOf(last(path))
  const id = ui.cursor.get(path)
  return id && order.includes(id) ? id : order[0]
}

function markHtml(id: string) {
  if (isGroup(id)) return `<i class="mark turn ${openUnder(id).length ? 'needs' : ''}">${sq('M8 5l5 5-5 5')}</i>`
  return `<i class="mark ${decision(id) ? 'ring' : 'dot'}"></i>`
}
function dateHtml(id: string) {
  const d = decision(id)
  if (isGroup(id)) return ''
  return `<span class="date">${d?.due ? `by ${dateText(d.due)}` : dateText(nodeOf(id).at)}</span>`
}
function rowHtml(up: string, id: string) {
  const { order } = layerOf(last(up))
  const pick = chosen(up)
  const on = id === pick
  const d = decision(id)
  const state = on ? 'on' : order.indexOf(id) < order.indexOf(pick) ? 'above' : ''
  const ask = d && isLive() ? `<div class="ask" ${up === ui.focus ? '' : 'inert'}>${askHtml(d, up !== ui.focus)}</div>` : ''
  return `<div class="item ${state}" data-id="${id}"><div class="line" role="button" tabindex="${on ? 0 : -1}" data-row="${up}/${id}">${markHtml(id)}<div class="main">${textOf(id)}</div><div class="meta">${dateHtml(id)}</div></div>${ask}</div>`
}
function layerHtml(path: string) {
  const { order, split } = layerOf(last(path))
  return `<div class="layer" data-layer="${path}"><svg></svg>${order.map((id, i) => `${split[i] ? '<hr>' : ''}${rowHtml(path, id)}`).join('')}</div>`
}
/** The right column has only what is linked to the open item itself, never what is linked to the events inside it. */
function sideHtml(path: string) {
  const id = last(path)
  const d = decision(id)
  const files = filesOf(id)
  const source = sourceOf(id)
  const stamp = d ? sinceText(d) : isGroup(id) || id === tree().root ? '' : timeText(nodeOf(id).at)
  const original = source && !files.some((f) => f.url === nodeOf(id).source && !f.blob) ? refHtml(source.url, source.icon, source.label) : ''
  const own = `${stamp && `<p class="stamp">${stamp}</p>`}${original}${files.map((f) => (f.blob && !d ? pictureHtml(f) : fileHtml(f))).join('')}`
  const also = alsoIn(path)
  return `${own && `<section>${own}</section>`}${also && `<section><div class="links">${also}</div></section>`}`
}

/** Rows that stay keep their element, so that they fade and don't jump. */
function patch(box: Element, html: string) {
  const next = document.createElement('div')
  next.innerHTML = html
  const was = box.firstElementChild
  const now = next.firstElementChild!
  const shape = (el: Element) => [...el.children].slice(1).map((x) => (x as HTMLElement).dataset.id ?? '-').join()
  if (!was || shape(was) !== shape(now)) {
    box.replaceChildren(now)
    return
  }
  ;[...was.children].forEach((x, i) => {
    const y = now.children[i]
    if (!(x as HTMLElement).dataset.id) return
    if (x.innerHTML !== y.innerHTML) x.innerHTML = y.innerHTML
    if (x.className !== y.className) x.className = y.className
  })
}
function set(el: Element, html: string) {
  const known = el as Element & { html?: string }
  if (known.html === html) return
  el.innerHTML = html
  known.html = html
}

export function drawColumns(quick: boolean) {
  const ids = ui.focus.split('/')
  const wide = Math.min(660, innerWidth)
  const gap = (innerWidth - wide) / 2
  const paths = ids.map((_, i) => ids.slice(0, i + 1).join('/'))
  const swift = still || quick
  paths.slice(1).forEach((p) => ui.cursor.set(parent(p), last(p)))
  columns.forEach((el, p) => {
    if (paths.includes(p)) return
    columns.delete(p)
    if (swift) el.remove()
    else {
      el.classList.add('gone')
      setTimeout(() => el.remove(), 260)
    }
  })
  strip.style.transition = swift ? 'none' : ''
  strip.style.transform = `translateX(${gap - (paths.length - 1) * wide}px)`
  sizer.disconnect()
  paths.forEach((p, i) => {
    let el = columns.get(p)
    const fresh = !el
    if (!el) {
      el = document.createElement('div')
      el.innerHTML = '<div class="head"></div><div class="side"></div><div class="scroll"></div>'
      el.dataset.col = p
      if (!swift) {
        const { style } = el
        style.opacity = '0'
        requestAnimationFrame(() => requestAnimationFrame(() => (style.opacity = '')))
      }
      strip.append(el)
      columns.set(p, el)
    }
    const d = decisionOf(p)
    el.className = `col ${p === ui.focus ? '' : 'past'} ${gap < 230 ? 'narrow' : ''}`
    el.style.left = `${i * wide}px`
    el.style.width = `${wide}px`
    set($('.head', el), `<h1>${nameOf(last(p))}</h1><p class="state">${textOf(last(p))}</p>${d ? `<div class="ask">${askHtml(d)}</div>` : ''}`)
    const side = $('.side', el)
    set(side, p === ui.focus ? sideHtml(p) : '')
    side.style.width = gap < 230 ? '' : `${Math.min(gap, 400)}px`
    const box = $('.scroll', el)
    patch(box, layerHtml(p))
    sizer.observe(box.firstElementChild!)
    if (fresh || (ui.seek && p === ui.focus)) bring(box, fresh || swift)
  })
  ui.seek = null
  drawArrows()
}

/** The chosen row stays near the top, with the end of the row before it still in view. */
function bring(box: HTMLElement, quick: boolean) {
  const on = box.querySelector('.on')
  if (on) box.scrollTo({ top: on.getBoundingClientRect().top - box.getBoundingClientRect().top + box.scrollTop - 70, behavior: quick ? 'auto' : 'smooth' })
}

/** The arrows in the margin join a cause and an effect that aren't next to each other. */
function drawArrows() {
  const drawn = [...strip.querySelectorAll<HTMLElement>('.layer')].map((el) => {
    const { order, arrows } = layerOf(last(el.dataset.layer!))
    if (!arrows.length) return [el, ''] as const
    const top = el.getBoundingClientRect().top
    const rows = [...el.querySelectorAll('.mark')].map((x) => {
      const r = x.getBoundingClientRect()
      return r.top + r.height / 2 - top
    })
    // An arrow points at the middle of the icon. One that leaves an icon with an arrow of its own starts just under it
    const into = new Set(arrows.flatMap((r) => r.to))
    const html = arrows.map((r) => {
      const x = -5 - r.lane * LANE
      const y = rows[r.from] + (into.has(r.from) ? 6 : 0)
      const end = rows[r.to.at(-1)!]
      const branches = r.to.map((t) => `<path data-to="${order[t]}" d="M${x} ${rows[t] - 5}Q${x} ${rows[t]} ${x + 5} ${rows[t]}H4M0.500 ${rows[t] - 3.5}L4 ${rows[t]}L0.500 ${rows[t] + 3.5}"/>`)
      return `<g data-from="${r.a}"><path d="M4 ${y}H${x + 5}Q${x} ${y} ${x} ${y + 5}V${end - 5}"/>${branches.join('')}</g>`
    })
    return [el, html.join('')] as const
  })
  // All reads come before all writes, so the browser lays the page out once
  for (const [el, html] of drawn) set($('svg', el), html)
}

/** The arrows to and from the row under the pointer turn darker. */
strip.addEventListener('pointerover', (e) => {
  strip.querySelectorAll('.lit').forEach((x) => x.classList.remove('lit'))
  const item = (e.target as Element).closest('.line')?.parentElement
  if (!item) return
  const { id } = item.dataset
  for (const arrow of $('svg', item.parentElement!).children as Iterable<SVGElement>) {
    if (arrow.dataset.from === id) arrow.classList.add('lit')
    else {
      const ends = [...(arrow.children as Iterable<SVGElement>)].filter((p) => p.dataset.to === id)
      if (ends.length) [arrow.children[0], ...ends].forEach((p) => p.classList.add('lit'))
    }
  }
})

function pick(i: number) {
  const { order } = layerOf(last(ui.focus))
  const id = order[Math.min(Math.max(i, 0), order.length - 1)]
  if (!id || id === chosen(ui.focus)) return
  ui.cursor.set(ui.focus, id)
  ui.toast = null
  ui.seek = ui.focus
  act.draw()
}
const KEYS: Record<string, string> = { w: 'ArrowUp', k: 'ArrowUp', s: 'ArrowDown', j: 'ArrowDown', a: 'ArrowLeft', h: 'ArrowLeft', d: 'ArrowRight', l: 'ArrowRight', Enter: 'ArrowRight' }
/** The arrow keys, WASD and HJKL move between rows and columns. Answers whether the key did something. */
export function stepColumns(e: KeyboardEvent): boolean {
  if (e.key === 'Enter' && (e.target as Element).closest('button,a')) return false
  const key = KEYS[e.key] ?? e.key
  // While the date strip is open, left and right change the day
  if (ui.dialing && (key === 'ArrowLeft' || key === 'ArrowRight') && e.key.startsWith('Arrow')) return false
  const { order } = layerOf(last(ui.focus))
  const id = chosen(ui.focus)
  const at = order.indexOf(id)
  if (key === 'ArrowUp') pick(at - 1)
  else if (key === 'ArrowDown') pick(at + 1)
  else if (key === 'Home') pick(0)
  else if (key === 'End') pick(order.length - 1)
  else if (key === 'PageUp' || key === 'PageDown') pick(page(at, key === 'PageUp' ? -1 : 1))
  else if (key === 'ArrowLeft') {
    if (ui.focus !== tree().root) act.go(parent(ui.focus))
  } else if (key === 'ArrowRight') {
    if (id) act.go(`${ui.focus}/${id}`)
  } else return false
  return true
}
function page(at: number, way: number) {
  const col = columns.get(ui.focus)!
  const items = [...col.querySelectorAll<HTMLElement>('.item')]
  const room = $('.scroll', col).clientHeight - 140
  let i = at
  while (items[i + way] && Math.abs(items[i + way].offsetTop - items[at].offsetTop) < room) i += way
  return i === at ? at + way : i
}
