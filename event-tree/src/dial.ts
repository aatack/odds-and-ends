import { dateOf, dayOf, dayText, monthText, weekdayOf, weekdayText } from './dates'
import { decision, last, nodeOf, under } from './model'
import { $, act, isLive, still, ui, within } from './ui'

// The date strip works like a compass. The chosen day is in the middle, and
// days get closer together towards the edges, so every day is in reach.

const NEAR = 5
const dial = $('#dial')
let spot = ui.day
let turning = 0
let held: { x: number; day: number; moved: boolean } | null = null

const half = () => dial.clientWidth / 2
const range = () => ui.today - ui.first
const scale = () => (half() - 10) / Math.asinh(range() / NEAR)
const xOf = (day: number) => half() + scale() * Math.asinh((day - spot) / NEAR)
const offAt = (x: number) => NEAR * Math.sinh((x - half()) / scale())

function months() {
  const out: { from: number; to: number }[] = []
  for (let from = ui.first; from <= ui.today; ) {
    const d = new Date(from * 86_400_000)
    const next = dayOf(Date.UTC(d.getUTCFullYear(), d.getUTCMonth() + 1, 1))
    out.push({ from, to: Math.min(next - 1, ui.today) })
    from = next
  }
  return out
}

/** Taller marks are days when more happened in the open item. */
function paint(over: number | null = null) {
  const count = new Map<number, number>()
  for (const id of under(last(ui.focus))) {
    if (decision(id)) continue
    const day = dayOf(nodeOf(id).at)
    count.set(day, (count.get(day) ?? 0) + 1)
  }
  const mid = half()
  const fade = (x: number) => (1 - (Math.abs(x - mid) / mid) ** 3 * 0.72).toFixed(2)
  let out = ''
  let lastX = -9
  for (let day = Math.ceil(spot - range()); day <= spot + range(); day++) {
    const x = xOf(day)
    const real = day >= ui.first && day <= ui.today
    const n = real ? (count.get(day) ?? 0) : 0
    if (Math.abs(x - mid) > mid - 6) continue
    // Near the edges, only some of the empty days fit
    if (!n && day !== ui.today) {
      if (x - lastX < 2.6) continue
      lastX = x
    }
    const kind = n ? 'some' : real ? '' : 'none'
    if (day === ui.today) out += `<circle class="live-dot" cx="${x}" cy="44" r="4"/>`
    else out += `<line class="${kind}" x1="${x}" x2="${x}" y1="${48 - (n ? Math.min(8 + n * 2.5, 20) : 5)}" y2="48" opacity="${fade(x)}"/>`
  }

  // The first day of each month and Mondays, where there is room
  const put: [number, number][] = []
  const label = (day: number, w: number) => {
    const x = xOf(day)
    if (Math.abs(x - mid) >= mid - w / 2 || !put.every(([a, b]) => Math.abs(x - a) > (w + b) / 2 + 8)) return
    put.push([x, w])
    out += `<text x="${x}" y="67" opacity="${fade(x)}">${dateOf(day)}</text>`
  }
  const all = months()
  all.slice(1).forEach(({ from }) => label(from, 8))
  for (let day = ui.today; day >= ui.first; day--) if (weekdayOf(day) === 1) label(day, 15)
  // Each month's name is under the middle of its days, and a thin line parts it from the next
  all.forEach(({ from, to }) => {
    const a = Math.max(xOf(from - 0.5), 4)
    const b = Math.min(xOf(to + 0.5), mid * 2 - 4)
    const on = spot >= from - 0.5 && spot < to + 0.5
    if (b - a < 28 && !on) return
    if (from > ui.first) out += `<path class="part" d="M${a} 77V89"/>`
    out += `<text class="month ${on ? 'on' : ''}" x="${(a + b) / 2}" y="87">${monthText(from)}</text>`
  })

  const day = Math.round(spot)
  out += `<path class="needle" d="M${mid} 25V51"/><text class="chosen" x="${mid}" y="16">${weekdayText(day)}</text>`
  if (over !== null && Math.abs(xOf(over) - mid) > 74) out += `<text class="over" x="${Math.min(Math.max(xOf(over), 24), mid * 2 - 24)}" y="16">${dayText(over)}</text>`
  $<SVGElement>('svg', dial).innerHTML = out
  dial.setAttribute('aria-valuemin', String(ui.first))
  dial.setAttribute('aria-valuemax', String(ui.today))
  dial.setAttribute('aria-valuenow', String(day))
  dial.setAttribute('aria-valuetext', day === ui.today ? 'Live' : dayText(day))
}

function turnTo(day: number) {
  if (held?.moved) return paint()
  cancelAnimationFrame(turning)
  const from = spot
  const t0 = performance.now()
  const span = still ? 0 : Math.min(180 + Math.abs(day - from) * 14, 460)
  const step = () => {
    const p = span && from !== day ? Math.min(Math.max((performance.now() - t0) / span, 0), 1) : 1
    spot = from + (day - from) * (1 - (1 - p) ** 3)
    paint()
    if (p < 1) turning = requestAnimationFrame(step)
  }
  step()
}

export function drawDial() {
  const bar = $('#bar')
  if (ui.dialing && bar.inert) spot = ui.day
  bar.classList.toggle('up', ui.dialing)
  bar.inert = !ui.dialing
  $<HTMLButtonElement>('.live', bar).disabled = isLive()
  document.body.classList.toggle('dialing', ui.dialing)
  if (ui.dialing) turnTo(ui.day)
}

const dayAt = (e: PointerEvent) => spot + offAt(e.clientX - dial.getBoundingClientRect().left)
dial.addEventListener('pointerdown', (e) => {
  if (e.button) return
  cancelAnimationFrame(turning)
  dial.setPointerCapture(e.pointerId)
  held = { x: e.clientX, day: within(dayAt(e)), moved: false }
})
dial.addEventListener('pointermove', (e) => {
  if (!held) return paint(within(Math.round(dayAt(e))))
  if (!held.moved && Math.abs(e.clientX - held.x) < 4) return
  // The day under the pointer stays under it while you drag
  held.moved = true
  spot = within(held.day - offAt(e.clientX - dial.getBoundingClientRect().left))
  const day = Math.round(spot)
  if (day === ui.day) paint()
  else act.setDay(day)
})
dial.addEventListener('pointerup', () => {
  if (!held) return
  const { moved, day } = held
  held = null
  if (moved) turnTo(ui.day)
  else act.setDay(Math.round(day))
})
dial.addEventListener('pointercancel', () => {
  held = null
  turnTo(ui.day)
})
dial.addEventListener('pointerleave', () => !held && paint())

let rolled = 0
function roll(e: WheelEvent) {
  e.preventDefault()
  rolled += (Math.abs(e.deltaX) > Math.abs(e.deltaY) ? e.deltaX : e.deltaY) / 40
  const n = Math.trunc(rolled)
  if (!n) return
  rolled -= n
  act.setDay(ui.day + n)
}
dial.addEventListener('wheel', roll, { passive: false })

// The date button works in the same way without the strip: scroll over it, or drag it. Right and up go forward
const knob = $('#when')
let pull: { x: number; y: number; day: number } | null = null
let pulled = false
knob.addEventListener('wheel', roll, { passive: false })
knob.addEventListener('pointerdown', (e) => {
  pulled = false
  if (e.button) return
  knob.setPointerCapture(e.pointerId)
  pull = { x: e.clientX, y: e.clientY, day: ui.day }
})
knob.addEventListener('pointermove', (e) => {
  if (!pull) return
  const x = e.clientX - pull.x
  const y = e.clientY - pull.y
  if (!pulled && Math.hypot(x, y) < 5) return
  pulled = true
  document.body.classList.add('pulling')
  const day = within(pull.day + Math.round((x - y) / 7))
  if (day !== ui.day) act.setDay(day)
})
for (const type of ['pointerup', 'pointercancel'] as const) {
  knob.addEventListener(type, () => {
    pull = null
    document.body.classList.remove('pulling')
  })
}
knob.addEventListener('click', () => !pulled && act.openDial(!ui.dialing))
