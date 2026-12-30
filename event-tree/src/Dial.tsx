import { useEffect, useLayoutEffect, useReducer, useRef, useState, type PointerEvent, type ReactNode } from 'react'
import { openDial, setDay } from './actions'
import { DAY, dateOf, dayOf, dayText, monthText, weekdayOf, weekdayText } from './dates'
import { decision, last, nodeOf, under } from './model'
import { useWheel } from './parts'
import { isLive, still, ui, within } from './state'

// The date strip works like a compass. The chosen day is in the middle, and
// days get closer together towards the edges, so every day is in reach.

const NEAR = 5

/** Where each day is, with `spot` in the middle. */
function scaleOf(width: number, spot: number) {
  const mid = width / 2
  const scale = (mid - 10) / Math.asinh((ui.today - ui.first) / NEAR)
  return {
    mid,
    xOf: (day: number) => mid + scale * Math.asinh((day - spot) / NEAR),
    offAt: (x: number) => NEAR * Math.sinh((x - mid) / scale),
  }
}
function months() {
  const out: { from: number; to: number }[] = []
  for (let from = ui.first; from <= ui.today; ) {
    const d = new Date(from * DAY)
    const next = dayOf(Date.UTC(d.getUTCFullYear(), d.getUTCMonth() + 1, 1))
    out.push({ from, to: Math.min(next - 1, ui.today) })
    from = next
  }
  return out
}

/** Taller marks are days when more happened in the open item. */
function marks(width: number, spot: number, over: number | null) {
  const { mid, xOf } = scaleOf(width, spot)
  const count = new Map<number, number>()
  for (const id of under(last(ui.focus))) {
    if (decision(id)) continue
    const day = dayOf(nodeOf(id).at)
    count.set(day, (count.get(day) ?? 0) + 1)
  }
  const fade = (x: number) => (1 - (Math.abs(x - mid) / mid) ** 3 * 0.72).toFixed(2)
  const out: ReactNode[] = []
  const range = ui.today - ui.first
  let lastX = -9
  for (let day = Math.ceil(spot - range); day <= spot + range; day++) {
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
    if (day === ui.today) out.push(<circle key={day} className="live-dot" cx={x} cy="44" r="4" />)
    else out.push(<line key={day} className={kind} x1={x} x2={x} y1={48 - (n ? Math.min(8 + n * 2.5, 20) : 5)} y2="48" opacity={fade(x)} />)
  }

  // The first day of each month and Mondays, where there is room
  const put: [number, number][] = []
  const label = (day: number, w: number) => {
    const x = xOf(day)
    if (Math.abs(x - mid) >= mid - w / 2 || !put.every(([a, b]) => Math.abs(x - a) > (w + b) / 2 + 8)) return
    put.push([x, w])
    out.push(<text key={`date ${day}`} x={x} y="67" opacity={fade(x)}>{dateOf(day)}</text>)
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
    if (from > ui.first) out.push(<path key={`part ${from}`} className="part" d={`M${a} 77V89`} />)
    out.push(<text key={`month ${from}`} className={`month ${on ? 'on' : ''}`} x={(a + b) / 2} y="87">{monthText(from)}</text>)
  })
  const beside = over !== null && Math.abs(xOf(over) - mid) > 74
  return (
    <>
      {out}
      <path className="needle" d={`M${mid} 25V51`} />
      <text className="chosen" x={mid} y="16">{weekdayText(Math.round(spot))}</text>
      {beside && <text className="over" x={Math.min(Math.max(xOf(over), 24), mid * 2 - 24)} y="16">{dayText(over)}</text>}
    </>
  )
}

/** Scrolling moves the day. */
function useRoll() {
  const rolled = useRef(0)
  return (e: WheelEvent) => {
    rolled.current += (Math.abs(e.deltaX) > Math.abs(e.deltaY) ? e.deltaX : e.deltaY) / 40
    const n = Math.trunc(rolled.current)
    rolled.current -= n
    if (n) setDay(ui.day + n)
  }
}

export function Dial() {
  const { day, dialing } = ui
  const dial = useRef<HTMLDivElement>(null)
  /** The day in the middle, which has a fraction while the strip moves. */
  const spot = useRef(day)
  const held = useRef<{ x: number; day: number; moved: boolean } | null>(null)
  const frame = useRef(0)
  const drawn = useRef<ReactNode>(null)
  const [width, setWidth] = useState(0)
  const [over, setOver] = useState<number | null>(null)
  const [, paint] = useReducer((n: number) => n + 1, 0)

  const wasOpen = useRef(false)
  if (dialing && !wasOpen.current) spot.current = day
  const turnTo = (to: number) => {
    cancelAnimationFrame(frame.current)
    if (held.current?.moved) return
    setOver(null)
    const from = spot.current
    const t0 = performance.now()
    const span = still || from === to ? 0 : Math.min(180 + Math.abs(to - from) * 14, 460)
    const step = () => {
      const p = span ? Math.min(Math.max((performance.now() - t0) / span, 0), 1) : 1
      spot.current = from + (to - from) * (1 - (1 - p) ** 3)
      paint()
      if (p < 1) frame.current = requestAnimationFrame(step)
    }
    step()
  }
  useLayoutEffect(() => {
    wasOpen.current = dialing
    if (dialing) turnTo(day)
  }, [day, dialing])
  useEffect(() => {
    const sizer = new ResizeObserver(() => setWidth(dial.current!.clientWidth))
    sizer.observe(dial.current!)
    return () => sizer.disconnect()
  }, [])
  useWheel(dial, useRoll())

  const offAt = (e: PointerEvent) => scaleOf(width, spot.current).offAt(e.clientX - dial.current!.getBoundingClientRect().left)
  const onDown = (e: PointerEvent) => {
    if (e.button) return
    cancelAnimationFrame(frame.current)
    dial.current!.setPointerCapture(e.pointerId)
    held.current = { x: e.clientX, day: within(spot.current + offAt(e)), moved: false }
  }
  const onMove = (e: PointerEvent) => {
    const { current } = held
    if (!current) return setOver(within(Math.round(spot.current + offAt(e))))
    if (!current.moved && Math.abs(e.clientX - current.x) < 4) return
    // The day under the pointer stays under it while you drag
    current.moved = true
    spot.current = within(current.day - offAt(e))
    const next = Math.round(spot.current)
    setOver(null)
    if (next === ui.day) paint()
    else setDay(next)
  }
  const onUp = () => {
    const { current } = held
    held.current = null
    if (!current) return
    if (current.moved) turnTo(ui.day)
    else if (Math.round(current.day) === ui.day) turnTo(ui.day)
    else setDay(Math.round(current.day))
  }
  const onCancel = () => {
    held.current = null
    turnTo(ui.day)
  }

  // A closed strip keeps its last picture while it slides away
  if (dialing && width) drawn.current = marks(width, spot.current, over)
  const middle = Math.round(spot.current)
  return (
    <div className={`day ${dialing ? 'up' : ''}`} inert={!dialing}>
      <div
        className="dial"
        ref={dial}
        role="slider"
        tabIndex={0}
        aria-label="Date"
        aria-valuemin={ui.first}
        aria-valuemax={ui.today}
        aria-valuenow={middle}
        aria-valuetext={middle === ui.today ? 'Live' : dayText(middle)}
        onPointerDown={onDown}
        onPointerMove={onMove}
        onPointerUp={onUp}
        onPointerCancel={onCancel}
        onPointerLeave={() => !held.current && setOver(null)}
      >
        <svg>{drawn.current}</svg>
      </div>
      <button className="live" disabled={isLive()} onClick={() => setDay(ui.today)}>
        <i />
        Live
      </button>
    </div>
  )
}

/** Opens the strip. It also works without it: scroll over it, or drag it. Right and up go forward. */
export function DateButton() {
  const button = useRef<HTMLButtonElement>(null)
  const pull = useRef<{ x: number; y: number; day: number } | null>(null)
  const pulled = useRef(false)
  useWheel(button, useRoll())
  const onDown = (e: PointerEvent) => {
    pulled.current = false
    if (e.button) return
    button.current!.setPointerCapture(e.pointerId)
    pull.current = { x: e.clientX, y: e.clientY, day: ui.day }
  }
  const onMove = (e: PointerEvent) => {
    if (!pull.current) return
    const x = e.clientX - pull.current.x
    const y = e.clientY - pull.current.y
    if (!pulled.current && Math.hypot(x, y) < 5) return
    pulled.current = true
    document.body.classList.add('pulling')
    const day = within(pull.current.day + Math.round((x - y) / 7))
    if (day !== ui.day) setDay(day)
  }
  const onEnd = () => {
    pull.current = null
    document.body.classList.remove('pulling')
  }
  return (
    <button
      className={`when-btn ${isLive() ? '' : 'past'}`}
      ref={button}
      aria-expanded={ui.dialing}
      onPointerDown={onDown}
      onPointerMove={onMove}
      onPointerUp={onEnd}
      onPointerCancel={onEnd}
      onClick={() => !pulled.current && openDial(!ui.dialing)}
    >
      <i />
      {isLive() ? 'Live' : dayText(ui.day)}
    </button>
  )
}
