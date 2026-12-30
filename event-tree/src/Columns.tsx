import { useEffect, useLayoutEffect, useRef, useState, type MouseEvent } from 'react'
import { go } from './actions'
import { Ask } from './Ask'
import { dateText, timeText } from './dates'
import { decision, isGroup, last, layerOf, nodeOf, openUnder, textOf, tree } from './model'
import { AlsoIn, filesOf, Glyph, Icon, isPlain, nameOf, otherPlaces, Picture, safe, sinceText, sourceOf } from './parts'
import { chosen, isLive, still, ui } from './state'
import { useGlide } from './useGlide'
import { useLeaving } from './useLeaving'

// The open item is in the middle column, with its rows under it. Opening a
// row moves everything to the left and adds a column.

const LANE = 8

export function Columns() {
  const ids = ui.focus.split('/')
  const wide = Math.min(660, innerWidth)
  const gap = (innerWidth - wide) / 2
  const swift = still || !!ui.how.quick
  const columns = ids.map((_, i) => {
    const path = ids.slice(0, i + 1).join('/')
    return { path, left: i * wide, body: <Column path={path} room={gap < 230 ? undefined : Math.min(gap, 400)} swift={swift} /> }
  })
  const all = useLeaving(columns, 260, swift)
  useEffect(() => {
    ui.seek = null
  })
  return (
    <div className="cols">
      <div className={`strip ${swift ? 'swift' : ''}`} style={{ transform: `translateX(${gap - (ids.length - 1) * wide}px)` }}>
        {all.map(({ path, left, body }) => {
          const kind = columns.every((c) => c.path !== path) ? 'gone' : path === ui.focus ? '' : 'past'
          return (
            <div key={path} data-col={path} className={`col ${kind} ${gap < 230 ? 'narrow' : ''}`} style={{ left, width: wide }} onClick={(e) => kind === 'past' && isPlain(e) && go(path)}>
              {body}
            </div>
          )
        })}
      </div>
    </div>
  )
}

function Column({ path, room, swift }: { path: string; room?: number; swift: boolean }) {
  const id = last(path)
  const d = decision(id)
  const box = useRef<HTMLDivElement>(null)
  const fresh = useRef(true)
  const glide = useGlide(box)
  // The chosen row stays near the top, with the end of the row before it still in view
  useLayoutEffect(() => {
    const { current } = box
    const on = current!.querySelector('.on')
    if (on && (fresh.current || ui.seek === path)) {
      const top = on.getBoundingClientRect().top - current!.getBoundingClientRect().top + current!.scrollTop - 70
      glide(top, fresh.current || swift)
    }
    fresh.current = false
  })
  return (
    <>
      <div className="head">
        <h1>{nameOf(id)}</h1>
        <p className="state">{textOf(id)}</p>
        {d && (
          <div className="ask">
            <Ask d={d} />
          </div>
        )}
      </div>
      <div className="side" style={{ width: room }}>
        {path === ui.focus && <Side path={path} />}
      </div>
      <div className="scroll" ref={box}>
        <Layer path={path} />
      </div>
    </>
  )
}

/** Only what is linked to the open item itself, never what is linked to the events inside it. */
function Side({ path }: { path: string }) {
  const id = last(path)
  const d = decision(id)
  const files = filesOf(id)
  const source = sourceOf(id)
  const stamp = d ? sinceText(d) : isGroup(id) || id === tree().root ? '' : timeText(nodeOf(id).at)
  const original = source && !files.some((f) => f.url === nodeOf(id).source && !f.blob)
  return (
    <>
      {(stamp || original || files.length > 0) && (
        <section>
          {stamp && <p className="stamp">{stamp}</p>}
          {original && <Ref url={source.url} icon={source.icon} label={source.label} />}
          {files.map((f) =>
            f.blob && !d ? (
              <Picture key={f.id} file={f} />
            ) : (
              <Ref key={f.id} url={safe(f.url)} icon={f.number ? 'github' : 'picture'} label={`${f.number ? `#${f.number} ` : ''}${f.name}`} />
            ),
          )}
        </section>
      )}
      {otherPlaces(path).length > 0 && (
        <section>
          <div className="links">
            <AlsoIn path={path} />
          </div>
        </section>
      )}
    </>
  )
}
const Ref = ({ url, icon, label }: { url?: string; icon: string; label: string }) => (
  <a className="ref" href={url} target="_blank" rel="noopener">
    <Icon name={icon} />
    <span>{label}</span>
  </a>
)

function Layer({ path }: { path: string }) {
  const { order, split, arrows } = layerOf(last(path))
  const [over, setOver] = useState<string | null>(null)
  const [marks, setMarks] = useState<number[]>([])
  const layer = useRef<HTMLDivElement>(null)
  // The arrows need to know where each row's icon is
  useLayoutEffect(() => {
    if (!arrows.length) return
    const measure = () => {
      const { top } = layer.current!.getBoundingClientRect()
      const next = [...layer.current!.querySelectorAll('.mark')].map((el) => {
        const r = el.getBoundingClientRect()
        return r.top + r.height / 2 - top
      })
      setMarks((was) => (was.join() === next.join() ? was : next))
    }
    measure()
    const sizer = new ResizeObserver(measure)
    sizer.observe(layer.current!)
    return () => sizer.disconnect()
  })
  const pick = order.indexOf(chosen(path))
  return (
    <div className="layer" ref={layer}>
      <svg>{marks.length === order.length && <Arrows order={order} arrows={arrows} marks={marks} over={over} />}</svg>
      {order.flatMap((id, i) => [split[i] && <hr key={`${id} line`} />, <Row key={id} up={path} id={id} state={i === pick ? 'on' : ''} onOver={setOver} />])}
    </div>
  )
}

/** They join a cause and an effect that aren't next to each other. Those of the row under the pointer are darker. */
function Arrows({ order, arrows, marks, over }: Pick<ReturnType<typeof layerOf>, 'order' | 'arrows'> & { marks: number[]; over: string | null }) {
  const into = new Set(arrows.flatMap((r) => r.to))
  return arrows.map((r) => {
    const x = -5 - r.lane * LANE
    // An arrow points at the middle of the icon. One that leaves an icon with an arrow of its own starts just under it
    const y = marks[r.from] + (into.has(r.from) ? 6 : 0)
    const lit = r.a === over || r.to.some((t) => order[t] === over)
    return (
      <g key={r.a} className={r.a === over ? 'lit' : ''}>
        <path className={lit ? 'lit' : ''} d={`M4 ${y}H${x + 5}Q${x} ${y} ${x} ${y + 5}V${marks[r.to.at(-1)!] - 5}`} />
        {r.to.map((t) => (
          <path key={order[t]} className={order[t] === over ? 'lit' : ''} d={`M${x} ${marks[t] - 5}Q${x} ${marks[t]} ${x + 5} ${marks[t]}H4M0.500 ${marks[t] - 3.5}L4 ${marks[t]}L0.500 ${marks[t] + 3.5}`} />
        ))}
      </g>
    )
  })
}

function Row({ up, id, state, onOver }: { up: string; id: string; state: string; onOver(id: string | null): void }) {
  const path = `${up}/${id}`
  const d = decision(id)
  const here = up === ui.focus
  const open = (e: MouseEvent) => {
    if (!isPlain(e)) return
    e.stopPropagation()
    if (here) return go(path)
    // A row in a column to the left leads back to that column, and is the chosen one there
    ui.cursor.set(up, id)
    go(up)
  }
  return (
    <div className={`item ${state}`}>
      <div className="line" role="button" tabIndex={state === 'on' ? 0 : -1} onClick={open} onPointerEnter={() => onOver(id)} onPointerLeave={() => onOver(null)}>
        {isGroup(id) ? (
          <i className={`mark turn ${openUnder(id).length ? 'needs' : ''}`}>
            <Glyph d="M8 5l5 5-5 5" />
          </i>
        ) : (
          <i className={`mark ${d ? 'ring' : 'dot'}`} />
        )}
        <div className="main">{textOf(id)}</div>
        <div className="meta">{!isGroup(id) && <span className="date">{d?.due ? `by ${dateText(d.due)}` : dateText(nodeOf(id).at)}</span>}</div>
      </div>
      {d && isLive() && (
        <div className="ask" inert={!here}>
          <Ask d={d} plain={!here} />
        </div>
      )}
    </div>
  )
}
