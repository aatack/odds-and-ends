import { useLayoutEffect, useRef, type KeyboardEvent, type MouseEvent, type ReactElement } from 'react'
import { fold, go, goToWait, unfold } from './actions'
import { both } from './answers'
import { Ask } from './Ask'
import { createCanvas, isClosed, MOVE, WIDTHS, type Kind, type Spec } from './canvas'
import { dateText, timeText } from './dates'
import { decision, everAsked, isGroup, last, nodeOf, openUnder, textOf, tree, visible } from './model'
import { AlsoIn, filesOf, Icon, IconButton, isPlain, nameOf, otherPlaces, Picture, safe, sinceText, sourceOf } from './parts'
import { still, ui } from './state'
import { useLeaving } from './useLeaving'

const isOpened = (path: string) => path === tree().root || `${ui.focus}/`.startsWith(`${path}/`) || ui.open.has(path)

function specOf(path: string, depth: number): Spec {
  const id = last(path)
  const open = isOpened(path)
  const card = (kind: Kind, kids: Spec[] = []): Spec => ({ path, kind, depth, kids })
  if (open && (isGroup(id) || path === tree().root)) return card('box', visible(id).map((k) => specOf(`${path}/${k}`, depth + 1)))
  if (isGroup(id)) return card('group')
  if (decision(id)) return card(open ? 'big dec' : 'dec')
  return card(open ? 'big' : 'leaf')
}
const flat = (spec: Spec): Spec[] => [spec, ...spec.kids.flatMap(flat)]

export function Graph({ version }: { version: number }) {
  const view = useRef<HTMLDivElement>(null)
  const canvas = useRef<ReturnType<typeof createCanvas>>(null)
  const spec = specOf(tree().root, 0)
  const cards = flat(spec).map((s) => ({ ...s, body: <Body path={s.path} kind={s.kind} /> }))
  const all = useLeaving(cards, MOVE + 40, still || !!ui.how.quick)
  useLayoutEffect(() => {
    canvas.current = createCanvas(view.current!)
    return () => canvas.current!.destroy()
  }, [])
  useLayoutEffect(() => canvas.current!.settle(spec, ui.how), [version])
  return (
    <div className="view" ref={view} onClickCapture={(e) => canvas.current!.wasDragged() && e.stopPropagation()}>
      <div className="stage">
        <svg />
        {all.map((card) => (
          <Card key={card.path} {...card} />
        ))}
      </div>
    </div>
  )
}

/** A click on a card opens it where it is, and a click on an open one closes it. The rest of the canvas does nothing. */
function Card({ path, kind, depth, body }: ReturnType<typeof flat>[number] & { body: ReactElement }) {
  const root = path === tree().root
  const toggle = () => (isClosed(kind) ? unfold(path) : fold(path))
  const behind = path !== ui.focus && ui.focus.startsWith(`${path}/`)
  const onKey = (e: KeyboardEvent) => {
    if (e.target !== e.currentTarget || (e.key !== 'Enter' && e.key !== ' ')) return
    e.preventDefault()
    toggle()
  }
  return (
    <div
      data-path={path}
      className={kind === 'box' ? `n box ${depth % 2 ? '' : 'odd'} ${root ? 'root' : ''} ${behind ? 'behind' : ''}` : `n c ${kind}`}
      style={{ zIndex: depth * 2 }}
      tabIndex={root ? undefined : 0}
      role={isClosed(kind) ? 'button' : undefined}
      onClick={root ? undefined : (e: MouseEvent) => isPlain(e) && toggle()}
      onKeyDown={root ? undefined : onKey}
    >
      <div className="in" style={kind === 'box' ? undefined : { width: WIDTHS[kind] }}>
        {body}
      </div>
    </div>
  )
}

const Alone = ({ path }: { path: string }) => <IconButton kind="alone" name="Open on its own" d="M11.500 3.500h5v5M8.500 16.500h-5v-5M16.500 3.500l-5 5M3.500 16.500l5-5" onClick={() => go(path)} />
const Shut = ({ path }: { path: string }) => <IconButton kind="shut" name="Collapse" d="M8.500 3.500v5h-5M11.500 16.500v-5h5M8.500 8.500l-5-5M11.500 11.500l5 5" onClick={() => fold(path)} />
const Title = ({ path }: { path: string }) => path === ui.focus && <h2>{nameOf(last(path))}</h2>
function Words({ id }: { id: string }) {
  const text = <div className="text">{textOf(id)}</div>
  const item = tree().items.get(id)
  return item ? (
    <div className="row">
      <Icon name={item.tool ?? 'note'} />
      {text}
    </div>
  ) : (
    text
  )
}

function Body({ path, kind }: { path: string; kind: Kind }) {
  if (kind === 'box') return <BoxBody path={path} />
  if (kind === 'group') return <GroupBody path={path} />
  if (kind === 'big' || kind === 'big dec') return <OpenBody path={path} />
  const id = last(path)
  return (
    <>
      <Words id={id} />
      {kind === 'leaf' && <div className="when">{dateText(nodeOf(id).at)}</div>}
    </>
  )
}
function GroupBody({ path }: { path: string }) {
  const id = last(path)
  const who = [...new Set(openUnder(id).flatMap((d) => d.who))]
  return (
    <>
      <div className="text">{textOf(id)}</div>
      {who.length > 0 && (
        <button className="wait" onClick={() => goToWait(path)}>
          Waiting for {both(who)}
        </button>
      )}
      {!who.length && everAsked(id) && (
        <div className="fin">
          <Icon name="done" />
          Done
        </div>
      )}
      <Alone path={path} />
    </>
  )
}
function BoxBody({ path }: { path: string }) {
  const root = path === tree().root
  return (
    <>
      <Title path={path} />
      <div className="text">{textOf(last(path))}</div>
      {otherPlaces(path).length > 0 && (
        <div className="links">
          <AlsoIn path={path} />
        </div>
      )}
      {!root && path !== ui.focus && <Alone path={path} />}
      {!root && <Shut path={path} />}
    </>
  )
}
function OpenBody({ path }: { path: string }) {
  const id = last(path)
  const d = decision(id)
  const files = d ? [] : filesOf(id)
  const source = sourceOf(id)
  return (
    <>
      <Title path={path} />
      <Words id={id} />
      {d && <Ask d={d} path={path} />}
      <div className="links">
        <span>{d ? sinceText(d) : timeText(nodeOf(id).at)}</span>
        {source && (
          <a href={source.url} target="_blank" rel="noopener">
            {source.label}
          </a>
        )}
        {files.map(
          (f) =>
            f.number &&
            safe(f.url) &&
            f.url !== nodeOf(id).source && (
              <a key={f.id} href={f.url} target="_blank" rel="noopener">
                Change #{f.number}
              </a>
            ),
        )}
        <AlsoIn path={path} />
      </div>
      {files.map((f) => f.blob && <Picture key={f.id} file={f} />)}
      <Shut path={path} />
    </>
  )
}
