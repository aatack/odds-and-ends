import { go, setLook } from './actions'
import { Columns } from './Columns'
import { DateButton, Dial } from './Dial'
import { Graph } from './Graph'
import { last, tree } from './model'
import { IconButton, nameOf } from './parts'
import { ui, useVersion } from './state'

export function App() {
  const version = useVersion()
  return (
    <div className={ui.dialing ? 'dialing' : ''}>
      <div className="top">
        <span className="turns">
          <IconButton name="Back" d="M12.500 4.500 7 10l5.500 5.500" disabled={ui.page <= 0} onClick={() => history.back()} />
          <IconButton name="Forward" d="M7.500 4.500 13 10l-5.500 5.500" disabled={ui.page >= ui.pages} onClick={() => history.forward()} />
          <IconButton name="Home" d="M3.500 9.500 10 4l6.500 5.500M5.500 8v8h9V8" disabled={ui.focus === tree().root} onClick={() => go(tree().root)} />
        </span>
        <Crumbs />
        <div className="seg" role="group" aria-label="View">
          {(['graph', 'cols'] as const).map((look) => (
            <button key={look} aria-pressed={ui.look === look} onClick={() => setLook(look)}>
              {look === 'graph' ? 'Graph' : 'Columns'}
            </button>
          ))}
        </div>
        <DateButton />
      </div>
      {ui.look === 'graph' ? <Graph version={version} /> : <Columns />}
      <Dial />
      {ui.toast && (
        <div className="toast">
          <span>{ui.toast.text}</span>
          {ui.toast.undo && <button onClick={ui.toast.undo}>Undo</button>}
        </div>
      )}
    </div>
  )
}

/** The path of the open item. */
function Crumbs() {
  const ids = ui.focus.split('/')
  return (
    <div className="crumbs">
      {ids.slice(1, -1).flatMap((id, i) => [
        <button key={i} title={nameOf(id)} onClick={() => go(ids.slice(0, i + 2).join('/'))}>
          {nameOf(id)}
        </button>,
        <i key={`${i} /`}>/</i>,
      ])}
      {ids.length > 1 && <b title={nameOf(last(ui.focus))}>{nameOf(last(ui.focus))}</b>}
    </div>
  )
}
