import { FolderOpen, Paperclip, Play, X } from 'lucide-react'
import { ListSection } from './ListSection'
import { useState } from 'react'
import { useEgdb } from 'egdb-client/react'
import type { Item, ItemInfo, PasteTarget } from '../../shared/types'
import { pillText } from '../../shared/text'
import { ItemPicker } from './ItemPicker'
import { pasteHere } from './paste'
import type { Recent } from './sections'
import { Card } from './sizes'
import { api } from './useWorkflows'
import { useOnScreen } from './ScriptCard'
import { uuid } from './state/cache'
import { newNotesOps } from './state/ops'
import { useSetLocalDisplay } from './itemLocal'

type Act = (fn: () => Promise<unknown>) => Promise<void>

/**
 * What is pinned to an item (`pins` links from it: subtasks, pull requests, files, links), and the items it is pinned
 * to, each a list of pills: in the right pane, and in the debug view on a phone. A pin opens when pressed; its × takes
 * it off. Each list's + opens the picker: pick anything to pin it, or type a title and Tab to make a set of notes there.
 */
export function Pins(props: { id: string; pins: ItemInfo[]; pinnedIn: ItemInfo[]; items: Item[]; recent: Recent; act: Act; onOpen: (id: string) => void }) {
  const { id, pins, pinnedIn, act } = props
  const egdb = useEgdb()
  // A set of notes opens on its notes here (kept in the window, as any view picked is), though it has none yet.
  const setLocalDisplay = useSetLocalDisplay()
  const makeNotes = (pin: { pinTo?: string; pinIn?: string }) => (title: string) => {
    const notes = uuid()
    setLocalDisplay({ id: notes }, 'notes')
    void act(() => egdb.write(newNotesOps(notes, title, pin)))
  }
  return (
    <>
      <PinList
        title="Pinned"
        {...props}
        paste={{ pinTo: id }}
        shown={pins}
        pin={(other) => void act(() => api().pin(id, [other], true))}
        unpin={(other) => void act(() => api().pin(id, [other], false))}
        make={makeNotes({ pinTo: id })}
        run={(script, focus) => void act(() => api().runNow(script, { item: id, focus }))}
      />
      <PinList
        title="Pinned in"
        {...props}
        paste={{ pinIn: id }}
        shown={pinnedIn}
        pin={(other) => void act(() => api().pin(other, [id], true))}
        unpin={(other) => void act(() => api().pin(other, [id], false))}
        make={makeNotes({ pinIn: id })}
      />
    </>
  )
}

function PinList(props: {
  title: string
  id: string
  shown: ItemInfo[]
  items: Item[]
  recent: Recent
  onOpen: (id: string) => void
  pin: (id: string) => void
  unpin: (id: string) => void
  make: (title: string) => void
  /** Where what is pasted on it goes: pinned here. */
  paste: PasteTarget
  /** Given, a script pinned here has a play button: it runs on the item it is pinned to, with the item on screen as focus. */
  run?: (script: string, focus: string | null) => void
}) {
  const { title, id, shown, onOpen } = props
  const onScreen = useOnScreen()
  const [picking, setPicking] = useState(false)
  return (
    <section className="side-section" {...pasteHere(props.paste)}>
      <ListSection
        id={`pins:${title === 'Pinned' ? 'pinned' : 'pinned-in'}`}
        className="list-pinned"
        title={title}
        icon={title === 'Pinned' ? Paperclip : FolderOpen}
        open
        onAdd={() => setPicking(true)}
        addTip={`${title}: add`}
        rows={shown.map((e) => (
            <span key={e.id} className="side-pill">
              <Card id={e.id} type={e.type} label={pillText(e)} onOpen={() => onOpen(e.id)} />
              {props.run && e.type === 'script' && (
                <button data-ui className="pin-play" title={`Run ${pillText(e)} on this`} aria-label="Run" onClick={() => props.run!(e.id, onScreen)}>
                  <Play className="icon" />
                </button>
              )}
              <button data-ui className="pin-off" title="Unpin" aria-label="Unpin" onClick={() => props.unpin(e.id)}>
                <X className="icon" />
              </button>
            </span>
          ))}
      />
      {picking && (
        <ItemPicker
          title={title}
          verb="Pin"
          items={props.items.filter((i) => i.id !== id && !shown.some((s) => s.id === i.id))}
          recent={props.recent}
          onPick={(other) => {
            setPicking(false)
            props.pin(other)
          }}
          onTab={(text) => {
            setPicking(false)
            if (text.trim()) props.make(text.trim())
          }}
          onClose={() => setPicking(false)}
        />
      )}
    </section>
  )
}
