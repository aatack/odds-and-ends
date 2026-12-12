// Dragging an item and dropping it, the same everywhere (one listener on the document: `useDrop`).
//
// - Any item's pill or line (`Pill`, `Card`) can be dragged (`dragItem`): it carries the item's id, and `[id]()` as
//   text, so dropped in a text box it goes in as a reference to it.
// - Anywhere something can be pasted (`pasteHere`: a chat, the notes, Pinned, Pinned in) takes a dropped item the same
//   way, and so does anywhere marked `dropHere`: a note (into its notes), a bot or person (assigned to them), the left
//   pane's Inbox (assigned to you) and Favourites (pinned to you). The nearest such place around where it is dropped
//   takes it, and is outlined while it is over it. Each is a link written through the window's egdb (so it can be
//   undone); the backend sees it as it sees any other write.

import { useEffect } from 'react'
import { useEgdb } from 'egdb-client/react'
import { op } from 'egdb-client'
import type { PasteTarget } from '../../shared/types'

/** Where a dropped item goes: as a paste would put it, or assigned to someone. */
export type DropTarget = PasteTarget | { assignTo: string }

const MIME = 'application/x-workflows-item'

/** Makes an element (an item's pill or line) drag the item `id`. */
export const dragItem = (id: string) => ({
  draggable: true,
  onDragStart: (e: React.DragEvent) => {
    e.stopPropagation()
    e.dataTransfer.setData(MIME, id)
    e.dataTransfer.setData('text/plain', `[${id}]()`)
    e.dataTransfer.effectAllowed = 'copyLink'
  },
})

/** Marks an element as a place a dragged item can be dropped (`target`). */
export const dropHere = (target: DropTarget) => ({ 'data-drop': JSON.stringify(target) })

const typedIn = (el: Element | null) => el instanceof HTMLElement && (el.matches('textarea, input') || el.isContentEditable)

/** The place under `el` that takes a dropped item, and where it goes. */
function placeOf(el: Element | null): { el: HTMLElement; target: DropTarget } | null {
  if (!el || typedIn(el)) return null
  const at = el.closest<HTMLElement>('[data-drop], [data-paste]')
  const raw = at?.dataset.drop ?? at?.dataset.paste
  return at && raw ? { el: at, target: JSON.parse(raw) as DropTarget } : null
}

type Act = (fn: () => Promise<unknown>) => Promise<void>

/** Listens for items dropped anywhere on the document while mounted; what goes wrong is shown as `act` shows it. */
export function useDrop(act: Act) {
  const egdb = useEgdb()
  useEffect(() => {
    let over: HTMLElement | null = null
    const mark = (el: HTMLElement | null) => {
      if (over === el) return
      over?.classList.remove('drop-over')
      el?.classList.add('drop-over')
      over = el
    }
    const dragover = (e: DragEvent) => {
      if (!e.dataTransfer?.types.includes(MIME)) return
      const place = placeOf(e.target as Element)
      mark(place?.el ?? null)
      if (!place) return
      e.preventDefault()
      e.dataTransfer.dropEffect = 'link'
    }
    const drop = (e: DragEvent) => {
      mark(null)
      const id = e.dataTransfer?.getData(MIME)
      const place = id ? placeOf(e.target as Element) : null
      if (!id || !place) return
      e.preventDefault()
      e.stopPropagation()
      const t = place.target
      void act(async () => {
        if ('assignTo' in t) return t.assignTo !== id && egdb.write([op.link(id, t.assignTo, 'assignees')])
        if ('pinTo' in t) return t.pinTo !== id && egdb.write([op.link(t.pinTo, id, 'pins')])
        if ('pinIn' in t) return t.pinIn !== id && egdb.write([op.link(id, t.pinIn, 'pins')])
        if (t.into && t.into !== id) await egdb.write([op.link(t.into, id, t.via ?? 'comments')])
      })
    }
    const end = () => mark(null)
    document.addEventListener('dragover', dragover)
    document.addEventListener('drop', drop, true)
    document.addEventListener('dragend', end)
    return () => {
      document.removeEventListener('dragover', dragover)
      document.removeEventListener('drop', drop, true)
      document.removeEventListener('dragend', end)
    }
  }, [act, egdb])
}
