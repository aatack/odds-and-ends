import { useAtom, useAtomValue } from 'jotai'
import { atomWithStorage } from 'jotai/utils'
import type { CSSProperties } from 'react'

// The widths of the side panels on a desktop: the pages on the left (`nav`) and the item's pane on the right (`pane`),
// each dragged by its inner edge. Both start at, and snap to, the right pane's width as it was (`PANEL_WIDTH`); a double
// press on an edge puts it back. The window's own state, kept in local storage.

export const PANEL_WIDTH = 300
const MIN = 180
const MAX = 640
/** How near the default a drag has to come to land on it. */
const SNAP = 20

type Side = 'nav' | 'pane'
const widthsAtom = atomWithStorage<Partial<Record<Side, number>>>('workflows.panels', {}, undefined, { getOnInit: true })

/** The panels' widths, as the custom properties `.side-nav` and `.side-pane` take theirs from. */
export function usePanelWidths(): CSSProperties {
  const w = useAtomValue(widthsAtom)
  return { '--nav-width': `${w.nav ?? PANEL_WIDTH}px`, '--pane-width': `${w.pane ?? PANEL_WIDTH}px` } as CSSProperties
}

/** The edge between a panel and the middle, dragged to resize the panel. */
export function PanelHandle({ side }: { side: Side }) {
  const [widths, setWidths] = useAtom(widthsAtom)
  const set = (width: number | undefined) => setWidths((w) => ({ ...w, [side]: width }))
  return (
    <div
      className={`panel-handle panel-handle-${side}`}
      role="separator"
      aria-orientation="vertical"
      aria-label={side === 'nav' ? 'Resize the pages' : 'Resize the side pane'}
      title="Drag to resize; double-click for the default"
      onDoubleClick={() => set(undefined)}
      onPointerDown={(e) => {
        if (e.button !== 0) return
        e.preventDefault()
        const el = e.currentTarget
        el.setPointerCapture(e.pointerId)
        const start = e.clientX
        const from = widths[side] ?? PANEL_WIDTH
        document.body.classList.add('resizing-panel')
        const move = (m: PointerEvent) => {
          const dx = m.clientX - start
          const raw = Math.min(MAX, Math.max(MIN, from + (side === 'nav' ? dx : -dx)))
          set(Math.abs(raw - PANEL_WIDTH) <= SNAP ? undefined : Math.round(raw))
        }
        const up = () => {
          document.body.classList.remove('resizing-panel')
          el.removeEventListener('pointermove', move)
          el.removeEventListener('pointerup', up)
          el.removeEventListener('pointercancel', up)
        }
        el.addEventListener('pointermove', move)
        el.addEventListener('pointerup', up)
        el.addEventListener('pointercancel', up)
      }}
    />
  )
}
