import { ChevronRight, Plus, type LucideIcon } from 'lucide-react'
import { useAtom } from 'jotai'
import { atomWithStorage } from 'jotai/utils'
import { useState, type ReactNode } from 'react'

/** Which lists are open, by their key, kept between runs. A list not in it is as its `open` says. */
const openAtom = atomWithStorage<Record<string, boolean>>('workflows.lists', {}, undefined, { getOnInit: true })

/** Whether a list is open: chosen so (`force`), else as it was left, else as it starts. */
const isOpen = (opens: Record<string, boolean>, id: string, start = false, force = false) => force || (opens[id] ?? start)

/** Which lists are open, for whoever must know which rows show (a finder's arrow keys skip a shut list). */
export function useListsOpen(): (id: string, start?: boolean, force?: boolean) => boolean {
  const [opens] = useAtom(openAtom)
  return (id, start, force) => isOpen(opens, id, start, force)
}

/** How many rows a list shows before "Show more". */
export const LIST_LIMIT = 16

/**
 * A list of items, the one way the app lists them beside or in a view (the left pane's Inbox, Bots and Favourites; an
 * inbox's sections; the right pane's pins): a chevron that opens and shuts it (remembered, by `id`), its icon and
 * title (pressed: `onTitle`, else it opens and shuts), on the right a count or a + (`onAdd`), and its rows (`Card`s),
 * the first `LIST_LIMIT` and then "Show more".
 */
export function ListSection(props: {
  /** Where its open state is kept: unique across the app ("nav:inbox", "inbox:assigned", "pins:pinned"). */
  id: string
  title: string
  icon: LucideIcon
  /** Open the first time it is seen. */
  open?: boolean
  /** Open whatever was chosen (while something is searched for, say). */
  forceOpen?: boolean
  onTitle?: () => void
  /** Its title row marked as the page on screen. */
  chosen?: boolean
  titleTip?: string
  /** On the right of its title: a count, or a status ("3 · 1 working"). Left out with `onAdd`, a +. */
  right?: ReactNode
  onAdd?: () => void
  addTip?: string
  rows: ReactNode[]
  /** Shown when it has no rows, if anything. */
  empty?: ReactNode
  /** Show every row, not just the first `LIST_LIMIT`. */
  all?: boolean
  /** Rows already left out by whoever gave them (a finder cuts its own): "Show more" says this many. */
  hidden?: number
  onAll?: () => void
  className?: string
  /** Attributes for its outermost element (`dropHere`, say). */
  attrs?: Record<string, string>
}) {
  const [opens, setOpens] = useAtom(openAtom)
  const [allLocal, setAllLocal] = useState(false)
  const open = isOpen(opens, props.id, props.open, props.forceOpen)
  const toggle = () => setOpens({ ...opens, [props.id]: !open })
  const all = props.all ?? allLocal
  const shown = all || props.hidden !== undefined ? props.rows : props.rows.slice(0, LIST_LIMIT)
  const more = props.hidden ?? props.rows.length - shown.length
  const Icon = props.icon
  return (
    <div className={`list-section ${open ? 'open' : ''} ${props.className ?? ''}`} {...props.attrs}>
      <div className={`list-section-row ${props.chosen ? 'chosen' : ''}`}>
        <button data-ui className="list-section-toggle" title={open ? `Close ${props.title}` : `Open ${props.title}`} aria-expanded={open} onClick={toggle}>
          <ChevronRight className="icon" />
        </button>
        <button data-ui className="list-section-head" title={props.titleTip} onClick={props.onTitle ?? toggle}>
          <Icon className="icon list-section-icon" />
          <span className="pill-label">{props.title}</span>
        </button>
        {props.right !== undefined && props.right !== null && props.right !== '' ? (
          <span className="list-section-right">{props.right}</span>
        ) : (
          props.onAdd && (
            <button data-ui className="list-section-add" title={props.addTip ?? `${props.title}: add`} aria-label={props.addTip ?? `${props.title}: add`} onClick={props.onAdd}>
              <Plus className="icon" />
            </button>
          )
        )}
      </div>
      <div className="list-section-children" aria-hidden={!open}>
        <div>
          {shown.length ? shown : props.empty}
          {more > 0 && (
            <button data-ui className="list-section-more" onClick={props.onAll ?? (() => setAllLocal(true))}>
              Show {more} more
            </button>
          )}
        </div>
      </div>
    </div>
  )
}
