import { memo, useCallback, useContext, useRef, useState } from 'react'
import { Maximize2, Minimize2 } from 'lucide-react'
import { expandable, FocusWidgetContext } from './focusWidget'
import type { Catalog, ItemDetail, ItemInfo, Overview } from '../../shared/types'
import { cardText } from '../../shared/text'
import { isPerson, nameOf } from './people'
import { useItemMenu } from './ItemMenu'
import { ItemAvatar, ItemCard } from './sizes'
import { shortTime, time } from './time'
import { useAtomValue } from 'jotai'
import { shows } from './components/ui/Markdown'
import { findAtom } from './views'
import { Margin } from './Margin'
import type { Mentions } from './TextInput'

type Act = (fn: () => Promise<unknown>) => Promise<void>

export { minutes, time } from './time'

/** Who made an item, if it is someone to open: a bot (its run's actor, `bot:<id>`) or a person; else null. */
function ownerOf(o: Overview, by: string): { id: string; name: string; bot: boolean } | null {
  const id = by.startsWith('bot:') ? by.slice(4) : by
  const bot = o.bots.find((b) => b.id === id)
  if (bot) return { id, name: bot.name, bot: true }
  const person = o.users.find((u) => u.id === id)
  return person ? { id, name: person.name, bot: false } : null
}

/** Who sent a message, for runs: a bot's run is the bot. */
const senderOf = (o: Overview, by: string): string => ownerOf(o, by)?.id ?? by

/** The words an item shows in the chat, for Ctrl+F: its card's text (`cardText`), whatever its type. */
const words = (e: ItemInfo) => cardText(e)

/**
 * A topic's chat: its comments (its `comments` links), in the order they were added, each as its card. What
 * the person looking added is on the right; everything else on the left, with its type's icon as its picture (and,
 * for other people, their name). A note is its words; a child task, its card (which opens it); a script, its summary
 * as a message.
 * While Ctrl+F's find line has a phrase in it, only what shows the phrase is left, with the phrase marked.
 * Anything is edited in its bubble (Edit in its menu), as its card says (`CARDS`).
 */
export function Chat(props: { detail: ItemDetail; overview: Overview; catalog: Catalog; act: Act; onOpen: (id: string) => void; mentions: Mentions; mobile?: boolean }) {
  const { detail, overview, catalog } = props
  const find = useAtomValue(findAtom)?.trim() ?? ''
  // The callbacks are the same from one render to the next (calling the latest given), so a message that hasn't
  // changed isn't drawn again: a long chat stays quick.
  const latest = useRef(props)
  latest.current = props
  const act = useCallback<Act>((fn) => latest.current.act(fn), [])
  const onOpen = useCallback((id: string) => latest.current.onOpen(id), [])
  // The topic whose words are being edited, if any.
  const [editing, setEditing] = useState<string | null>(null)
  const shown = detail.children.filter((e) => !find || shows(words(e), find))
  return (
    <section className={`chat ${props.mobile ? 'mobile' : ''}`}>
      {find && !shown.length && <div className="chat-note">Nothing here says “{find}”.</div>}
      {shown.map((e, i) => (
          <Message
            key={e.id}
            // A run of messages from one sender has one avatar, beside its last; a new sender starts after a wider gap.
            first={i === 0 || senderOf(overview, shown[i - 1].createdBy) !== senderOf(overview, e.createdBy)}
            last={i === shown.length - 1 || senderOf(overview, shown[i + 1].createdBy) !== senderOf(overview, e.createdBy)}
            info={e}
            mine={e.createdBy === overview.me.id}
            me={overview.me.id}
            here={detail.item.id}
            who={isPerson(overview, e.createdBy) ? nameOf(overview, e.createdBy) : null}
            ownerId={ownerOf(overview, e.createdBy)?.id ?? null}
            ownerName={ownerOf(overview, e.createdBy)?.name ?? null}
            ownerBot={ownerOf(overview, e.createdBy)?.bot ?? false}
            find={find}
            catalog={catalog}
            act={act}
            onOpen={onOpen}
            onEdit={setEditing}
            // Only the one being edited is given these, so the rest aren't drawn again as they change.
            mentions={editing === e.id ? props.mentions : undefined}
          />
      ))}
    </section>
  )
}

type MessageProps = {
  here: string
  first: boolean
  last: boolean
  info: ItemInfo
  mine: boolean
  me: string
  who: string | null
  ownerId: string | null
  ownerName: string | null
  ownerBot: boolean
  find: string
  catalog: Catalog
  act: Act
  onOpen: (id: string) => void
  /** Starts editing an item where its card is (its id), or stops (null). */
  onEdit: (id: string | null) => void
  /** Given while it is being edited: what its box's `@` picks from. */
  mentions?: Mentions
}

/** One item, as a message: right-click it to open it or debug it. Drawn again only when something it shows changed. */
const Message = memo(function Message(props: MessageProps) {
  const { info: e, mine, me, who, act } = props
  const menu = useItemMenu()
  const widget = useContext(FocusWidgetContext)
  const [expanded, setExpanded] = useState(false)
  const canExpand = !!widget && expandable(e)
  // Beside the last of a run only; the others keep its room, so the bubbles line up.
  const avatar = !props.last ? (
    <span className="avatar-space" />
  ) : (
    <ItemAvatar info={e} owner={props.ownerId ? { id: props.ownerId, bot: props.ownerBot, name: props.ownerName ?? props.ownerId, onOpen: () => props.onOpen(props.ownerId!) } : null} />
  )
  return (
    <div className={`bubble-row ${mine ? 'mine' : 'theirs'} ${props.first ? 'run-start' : ''}`}>
      {!mine && avatar}
      <div className={`bubble-stack ${expanded ? 'expanded' : ''}`}>
        <div className={`bubble bubble-${e.type} ${expanded ? 'open' : ''}`} title={`${who ? `${who}, ` : ''}${time(e.createdAt)}`} {...menu(e.id, () => props.onEdit(e.id), undefined, { parent: props.here, via: 'comments' })}>
          {!mine && who && props.first && <span className="bubble-who">{who}</span>}
          {canExpand && (
            <button data-ui className="bubble-expand" title={expanded ? 'Close' : 'Open it here'} aria-label={expanded ? 'Close' : 'Open it here'} onClick={(ev) => { ev.stopPropagation(); setExpanded(!expanded) }}>
              {expanded ? <Minimize2 className="icon" /> : <Maximize2 className="icon" />}
            </button>
          )}
          <ItemCard {...props} editing={props.mentions ? { mentions: props.mentions, onDone: () => props.onEdit(null) } : undefined} />
          {expanded && widget && <div className={`bubble-widget bubble-focus focus-${e.type}`}>{widget(e)}</div>}
          <span className="bubble-time">{shortTime(e.createdAt)}</span>
        </div>
      </div>
      {mine && (props.ownerId || !props.last ? avatar : <span className="avatar-space" />)}
      {/* Its notes, and who else has it, in the margin to its right. */}
      <Margin info={e} other="notes" />
    </div>
  )
}, (a, b) => {
  const { info: ea, ...ra } = a
  const { info: eb, ...rb } = b
  return (Object.keys(ra) as (keyof typeof ra)[]).every((k) => ra[k] === rb[k]) && JSON.stringify(ea) === JSON.stringify(eb)
})
