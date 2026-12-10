import { memo, useCallback, useRef, useState } from 'react'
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
      {shown.map((e) => (
          <Message
            key={e.id}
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
  return (
    <div className={`bubble-row ${mine ? 'mine' : 'theirs'}`}>
      {!mine && <ItemAvatar info={e} owner={props.ownerId ? { id: props.ownerId, bot: props.ownerBot, name: props.ownerName ?? props.ownerId, onOpen: () => props.onOpen(props.ownerId!) } : null} />}
      <div className="bubble-stack">
        <div className={`bubble bubble-${e.type}`} title={`${who ? `${who}, ` : ''}${time(e.createdAt)}`} {...menu(e.id, () => props.onEdit(e.id), undefined, { parent: props.here, via: 'comments' })}>
          {!mine && who && <span className="bubble-who">{who}</span>}
          <ItemCard {...props} editing={props.mentions ? { mentions: props.mentions, onDone: () => props.onEdit(null) } : undefined} />
          <span className="bubble-time">{shortTime(e.createdAt)}</span>
        </div>
      </div>
      {mine && props.ownerId && <ItemAvatar info={e} owner={{ id: props.ownerId, bot: false, name: props.ownerName ?? props.ownerId, onOpen: () => props.onOpen(props.ownerId!) }} />}
      {/* Its notes, and who else has it, in the margin to its right. */}
      <Margin info={e} other="notes" />
    </div>
  )
}, (a, b) => {
  const { info: ea, ...ra } = a
  const { info: eb, ...rb } = b
  return (Object.keys(ra) as (keyof typeof ra)[]).every((k) => ra[k] === rb[k]) && JSON.stringify(ea) === JSON.stringify(eb)
})
