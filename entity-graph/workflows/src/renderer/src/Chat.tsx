import { memo, useCallback, useRef, useState } from 'react'
import type { Catalog, ItemDetail, ItemInfo, Overview } from '../../shared/types'
import { isPerson, nameOf } from './people'
import { useItemMenu } from './ItemMenu'
import { ItemAvatar, ItemCard } from './sizes'
import { shortTime, time } from './time'
import { useAtomValue } from 'jotai'
import { shows } from './components/ui/Markdown'
import { findAtom } from './views'
import { api } from './useWorkflows'
import { Margin } from './Margin'
import { modalOpen } from './state/ui'
import { TextInput, type Mentions } from './TextInput'

type Act = (fn: () => Promise<unknown>) => Promise<void>

export { minutes, time } from './time'

/** Who made an item, if it is someone to open: a bot (its run's actor, `bot:<id>`) or a person; else null. */
function ownerOf(o: Overview, by: string): { id: string; name: string } | null {
  const id = by.startsWith('bot:') ? by.slice(4) : by
  const bot = o.bots.find((b) => b.id === id)
  if (bot) return { id, name: bot.name }
  const person = o.users.find((u) => u.id === id)
  return person ? { id, name: person.name } : null
}

/** The words an item shows in the chat, for Ctrl+F. */
const words = (e: ItemInfo) => (e.type === 'topic' ? String(e.params.text ?? '') : [e.summary, e.message].filter(Boolean).join('\n'))

/**
 * A topic's chat: its comments (its `comments` links), in the order they were added, each as its card. What
 * the person looking added is on the right; everything else on the left, with who it came from as its picture (and,
 * for other people, their name). A note is its words; a child task, its card (which opens it); a script, its summary
 * as a message. Cancelled items (but scripts) are small notes in the middle.
 * While Ctrl+F's find line has a phrase in it, only what shows the phrase is left, with the phrase marked.
 * A topic's words are edited in its bubble: Edit in its menu.
 */
export function Chat(props: { detail: ItemDetail; overview: Overview; catalog: Catalog; act: Act; onOpen: (id: string) => void; mentions: Mentions; mobile?: boolean }) {
  const { detail, overview, catalog } = props
  const menu = useItemMenu()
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
      {shown.map((e) =>
        e.cancelled && e.type !== 'topic' && e.type !== 'script' ? (
          <div key={e.id} className="chat-note" title={time(e.createdAt)} {...menu(e.id)}>
            {e.message}
          </div>
        ) : (
          <Message
            key={e.id}
            info={e}
            mine={e.createdBy === overview.me.id}
            me={overview.me.id}
            here={detail.item.id}
            who={isPerson(overview, e.createdBy) ? nameOf(overview, e.createdBy) : null}
            ownerId={ownerOf(overview, e.createdBy)?.id ?? null}
            ownerName={ownerOf(overview, e.createdBy)?.name ?? null}
            find={find}
            catalog={catalog}
            act={act}
            onOpen={onOpen}
            onEdit={setEditing}
            // Only the one being edited is given these, so the rest aren't drawn again as they change.
            mentions={editing === e.id ? props.mentions : undefined}
          />
        ),
      )}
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
  find: string
  catalog: Catalog
  act: Act
  onOpen: (id: string) => void
  /** Starts editing a topic's words (its id), or stops (null). */
  onEdit: (id: string | null) => void
  /** Given while it is being edited: what its box's `@` picks from. */
  mentions?: Mentions
}

/** One item, as a message: right-click it to open it or debug it. Drawn again only when something it shows changed. */
const Message = memo(function Message(props: MessageProps) {
  const { info: e, mine, me, who, act } = props
  const menu = useItemMenu()
  const editable = e.type === 'topic' && !e.cancelled
  return (
    <div className={`bubble-row ${mine ? 'mine' : 'theirs'}`}>
      {!mine && <ItemAvatar info={e} owner={props.ownerId ? { name: props.ownerName ?? props.ownerId, onOpen: () => props.onOpen(props.ownerId!) } : null} />}
      <div className="bubble-stack">
        <div className={`bubble bubble-${e.type}`} title={`${who ? `${who}, ` : ''}${time(e.createdAt)}`} {...menu(e.id, editable ? () => props.onEdit(e.id) : undefined)}>
          {!mine && who && <span className="bubble-who">{who}</span>}
          {props.mentions ? <EditBox info={e} mentions={props.mentions} act={act} onDone={() => props.onEdit(null)} /> : <ItemCard {...props} />}
          <span className="bubble-time">{shortTime(e.createdAt)}</span>
        </div>
      </div>
      {/* Its notes, and who else has it, in the margin to its right. */}
      <Margin info={e} other="notes" />
    </div>
  )
}, (a, b) => {
  const { info: ea, ...ra } = a
  const { info: eb, ...rb } = b
  return (Object.keys(ra) as (keyof typeof ra)[]).every((k) => ra[k] === rb[k]) && JSON.stringify(ea) === JSON.stringify(eb)
})

/**
 * A topic's words, being edited in its bubble: Enter (or leaving the box) writes them, Shift+Enter is a new line, and
 * Escape leaves them as they were.
 */
function EditBox({ info, mentions, act, onDone }: { info: ItemInfo; mentions: Mentions; act: Act; onDone: () => void }) {
  const before = String(info.params.text ?? '')
  const [draft, setDraft] = useState(before)
  const done = useRef(false)
  const finish = (save: boolean) => {
    if (done.current) return
    done.current = true
    onDone()
    if (save && draft.trim() && draft !== before) void act(() => api().setValue(info.id, 'text', draft))
  }
  return (
    <TextInput
      autoFocus
      className="bubble-edit"
      value={draft}
      mentions={mentions}
      onText={setDraft}
      onFocus={(t) => t.target.setSelectionRange(t.target.value.length, t.target.value.length)}
      // Not when the `@` finder took the focus: it gives it back.
      onBlur={() => !modalOpen() && finish(true)}
      onKeyDown={(k) => {
        if (k.key === 'Enter' && !k.shiftKey) {
          k.preventDefault()
          finish(true)
        } else if (k.key === 'Escape') {
          k.preventDefault()
          k.stopPropagation()
          finish(false)
        }
      }}
    />
  )
}
