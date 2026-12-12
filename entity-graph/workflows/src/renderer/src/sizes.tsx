// The four sizes anything is drawn at, from one place:
//
// - avatar: its picture, beside it in the chat (who said a note; any other item, its type);
// - pill: inline in text, as `[id]()` is drawn: its icon, its short title (`pillText`), which open it, and a dot for how it stands;
// - card: in a chat or a list, by its type (`CARDS`); else all its text (`cardText`) and how it stands (status.tsx);
// - focus: on its own, filling the view (`displayOf`): its focus, comments, notes or assignments.

import type { ReactNode } from 'react'
import type { Catalog, ItemKind, ItemInfo } from '../../shared/types'
import { isTask, titleKey } from '../../shared/views'
import { EditValue } from './EditValue'
import type { Mentions } from './TextInput'
import { Markdown } from './components/ui/Markdown'
import { useItemMenu } from './ItemMenu'
import { dragItem, dropHere } from './drop'
import { itemInfoIcon, typeClass } from './icons'
import { Avatar } from './avatars'
import { SlackCard } from './SlackView'
import { FileCard } from './FileView'
import { TaskCard } from './TaskCard'
import { Marked } from './components/ui/Marked'
import { cardText } from '../../shared/text'
import { StatusDot, StatusLine } from './status'
import { ScriptCard } from './ScriptCard'
import { WidgetView } from './WidgetView'

type Act = (fn: () => Promise<unknown>) => Promise<void>

/**
 * An item's picture, beside its message in the chat. Given who made it (`owner`: a bot or a person), hovering it
 * names them and pressing it opens them; otherwise it is named for what it is.
 */
export function ItemAvatar({ info, owner }: { info: { type: ItemKind; createdBy: string }; owner?: { id: string; bot: boolean; name: string; onOpen: () => void } | null }) {
  const [Icon, name] = itemInfoIcon(info)
  if (!owner)
    return (
      <span className="avatar" title={name}>
        <Icon className={typeClass(info.type)} />
      </span>
    )
  // Made by a bot or a person: their avatar, filling the circle.
  return (
    <button data-ui className="avatar avatar-of" title={owner.name} aria-label={owner.name} onClick={owner.onOpen}>
      <Avatar id={owner.id} bot={owner.bot} fill />
    </button>
  )
}

/**
 * Anything, inline in text: its icon (or `icon`, drawn as given) and its name, outlined, opening it when pressed;
 * right-click for its menu. Tasks, bots and people are all drawn so (`[id]()` in any text).
 */
export function Pill({ id, label, icon, onOpen }: { id: string; label: ReactNode; icon?: ReactNode; onOpen?: () => void }) {
  const menu = useItemMenu()
  return (
    <button data-ui className="link item-ref" onClick={onOpen} {...menu(id)} {...dragItem(id)}>
      {icon}
      <span className="pill-label">{label}</span>
      <StatusDot id={id} />
    </button>
  )
}

/**
 * An item as a line, wherever items are listed beside the view (the left pane's sections, the right pane's pins): its
 * own icon (a bot's or person's avatar, else its type's), its name and how it stands, with no border. Opens it when
 * pressed; right-click for its menu.
 */
export function Card({ id, type, label, onOpen, chosen = false, icon, onHover, children }: { id: string; type: ItemKind; label: ReactNode; onOpen: () => void; chosen?: boolean; icon?: ReactNode; onHover?: () => void; children?: ReactNode }) {
  const menu = useItemMenu()
  const [Icon] = itemInfoIcon({ type })
  return (
    <button
      data-ui
      className={`item-line ${chosen ? 'chosen' : ''}`}
      onClick={onOpen}
      onMouseMove={onHover}
      {...menu(id)}
      {...dragItem(id)}
      // A bot or person: an item dropped on it is assigned to them.
      {...(type === 'bot' || type === 'user' ? dropHere({ assignTo: id }) : {})}
    >
      {icon ?? (type === 'bot' || type === 'user' ? <Avatar id={id} bot={type === 'bot'} /> : <Icon className={typeClass(type)} />)}
      <span className="pill-label">{label}</span>
      <StatusDot id={id} />
      {children}
    </button>
  )
}

/** Given while a card is being edited (Edit in its menu): what its box's `@` picks from, and how to stop. */
export type Editing = { mentions: Mentions; onDone: () => void }

/** `here`: the item whose chat it is shown in, if any (a script's play button runs it there). */
export type CardProps = { info: ItemInfo; find: string; catalog: Catalog; act: Act; onOpen: (id: string) => void; editing?: Editing; here?: string }

/**
 * Each type's card: what it shows in a chat, and how it is edited (`editing`: each card says which of its values its
 * box edits). A type left out shows what it says (`message`, or its summary), and edits its name (`titleKey`).
 */
export const CARDS: Partial<Record<ItemKind, (p: CardProps) => ReactNode>> = {
  // A task (someone owns or has it) is a card that opens it; any other topic (a comment) is what it says. Its words are edited.
  topic: ({ info: e, onOpen, find, editing, act }) =>
    editing ? (
      <EditValue info={e} valueKey="text" editing={editing} act={act} />
    ) : isTask(e) ? (
      <button data-ui className="link card-link" onClick={() => onOpen(e.id)}>
        <TaskCard info={e} find={find} />
      </button>
    ) : (
      <Markdown text={String(e.params.text ?? '')} highlight={find} />
    ),
  file: ({ info: e, onOpen, editing, act }) => (editing ? <EditValue info={e} valueKey="title" editing={editing} act={act} /> : <FileCard info={e} onOpen={onOpen} />),
  // A script: its name, what it does, how it stands, and a play button that runs it on the item it sits in.
  script: ({ info: e, act, editing, here }) => (editing ? <EditValue info={e} valueKey="name" editing={editing} act={act} /> : <ScriptCard info={e} on={here ?? null} act={act} />),
  // A widget: drawn as itself, small (`card`), given the item whose chat it is in. Its name is edited.
  widget: ({ info: e, editing, act, here }) => (editing ? <EditValue info={e} valueKey="name" editing={editing} act={act} /> : <WidgetView info={e} card focus={here ?? null} />),
  link: ({ info: e, find, editing, act }) => editing ? <EditValue info={e} valueKey="title" editing={editing} act={act} /> : (
    <a className="link-card" href={String(e.params.url)} target="_blank" rel="noreferrer">
      <Marked text={String(e.params.title || e.params.url)} phrase={find} />
    </a>
  ),
  slack_message: ({ info: e, find, editing, act }) => (editing ? <EditValue info={e} valueKey="title" editing={editing} act={act} /> : <SlackCard info={e} find={find} />),
  slack_channel: ({ info: e, find, editing, act }) => (editing ? <EditValue info={e} valueKey="title" editing={editing} act={act} /> : <SlackCard info={e} find={find} />),
}

/** An item's card, by its type; else all the text it holds (`cardText`), and how it stands, if that says anything. */
export function ItemCard(props: CardProps) {
  const card = CARDS[props.info.type]
  if (card) return <>{card(props)}</>
  if (props.editing) return <EditValue info={props.info} valueKey={titleKey(props.info.type)} editing={props.editing} act={props.act} />
  return (
    <>
      <Markdown text={cardText(props.info)} highlight={props.find} />
      <StatusLine id={props.info.id} />
    </>
  )
}

export { DISPLAY } from '../../shared/views'
