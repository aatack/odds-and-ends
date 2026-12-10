import { useEntity, useEntityView } from 'egdb-client/react'
import { Avatar } from './avatars'
import type { Item } from '../../shared/types'
import { pillText } from '../../shared/text'
import { ItemIcon } from './icons'
import { Pill } from './sizes'
import { inferredInfoOf, infoOf } from '../../shared/model'

/**
 * A reference to an item in text (`[itemId]()`, as `@` inserts): its pill (`Pill`), its icon and
 * title, which open it. An item the overview doesn't have (nobody owns or has it)
 * is looked up for its title.
 */
export function ItemRef({ id, item, label, onOpen }: { id: string; item: Item | undefined; label?: string; onOpen: (id: string) => void }) {
  // Read from the window's egdb: undefined while it loads; null: no such item, nor anything it looks like.
  const record = useEntity(id)
  const view = useEntityView()
  const info = record.status === 'ready' ? (infoOf(view, id) ?? inferredInfoOf(id)) : undefined
  const found = item || info === undefined ? undefined : info && pillText(info)
  // A URL that is no item (one in text no note brought in) is a link, as it was; anything else that is no item, its text.
  if (!item && found === null && /^https?:/.test(id))
    return (
      <a href={id} target="_blank" rel="noreferrer">
        {label || id}
      </a>
    )
  if (!item && found === null) return <>{label || id}</>
  return <Pill id={id} icon={item ? <ItemIcon item={item} /> : info && (info.type === 'bot' || info.type === 'user') ? <Avatar id={id} bot={info.type === 'bot'} /> : undefined} label={label || (item?.title ?? found ?? id)} onOpen={() => onOpen(id)} />
}
