import { Bot, SquareCode, User, UserMinus, UserPlus } from 'lucide-react'
import { Avatar } from './avatars'
import { useState, type ReactNode } from 'react'
import type { Item, Overview } from '../../shared/types'
import { ItemIcon } from './icons'
import { ItemPicker } from './ItemPicker'
import { everyone, nameOf } from './people'
import type { Recent } from './sections'
import { api } from './useWorkflows'

type Act = (fn: () => Promise<unknown>) => Promise<void>

/**
 * A multiselect as a pill: with nothing chosen, `none`; with one, its icon and name; with more, their pictures.
 * Clicking it opens the finder as a multiselect over `people` (bots and people) and `items`: what is chosen shows
 * first, ticked (pick it again to take it off), and picking anything else adds it. Who has a task (top right of its
 * view) is this, and so are the edit log's who and what.
 */
export function PickPill(props: {
  title: string
  none: string
  value: string[]
  setValue: (ids: string[]) => void
  overview: Overview
  /** Bots and people to offer. */
  people?: boolean
  /** Others to offer beside them (a script's owner may be an item type). */
  others?: { id: string; name: string }[]
  /** Items to offer, and what the finder reads as recent. */
  items?: Item[]
  recent?: Recent
  verb?: string
  /** Picture a chosen one as working (a bot on it now). */
  working?: string | null
}) {
  const { title, none, value, setValue, overview, people = false, others = [], items = [], recent, verb = 'Choose', working = null } = props
  const [picking, setPicking] = useState(false)
  const item = (id: string) => items.find((i) => i.id === id)
  const name = (id: string) => {
    if (item(id)) return item(id)!.title
    const other = others.find((o) => o.id === id)
    if (other) return other.name
    const n = nameOf(overview, id)
    return n === 'you' ? 'You' : n
  }
  const icon = (id: string): ReactNode =>
    item(id) ? <ItemIcon item={item(id)!} /> : overview.bots.some((b) => b.id === id) ? <Avatar id={id} bot /> : overview.scripts.some((s) => s.id === id) ? <SquareCode className="icon t-script" /> : others.some((o) => o.id === id) ? <User className="icon" /> : <Avatar id={id} bot={false} />
  return (
    <>
      <button data-ui className="assignee-pill" title={value.length ? `${title}: ${value.map(name).join(', ')}` : `${title}: ${none}`} onClick={() => setPicking(true)}>
        {value.length === 0 && <span className="muted">{none}</span>}
        {value.length === 1 && (
          <>
            {icon(value[0])}
            <span className="pill-label">{name(value[0])}</span>
          </>
        )}
        {value.length > 1 &&
          value.map((id) => (
            <span key={id} className={`assignee-avatar ${working === id ? 'working' : ''}`} title={name(id)}>
              {icon(id)}
            </span>
          ))}
      </button>
      {picking && (
        <ItemPicker
          title={title}
          items={items}
          recent={recent ?? { me: overview.me.id, viewed: [], users: overview.users, bots: overview.bots }}
          sections={items.length ? undefined : []}
          verb={verb}
          bots={[...(people ? everyone(overview).map((p) => ({ ...p, name: p.id === overview.me.id ? `${p.name} (you)` : p.name })) : []), ...others.map((o) => ({ ...o, bot: false }))]}
          multiple
          value={value}
          setValue={setValue}
          onClose={() => setPicking(false)}
        />
      )}
    </>
  )
}

/** Who has the task, in the top right of its view (`PickPill` over bots and people). */
export function AssigneePill({ item, overview, act }: { item: Item; overview: Overview; act: Act }) {
  return (
    <PickPill
      title="Assignees"
      none="Nobody"
      verb="Assign"
      people
      overview={overview}
      value={item.assignees}
      working={item.bot}
      setValue={(next) =>
        void act(async () => {
          for (const id of next.filter((id) => !item.assignees.includes(id))) await api().assign(item.id, id, true)
          for (const id of item.assignees.filter((id) => !next.includes(id))) await api().assign(item.id, id, false)
        })
      }
    />
  )
}

/** Adds the person signed in to the task's assignees, or takes them off if they have it: Ctrl+U, and `AssignMeButton`. */
/** Only the assignee: the owner is left as it is, even on a topic nobody owns. */
export function toggleMe(item: Item, me: string, act: Act) {
  return act(() => api().assign(item.id, me, !item.assignees.includes(me), false))
}

/** Beside the assignees pill: assign yourself (a person with a plus), or unassign yourself (a minus) if you have it. */
export function AssignMeButton({ item, overview, act }: { item: Item; overview: Overview; act: Act }) {
  const mine = item.assignees.includes(overview.me.id)
  const Icon = mine ? UserMinus : UserPlus
  return (
    <button data-ui className={`side-action ${mine ? 'unassign' : 'assign'}`} title={mine ? 'Unassign yourself (Ctrl+U)' : 'Assign yourself (Ctrl+U)'} onClick={() => void toggleMe(item, overview.me.id, act)}>
      <Icon className="icon" />
      {mine ? 'Unassign me' : 'Assign me'}
    </button>
  )
}

/** Who owns an item, in the right pane: one person or bot, or nobody (`PickPill`; picking another takes it from the last). */
export function OwnerPill({ id, owner, overview, act, types = [] }: { id: string; owner: string | null; overview: Overview; act: Act; types?: string[] }) {
  return (
    <PickPill
      title="Owner"
      none="Nobody"
      verb="Give"
      people
      others={types.map((t) => ({ id: t, name: `Every ${t}` }))}
      overview={overview}
      value={owner ? [owner] : []}
      setValue={(next) => void act(() => api().setOwner(id, next.filter((o) => o !== owner).pop() ?? null))}
    />
  )
}
