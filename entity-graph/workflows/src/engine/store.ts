// What the engine's writes and reads share: the shapes of egdb's answers it hands on (an item as egdb holds it, where a
// write landed), and the names it writes by. The store itself is egdb, through egdb-client's `Egdb` (egdb.ts's
// `EgdbSink`): the engine reads it with `view()` and writes it as ops.
//
// In egdb every item is an entity, and nothing more is kept than it needs:
//   - its `type`, and its params as values of their own (a note is `type` and
//     `text`); a script, the `state` it hands on;
//   - a `comments` or `notes` link to it from the topic it sits in (none for an
//     item in no item), sorted by its place there; who set its `type`, and when,
//     is who made the item, and when (egdb keeps both with every write);
//   - an `assignees` link from an item to each person, bot or script who has it,
//     and an `owns` link to it from its owner, each sorted by when it was made.
// Every write says who made it (its author) and when, and egdb keeps every value
// and link an entity ever had: that is the history.
//
// What only the running app needs (when a script is next due, its last error)
// is held in the engine's memory and not written.

/** The links a topic holds what is in it by: its chat, and its tree. */
export type Via = 'comments' | 'notes'

/** One link, as the debug view shows it. */
export interface LinkView {
  type: string
  direction: 'outbound' | 'inbound'
  other: string
  sort: number | null
  at: number | null
  by: string | null
}

/** An item as egdb holds it: its values and links, and who made it and when. */
export interface Inspection {
  id: string
  values: Record<string, unknown>
  /** When each value was set, and by whom (egdb's event for it). */
  set: Record<string, { at: number; by: string }>
  links: LinkView[]
  createdAt: number | null
  createdBy: string | null
  /** The type it looks like, added by the engine (`inferType`). */
  inferred?: string | null
}

/** Where a write landed in egdb: its batch's seqs and time. */
export interface Landed {
  first: number
  last: number
  timestamp: number
}

export const ROOT = '@root'
/** The values an item keeps beside its params. */
export { STATE_KEYS } from '../shared/model'

