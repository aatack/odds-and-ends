// What the four sizes (avatar, pill, card, focus: the window's sizes.tsx) share between the window and the backend,
// which writes them as text for bots (engine/views.ts): how each type fills the view, and an item's name as a pill.

import type { ItemKind } from './types'

/**
 * The views every item has, whatever its type (beside Debug, which is the same for everything): its focus (its type's
 * own: a file itself, a bot's settings, anything else's details), its comments (a chat), its notes (a tree), its
 * assignments (what is assigned to it, then what it owns: a person's or a bot's home), or its pins (what is pinned to
 * it, and what it is pinned to: the right pane's lists), or split (its notes on the left, its comments on the right). Which it opens on is
 * the window's own choice, kept by item (renderer itemLocal.ts); without one, its type's (`DISPLAY`), and a topic with
 * notes but no comments opens on its notes. Nothing on the item says.
 */
export type Display = 'focus' | 'comments' | 'notes' | 'split' | 'assignments' | 'pins'
export const DISPLAYS: { id: Display; label: string }[] = [
  { id: 'focus', label: 'Focus' },
  { id: 'comments', label: 'Comments' },
  { id: 'notes', label: 'Notes' },
  { id: 'split', label: 'Split' },
  { id: 'assignments', label: 'Inbox' },
  { id: 'pins', label: 'Pins' },
]

/** The view each type opens on, unless the window has picked another for the item. */
export const DISPLAY: Record<ItemKind, Display> = {
  topic: 'comments',
  bot: 'assignments',
  user: 'assignments',
  script: 'comments',
  link: 'focus',
  github_pr: 'focus',
  slack_message: 'focus',
  slack_channel: 'focus',
  file: 'focus',
  computer: 'focus',
  widget: 'focus',
}

/**
 * The view an item opens on unless the window has picked one: its type's, but a topic with notes and no comments (a
 * set of notes) opens on its notes. A type the app doesn't know opens as a topic does.
 */
export const displayOf = (i: { type: ItemKind; comments?: number; notes?: number }): Display =>
  i.type === 'topic' && !i.comments && i.notes ? 'notes' : (DISPLAY[i.type] ?? 'comments')

/** How an item reads at its focus as text, for bots: its comments as a chat (one with none but notes: its notes), or its details. */
export const focusKind = (i: { type: ItemKind }): 'chat' | 'details' => (DISPLAY[i.type] ?? 'comments') === 'comments' ? 'chat' : 'details'

/** Whether an item reads as its notes: a topic with notes and no comments (a set of notes). */
export const notesFirst = (read: { children: (id: string) => unknown[]; notes: (id: string) => unknown[] }, i: { id: string; type: ItemKind }): boolean =>
  i.type === 'topic' && !read.children(i.id).length && read.notes(i.id).length > 0

/** The value an item's name is kept in, past a topic's text: a script's, bot's, person's or widget's `name`, else its `title`. */
export const titleKey = (type: string): string => (type === 'script' || type === 'bot' || type === 'user' || type === 'widget' ? 'name' : 'title')

/** An item's name as its pill shows it (`[id]()` in any text): the first line of what it says. */
export const pillLabel = (i: { summary: string }): string => i.summary.split('\n')[0]

/**
 * Whether a topic is a task, as it stands: someone owns it (to see it through). Who has it (to action it now) is apart
 * from that. A topic nobody owns is a comment or a note, whatever its `open` (only its checkbox in the notes) says.
 */
export const isTask = (i: { owner?: string | null }): boolean => !!i.owner
