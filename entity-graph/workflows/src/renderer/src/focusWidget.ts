// An item's focus, drawn inside a chat bubble when its card is expanded: App gives the drawing (it has what each type's
// focus needs), the chat asks for it.

import { createContext, type ReactNode } from 'react'
import type { ItemInfo } from '../../shared/types'

/** The types whose card can open into its focus in the chat: anything but a topic, unless it is a set of notes (notes, no comments). */
const FOCUS_TYPES = new Set(['file', 'link', 'github_pr', 'computer', 'slack_message', 'slack_channel', 'bot'])
export const expandable = (i: ItemInfo): boolean => FOCUS_TYPES.has(i.type) || (i.type === 'topic' && !i.comments && !!i.notes)

export const FocusWidgetContext = createContext<((info: ItemInfo) => ReactNode) | null>(null)
