// What can be done to an item, by its type and state: the one list both the
// right pane (as buttons; on a phone, the header's menu) and the right-click
// menu's last section draw. Each type's own are part of the type, as its pill,
// card and focus are: `TYPE_ACTIONS`.

import { CircleX, type LucideIcon } from 'lucide-react'
import { api } from './useWorkflows'

export interface ItemAction {
  id: string
  label: string
  /** Shown on hover, where the label alone says too little. */
  title?: string
  icon: LucideIcon
  /** Its colour, as utility classes written out whole (hover included), so Tailwind finds them. */
  tone: string
  /** Shown as a button in the header; the rest are in the menu beside them. */
  important: boolean
  run: () => void
}

type Act = (fn: () => Promise<unknown>) => Promise<void>

type Target = { id: string; type: string; summary: string; params?: Record<string, unknown> }

/** Each type's own actions, after the one every item has (Drop): none yet. A file's Copy file would go here. */
export const TYPE_ACTIONS: Partial<Record<string, (e: Target, ctx: { act: Act }) => ItemAction[]>> = {}

/**
 * The actions on an item: Drop (its owner and every assignee come off it; nothing else changes), then its type's own
 * (`TYPE_ACTIONS`). There is no open or closed (AGENTS.md). Scripts a type owns are offered beside these (`typeScripts`).
 */
export function itemActions(e: Target, ctx: { act: Act }): ItemAction[] {
  const own: ItemAction[] = [
    { id: 'drop', label: 'Drop', title: 'Take its owner and everyone who has it off it', important: true, icon: CircleX, tone: 'drop', run: () => void ctx.act(() => api().drop(e.id)) },
  ]
  return [
    ...own,
    ...(TYPE_ACTIONS[e.type]?.(e, ctx) ?? []),
  ]
}
