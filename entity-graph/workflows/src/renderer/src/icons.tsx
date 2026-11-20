// Lucide (lucide.dev, ISC): its robot is what a bot looks like here, and the
// rest come from it too so that they match.
import { Bot, Box, File, Search, GitPullRequest, Hash, Layers, Link, MessageCircle, Settings, ShieldCheck, SquareCode, User, type LucideIcon } from 'lucide-react'
import type { ItemKind, Item, ItemInfo } from '../../shared/types'
import { isTask } from '../../shared/views'

/** One icon an item type. */
export const TYPE_ICON: Record<ItemKind, LucideIcon> = {
  topic: Layers,
  script: SquareCode,
  link: Link,
  github_pr: GitPullRequest,
  slack_message: MessageCircle,
  slack_channel: Hash,
  file: File,
  bot: Bot,
  user: User,
}

/** A type's icon and name; a type the app has nothing for, a box and its own name. */
export const typeIcon = (type: string): [LucideIcon, string] => [TYPE_ICON[type as ItemKind] ?? Box, TYPE_NAME[type as ItemKind] ?? type]

export const TYPE_NAME: Record<ItemKind, string> = {
  topic: 'Topic',
  script: 'Script',
  link: 'Link',
  github_pr: 'Pull request',
  slack_message: 'Slack message',
  slack_channel: 'Slack channel',
  file: 'File',
  bot: 'Bot',
  user: 'Person',
}

/** The blocker an open item that is not the human's turn is shown as waiting on: its first; null when only someone has it. */
export const waitingOn = (item: Item): ItemInfo | null => item.blockers[0] ?? null

/** Whether a bot has the item: one of `bots` is among who has it (a script having it is not a bot). */
export const withBot = (item: Item, bots: { id: string }[]): boolean => item.assignees.some((a) => bots.some((b) => b.id === a))

/** What an item waits on: a bot while one is on it, else its blocker (`waitingOn`), else the bot that has it; the human; with nobody, its type. */
export function ItemIcon({ item }: { item: Item }) {
  if (item.withYou) return <User className="icon" aria-label="You" />
  const waiting = waitingOn(item)
  if (item.bot || (!waiting && item.assignees.length)) return <Bot className="icon" aria-label={item.bot ? 'A bot is on it' : 'With a bot'} />
  // Otherwise what it waits on; nobody has it, what it is.
  const [Icon, name] = typeIcon(waiting?.type ?? item.type)
  return <Icon className="icon" aria-label={name} />
}

/** An item type's icon, named for whoever hovers it. */
export function TypeIcon({ type }: { type: ItemKind }) {
  const [Icon, name] = typeIcon(type)
  return (
    <span className="type-icon" title={name}>
      <Icon className="icon" />
    </span>
  )
}

/** Who someone is, as an icon: the human, a bot, a script, an outside client, a source, or the app. */
function whoIcon(by: string): [LucideIcon, string] {
  if (by === 'bot' || by.startsWith('bot:')) return [Bot, 'Bot']
  if (by.startsWith('script')) return [SquareCode, 'Script']
  if (by === 'mcp') return [Link, 'MCP client']
  if (by.startsWith('github')) return [GitPullRequest, by]
  if (by.startsWith('slack')) return [MessageCircle, by]
  if (by === 'system') return [Settings, 'YAWN']
  return [User, by]
}

/**
 * The one icon for an item, wherever it is drawn: a topic that is no task (a comment, a note: `isTask`) is whoever said
 * (or ran) it; anything else is its type. The chat's pictures, the blocker rows and the view header all use this.
 */
export function itemInfoIcon(e: { type: ItemKind; createdBy: string; owner?: string | null; assignees?: string[] }): [LucideIcon, string] {
  return e.type === 'topic' && !isTask(e) ? whoIcon(e.createdBy) : typeIcon(e.type)
}

/** An item's icon, inline. */
export function ItemInfoIcon({ info }: { info: { type: ItemKind; createdBy: string; params?: Record<string, unknown> } }) {
  const [Icon, name] = itemInfoIcon(info)
  return (
    <span className="type-icon" title={name}>
      <Icon className="icon" />
    </span>
  )
}
