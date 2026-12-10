// Lucide (lucide.dev, ISC): its robot is what a bot looks like here, and the
// rest come from it too so that they match.
import { Bot, Box, File, Monitor, Search, GitPullRequest, Hash, Layers, Link, MessageCircle, Settings, ShieldCheck, SquareCode, User, type LucideIcon } from 'lucide-react'
import type { ItemKind, Item, ItemInfo } from '../../shared/types'
import { Avatar } from './avatars'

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
  computer: Monitor,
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
  computer: 'Computer',
}

/** Whether a bot has the item: one of `bots` is among who has it (a script having it is not a bot). */
export const withBot = (item: Item, bots: { id: string }[]): boolean => item.assignees.some((a) => bots.some((b) => b.id === a))

/** Who an item is with: you, a bot (one on it, or someone else has it), or with nobody, its type. */
export function ItemIcon({ item }: { item: Item }) {
  // A bot or a person is their avatar.
  if (item.type === 'bot' || item.type === 'user') return <Avatar id={item.id} bot={item.type === 'bot'} name={item.title} />
  if (item.withYou) return <User className="icon" aria-label="You" />
  if (item.bot || item.assignees.length) return <Bot className="icon" aria-label={item.bot ? 'A bot is on it' : 'With a bot'} />
  // Nobody has it: what it is.
  const [Icon, name] = typeIcon(item.type)
  return <Icon className={typeClass(item.type)} aria-label={name} />
}

/** An icon's classes, with its type's (`t-<type>`): a theme may colour each type (the demo's does). */
export const typeClass = (type: string): string => `icon t-${type}`

/** An item type's icon, named for whoever hovers it. */
export function TypeIcon({ type }: { type: ItemKind }) {
  const [Icon, name] = typeIcon(type)
  return (
    <span className="type-icon" title={name}>
      <Icon className={typeClass(type)} />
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
 * The one icon for an item, wherever it is drawn: its type's, whatever it holds and whoever owns it. The chat's pictures
 * and the view header use this.
 */
export function itemInfoIcon(e: { type: ItemKind }): [LucideIcon, string] {
  return typeIcon(e.type)
}

/** An item's icon, inline. */
export function ItemInfoIcon({ info }: { info: { id?: string; type: ItemKind; createdBy: string; params?: Record<string, unknown>; summary?: string } }) {
  const [Icon, name] = itemInfoIcon(info)
  return (
    <span className="type-icon" title={name}>
      {info.id && (info.type === 'bot' || info.type === 'user') ? <Avatar id={info.id} bot={info.type === 'bot'} /> : <Icon className={typeClass(info.type)} />}
    </span>
  )
}
