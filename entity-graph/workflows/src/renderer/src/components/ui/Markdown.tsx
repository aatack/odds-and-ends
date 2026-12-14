import React, { createContext, useContext, useMemo } from 'react'
import ReactMarkdown, { type Components } from 'react-markdown'
import { fromMarkdown } from 'mdast-util-from-markdown'
import { toString } from 'mdast-util-to-string'
import type { PluggableList } from 'unified'
import remarkGfm from 'remark-gfm'
import { cn } from '../../helpers/cn'
import { CodeBlock } from './CodeBlock'
import { markdownHighlightPlugin } from './markdownHighlight'

// Text, rendered: every message, description and code sample in the app goes
// through here. A line of prose with no markup in it comes out as it would as a
// plain span (no margins), so it can stand anywhere text did. Pared down from
// entity-graph's (no maths, no custom fields); the typography is under
// `.markdown` in `styles.css`.

/** The text inside an element the renderer built, ignoring anything nested. */
const plainText = (node: React.ReactNode): string =>
  React.Children.toArray(node)
    .map((child) => (typeof child === 'string' ? child : ''))
    .join('')

/** A fenced block: its info string is the Prism language. */
const fence: Components['pre'] = ({ children }) => {
  const code = React.Children.toArray(children).find(
    (child): child is React.ReactElement<{ className?: string; children?: React.ReactNode }> => React.isValidElement(child),
  )
  const language = /language-([\w-]+)/.exec(code?.props.className ?? '')?.[1]
  return <CodeBlock code={plainText(code?.props.children).replace(/\n$/, '')} language={language} />
}

/** How a reference to an item, `[itemId]()`, is drawn: the app says, as the items are its. Without it, as a link. */
export const ItemRefContext = createContext<((id: string, label?: string) => React.ReactNode) | null>(null)

/** What a link to `#<place>` does (the Home page's buttons): the app says. Without it, a link as any other. */
export const GoContext = createContext<((place: string) => void) | null>(null)

const ITEM_ID = /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/
/** What may be an item's id: a UUID, a username, a URL (an id with no item is drawn as it was written). */
const MAYBE_ID = /^(?:[\w.-]+|https?:\/\/\S+)$/
/** Whether `s` is an item's id (a UUID). */
export const isItemId = (s: string): boolean => ITEM_ID.test(s)
/** Whether `s` may be an item's id, as `[s]()` reads it. */
export const mayBeId = (s: string): boolean => MAYBE_ID.test(s)

/**
 * Links open in the browser: the window's open handler sends http(s) there. One to nowhere whose text may be an item's
 * id (`[id]()`: a UUID, a username, a URL) refers to that item; one to an item's id (`[label](id)`, as a paste writes)
 * too, with its label.
 */
function Link({ href, children }: { href?: string; children?: React.ReactNode }) {
  const itemRef = useContext(ItemRefContext)
  const go = useContext(GoContext)
  const text = plainText(children)
  if (go && href?.startsWith('#'))
    return (
      <button data-ui className="go-button" onClick={() => go(href.slice(1))}>
        {children}
      </button>
    )
  if (!href && itemRef && MAYBE_ID.test(text)) return itemRef(text)
  if (href && itemRef && ITEM_ID.test(href)) return itemRef(href, text || undefined)
  // A URL is an item too (a note brings it in): drawn as its pill, with the link's own text if it has some.
  if (href && itemRef && /^https?:\/\//.test(href)) return itemRef(href, text === href ? undefined : text)
  return (
    <a href={href} target="_blank" rel="noreferrer">
      {children}
    </a>
  )
}

const COMPONENTS: Components = {
  pre: fence,
  a: Link,
}

const REMARK = [remarkGfm]

/** `highlight` is a phrase to mark in yellow wherever it appears in the rendered text (Ctrl+F's). */
export function Markdown({ text, className, highlight }: { text: string; className?: string; highlight?: string }): React.JSX.Element {
  const tree = useMemo(() => {
    const remark: PluggableList = highlight?.trim() ? [...REMARK, markdownHighlightPlugin(highlight)] : REMARK
    return (
      <ReactMarkdown remarkPlugins={remark} components={COMPONENTS}>
        {text}
      </ReactMarkdown>
    )
  }, [text, highlight])
  return <div className={cn('markdown', className)}>{tree}</div>
}

/** Source as a fenced block, for code that is not inside any prose. */
export const fenced = (code: string, language = ''): string => {
  const ticks = '`'.repeat(Math.max(3, ...[...code.matchAll(/`+/g)].map((m) => m[0].length + 1)))
  return `${ticks}${language}\n${code}\n${ticks}`
}

/** The text markdown shows, without its markup: what Ctrl+F looks through. */
export const displayText = (markdown: string): string => toString(fromMarkdown(markdown))

/** Whether what `markdown` shows has `phrase` in it, as the highlight matches: case-insensitive, trimmed. */
export const shows = (markdown: string, phrase: string): boolean =>
  displayText(markdown).toLowerCase().includes(phrase.trim().toLowerCase())
