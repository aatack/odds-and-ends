import { Annotation, Compartment, EditorSelection, EditorState, Prec, RangeSetBuilder, StateEffect, StateField, type Extension, type Range } from '@codemirror/state'
import { Decoration, EditorView, ViewPlugin, WidgetType, keymap, placeholder as placeholderExt, type DecorationSet, type ViewUpdate } from '@codemirror/view'
import { history, historyKeymap, standardKeymap } from '@codemirror/commands'
import { forwardRef, useContext, useEffect, useImperativeHandle, useLayoutEffect, useRef, useState, type CSSProperties, type ReactNode } from 'react'
import { createPortal } from 'react-dom'
import { fromMarkdown } from 'mdast-util-from-markdown'
import { gfmFromMarkdown } from 'mdast-util-gfm'
import { gfm } from 'micromark-extension-gfm'
import { cn } from './helpers/cn'
import { ItemRefContext, isItemId, mayBeId } from './components/ui/Markdown'
import type { Item } from '../../shared/types'
import { ItemPicker } from './ItemPicker'
import type { Recent } from './sections'

/** What `@` picks from: the items, the recent ones, and bots and people to offer first. */
export type Mentions = { items: Item[]; recent: Recent; bots?: { id: string; name: string; bot?: boolean }[] }

// The app's one text editor: the chat input, a note, a value, a file. What is typed is the value, character for
// character (no rich-text model that writes it back out its own way); how it is shown follows `format`:
// - `markdown`: parsed as Markdown.tsx renders it (mdast, with GFM), and drawn as it will look: bold, italics, code,
//   headings, links, with their markers hidden while the caret is off them, and `[id]()` (or `[label](id)`, a URL) as
//   the item's pill, deleted whole.
// - `code`: as it is, in the monospace font, with no formatting.
// With `mentions`, an `@` typed at the start of a word opens the finder, bots first; what is picked takes the `@`'s
// place as a reference, `[id]()`. Escape leaves the `@` as typed.
// Built on CodeMirror; `onKeyDown` sees each key first, and one it prevents goes no further.

export type EditorFormat = 'markdown' | 'code'

/** What a holder of the editor can do with it. */
export type EditorHandle = {
  /** Focuses it, with the caret at `at` (else at the end). */
  focus: (at?: number) => void
  /** Where the caret is. */
  caret: () => number
  /** Puts `text` in place of what is selected, as if typed. */
  insert: (text: string) => void
  /** The element typed into (contentEditable). */
  content: () => HTMLElement | null
}

export type EditorProps = {
  value: string
  /** Told every change, as it is typed. */
  onText: (text: string) => void
  format?: EditorFormat
  placeholder?: string
  className?: string
  style?: CSSProperties
  /** Focused as it opens, with the caret at the end. */
  autoFocus?: boolean
  /** The most lines it grows to before it scrolls; unbounded if left out. */
  maxLines?: number
  'aria-label'?: string
  spellCheck?: boolean
  /** Each key, before the editor's own handling; prevent it to stop that. */
  onKeyDown?: (e: KeyboardEvent) => void
  onFocus?: () => void
  onBlur?: () => void
  /** What an `@` typed at the start of a word picks from; without it, an `@` is only an `@`. */
  mentions?: Mentions
}

/** A pill drawn into the text: the element it sits in, and what it shows. React draws into it through a portal. */
type Slot = { id: string; label?: string }
type Slots = { add: (el: HTMLElement, slot: Slot) => void; remove: (el: HTMLElement) => void }

let pillKeys = 0

class PillWidget extends WidgetType {
  constructor(
    readonly id: string,
    readonly label: string | undefined,
    readonly source: string,
    readonly slots: Slots,
  ) {
    super()
  }
  eq(other: PillWidget) {
    return other.id === this.id && other.label === this.label
  }
  toDOM() {
    const el = document.createElement('span')
    el.className = 'cm-md-pill'
    el.dataset.key = String(++pillKeys)
    this.slots.add(el, { id: this.id, label: this.label })
    return el
  }
  destroy(el: HTMLElement) {
    this.slots.remove(el)
  }
  ignoreEvent() {
    return true
  }
}

type Node = {
  type: string
  position?: { start: { offset?: number }; end: { offset?: number } }
  children?: Node[]
  url?: string
  depth?: number
}

const range = (n: Node): [number, number] | null => {
  const from = n.position?.start.offset
  const to = n.position?.end.offset
  return from === undefined || to === undefined ? null : [from, to]
}

/** The text of a link as written (`[text]`), when it is plain. */
const linkText = (n: Node, doc: string): string => {
  const kids = n.children ?? []
  const [from] = range(kids[0] ?? n) ?? [0]
  const [, to] = range(kids[kids.length - 1] ?? n) ?? [0, 0]
  return kids.length ? doc.slice(from, to) : ''
}

/**
 * What a link refers to, as Markdown.tsx's `Link` reads it: `[id]()` (an id, a username, a URL as its text), `[label](id)`,
 * or a URL (bracketed, or bare). Null for a link to anywhere else.
 */
const refOf = (n: Node, doc: string, from: number): { id: string; label?: string } | null => {
  const href = n.url ?? ''
  const text = linkText(n, doc)
  if (!href && mayBeId(text)) return { id: text }
  if (href && isItemId(href)) return { id: href, label: text || undefined }
  if (doc[from] === '[' && /^https?:\/\//.test(href)) return { id: href, label: text === href ? undefined : text }
  if (doc[from] !== '[' && /^https?:\/\//.test(href)) return { id: href }
  return null
}

const mark = (cls: string) => Decoration.mark({ class: cls })
const hide = Decoration.replace({})
const line = (cls: string) => Decoration.line({ class: cls })

/** The decorations for `doc` as Markdown, with the markers of whatever the selection touches left showing. */
function decorate(view: EditorView, slots: Slots): { decorations: DecorationSet; atoms: DecorationSet } {
  const doc = view.state.doc.toString()
  const sel = view.state.selection.ranges
  // Touching: the selection is in it, or at either end. Inside: strictly within it.
  const touches = (from: number, to: number) => sel.some((r) => r.from <= to && r.to >= from)
  const inside = (from: number, to: number) => sel.some((r) => (r.from > from && r.from < to) || (r.to > from && r.to < to))
  const marks: Range<Decoration>[] = []
  const lines: Range<Decoration>[] = []
  const atoms: Range<Decoration>[] = []
  // Markers, shown while the selection is on the whole they belong to.
  const markers = (whole: [number, number], ...spans: [number, number][]) => {
    if (touches(...whole)) {
      for (const [a, b] of spans) if (b > a) marks.push(mark('cm-md-marker').range(a, b))
    } else for (const [a, b] of spans) if (b > a && !doc.slice(a, b).includes('\n')) marks.push(hide.range(a, b))
  }
  const eachLine = (from: number, to: number, cls: string) => {
    for (let at = view.state.doc.lineAt(from); ; at = view.state.doc.line(at.number + 1)) {
      lines.push(line(cls).range(at.from))
      if (at.to >= to || at.number === view.state.doc.lines) break
    }
  }
  let tree: Node
  try {
    tree = fromMarkdown(doc, { extensions: [gfm()], mdastExtensions: [gfmFromMarkdown()] }) as Node
  } catch {
    return { decorations: Decoration.none, atoms: Decoration.none }
  }
  const walk = (n: Node) => {
    const r = range(n)
    const kids = n.children ?? []
    const inner: [number, number] | null = r && kids.length ? [range(kids[0])?.[0] ?? r[0], range(kids[kids.length - 1])?.[1] ?? r[1]] : null
    if (r) {
      const [from, to] = r
      switch (n.type) {
        case 'strong':
        case 'emphasis':
        case 'delete':
          if (inner) {
            marks.push(mark(`cm-md-${n.type}`).range(inner[0], inner[1]))
            markers(r, [from, inner[0]], [inner[1], to])
          }
          break
        case 'inlineCode': {
          const src = doc.slice(from, to)
          const open = /^`+ ?/.exec(src)?.[0].length ?? 0
          const close = / ?`+$/.exec(src)?.[0].length ?? 0
          if (open + close < to - from) marks.push(mark('cm-md-code').range(from + open, to - close))
          markers(r, [from, from + open], [to - close, to])
          break
        }
        case 'heading':
          if (doc[from] === '#') {
            eachLine(from, to, `cm-md-h${Math.min(n.depth ?? 1, 3)}`)
            const hashes = /^#+[ \t]*/.exec(doc.slice(from, to))?.[0].length ?? 0
            markers(r, [from, from + hashes])
          }
          break
        case 'code':
          eachLine(from, to, 'cm-md-fence')
          return
        case 'blockquote':
          eachLine(from, to, 'cm-md-quote')
          break
        case 'link': {
          const ref = refOf(n, doc, from)
          if (ref && !doc.slice(from, to).includes('\n')) {
            // A bare URL being typed stays as text until the caret leaves it; a bracketed one is a pill at once.
            const bare = doc[from] !== '['
            if (bare ? !touches(from, to) : !inside(from, to)) {
              const pill = Decoration.replace({ widget: new PillWidget(ref.id, ref.label, doc.slice(from, to), slots) })
              marks.push(pill.range(from, to))
              atoms.push(pill.range(from, to))
              return
            }
            if (!bare) marks.push(mark('cm-md-marker').range(from, to))
            return
          }
          if (inner && doc[from] === '[') {
            marks.push(mark('cm-md-link').range(inner[0], inner[1]))
            markers(r, [from, inner[0]], [inner[1], to])
          } else marks.push(mark('cm-md-link').range(from, to))
          break
        }
      }
    }
    for (const k of kids) walk(k)
  }
  walk(tree)
  const build = (ranges: Range<Decoration>[]) => {
    const b = new RangeSetBuilder<Decoration>()
    // Sorted as a RangeSet wants them: by start, then line decorations first, then by their start side.
    ranges.sort((a, b) => a.from - b.from || a.value.startSide - b.value.startSide)
    for (const r of ranges) b.add(r.from, r.to, r.value)
    return b.finish()
  }
  return { decorations: build([...lines, ...marks]), atoms: build(atoms) }
}

const markdownView = (slots: Slots): Extension => {
  const plugin = ViewPlugin.fromClass(
    class {
      decorations: DecorationSet
      atoms: DecorationSet
      constructor(view: EditorView) {
        ;({ decorations: this.decorations, atoms: this.atoms } = decorate(view, slots))
      }
      update(u: ViewUpdate) {
        if (u.docChanged || u.selectionSet || u.focusChanged) ({ decorations: this.decorations, atoms: this.atoms } = decorate(u.view, slots))
      }
    },
    { decorations: (v) => v.decorations },
  )
  return [plugin, EditorView.atomicRanges.of((view) => view.plugin(plugin)?.atoms ?? Decoration.none)]
}

// A pill put in whole (picked with `@`, pasted, dropped) gets a space after it, so typing goes on as after a word. The
// next key alone may take it back: punctuation that follows a word directly. Any other key, a click or a change leaves
// the space as it is, and stops watching.
/** Text that is one reference, put in at once: `[…](…)` or a URL. */
const WHOLE_REF = /^(?:\[[^\]\n]*\]\([^)\s]*\)|https?:\/\/\S+)$/
/** Keys that follow a word with no space: they take back the space after a pill. */
const CLOSING = /^[.,;:!?)\]}'’…]$/
const watchSpace = StateEffect.define<number | null>()
/** Where the space after a pill just put in is, while the next key may take it back. */
const spaceAt = StateField.define<number | null>({
  create: () => null,
  update: (at, tr) => {
    for (const e of tr.effects) if (e.is(watchSpace)) return e.value
    if (at === null || tr.docChanged) return null
    return tr.selection && tr.selection.main.head !== at + 1 ? null : at
  },
})
const spaceAfterPill: Extension = [
  spaceAt,
  EditorState.transactionFilter.of((tr) => {
    if (!tr.docChanged || tr.annotation(fromOutside)) return tr
    const changes: { to: number; end: number; text: string }[] = []
    tr.changes.iterChanges((_fromA, toA, fromB, _toB, text) => changes.push({ to: toA, end: fromB + text.length, text: text.toString() }))
    const one = changes.length === 1 ? changes[0] : null
    if (!one || !WHOLE_REF.test(one.text) || /^\s/.test(tr.startState.doc.sliceString(one.to, one.to + 1))) return tr
    return [tr, { changes: { from: one.end, insert: ' ' }, selection: EditorSelection.cursor(one.end + 1), effects: watchSpace.of(one.end), sequential: true }]
  }),
]
/** As a key goes down: a closing punctuation mark right after a pill's space takes the space back; any key stops watching. */
const closeUp = (view: EditorView, key: string) => {
  const at = view.state.field(spaceAt, false)
  if (at === null || at === undefined) return
  const take = CLOSING.test(key) && view.state.selection.main.empty && view.state.selection.main.head === at + 1
  view.dispatch(take ? { changes: { from: at, to: at + 1 }, effects: watchSpace.of(null) } : { effects: watchSpace.of(null) })
}

/** Marks a change made from the value, not typed: not told back to `onText`. */
const fromOutside = Annotation.define<boolean>()

export const Editor = forwardRef<EditorHandle, EditorProps>(function Editor(props, outer) {
  const { value, format = 'markdown', placeholder, className, style, autoFocus, maxLines, spellCheck } = props
  const host = useRef<HTMLDivElement>(null)
  const view = useRef<EditorView | null>(null)
  // The latest props, read by the editor's handlers (made once).
  const latest = useRef(props)
  latest.current = props
  // The pills drawn into the text, each drawn by React into its element.
  const [pills, setPills] = useState<Map<HTMLElement, Slot>>(() => new Map())
  const slots = useRef<Slots>({
    add: (el, slot) => queueMicrotask(() => setPills((m) => new Map(m).set(el, slot))),
    remove: (el) =>
      queueMicrotask(() =>
        setPills((m) => {
          const next = new Map(m)
          next.delete(el)
          return next
        }),
      ),
  })
  const itemRef = useContext(ItemRefContext)
  // Where the `@` being completed is, while the finder is open for it.
  const [mentionAt, setMentionAt] = useState<number | null>(null)
  /** Puts the caret back in the text, at `at` (else at the end), once the finder over it has closed. */
  const refocus = (at?: number) => {
    const put = () => {
      const v = view.current
      if (!v) return
      v.focus()
      v.dispatch({ selection: EditorSelection.cursor(Math.min(at ?? v.state.doc.length, v.state.doc.length)) })
    }
    requestAnimationFrame(put)
    setTimeout(put, 50)
  }
  const insertRef = (id: string) => {
    const v = view.current
    if (mentionAt === null || !v) return
    const ref = `[${id}]()`
    v.dispatch({ changes: { from: mentionAt, to: mentionAt + 1, insert: ref }, selection: EditorSelection.cursor(mentionAt + ref.length) })
    setMentionAt(null)
    // Where the change left it: after the space that follows the pill (`spaceAfterPill`).
    refocus(v.state.selection.main.head)
  }

  // What can change without making the editor again: the placeholder, the label, spellchecking.
  const shown = useRef(new Compartment())
  const showing = (): Extension => [
    EditorView.contentAttributes.of({ spellcheck: String(spellCheck ?? format === 'markdown'), ...(props['aria-label'] ? { 'aria-label': props['aria-label'] } : {}) }),
    placeholder ? placeholderExt(placeholder) : [],
  ]

  useLayoutEffect(() => {
    const extensions: Extension[] = [
      history(),
      Prec.highest(
        EditorView.domEventHandlers({
          keydown: (e, v) => {
            closeUp(v, e.key)
            latest.current.onKeyDown?.(e)
            return e.defaultPrevented
          },
          focus: () => latest.current.onFocus?.(),
          blur: () => latest.current.onBlur?.(),
        }),
      ),
      keymap.of([...standardKeymap, ...historyKeymap]),
      EditorView.lineWrapping,
      shown.current.of(showing()),
      EditorView.updateListener.of((u) => {
        if (!u.docChanged || u.transactions.some((t) => t.annotation(fromOutside))) return
        const before = u.startState.doc.toString()
        const after = u.state.doc.toString()
        const caret = u.state.selection.main.head
        // One `@` typed at the start of a word: find what it refers to.
        if (latest.current.mentions && after.length === before.length + 1 && after[caret - 1] === '@' && /(^|\s)$/.test(after.slice(0, caret - 1)))
          setMentionAt(caret - 1)
        latest.current.onText(after)
      }),
    ]
    if (format === 'markdown') extensions.push(markdownView(slots.current), spaceAfterPill)
    const v = new EditorView({ parent: host.current!, state: EditorState.create({ doc: value, extensions }) })
    view.current = v
    if (autoFocus)
      requestAnimationFrame(() => {
        v.focus()
        v.dispatch({ selection: EditorSelection.cursor(v.state.doc.length) })
      })
    return () => {
      v.destroy()
      view.current = null
    }
    // Made once per format; the value, placeholder and attributes follow below, without making it again (which would
    // lose the focus as it is typed in).
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [format])

  useEffect(() => {
    view.current?.dispatch({ effects: shown.current.reconfigure(showing()) })
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [placeholder, spellCheck, props['aria-label']])

  // A value changed from outside (sent, put back, reset) replaces the text; the caret is kept where it can be.
  useEffect(() => {
    const v = view.current
    if (!v) return
    const now = v.state.doc.toString()
    if (now === value) return
    const head = Math.min(v.state.selection.main.head, value.length)
    v.dispatch({ annotations: fromOutside.of(true), changes: { from: 0, to: now.length, insert: value }, selection: EditorSelection.cursor(value.length >= now.length ? value.length : head) })
  }, [value])

  useImperativeHandle(
    outer,
    () => ({
      focus: (at) => {
        const v = view.current
        if (!v) return
        v.focus()
        v.dispatch({ selection: EditorSelection.cursor(Math.min(at ?? v.state.doc.length, v.state.doc.length)) })
      },
      caret: () => view.current?.state.selection.main.head ?? 0,
      insert: (text) => {
        const v = view.current
        if (!v) return
        v.dispatch(v.state.replaceSelection(text))
      },
      content: () => view.current?.contentDOM ?? null,
    }),
    [],
  )

  // Grown while typed in: kept in sight, not pushed under a phone's keyboard.
  const height = useRef(0)
  useLayoutEffect(() => {
    const el = host.current
    if (!el) return
    if (el.offsetHeight > height.current && el.contains(document.activeElement)) el.scrollIntoView({ block: 'nearest' })
    height.current = el.offsetHeight
  }, [value])

  const scroll: CSSProperties | undefined = maxLines ? ({ '--editor-max-lines': maxLines } as CSSProperties) : undefined
  return (
    <>
      <div ref={host} className={cn('editor', `editor-${format}`, !!maxLines && 'editor-capped', className)} style={{ ...scroll, ...style }} />
      {[...pills].map(([el, slot]) => createPortal(drawPill(itemRef, slot), el, el.dataset.key))}
      {mentionAt !== null && props.mentions && (
        <ItemPicker
          title="Mention"
          bots={props.mentions.bots}
          items={props.mentions.items}
          recent={props.mentions.recent}
          verb="Insert"
          onPick={insertRef}
          onClose={() => {
            setMentionAt(null)
            refocus()
          }}
        />
      )}
    </>
  )
})

const drawPill = (itemRef: ((id: string, label?: string) => ReactNode) | null, { id, label }: Slot): ReactNode =>
  itemRef ? itemRef(id, label) : <span>{label ?? id}</span>
