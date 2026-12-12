import fuzzysort from 'fuzzysort'
import type { ItemKind } from '../../shared/types'
import { useAtomValue } from 'jotai'
import { Check, Clock, Crown, Inbox, Layers, Search, Sparkles, Star, Undo2, Users, type LucideIcon } from 'lucide-react'
import { ListSection, LIST_LIMIT, useListsOpen } from './ListSection'
import { Card } from './sizes'
import { createContext, useContext, useEffect, useMemo, useRef, useState } from 'react'
import type { Item } from '../../shared/types'
import { ItemPicker } from './ItemPicker'
import { TYPE_NAME } from './icons'
import { FINDER_SECTIONS, SECTIONS, type Recent, type SectionId } from './sections'
import { api } from './useWorkflows'
import { everyone } from './people'
import { OverviewContext } from './status'
import { useFinderItems, useItemsOf } from './state/items'
import { Marked } from './components/ui/Marked'
import { searchFocusAtom, viewsAtom, type KeptFind } from './views'
import { useAiFind } from './aiFind'

/** A line of the finder: an item in a section, a bot, or the "n more" a section ends with when it has more than it shows. */
/** A bot or person a finder offers: `status` is what its row says (by default, the finder's verb). */
type Someone = { id: string; name: string; bot?: boolean; status?: string }

type Line = { key: string; item: Item; chosen?: boolean } | { key: string; bot: Someone; chosen?: boolean } | { key: string; more: string; n: number }

type Act = (fn: () => Promise<unknown>) => Promise<void>
/** How the app does what it does: given by the app, so every finder (a picker too) has the link sections' +. */
export const ActContext = createContext<Act | null>(null)
/** The sections that show a link from whoever the finder is for, and so can be added to (its + opens the picker). */
const ADDABLE: Partial<Record<SectionId, { verb: string; title: string }>> = {
  assigned: { verb: 'Assign', title: 'Assign something' },
  owned: { verb: 'Own', title: 'Own something' },
  pinned: { verb: 'Pin', title: 'Pin something' },
}

/** Each list's icon. */
const LIST_ICONS: Record<string, LucideIcon> = { ai: Sparkles, selected: Check, bots: Users, assigned: Inbox, owned: Crown, pinned: Star, unassigned: Undo2, everything: Layers, history: Clock }

/** How well a section's rows answer what is typed: 0 one is named just that, 1 one says it whole, 2 neither. */
const tierOf = (names: string[], text: string): number => {
  const t = text.trim().toLowerCase()
  if (!t) return 2
  const lower = names.map((n) => n.toLowerCase().replace(/ \(you\)$/, ''))
  return lower.some((n) => n === t) ? 0 : lower.some((n) => n.includes(t)) ? 1 : 2
}

/**
 * The finder, one view wherever items are found: home, an item's Assignments, and every item picker (`ItemPicker`,
 * this in a modal). Its sections (`FINDER_SECTIONS`, see `SECTIONS`) are the same everywhere: what Back goes through
 * (History, the nearest first), what is assigned to
 * whoever it is for (`recent.who`, else you), what they own, what is pinned to them, what was assigned to them lately,
 * then, while something is typed, everything else that matches. Each shows `perSection` rows, then "n more", which
 * shows the rest; an item shows in every section that has it. Typing filters the titles fuzzily; the arrow keys
 * move through what is left, Enter opens one (or shows a section's rest), and Tab makes a new item with what was typed
 * as its title (`onTab`; a picker has none). A picker picks rather than opens: `verb` says which. With `selected`,
 * what is selected comes first, ticked (a multiselect: picking a row toggles it). The link sections show even when
 * empty, each with a + that picks something to link. People and bots come last, in a section of their own, cut like
 * the rest. Escape with nothing typed calls `onEscape`. Every finder is this, and behaves the same: only what choosing
 * a row does differs.
 */
export function ItemsList(props: {
  items: Item[]
  recent: Recent
  /** Its sections, in order; left out, every finder's. Empty: the bots and people alone (a picker of people). */
  sections?: SectionId[]
  perSection?: number
  /** Enter, or a click: the row chosen. */
  onOpen: (id: string) => void
  /** Tab: with what is typed (perhaps nothing). Left out, Tab does nothing: a finder for looking things up, not starting them. */
  onTab?: (text: string) => void
  verb?: string
  /** The people and bots it offers, last, in a section of their own. Left out, everyone (you named as you). */
  bots?: Someone[]
  /** For a multiselect: the ids selected, shown first. */
  selected?: string[]
  /** Escape with nothing typed. */
  onEscape?: () => void
  /** How the link sections' + (assign, own, pin something) is done. Left out, the app's. */
  act?: Act
  /** Where its lists keep whether they are open (`<listKey>:<section>`): an inbox's apart from the pickers'. */
  listKey?: string
  /** What its search line had when last shown here, and how to keep it (the inbox keeps it in its view). */
  kept?: KeptFind
  onKeep?: (k: KeptFind) => void
  /** On a phone: buttons rather than keys (a New button for Tab), rows of two lines, and the search line focused only when asked (it raises the keyboard). */
  mobile?: boolean
}) {
  const { items, recent: given, sections = FINDER_SECTIONS, perSection = LIST_LIMIT, listKey = 'finder', onOpen, onTab, verb = 'Open', selected, onEscape, mobile = false } = props
  const overview = useContext(OverviewContext)
  const appAct = useContext(ActContext)
  const act = props.act ?? appAct ?? undefined
  const bots = useMemo(
    () => props.bots ?? (overview ? everyone(overview).map((p) => ({ ...p, name: p.id === overview.me.id ? `${p.name} (you)` : p.name })) : []),
    [props.bots, overview],
  )
  const [text, setText] = useState(props.kept?.text ?? '')
  const [at, setAt] = useState(0)
  const [expanded, setExpanded] = useState<string[]>([])
  // What is pinned to whoever the finder is for, and what was assigned to them lately: read from egdb (the latter from
  // its log), and kept up to date as it changes.
  const who = given.who?.length ? given.who : [given.me]
  const wantsExtra = sections.includes('pinned') || sections.includes('unassigned')
  const viewer = overview?.me.id || given.me
  const extra = useFinderItems(who, viewer, overview, wantsExtra, 200)
  // History: what Back goes through (the views of items below the one on screen), the nearest first, each once; never
  // what Forward would bring back. Read from egdb.
  const views = useAtomValue(viewsAtom)
  const historyIds = useMemo(
    () => (sections.includes('history') ? [...new Set(views.slice(0, -1).reverse().flatMap((v) => ('id' in v && v.id ? [v.id] : [])))] : []),
    [sections, views],
  )
  const history = useItemsOf(historyIds, viewer, overview)
  const recent = useMemo(() => ({ ...given, ...extra, history }), [given, extra, history])
  // Find with AI (Ctrl+Enter): what it found, first, as found and unfiltered.
  const ai = useAiFind(text, props.kept?.found)
  const aiItems = useItemsOf(ai.ids, viewer, overview, true)
  const found = ai.active ? ai.ids : undefined
  useEffect(() => {
    const k = props.kept
    if (props.onKeep && ((k?.text ?? '') !== text || k?.found?.join() !== found?.join())) props.onKeep({ text, found })
  }, [text, found?.join()])
  // The + of a link section: which link is being made, once something is picked.
  const [adding, setAdding] = useState<SectionId | null>(null)
  const add = (id: string) => {
    const kind = adding
    setAdding(null)
    if (!act || !kind) return
    void act(async () => {
      if (kind === 'assigned') for (const w of who) await api().assign(id, w, true)
      if (kind === 'owned') await api().setOwner(id, who[0])
      if (kind === 'pinned') for (const w of who) await api().pin(w, [id], true)
    })
  }
  const box = useRef<HTMLInputElement>(null)
  const focusAsked = useAtomValue(searchFocusAtom)
  useEffect(() => {
    if (!mobile || focusAsked) box.current?.focus()
  }, [focusAsked, mobile])

  // The sections, each filtered (best match first) when something is typed, and cut to `perSection` unless expanded.
  const groups = useMemo(() => {
    // What is typed is matched against every item the finder has, and those only the store gave it.
    const known = [...items, ...[...extra.pinned, ...extra.unassigned, ...history].filter((u) => !items.some((i) => i.id === u.id))]
    const matched = text.trim() ? new Map(fuzzysort.go(text, known, { key: 'title', threshold: 0.2 }).map((r, i) => [r.obj.id, i])) : null
    const chosen = new Set(selected ?? [])
    const seen = new Set<string>(chosen)
    const chosenLines: Line[] = [
      ...bots.filter((b) => chosen.has(b.id)).map((bot) => ({ key: `chosen:${bot.id}`, bot, chosen: true })),
      ...known.filter((i) => chosen.has(i.id)).map((item) => ({ key: `chosen:${item.id}`, item, chosen: true })),
    ]
    const chosenGroup = chosenLines.length ? [{ id: 'selected', label: 'Selected', count: chosenLines.length, lines: chosenLines, add: false, hidden: 0 }] : []
    const others = bots.filter((b) => !chosen.has(b.id))
    const allBots = text.trim() ? fuzzysort.go(text, others, { key: 'name', threshold: 0.2 }).map((r) => r.obj) : others
    const shownBots = expanded.includes('bots') ? allBots : allBots.slice(0, perSection)
    const botLines: Line[] = shownBots.map((bot) => ({ key: `bot:${bot.id}`, bot }))
    const botGroup = allBots.length ? [{ id: 'bots', label: 'People and bots', count: allBots.length, lines: botLines, add: false, hidden: allBots.length - shownBots.length, tier: tierOf(allBots.map((b) => b.name), text) }] : []
    const itemGroups = sections
      .map((id) => {
        // An item shows in every section that has it (pinned to you and assigned to you, say). Everything else is only
        // for what is typed, and only what no section above has.
        let all = id === 'everything' && !matched ? [] : SECTIONS[id].items(items, recent)
        all = all.filter((i) => !chosen.has(i.id) && (id !== 'everything' || !seen.has(i.id)))
        if (matched) all = all.filter((i) => matched.has(i.id)).sort((a, b) => matched.get(a.id)! - matched.get(b.id)!)
        all.forEach((i) => seen.add(i.id))
        const shown = expanded.includes(id) ? all : all.slice(0, perSection)
        const lines: Line[] = shown.map((item) => ({ key: `${id}:${item.id}`, item }))
        return { id, label: SECTIONS[id].label, count: all.length, lines, add: !!act && !!ADDABLE[id], hidden: all.length - shown.length, tier: tierOf(all.map((i) => i.title), text) }
      })
      // A link section that can be added to shows even when empty, but not while something is typed.
      .filter((g) => g.count || (g.add && !matched))
    // While something is typed, a section with a row named just that comes first, then one with a row that says it
    // whole, then the rest, each in its usual order (sorting is stable): a bot found by its name needs no scrolling.
    const aiGroup = ai.active ? [{ id: 'ai', label: 'Found with AI', count: aiItems.length, lines: aiItems.map((item): Line => ({ key: `ai:${item.id}`, item })), add: false, hidden: 0 }] : []
    return [...aiGroup, ...chosenGroup, ...[...itemGroups, ...botGroup].sort((a, b) => a.tier - b.tier)]
  }, [items, recent, history, extra, sections, perSection, expanded, text, bots, selected, act, ai.active, aiItems])
  // A shut list's rows are not there for the arrow keys; while something is typed, every list is open.
  const isOpen = useListsOpen()
  const listOpen = (id: string) => isOpen(`${listKey}:${id}`, true, !!text.trim())
  const flat = groups.filter((g) => listOpen(g.id)).flatMap((g) => g.lines)
  const current = Math.min(at, Math.max(flat.length - 1, 0))
  const choose = (line: Line) => ('item' in line ? onOpen(line.item.id) : 'bot' in line ? onOpen(line.bot.id) : setExpanded([...expanded, line.more]))
  // The highlighted row stays in sight as the arrows move it.
  const list = useRef<HTMLDivElement>(null)
  useEffect(() => {
    list.current?.querySelector('.item-line.chosen')?.scrollIntoView({ block: 'nearest' })
  }, [current, text])

  return (
    <div className={`items-view ${mobile ? 'mobile' : ''}`} ref={list}>
      <div
        className="builder-row compact search"
        onMouseDown={(e) => {
          if ((e.target as HTMLElement).closest('input')) return
          e.preventDefault()
          box.current?.focus()
        }}
      >
        <span className="builder-icon" title="Search">
          <span className="type-icon">
            <Search className="icon" />
          </span>
        </span>
        <div className="builder-fields hinted">
          <input
            ref={box}
            data-ai-find
            value={text}
            aria-label="Search tasks"
            onChange={(e) => {
              setText(e.target.value)
              setAt(0)
            }}
            onKeyDown={(e) => {
              if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
                e.preventDefault()
                setAt(Math.max(0, Math.min(flat.length - 1, current + (e.key === 'ArrowDown' ? 1 : -1))))
              }
              if (e.key === 'Enter' && (e.ctrlKey || e.metaKey)) {
                e.preventDefault()
                ai.start()
                return
              }
              if (e.key === 'Enter' && flat[current]) {
                e.preventDefault()
                choose(flat[current])
              }
              if (e.key === 'Tab') {
                e.preventDefault()
                onTab?.(text.trim())
              }
              if (e.key === 'Escape') {
                if (!text && onEscape) {
                  e.preventDefault()
                  onEscape()
                } else setText('')
              }
            }}
          />
          {!text && <span className="hint">Search</span>}
        </div>
        {mobile ? (
          onTab && (
            <button data-ui className="search-new" onClick={() => onTab(text.trim())}>
              New
            </button>
          )
        ) : (
          <span className="keys">
            <span className="key-pill">
              <kbd>Enter</kbd> {verb}
            </span>
            {onTab && (
              <span className="key-pill">
                <kbd>Tab</kbd> New
              </span>
            )}
            {text.trim() && (
              <span className="key-pill" role="button" style={{ cursor: 'pointer' }} title="Find with AI" onClick={ai.start}>
                <kbd>Ctrl+Enter</kbd> Find with AI
              </span>
            )}
          </span>
        )}
      </div>

      {/* The rows, under the search line: in a picker, they scroll on their own while it stays put. */}
      <div className="items-scroll">
      {groups.map((g) => (
        <ListSection
          key={g.id}
          id={`${listKey}:${g.id}`}
          className={`list-${g.id} items-group`}
          title={g.label}
          icon={LIST_ICONS[g.id] ?? Layers}
          open
          forceOpen={!!text.trim()}
          onAdd={g.add ? () => setAdding(g.id as SectionId) : undefined}
          addTip={ADDABLE[g.id as SectionId]?.title}
          right={g.add ? undefined : g.id === 'ai' && ai.running ? `${g.count} · looking…` : g.count}
          hidden={g.hidden}
          onAll={() => setExpanded([...expanded, g.id])}
          rows={g.lines.map((line) => {
            const chosen = flat[current]?.key === line.key
            const hover = () => setAt(flat.indexOf(line))
            if ('bot' in line) {
              const b = line.bot
              const type = (b.id in TYPE_NAME ? b.id : overview?.scripts.some((x) => x.id === b.id) ? 'script' : b.bot === false ? 'user' : 'bot') as ItemKind
              return <Card key={line.key} id={b.id} type={type} label={<Marked text={b.name} phrase={text} />} chosen={chosen} onHover={hover} onOpen={() => choose(line)} icon={line.chosen ? <Check className="icon" /> : undefined} />
            }
            if (!('item' in line)) return null
            const i = line.item
            return <Card key={line.key} id={i.id} type={i.type} label={<Marked text={i.title} phrase={text} />} chosen={chosen} onHover={hover} onOpen={() => onOpen(i.id)} icon={line.chosen ? <Check className="icon" /> : undefined} />
          })}
        />
      ))}
      {ai.error && <p className="muted">Find with AI: {ai.error}</p>}
      {!flat.length && !groups.length && <p className="muted">{text.trim() ? 'Nothing matches.' : 'No tasks.'}</p>}
      </div>
      {adding && (
        <ItemPicker
          title={ADDABLE[adding]!.title}
          verb={ADDABLE[adding]!.verb}
          items={items.filter((i) => !SECTIONS[adding].items(items, recent).some((h) => h.id === i.id) && !who.includes(i.id))}
          recent={given}
          bots={bots.filter((b) => !who.includes(b.id))}
          onPick={add}
          onClose={() => setAdding(null)}
        />
      )}
    </div>
  )
}
