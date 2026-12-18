import { autoUpdate, flip, offset, shift, useFloating } from '@floating-ui/react-dom'
import { useAtom, useSetAtom } from 'jotai'
import { ChevronRight, X } from 'lucide-react'
import { useEffect, useRef, useState, type MouseEvent, type ReactNode } from 'react'
import { op, type Op } from 'egdb-client'
import type { Overview } from '../../shared/types'
import { useItemDetail } from './state/detail'
import { DISPLAYS, type Display } from '../../shared/views'
import { ItemPicker } from './ItemPicker'
import type { Recent } from './sections'
import { itemActions } from './itemActions'
import { everyone, nameOf } from './people'
import { api } from './useWorkflows'
import { itemText } from './itemText'
import { useEgdb } from 'egdb-client/react'
import { mnemonics } from './mnemonics'
import { useSetLocalDisplay } from './itemLocal'
import { forwardAtom, HISTORY_LIMIT, menuAtom, renameAtom, sameView, viewsAtom, type Shown, type View } from './views'

/**
 * What to spread on anything standing for an item, so a right-click on it opens the item menu. `edit`, given, is the
 * menu's Edit: it starts editing the item where it is drawn. `move`, given, is its Move to and Put in it, done where it
 * is drawn (the notes tree picks the other end as its keys do); without it, they open the picker. `from`, given, is
 * where it is shown (a chat's comments): Move to takes it out of there; shown in no place, it only puts it in another.
 */
export function useItemMenu() {
  const setMenu = useSetAtom(menuAtom)
  return (id: string, edit?: () => void, move?: (into: boolean) => void, from?: Shown) => ({
    onContextMenu: (e: MouseEvent) => {
      e.preventDefault()
      e.stopPropagation()
      setMenu({ x: e.clientX, y: e.clientY, id, edit, move, from })
    },
  })
}

type Act = (fn: () => Promise<unknown>) => Promise<void>
/** A link the menu offers, and the picker its Choose… opens once the menu has closed. */
type LinkKind = 'pin' | 'assign' | 'owner' | 'move' | 'putIn'
const SUGGESTED = 5

/**
 * The right-click menu on an item, the same for every type, in sections. Each option underlines its access key
 * (`mnemonics`), and the keys work it as Windows' do (`menuKey`). No tooltips: they got in the way.
 * - **Open** (its focus; hover for its other views: Comments, Notes, Assignments, Debug, Edit log); Edit, for what can
 *   be edited where it was pressed (`useItemMenu`'s `edit`); and Rename for a topic on screen.
 * - **Copy** (its card, as text; hover for its pill, card, focus or id, and a file item's file itself, in the app on
 *   this machine).
 * - **Links**: Pin to, Assign to and Set owner, each with suggestions, Choose… (the picker) and the links it has
 *   now, to take off. Then Move to (out of where it is shown, into another item by the same link: in a chat it stays
 *   a comment; shown in no place, a note, and nothing is taken out) and Put in it (what is picked goes into its notes,
 *   staying wherever else it is), as the notes tree's `x` and `r`: in the tree they start the same pick
 *   (`useItemMenu`'s `move`), elsewhere they open the picker.
 * - **Its actions** (`itemActions`: Drop, its type's own, the custom ones), as the right pane has them.
 */
export function ItemMenu({ act, overview, recent }: { overview: Overview; recent: Recent; act: Act }) {
  const egdb = useEgdb()
  const setLocalDisplay = useSetLocalDisplay()
  const [menu, setMenu] = useAtom(menuAtom)
  const [views, setViews] = useAtom(viewsAtom)
  const setForwards = useSetAtom(forwardAtom)
  const setRename = useSetAtom(renameAtom)
  // The item itself, read from the window's egdb (state/detail.ts): its actions, and the links it has.
  const { detail } = useItemDetail(menu?.id ?? null, overview.me.id || egdb.author, overview)
  // Which submenu is open (one at a time, by its row).
  const [sub, setSub] = useState<string | null>(null)
  // Which row has the keys, if any yet (none until a key or the mouse picks one).
  const [at, setAt] = useState<At>({ top: null, sub: null })
  // What the key handler works on: the menu as last drawn.
  const keysRef = useRef<MenuKeys | null>(null)
  const [picking, setPicking] = useState<{ kind: LinkKind; id: string; from?: Shown | null } | null>(null)
  // Placed by Floating UI at the cursor: flipped above it, or shifted along, so it always stays in the window,
  // and placed again as it grows (its actions come in a moment after it opens).
  const { refs, floatingStyles } = useFloating({
    strategy: 'fixed',
    placement: 'bottom-start',
    middleware: [offset(2), flip({ padding: 8 }), shift({ padding: 8 })],
    whileElementsMounted: autoUpdate,
  })
  useEffect(() => {
    if (!menu) return
    const { x, y } = menu
    refs.setReference({
      getBoundingClientRect: () => ({ x, y, left: x, top: y, right: x, bottom: y, width: 0, height: 0 }),
    })
  }, [menu, refs])
  useEffect(() => {
    setSub(null)
    setAt({ top: null, sub: null })
  }, [menu])
  useEffect(() => {
    if (!menu) return
    const close = () => setMenu(null)
    const onKey = (e: KeyboardEvent) => keysRef.current && menuKey(e, keysRef.current)
    window.addEventListener('mousedown', close)
    window.addEventListener('keydown', onKey, true)
    window.addEventListener('blur', close)
    return () => {
      window.removeEventListener('mousedown', close)
      window.removeEventListener('keydown', onKey, true)
      window.removeEventListener('blur', close)
    }
  }, [menu, setMenu])

  /**
   * Puts `what` in `into` (null: in nothing more), by `via` (else the link it is shown by, else notes), and takes it out
   * of `from` (where it was shown, if anywhere). Anywhere else it sits, it stays: an item may sit in any number of places.
   */
  const moveInto = (what: string, into: string | null, via?: 'notes' | 'comments', from?: Shown | null) =>
    act(async () => {
      const by = via ?? from?.via ?? 'notes'
      if (from && from.parent === into && from.via === by) return
      const ops: Op[] = [...(from ? [op.unlink(from.parent, what, from.via)] : []), ...(into ? [op.link(into, what, by)] : [])]
      if (ops.length) await egdb.write(ops)
    })
  const picker = picking && <LinkPicker {...picking} overview={overview} recent={recent} act={act} moveInto={moveInto} onClose={() => setPicking(null)} />
  if (!menu) return picker || null
  const id = menu.id
  const info = detail?.info.id === id ? detail.info : null
  const done = (fn: () => unknown) => () => {
    setMenu(null)
    fn()
  }
  // Opened as any view is (useWorkflows' open): on top of the stack, clearing what Back took off.
  const push = (view: View) => {
    if (!sameView(views[views.length - 1], view)) setViews([...views, view].slice(-HISTORY_LIMIT))
    setForwards([])
  }
  // A view picked here is kept in this window (itemLocal.ts), as the header's menu keeps it.
  const openAs = (display: Display) => {
    if (info) setLocalDisplay(info, display)
    push({ kind: 'event', id })
  }
  const copy = (text: string | null | Promise<string | null>) =>
    void Promise.resolve(text).then((t) => {
      if (t !== null) void navigator.clipboard.writeText(t)
    })
  const onScreen = views[views.length - 1]
  // The item on screen, which anything else is likeliest to be pinned to.
  const focused = onScreen && (onScreen.kind === 'event' || onScreen.kind === 'debug') && onScreen.id !== id ? onScreen.id : null
  const title = (other: string) => overview.items.find((i) => i.id === other)?.title ?? detail?.pinnedIn.find((p) => p.id === other)?.summary.split('\n')[0] ?? other
  const who = (other: string) => {
    const n = nameOf(overview, other)
    return n === 'you' ? 'You' : n
  }
  const assignees = detail?.item?.item.assignees ?? []
  const owner = info?.owner ?? null
  const pinnedIn = info?.pinnedIn ?? []
  // Suggested: for pins, the item on screen, then what was viewed lately; for people, you, then whoever things went to lately, then the bots.
  const people = [...new Set([overview.me.id, ...overview.recentAssignees, ...overview.bots.map((b) => b.id)])]
  const links: { kind: LinkKind; label: string; suggest: string[]; has: string[]; name: (id: string) => string; set: (other: string, on: boolean) => Promise<unknown> }[] = [
    {
      kind: 'pin',
      label: 'Pin to',
      suggest: [...new Set([...(focused ? [focused] : []), ...recent.viewed])].filter((o) => o !== id && !pinnedIn.includes(o) && overview.items.some((i) => i.id === o)),
      has: pinnedIn,
      name: title,
      set: (other, on) => api().pin(other, [id], on),
    },
    {
      kind: 'assign',
      label: 'Assign to',
      suggest: people.filter((p) => !assignees.includes(p)),
      has: assignees,
      name: who,
      set: (other, on) => api().assign(id, other, on),
    },
    {
      kind: 'owner',
      label: 'Set owner',
      suggest: people.filter((p) => p !== owner),
      has: owner ? [owner] : [],
      name: who,
      set: (other, on) => api().setOwner(id, on ? other : null),
    },
  ]
  // Where it sits now, and where it might go: the item on screen, then what was viewed lately.
  // Where it was shown, when the menu was opened (a chat's comments): Move to takes it out of there.
  const from = menu.from ?? null
  const parent = from?.parent ?? null
  const parentVia = from?.via ?? null
  const moveTo = [...new Set([...(focused ? [focused] : []), ...recent.viewed])].filter((o) => o !== id && o !== parent && overview.items.some((i) => i.id === o))
  // The menu as data, so the mouse and the keys work it alike: its rows (a submenu each may have), separators and notes.
  const top: Entry[] = [
    {
      key: 'open',
      label: 'Open',
      run: done(() => openAs('focus')),
      sub: [
        ...DISPLAYS.map((d): Row => ({ key: d.id, label: d.label, run: done(() => openAs(d.id as Display)) })),
        SEPARATOR,
        { key: 'debug', label: 'Debug', run: done(() => push({ kind: 'debug', id })) },
        { key: 'log', label: 'Edit log', run: done(() => push({ kind: 'log', id })) },
      ],
    },
    ...(menu.edit ? [{ key: 'edit', label: 'Edit', run: done(menu.edit) }] : []),
    // What is on screen is renamed in its header.
    ...(info && sameView(onScreen, { kind: 'event', id }) ? [{ key: 'rename', label: 'Rename', dynamic: true, run: done(() => setRename(id)) }] : []),
    {
      key: 'copy',
      label: 'Copy',
      run: done(() => copy(itemText(egdb, id, 'card', overview))),
      sub: [
        // As the file's focus copies it: for pasting into Slack or a file manager.
        ...(info?.type === 'file' && api().copyFile ? [{ key: 'file', label: 'File', run: done(() => void act(() => api().copyFile!(id))) }] : []),
        { key: 'pill', label: 'Pill text', run: done(() => copy(itemText(egdb, id, 'pill', overview))) },
        { key: 'card', label: 'Card text', run: done(() => copy(itemText(egdb, id, 'card', overview))) },
        { key: 'focus', label: 'Focus text', run: done(() => copy(itemText(egdb, id, 'focus', overview))) },
        { key: 'id', label: 'ID', run: done(() => copy(id)) },
      ],
    },
    SEPARATOR,
    ...links.map(
      (l): Row => ({
        key: l.kind,
        label: l.label,
        run: done(() => setPicking({ kind: l.kind, id })),
        sub: [
          ...l.suggest.slice(0, SUGGESTED).map((o): Row => ({ key: `+${o}`, label: l.name(o), target: true, dynamic: true, run: done(() => void act(() => l.set(o, true))) })),
          { key: 'choose', label: 'Choose…', run: done(() => setPicking({ kind: l.kind, id })) },
          ...(l.has.length > 0
            ? [
                SEPARATOR,
                { note: 'Unlink' },
                ...l.has.map((o): Row => ({ key: `-${o}`, label: l.name(o), target: true, dynamic: true, icon: <X className="icon" />, run: done(() => void act(() => l.set(o, false))) })),
              ]
            : []),
        ],
      }),
    ),
    // Moving, as the notes tree's keys: there, the tree picks the other end; elsewhere, suggestions and the picker.
    menu.move
      ? { key: 'move', label: 'Move to', run: done(() => menu.move!(true)) }
      : {
          key: 'move',
          label: 'Move to',
          run: done(() => setPicking({ kind: 'move', id, from })),
          sub: [
            ...moveTo.slice(0, SUGGESTED).map((o): Row => ({ key: `>${o}`, label: title(o), target: true, dynamic: true, run: done(() => void moveInto(id, o, undefined, from)) })),
            { key: 'choose', label: 'Choose…', run: done(() => setPicking({ kind: 'move', id, from })) },
            ...(parent
              ? [
                  SEPARATOR,
                  { note: parentVia === 'comments' ? 'In the chat of' : 'In the notes of' },
                  { key: `<${parent}`, label: title(parent), target: true, dynamic: true, icon: <X className="icon" />, run: done(() => void moveInto(id, null, undefined, from)) },
                ]
              : []),
          ],
        },
    { key: 'putIn', label: 'Put in it', run: done(() => (menu.move ? menu.move(false) : setPicking({ kind: 'putIn', id }))) },
    ...(info
      ? [
          SEPARATOR,
          ...itemActions(info, { act }).map((a): Row => ({ key: `act:${a.id}`, label: a.label, dynamic: true, icon: <a.icon className={`icon ${a.tone}`} />, run: done(a.run) })),
        ]
      : []),
  ]
  keysRef.current = { top, at, setAt, sub, setSub, close: () => setMenu(null) }
  const level = (entries: Entry[], inSub: boolean) => {
    const rows = entries.filter(isRow)
    const keys = mnemonics(rows)
    const active = inSub ? at.sub : at.top
    return entries.map((e, i) => {
      if (e === SEPARATOR) return <div key={`sep${i}`} className="menu-separator" />
      if (!isRow(e)) return <div key={`note${i}`} className="menu-note">{e.note}</div>
      const k = keys[rows.indexOf(e)]
      const text = k === null ? e.label : <>{e.label.slice(0, k)}<u>{e.label[k]}</u>{e.label.slice(k + 1)}</>
      // One span, so a flex row doesn't split it at the underline.
      const label = <span className={e.target ? 'menu-target' : undefined}>{text}</span>
      const hover = () => (inSub ? setAt({ ...at, sub: e.key }) : (setAt({ top: e.key, sub: null }), setSub(e.sub ? e.key : null)))
      const cls = [e.icon ? 'menu-action' : '', e.sub ? 'menu-parent' : '', active === e.key ? 'active' : ''].filter(Boolean).join(' ')
      const button = (
        <button key={e.key} className={cls} onMouseEnter={e.sub ? undefined : hover} onClick={e.run}>
          {e.icon}
          {label}
          {e.sub && <ChevronRight className="icon" />}
        </button>
      )
      if (!e.sub) return button
      return (
        <div key={e.key} className="menu-row" onMouseEnter={hover}>
          {button}
          {sub === e.key && <div className={`menu menu-sub ${menu.x > window.innerWidth - 480 ? 'leftward' : ''}`}>{level(e.sub, true)}</div>}
        </div>
      )
    })
  }
  return (
    <div className="menu item-menu" ref={refs.setFloating} style={floatingStyles} onMouseDown={(e) => e.stopPropagation()}>
      {level(top, false)}
    </div>
  )
}

/** One of the menu's options: pressed (or its key typed), `run`; with `sub`, a submenu too. */
type Row = { key: string; label: string; run: () => void; sub?: Entry[]; icon?: ReactNode; target?: boolean; dynamic?: boolean }
const SEPARATOR = 'separator' as const
type Entry = Row | typeof SEPARATOR | { note: string }
const isRow = (e: Entry): e is Row => typeof e === 'object' && 'key' in e
/** Which row has the keys: one in the menu, and one in its open submenu once the keys are in it. */
type At = { top: string | null; sub: string | null }

/**
 * The menu's keys, as Windows has them: up and down (or W and S) move, Enter presses, right (D) opens a submenu, left
 * (A) leaves it or the menu, Escape closes, and an option's underlined letter presses it (or opens its submenu). Taken
 * before anything else sees them while the menu is open, as are other plain characters, so nothing types beneath it.
 */
function menuKey(e: KeyboardEvent, m: MenuKeys) {
  if (e.ctrlKey || e.metaKey || e.altKey) return
  const key = e.key.length === 1 ? e.key.toLowerCase() : e.key
  const handled = () => {
    e.preventDefault()
    e.stopImmediatePropagation()
  }
  if (key === 'Escape') return handled(), m.close()
  const parent = m.top.find((r): r is Row => isRow(r) && r.key === m.sub)
  const inSub = !!parent && m.at.sub !== null
  const entries = inSub ? parent.sub! : m.top
  const rows = entries.filter(isRow)
  const current = rows.find((r) => r.key === (inSub ? m.at.sub : m.at.top))
  const into = (r: Row) => r.sub && (m.setSub(r.key), m.setAt({ top: r.key, sub: r.sub.filter(isRow)[0]?.key ?? null }))
  const move = (by: number) => {
    const i = current ? rows.indexOf(current) : by > 0 ? -1 : rows.length
    const next = rows[(i + by + rows.length) % rows.length]
    if (!next) return
    if (inSub) m.setAt({ ...m.at, sub: next.key })
    else m.setAt({ top: next.key, sub: null }), m.setSub(null)
  }
  if (key === 'ArrowUp' || key === 'w') return handled(), move(-1)
  if (key === 'ArrowDown' || key === 's') return handled(), move(1)
  if (key === 'ArrowRight' || key === 'd') return handled(), !inSub && current && into(current)
  if (key === 'ArrowLeft' || key === 'a') {
    handled()
    if (inSub) m.setAt({ top: m.at.top, sub: null }), m.setSub(null)
    else m.close()
    return
  }
  if (key === 'Enter') return handled(), current?.run()
  if (key.length !== 1) return
  handled()
  const keys = mnemonics(rows)
  const hit = rows.find((r, i) => keys[i] !== null && r.label[keys[i]!].toLowerCase() === key)
  if (!hit) return
  if (hit.sub && !inSub) into(hit)
  else hit.run()
}
type MenuKeys = { top: Entry[]; at: At; setAt: (at: At) => void; sub: string | null; setSub: (key: string | null) => void; close: () => void }

/**
 * Choose…, for one of the menu's links: the picker as a multiselect over what it links to (items to pin it to; people
 * and bots to assign it to), ticking what it has now; picking a row links it, or takes it off. An owner is one: picking
 * someone gives it to them.
 */
function LinkPicker({ kind, id, from = null, overview, recent, act, moveInto, onClose }: { kind: LinkKind; id: string; from?: Shown | null; overview: Overview; recent: Recent; act: Act; moveInto: (what: string, into: string | null, via?: 'notes' | 'comments', from?: Shown | null) => Promise<void>; onClose: () => void }) {
  const egdb = useEgdb()
  const { detail: d, loading } = useItemDetail(id, overview.me.id || egdb.author, overview)
  const value = loading ? null : !d ? [] : kind === 'pin' ? d.info.pinnedIn : kind === 'assign' ? (d.item?.item.assignees ?? []) : d.info.owner ? [d.info.owner] : []
  if (!value) return null
  // One pick, and the item moves: into what is picked (Move to), or what is picked into its notes (Put in it).
  if (kind === 'move' || kind === 'putIn')
    return (
      <ItemPicker
        title={kind === 'move' ? 'Move into…' : 'Put in it…'}
        items={overview.items.filter((i) => i.id !== id)}
        recent={recent}
        verb={kind === 'move' ? 'Move here' : 'Put in'}
        onPick={(to) => {
          onClose()
          void (kind === 'move' ? moveInto(id, to, undefined, from) : moveInto(to, id, 'notes'))
        }}
        onClose={onClose}
      />
    )
  const people = everyone(overview).map((p) => ({ ...p, name: p.id === overview.me.id ? `${p.name} (you)` : p.name }))
  if (kind === 'owner')
    return (
      <ItemPicker
        title="Set owner"
        items={[]}
        sections={[]}
        recent={recent}
        verb="Give"
        bots={people}
        onPick={(to) => {
          onClose()
          void act(() => api().setOwner(id, to))
        }}
        onClose={onClose}
      />
    )
  return (
    <ItemPicker
      title={kind === 'pin' ? 'Pin it to' : 'Assign to'}
      items={kind === 'pin' ? overview.items.filter((i) => i.id !== id) : []}
      sections={kind === 'pin' ? undefined : []}
      recent={recent}
      verb={kind === 'pin' ? 'Pin' : 'Assign'}
      bots={people}
      multiple
      value={value}
      setValue={(next) => {
        const on = next.filter((o) => !value.includes(o))
        const off = value.filter((o) => !next.includes(o))
        void act(async () => {
          for (const o of on) await (kind === 'pin' ? api().pin(o, [id], true) : api().assign(id, o, true))
          for (const o of off) await (kind === 'pin' ? api().pin(o, [id], false) : api().assign(id, o, false))
        })
      }}
      onClose={onClose}
    />
  )
}
