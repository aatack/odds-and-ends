import { createContext, useCallback, useContext, useEffect, useMemo, useRef, useState, type ReactNode } from 'react'
import { PanelHandle, usePanelWidths } from './panels'
import { ListSection } from './ListSection'
import { FocusWidgetContext } from './focusWidget'
import { SlackMessages } from './SlackView'
import { Avatar } from './avatars'
import type { Catalog, Item, ItemDetail, ItemInfo, ItemInfoDetail, Overview } from '../../shared/types'
import { useAtom, useAtomValue, useSetAtom } from 'jotai'
import { ChevronDown, ChevronLeft, ChevronRight, ChevronUp, CircleHelp, History, Inbox, Menu, PanelRight, Plug, Server, Shapes, SkipForward, Smartphone, Star, UserMinus, UserPlus, X, type LucideIcon } from 'lucide-react'
import { itemActions } from './itemActions'
import { Dropdown, DropdownItem, DropdownSeparator } from './components/ui/Dropdown'
import { TypesPage } from './TypesPage'
import { IconButton } from './components/ui/IconButton'
import { appearanceAtom, applyAppearance, MODES, SERIFS, THEMES } from './appearance'
import { Chat } from './Chat'
import { createPortal } from 'react-dom'
import { autoUpdate, flip, offset, shift, size, useFloating } from '@floating-ui/react-dom'
import { DialogContext, modalOpen, openModal } from './state/ui'
import { DebugView } from './DebugView'
import { Pins } from './Pins'
import { ItemMenu, useItemMenu } from './ItemMenu'
import { ItemInfoView } from './ItemInfoView'
import { ItemPicker } from './ItemPicker'
import { ActContext, ItemsList } from './ItemsList'
import { INBOX_SECTIONS } from './sections'
import { Composer } from './Composer'
import { ItemRefContext, Markdown } from './components/ui/Markdown'
import { GuideDoc } from './GuideDoc'
import { ItemRef } from './ItemRef'
import { Card, Pill } from './sizes'
import { DISPLAYS, displayOf, type Display } from '../../shared/views'
import { FileFocus, uploadFiles } from './FileView'
import { pasteHere, usePaste } from './paste'
import { dropHere, useDrop } from './drop'
import { NotesView } from './notes/NotesView'
import { EgdbProvider, useEgdb, useUndo } from 'egdb-client/react'
import { newEgdb } from './egdb'
import { ItemInfoIcon, TypeIcon, TYPE_NAME, typeClass, typeIcon } from './icons'
import { IntegrationsPage } from './IntegrationsPage'
import { McpPage } from './McpPage'
import { defaultActions } from './defaultActions'
import { minutes, useNow } from './time'
import { LogPage } from './LogPage'
import { OverviewContext, StatusLine } from './status'
import { ActionCard, ScriptCard, useOnScreen } from './ScriptCard'
import { WidgetView } from './WidgetView'
import { LinkFocus } from './LinkFocus'
import { ComputerFocus } from './ComputerFocus'
import { api, cache, useWorkflows } from './useWorkflows'
import { useItemDetail } from './state/detail'
import { useFinderItems } from './state/items'
import { opsFor, loadsFor } from './state/ops'
import { findAtom, findFocusAtom, forwardAtom, menuAtom, NEXT_ORDERS, nextOrderAtom, previewAtom, renameAtom, searchFocusAtom, useKeptFind, viewedAtom, viewKeyOf, viewsAtom, type View } from './views'
import { FindLine } from './FindLine'
import { AssigneePill, OwnerPill, PickPill, toggleMe } from './Assignees'
import { BotsPage, botStatus } from './BotsPage'
import { BotView } from './BotView'
import { Bot, SquareCode } from 'lucide-react'
import { everyone, nameOf, sourceAtom, userAtom, type Someone } from './people'
import { begin, cameByLink, Start } from './Start'
import { inBrowser, REFUSED_EVENT, useMobile, usePhoneView } from './phone'
import { PhonePage } from './PhonePage'
import { GROUPS } from '../../shared/model'
import { useLocalDisplay } from './itemLocal'

/** A new topic's title when nothing was typed: when it was started, e.g. "New topic, Thursday 20:39". */
const newTopicTitle = (at = new Date()) =>
  `New topic, ${at.toLocaleDateString([], { weekday: 'long' })} ${at.toLocaleTimeString([], { hour: '2-digit', minute: '2-digit', hour12: false })}`

/**
 * First who you are and which source to open (`Start`, which opens them at once when both are kept); then the app,
 * as that person, on that source.
 */
export function Root() {
  const [user, setUser] = useAtom(userAtom)
  const [source, setSource] = useAtom(sourceAtom)
  // On the phone, signed in before (and not opened from a new link): straight into the app, drawn from what was kept
  // (state/cache.ts), while the backend is asked in the background; refused, it is back to signing in.
  const [resumed] = useState(() => inBrowser && !!user && !!source && !!api().token?.() && !cameByLink())
  const [open, setOpen] = useState<string | null>(() => {
    if (!resumed) return null
    api().setUser(user)
    return `${source}\n${user}`
  })
  useEffect(() => {
    if (resumed && user && source) void begin({ user, source }).catch(() => setOpen(null))
    // Once, as the page opens.
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [])
  // The views on the stack are a source's: another source starts afresh.
  const setViews = useSetAtom(viewsAtom)
  const setForwards = useSetAtom(forwardAtom)
  const setViewed = useSetAtom(viewedAtom)
  // In a browser, a token the backend refuses (a new one made on the Phone page) is asked for again.
  useEffect(() => {
    const refused = () => setOpen(null)
    window.addEventListener(REFUSED_EVENT, refused)
    return () => window.removeEventListener(REFUSED_EVENT, refused)
  }, [])
  // Whether the views are laid out for a phone: decided here, once, and passed down.
  const mobile = useMobile()
  const phoneView = usePhoneView()
  const app = rootView()
  // Phone view (the app's menu): the app drawn in a phone's screen, in the middle of the window.
  return phoneView.on ? (
    <div className="phone-view">
      <div className="phone-frame">{app}</div>
    </div>
  ) : (
    app
  )
  function rootView() {
    if (!open || !user || !source)
      return (
        <Start
          kept={{ user: user ?? undefined, source: source ?? undefined }}
          onBegin={(s) => {
            // Signing in starts on your inbox (an empty stack); another source also forgets what was viewed.
            setViews([])
            setForwards([])
            if (s.source !== source) setViewed([])
            setUser(s.user)
            setSource(s.source)
            setOpen(`${s.source}\n${s.user}`)
          }}
        />
      )
    return <WithEgdb key={open} user={user}><App mobile={mobile} onSignOut={() => {
      api().setUser(null)
      setUser(null)
      setOpen(null)
    }} onCloseSource={() => {
      void api().closeSource()
      setSource(null)
      setOpen(null)
    }} /></WithEgdb>
  }
}

/** egdb-client's cache and hooks (egdb.ts) for everything in the app, as `user`, following the change feed while open. */
function WithEgdb({ user, children }: { user: string; children: ReactNode }) {
  const [egdb] = useState(() => newEgdb(api, user, (e) => console.warn('egdb:', e)))
  useEffect(() => egdb.follow(), [egdb])
  // The outbox's changes go as ops through it, so they are on its undo stack (`state/ops.ts`).
  useEffect(() => {
    cache.writeVia = async (w, before) => {
      // What it is about, with its links, read first: so it goes as ops whether or not it is shown. egdb's `load`
      // reads only what the window's egdb lacks, so a change about what is on screen shows at once.
      const loads = loadsFor(w)
      if (loads.length) await egdb.load(loads, GROUPS)
      const ops = opsFor(w, before, cache.me(), egdb.view())
      if (!ops) return false
      // Shown as soon as it is written; the outbox hands on the next without waiting for it to land.
      return ops.length ? { landed: egdb.write(ops) } : true
    }
    return () => void (cache.writeVia = null)
  }, [egdb])
  return <EgdbProvider egdb={egdb}>{children}</EgdbProvider>
}

/**
 * Ctrl+Z undoes the person's last change made through the window's egdb (the notes tree, the outbox's changes and
 * pastes), and Ctrl+Shift+Z or
 * Ctrl+Y redoes it: both show at once (egdb-client keeps what a change replaced, and the changes undone, here), and
 * egdb takes the change's events off behind, only the person's own and only for five minutes. In a text box the keys
 * are the box's own. A refusal (a later change replaced it, or they changed something else since) shows as an error.
 */
function useUndoKeys(act: (fn: () => Promise<unknown>) => Promise<void>) {
  const egdb = useEgdb()
  useEffect(() => {
    const onKey = (e: KeyboardEvent) => {
      if (!e.ctrlKey || e.altKey || e.metaKey) return
      const t = e.target
      if (t instanceof HTMLElement && (t.isContentEditable || ['INPUT', 'TEXTAREA', 'SELECT'].includes(t.tagName))) return
      const key = e.key.toLowerCase()
      const redo = (key === 'z' && e.shiftKey) || (key === 'y' && !e.shiftKey)
      if (!redo && !(key === 'z' && !e.shiftKey)) return
      e.preventDefault()
      void act(async () => {
        await (redo ? egdb.redo() : egdb.undo())
      })
    }
    window.addEventListener('keydown', onKey)
    return () => window.removeEventListener('keydown', onKey)
  }, [egdb, act])
}

export function App({ mobile, onSignOut, onCloseSource }: { mobile: boolean; onSignOut: () => void; onCloseSource: () => void }) {
  const items = useWorkflows()
  usePaste(items.act)
  useDrop(items.act)
  const look = useAtomValue(appearanceAtom)
  useEffect(() => applyAppearance(look), [look])
  useUndoKeys(items.act)
  // Ctrl+W, Alt+Left and Ctrl+Shift+Tab (sent by the main process) take the top view off the stack; Alt+Right and Ctrl+Tab put it back.
  const { back, forward, open } = items
  useEffect(() => api().onBack(back), [back])
  useEffect(() => api().onForward(forward), [forward])
  // Ctrl+L puts the items view on top of the stack; if it is already showing, it puts the cursor in its search line.
  // Ctrl+F finds in the view: the items view's own search line, or a find line over a chat.
  const focusSearch = useSetAtom(searchFocusAtom)
  const setFind = useSetAtom(findAtom)
  const focusFind = useSetAtom(findFocusAtom)
  const { act } = items
  const canFind = (!!items.detail?.item || items.detail?.info.type === 'topic') && items.view?.kind === 'event'
  // A find belongs to the view it was made in.
  const viewKey = JSON.stringify(items.view)
  useEffect(() => setFind(null), [viewKey, setFind])
  const showingItems = !items.view || items.view.kind === 'items'
  const { next, selected } = items
  useEffect(() => {
    const onKey = (e: KeyboardEvent) => {
      if (!e.ctrlKey || e.altKey || e.shiftKey || e.metaKey) return
      const key = e.key.toLowerCase()
      if (key === 'l') {
        e.preventDefault()
        if (showingItems) focusSearch((n) => n + 1)
        else open({ kind: 'items' })
      } else if (key === 'f') {
        e.preventDefault()
        if (showingItems) focusSearch((n) => n + 1)
        else if (canFind) {
          setFind((f) => f ?? '')
          focusFind((n) => n + 1)
        }
      }
    }
    window.addEventListener('keydown', onKey)
    return () => window.removeEventListener('keydown', onKey)
  }, [open, showingItems, focusSearch, canFind, setFind, focusFind])
  // Ctrl+Enter is Next; Ctrl+Shift+Enter closes the item on screen (takes off its owner and assignees), then is Next.
  // Caught before anything else sees the key (the capture phase), so a text box's own Enter (send, open) never runs too.
  useEffect(() => {
    const onKey = (e: KeyboardEvent) => {
      if (e.key !== 'Enter' || !e.ctrlKey || e.altKey || e.metaKey || e.isComposing) return
      // In a find box, plain Ctrl+Enter is Find with AI (ItemsList), not Next.
      if (!e.shiftKey && (e.target as HTMLElement | null)?.closest?.('[data-ai-find]')) return
      e.preventDefault()
      e.stopPropagation()
      const dropping = e.shiftKey ? selected : null
      void (async () => {
        if (dropping) await act(() => api().drop(dropping))
        await next()
      })()
    }
    window.addEventListener('keydown', onKey, true)
    return () => window.removeEventListener('keydown', onKey, true)
  }, [next, act, selected])
  // Ctrl+U assigns the person signed in to the task on screen, or takes them off it; anywhere, even in a text box.
  const task = items.detail?.item?.item
  const me = items.overview.me.id
  useEffect(() => {
    const onKey = (e: KeyboardEvent) => {
      if (e.key.toLowerCase() !== 'u' || !e.ctrlKey || e.altKey || e.shiftKey || e.metaKey) return
      e.preventDefault()
      e.stopPropagation()
      if (task && me) void toggleMe(task, me, act)
    }
    window.addEventListener('keydown', onKey, true)
    return () => window.removeEventListener('keydown', onKey, true)
  }, [task, me, act])
  // `[itemId]()` in any text is drawn as the pill of the item it refers to; `[botId]()` and `[username]()` as the bot's or person's.
  const byId = useMemo(() => new Map(items.overview.items.map((i) => [i.id, i])), [items.overview.items])
  const { bots, users } = items.overview
  const itemRef = useCallback(
    (id: string, label?: string) => {
      const bot = bots.find((b) => b.id === id)
      const person = users.find((u) => u.id === id)
      if (bot || person)
        return (
          <Pill
            id={id}
            icon={<Avatar id={id} bot={!!bot} />}
            label={bot?.name ?? person!.name}
            onOpen={bot ? () => open({ kind: 'event', id }) : undefined}
          />
        )
      return <ItemRef id={id} item={byId.get(id)} label={label} onOpen={(to) => open({ kind: 'event', id: to })} />
    },
    [byId, bots, users, open],
  )
  const panelWidths = usePanelWidths()
  const focusWidget = useCallback((info: ItemInfo) => <FocusWidget info={info} mobile={mobile} />, [mobile])
  return (
    <ItemsContext.Provider value={items}>
      <OverviewContext.Provider value={items.overview}>
      <ActContext.Provider value={items.act}>
      <ItemRefContext.Provider value={itemRef}>
      <FocusWidgetContext.Provider value={focusWidget}>
        {/* On a desktop: the pages on the left, the view in the middle, the item's people, actions and pins on the right. */}
        <div className={`app ${mobile ? 'mobile' : ''}`} style={panelWidths}>
          {!mobile && <SideNav onSignOut={onSignOut} onCloseSource={onCloseSource} />}
          {!mobile && <PanelHandle side="nav" />}
          <ItemsMain mobile={mobile} />
          {mobile && <AppMenu mobile={mobile} onSignOut={onSignOut} onCloseSource={onCloseSource} />}
        </div>
        <ItemMenu act={items.act} overview={items.overview} recent={items.recent} />
        <Preview mobile={mobile} />
      </FocusWidgetContext.Provider>
      </ItemRefContext.Provider>
      </ActContext.Provider>
      </OverviewContext.Provider>
    </ItemsContext.Provider>
  )
}

/** The app's state, shared by the content pane and the corner buttons. */
const ItemsContext = createContext<ReturnType<typeof useWorkflows> | null>(null)
const useItems = () => useContext(ItemsContext)!

/** The pages the left pane's menu (under who is signed in) goes to; Inbox, Bots and Help are in the pane itself. */
const MENU_PAGES: { kind: 'integrations' | 'types' | 'mcp' | 'phone' | 'log'; label: string; icon: LucideIcon }[] = [
  { kind: 'integrations', label: 'Integrations', icon: Plug },
  { kind: 'types', label: 'Types', icon: Shapes },
  { kind: 'mcp', label: 'MCP', icon: Server },
  { kind: 'phone', label: 'Phone', icon: Smartphone },
  { kind: 'log', label: 'Edit log', icon: History },
]


/**
 * The left pane, on a desktop: Inbox (what is assigned to you), Bots (those you own) and Favourites (what is pinned to
 * you), each opening with its chevron to list them; at the foot, who is signed in, whose menu has the other pages, the
 * source and how the app looks; and Help beside it.
 */
function SideNav({ onSignOut, onCloseSource }: { onSignOut: () => void; onCloseSource: () => void }) {
  const w = useItems()
  const me = w.overview.me.id
  const busy = w.overview.bots.filter((b) => b.runId).length
  const source = useAtomValue(sourceAtom)
  const at = w.view?.kind ?? 'items'
  const on = w.view?.kind === 'event' ? w.view.id : null
  const inbox = w.overview.items.filter((i) => i.assignees.includes(me))
  const bots = w.overview.bots.filter((b) => b.owner === me)
  const working = bots.filter((b) => b.runId).length
  const { pinned } = useFinderItems([me], me, w.overview, !!me, 200)
  const [pinning, setPinning] = useState(false)
  const child = (id: string, type: Item['type'], label: string, extra?: ReactNode) => (
    <Card key={id} id={id} type={type} label={label} chosen={on === id} onOpen={() => w.open({ kind: 'event', id })}>
      {extra}
    </Card>
  )
  return (
    <nav className="side-nav">
      <div className="side-nav-pages">
        <ListSection id="nav:inbox" className="list-inbox" title="Inbox" icon={Inbox} attrs={dropHere({ assignTo: me })} chosen={at === 'items'} titleTip="Inbox (Ctrl+L): what is assigned to you" onTitle={() => w.open({ kind: 'items' })} right={inbox.length || undefined} rows={inbox.map((i) => child(i.id, i.type, i.title))} />
        <ListSection
          id="nav:bots"
          className="list-bots"
          title="Bots"
          icon={Bot}
          chosen={at === 'bots'}
          onTitle={() => w.open({ kind: 'bots' })}
          right={bots.length ? `${bots.length}${working ? ` · ${working} working` : ''}` : undefined}
          rows={bots.map((b) => child(b.id, 'bot', b.name, b.runId ? <span className="side-nav-working" title="Working" /> : undefined))}
        />
        <ListSection id="nav:favourites" className="list-pinned" title="Favourites" icon={Star} attrs={dropHere({ pinTo: me })} titleTip="What is pinned to you" onAdd={() => setPinning(true)} addTip="Pin something to you" rows={pinned.map((i) => child(i.id, i.type, i.title))} />
      </div>
      {pinning && (
        <ItemPicker
          title="Favourites"
          verb="Pin"
          items={w.overview.items.filter((i) => !pinned.some((p) => p.id === i.id))}
          recent={w.recent}
          onPick={(id) => {
            setPinning(false)
            void w.act(() => api().pin(me, [id], true))
          }}
          onClose={() => setPinning(false)}
        />
      )}
      <div className="side-nav-foot">
        <Dropdown
          menuClassName="popover"
          trigger={({ toggle: open }) => (
            <button data-ui className="side-nav-page side-nav-me" title={source ?? undefined} onClick={open}>
              <Avatar id={me} bot={false} />
              <span className="pill-label">{w.overview.me.name}</span>
              <ChevronUp className="icon side-nav-chevron" />
            </button>
          )}
        >
          {(close) => (
            <MenuOptions
              close={close}
              onSignOut={onSignOut}
              onCloseSource={onCloseSource}
              pages={MENU_PAGES.filter((p) => p.kind !== 'phone' || !inBrowser).map((p) => (
                <DropdownItem key={p.kind} active={at === p.kind} onClick={() => { close(); w.open({ kind: p.kind }) }}>
                  <span className="menu-page"><p.icon className="icon menu-icon" />{p.label}</span>
                </DropdownItem>
              ))}
            />
          )}
        </Dropdown>
        <IconButton title="Help: how this works" onClick={() => w.open({ kind: 'home' })}>
          <CircleHelp className={`size-[15px] ${at === 'home' ? 'side-nav-help-on' : ''}`} />
        </IconButton>
      </div>
    </nav>
  )
}

/** One of the looks, in the left pane's menu: its name, then a chip per choice. */
function Choices<T extends string>({ label, options, value, set }: { label: string; options: readonly { id: T; name: string }[]; value: T; set: (v: T) => void }) {
  return (
    <div className="side-choices">
      <span className="muted">{label}</span>
      <div className="menu-choices">
        {options.map((o) => (
          <button key={o.id} data-ui className={o.id === value ? 'chosen' : ''} onClick={() => set(o.id)}>
            {o.name}
          </button>
        ))}
      </div>
    </div>
  )
}

/**
 * The app's menu, the same on a desktop (the left pane's, under who is signed in) and a phone (`AppMenu`, which lists
 * the pages in it, under Undo and Redo): Undo and Redo, doing what Ctrl+Z and Ctrl+Shift+Z do (`useUndoKeys`) and greyed out while the
 * window's egdb has nothing for them; who is signed in and on which source, to leave either; and how the app looks.
 */
function MenuOptions({ close, onSignOut, onCloseSource, pages }: { close: () => void; onSignOut: () => void; onCloseSource: () => void; pages?: ReactNode }) {
  const w = useItems()
  const [look, setLook] = useAtom(appearanceAtom)
  const [nextOrder, setNextOrder] = useAtom(nextOrderAtom)
  const source = useAtomValue(sourceAtom)
  const egdb = useEgdb()
  const can = useUndo()
  const then = (fn: () => void) => () => {
    close()
    fn()
  }
  return (
    <>
      <DropdownItem disabled={can.undo === 0} onClick={then(() => void w.act(async () => void (await egdb.undo())))}>
        Undo
      </DropdownItem>
      <DropdownItem disabled={can.redo === 0} onClick={then(() => void w.act(async () => void (await egdb.redo())))}>
        Redo
      </DropdownItem>
      <DropdownSeparator />
      {pages && (
        <>
          {pages}
          <DropdownSeparator />
        </>
      )}
      <DropdownItem onClick={then(onSignOut)}>
        Sign out <span className="menu-status">{w.overview.me.name}</span>
      </DropdownItem>
      <DropdownItem onClick={then(onCloseSource)}>
        {inBrowser ? 'Disconnect' : 'Close source'} <span className="menu-status">{source}</span>
      </DropdownItem>
      <DropdownSeparator />
      <Choices label="Style" options={THEMES} value={look.theme} set={(theme) => setLook({ ...look, theme })} />
      <Choices label="Mode" options={MODES} value={look.mode} set={(mode) => setLook({ ...look, mode })} />
      <Choices label="Serif" options={SERIFS} value={look.serif} set={(serif) => setLook({ ...look, serif })} />
      <DropdownSeparator />
      <Choices label="Next opens" options={NEXT_ORDERS} value={nextOrder} set={setNextOrder} />
    </>
  )
}

/** On a phone, the button at the top right, clear of the chat input: the pages (there is no left pane), then the app's menu. */
function AppMenu({ mobile, onSignOut, onCloseSource }: { mobile: boolean; onSignOut: () => void; onCloseSource: () => void }) {
  const w = useItems()
  const [open, setOpen] = useState(false)
  const viewKey = viewKeyOf(w.views)
  const busy = w.overview.bots.filter((b) => b.runId).length
  // Anywhere new (Back, Next, the phone's own Back) closes it.
  useEffect(() => setOpen(false), [viewKey])
  useEffect(() => {
    if (!open) return
    const close = () => setOpen(false)
    window.addEventListener('mousedown', close)
    return () => window.removeEventListener('mousedown', close)
  }, [open])
  const go = (view: View) => {
    w.open(view)
    setOpen(false)
  }
  return (
    <div className={`app-menu ${mobile ? 'mobile' : ''}`} onMouseDown={(e) => e.stopPropagation()}>
      {open && (
        <div className="menu app-menu-list">
          <MenuOptions
            close={() => setOpen(false)}
            onSignOut={onSignOut}
            onCloseSource={onCloseSource}
            pages={
              <>
                <button onClick={() => go({ kind: 'home' })}>Help</button>
                <button onClick={() => go({ kind: 'items' })}>Inbox</button>
                <button onClick={() => go({ kind: 'bots' })}>
                  Bots <span className="menu-status">{busy} of {w.overview.bots.length} working</span>
                </button>
                <button onClick={() => go({ kind: 'integrations' })}>Integrations</button>
                <button onClick={() => go({ kind: 'types' })}>Types</button>
                <button onClick={() => go({ kind: 'mcp' })}>MCP</button>
                {/* Only here: the phone may not change how it is reached. */}
                {!inBrowser && <button onClick={() => go({ kind: 'phone' })}>Phone</button>}
                <button onClick={() => go({ kind: 'log' })}>Edit log</button>
              </>
            }
          />
        </div>
      )}
      <button data-ui className="corner-button" title="Menu" aria-label="Menu" onClick={() => setOpen(!open)}>
        <Menu className="icon" />
        {busy > 0 && <span className="busy">{busy}</span>}
      </button>
    </div>
  )
}

/** An item's focus, as its card expanded in a chat shows it (`FocusWidgetContext`): its type's own, smaller. */
function FocusWidget({ info, mobile }: { info: ItemInfo; mobile: boolean }) {
  const w = useItems()
  const open = (id: string) => w.open({ kind: 'event', id })
  if (info.type === 'file') return <FileFocus key={info.id} info={info} mobile={mobile} />
  if (info.type === 'link' || info.type === 'github_pr') return <LinkFocus info={info} />
  if (info.type === 'computer') return <ComputerFocus info={info} />
  if (info.type === 'slack_message' || info.type === 'slack_channel') return <SlackMessages info={info} />
  if (info.type === 'bot') return <BotView bot={w.overview.bots.find((b) => b.id === info.id) ?? null} act={w.act} overview={w.overview} onOpen={open} mobile />
  return <NotesView info={info} tasks={w.overview.items} recent={w.recent} bots={everyone(w.overview)} onOpen={open} onBack={() => {}} mobile={mobile} bare />
}

/**
 * The middle of the window, and the right pane beside it: the top view on the stack. Every view's first line is the
 * same (`ViewHeader`): Back, Forward, the item as its pill, and Next; pressed anywhere else, an item's offers its views.
 * Below is the view itself. The right pane has the item's people and actions, then its pins (on a phone, there is
 * none: the header's panel button opens the same over the view).
 */
function ItemsMain({ mobile }: { mobile: boolean }) {
  const w = useItems()
  const openItem = (id: string) => w.open({ kind: 'event', id })
  // What the items view opens takes its place, so Back goes to where you were before it.
  const openFromItems = (id: string) => w.open({ kind: 'event', id })
  const d = w.detail
  // The view the item is shown in: picked here (kept in this window, by item), else its default (`displayOf`).
  const [localShown, pickLocal] = useLocalDisplay(d?.info ?? null)
  // `c` and `n` show its comments or notes, Shift+C and Shift+N both side by side (Split), with the keys in the chat
  // input (C) or the tree (N). Not while typing, nor under a dialog, nor in the debug view.
  const onItem = w.view?.kind === 'event'
  useEffect(() => {
    if (!d || !onItem) return
    const onKey = (e: KeyboardEvent) => {
      if (e.ctrlKey || e.altKey || e.metaKey || e.repeat || modalOpen()) return
      const t = e.target
      if (t instanceof HTMLElement && (t.isContentEditable || ['INPUT', 'TEXTAREA', 'SELECT'].includes(t.tagName))) return
      const k = e.key.toLowerCase()
      if (k !== 'c' && k !== 'n') return
      e.preventDefault()
      pickLocal(e.shiftKey ? 'split' : k === 'c' ? 'comments' : 'notes')
      requestAnimationFrame(() => {
        if (k === 'c') document.querySelector<HTMLElement>('.content .composer .cm-content')?.focus()
        else (document.activeElement as HTMLElement | null)?.blur?.()
      })
    }
    window.addEventListener('keydown', onKey)
    return () => window.removeEventListener('keydown', onKey)
  }, [d, onItem, pickLocal])
  // On a phone, the right pane, open over the view; anywhere new closes it.
  const [panel, setPanel] = useState(false)
  // The view on screen, as a key (not what it keeps): anywhere new closes the panel, and the column (header and all) is
  // drawn afresh only when it changes, so a theme with motion moves it in once per change (not again as its item loads).
  const viewKey = viewKeyOf(w.views)
  const [kept, keep] = useKeptFind()
  useEffect(() => setPanel(false), [viewKey])
  const frame = (view: ReactNode, side?: ReactNode) => (
    <>
      <main className="main">
        <div className="content" key={viewKey}>
          {view}
        </div>
      </main>
      {!mobile && <PanelHandle side="pane" />}
      {!mobile && (
        <aside className="side-pane" key={viewKey}>
          {side}
        </aside>
      )}
      {mobile && panel && side && (
        <div className="side-sheet-backdrop" onClick={(ev) => ev.target === ev.currentTarget && setPanel(false)}>
          <aside className="side-pane side-sheet">
            <button data-ui className="back side-sheet-close" title="Close" aria-label="Close" onClick={() => setPanel(false)}>
              <X className="icon" />
            </button>
            {side}
          </aside>
        </div>
      )}
    </>
  )
  const page = (title: string, body: ReactNode) =>
    frame(
      <div className="view">
        <ViewHeader canGoBack onBack={w.back} title={title} mobile={mobile} />
        {w.error && <div className="error">{w.error}</div>}
      <Unsent />
        <Unsent />
        <div className="view-body">{body}</div>
      </div>,
    )
  const onGo = (place: string) => (place === 'next' ? void w.next() : w.open({ kind: place } as View))
  if (w.view?.kind === 'types')
    return page('Types', <><GuideDoc page="types" onGo={onGo} mobile={mobile} />{w.catalog && <TypesPage catalog={w.catalog} act={w.act} onOpen={openItem} overview={w.overview} mobile={mobile} />}</>)
  if (w.view?.kind === 'bots') return page('Bots', <BotsPage bots={w.overview.bots} act={w.act} onOpen={openItem} mobile={mobile} />)
  if (w.view?.kind === 'log')
    return page('Edit log', <LogPage key={w.view.id ?? ''} overview={w.overview} recent={w.recent} entities={w.view.id ? [w.view.id] : []} mobile={mobile} />)
  if (w.view?.kind === 'integrations') return page('Integrations', <><GuideDoc page="integrations" onGo={onGo} mobile={mobile} /><IntegrationsPage onGo={onGo} mobile={mobile} /></>)
  if (w.view?.kind === 'mcp') return page('MCP', <McpPage mobile={mobile} />)
  if (w.view?.kind === 'phone') return page('Phone', <PhonePage mobile={mobile} />)
  // Help: how the app works (shared/paradigm.ts): as cards for a person, or as the markdown the bots are told.
  if (w.view?.kind === 'home') return page('Help', <GuideDoc page="home" onGo={onGo} mobile={mobile} />)
  // Home (nothing on the stack, or the items view) is the person signed in, shown as any item is: `selected` is them.
  const home = !w.view || w.view.kind === 'items'
  if (!d || !w.catalog)
    return frame(
      <div className="view">
        <ViewHeader canGoBack={w.views.length > 0} onBack={w.back} mobile={mobile} />
        {/* Home waits a moment for who is signed in; any other item, for its first fetch. */}
        {!home && (w.loading ? <div className="empty muted">Loading…</div> : <div className="empty">That item is not there any more.</div>)}
      </div>,
    )
  const e = d.info
  const debug = w.view?.kind === 'debug'
  // Nothing open is assigned to the person signed in.
  const inboxEmpty = !w.overview.items.some((i) => i.assignees?.includes(w.overview.me.id))
  const shown = localShown ?? displayOf(e)
  const act = w.act
  // A view picked from the debug view takes its place.
  const pick = (display: Display) => {
    if (display !== shown) pickLocal(display)
    if (debug) w.open({ kind: 'event', id: e.id })
  }
  const pins = <Pins id={e.id} pins={d.pins} pinnedIn={d.pinnedIn} items={w.overview.items} recent={w.recent} act={w.act} onOpen={openItem} />
  return frame(
    <div className="view">
      <ViewHeader
        mobile={mobile}
        canGoBack={w.views.length > 0}
        onBack={w.back}
        title={`${debug ? 'Debug: ' : ''}${e.summary.split('\n')[0]}`}
        info={e}
        onPanel={mobile ? () => setPanel(!panel) : undefined}
        menu={viewMenu(debug ? 'debug' : shown, pick, () => w.open({ kind: 'debug', id: e.id }))}
        onRename={!debug ? (title) => void w.act(() => api().rename(e.id, title)) : undefined}
      />
      {w.error && <div className="error">{w.error}</div>}
      <Unsent />
      {home && w.empty && !inboxEmpty && <p className="muted view-note">Nothing needs you.</p>}
      <div className={`view-body ${!debug && (shown === 'comments' || shown === 'notes' || shown === 'split' || (shown === 'focus' && (e.type === 'file' || e.type === 'bot' || e.type === 'link' || e.type === 'github_pr' || e.type === 'script' || e.type === 'computer' || e.type === 'widget'))) ? 'fill' : ''}`}>
        {debug ? (
          <DebugView id={e.id} types={w.catalog?.types.map((t) => t.type)} />
        ) : shown === 'assignments' ? (
          // What is assigned to it, what it owns, what is pinned to it: a person's or a bot's home. Yours, from Home,
          // makes topics with Tab, and what it opens takes its place.
          <>
            {/* Your own inbox: Help, always; empty, the help itself, as cards. */}
            {e.id === w.overview.me.id &&
              (inboxEmpty ? (
                <section className="inbox-help">
                  <p className="muted">Nothing is assigned to you. Here is how YAWN works:</p>
                  <GuideDoc page="home" onGo={onGo} mobile={mobile} people />
                </section>
              ) : (
                <p className="inbox-help-link">
                  <button data-ui className="link" onClick={() => w.open({ kind: 'home' })}>
                    <CircleHelp className="icon" /> Help
                  </button>
                </p>
              ))}
            <ItemsList
              key={viewKey}
              kept={kept}
              onKeep={keep}
              items={w.overview.items}
              recent={{ ...w.recent, who: [e.id] }}
              sections={INBOX_SECTIONS}
              listKey="inbox"
              onOpen={home ? openFromItems : openItem}
              onEscape={home && w.views.length > 0 ? w.back : undefined}
              onTab={home ? (title) => w.act(async () => openFromItems(await api().create(title || newTopicTitle(), null))) : undefined}
              act={w.act}
              mobile={mobile}
            />
          </>
        ) : shown === 'split' && d.item ? (
          // Its notes on the left and its comments on the right (one above the other on a phone), each as on its own.
          <div className={`split-view ${mobile ? 'mobile' : ''}`}>
            <NotesView key={`notes:${e.id}`} info={e} tasks={w.overview.items} recent={w.recent} bots={everyone(w.overview)} onOpen={openItem} onBack={w.back} mobile={mobile} />
            <ItemView key={`chat:${e.id}`} detail={d.item} catalog={w.catalog} act={act} onOpen={openItem} mobile={mobile} />
          </div>
        ) : shown === 'pins' ? (
          // What is pinned to it and what it is pinned to: the right pane's lists, on their own.
          <div className="pins-view">{pins}</div>
        ) : shown === 'notes' ? (
          <NotesView key={e.id} info={e} tasks={w.overview.items} recent={w.recent} bots={everyone(w.overview)} onOpen={openItem} onBack={w.back} mobile={mobile} />
        ) : shown === 'comments' && d.item ? (
          <ItemView key={e.id} detail={d.item} catalog={w.catalog} act={act} onOpen={openItem} mobile={mobile} />
        ) : e.type === 'file' ? (
          <FileFocus key={e.id} info={e} mobile={mobile} />
        ) : e.type === 'link' || e.type === 'github_pr' ? (
          <LinkFocus info={e} />
        ) : e.type === 'computer' ? (
          <ComputerFocus key={e.id} info={e} />
        ) : e.type === 'widget' ? (
          <WidgetView key={e.id} info={e} card={false} />
        ) : e.type === 'script' ? (
          // A script: its notes on the left (how it should work, to write it from), its source and details on the right.
          // The scripts the script type owns (Generate: write the source from these notes) head the right, not the right pane.
          <div className={`split-view script-focus ${mobile ? 'mobile' : ''}`}>
            <NotesView key={`notes:${e.id}`} info={e} tasks={w.overview.items} recent={w.recent} bots={everyone(w.overview)} onOpen={openItem} onBack={w.back} mobile={mobile} />
            <div className="script-focus-side">
              {d.typeScripts.length > 0 && (
                <div className="side-scripts">
                  {d.typeScripts.map((s) => (
                    <ScriptCard key={s.id} info={s} on={e.id} act={act} whole />
                  ))}
                </div>
              )}
              <ItemInfoView detail={d} catalog={w.catalog} act={w.act} onOpen={openItem} />
            </div>
          </div>
        ) : e.type === 'bot' ? (
          <BotView key={e.id} bot={w.overview.bots.find((b) => b.id === e.id) ?? null} act={w.act} overview={w.overview} onOpen={openItem} mobile={mobile} />
        ) : (
          <ItemInfoView detail={d} catalog={w.catalog} act={w.act} onOpen={openItem} />
        )}
      </div>
    </div>,
    // A script on Focus shows its type's scripts in the view itself (above), so the right pane leaves them out.
    <ItemSide detail={d} act={act} pins={pins} typeScripts={!debug && e.type === 'script' && shown === 'focus' ? [] : d.typeScripts} />,
  )
}

/** The top of the right pane for an item: who has it, who owns it, and what can be done to it. Its pins follow. */
function ItemSide({ detail: d, act, pins, typeScripts }: { detail: ItemInfoDetail; act: Act; pins: ReactNode; typeScripts: ItemInfo[] }) {
  const w = useItems()
  const e = d.info
  const actions = itemActions(e, { act })
  const me = w.overview.me.id
  const item = d.item?.item
  const mine = !!item?.assignees.includes(me)
  const focus = useOnScreen()
  type Card = { key: string; run: () => void } & ({ script: ItemInfo } | { icon: LucideIcon; label: string; description?: string; tone?: string })
  const cards: Card[] = [
    ...(item
      ? [{ key: 'me', icon: mine ? UserMinus : UserPlus, label: mine ? 'Unassign me' : 'Assign me', description: mine ? 'Take yourself off it (Ctrl+U)' : 'Put it on your list (Ctrl+U)', run: () => void toggleMe(item, me, act) }]
      : []),
    ...actions.map((a) => ({ key: a.id, icon: a.icon, label: a.label, description: a.title, tone: a.tone, run: a.run })),
    ...typeScripts.map((s) => ({ key: s.id, script: s, run: () => void act(() => api().runNow(s.id, { item: e.id, focus })) })),
  ]
  // Ctrl+1 to Ctrl+9 press the first nine cards, anywhere (a text box too).
  const runs = useRef<(() => void)[]>([])
  runs.current = cards.slice(0, 9).map((c) => c.run)
  useEffect(() => {
    const onKey = (ev: KeyboardEvent) => {
      if (!ev.ctrlKey || ev.altKey || ev.shiftKey || ev.metaKey || !/^Digit[1-9]$/.test(ev.code)) return
      const run = runs.current[Number(ev.code.slice(5)) - 1]
      if (!run) return
      ev.preventDefault()
      ev.stopPropagation()
      run()
    }
    window.addEventListener('keydown', onKey, true)
    return () => window.removeEventListener('keydown', onKey, true)
  }, [])
  return (
    <>
      <section className="side-section">
        {/* Labels in a column as wide as the wider; each box fills the rest, to the pane's right edge. */}
        <div className="side-fields">
          {d.item && (
            <>
              <span className="side-label">Assignees</span>
              <AssigneePill item={d.item.item} overview={w.overview} act={act} />
            </>
          )}
          <span className="side-label">Owner</span>
          {/* A script may be owned by an item type: it is then offered on every item of that type. */}
          <OwnerPill id={e.id} owner={e.owner} overview={w.overview} act={act} types={e.type === 'script' ? (Object.keys(TYPE_NAME) as string[]) : []} />
        </div>
        {/* What can be done to it, each a card: Assign me, Drop and its type's own, then the scripts its type owns.
            The first nine are Ctrl+1 to Ctrl+9, in this order. */}
        {cards.length > 0 && (
          <div className="side-scripts">
            {cards.map((c, i) => {
              const hint = i < 9 ? `Ctrl+${i + 1}` : undefined
              return 'script' in c ? (
                <ScriptCard key={c.key} info={c.script} on={e.id} act={act} whole hint={hint} />
              ) : (
                <ActionCard key={c.key} icon={c.icon} label={c.label} description={c.description} run={c.run} hint={hint} tone={c.tone} />
              )
            })}
          </div>
        )}
      </section>
      {pins}
    </>
  )
}

/**
 * Every view's first line, on a desktop and a phone alike: Back (to the items view, at the bottom of every stack; its
 * place kept on the items view itself) and Forward, the item as its pill, and Next on the right (on a phone, then the
 * button that opens the right pane). Given a `menu`, pressing anywhere in it but a button opens that menu (an
 * item's views). Right-click the title for the item's menu.
 */
function ViewHeader(props: {
  canGoBack: boolean
  onBack: () => void
  title?: string
  info?: ItemInfo
  /** On a phone, opens or closes the right pane over the view. */
  onPanel?: () => void
  menu?: (close: () => void, rename?: () => void) => ReactNode
  /** Given, the title can be edited: Rename in its menu, then Enter (or leaving it) saves and Escape doesn't. */
  onRename?: (title: string) => void
  mobile?: boolean
}) {
  const w = useItems()
  const [editing, setEditing] = useState<string | null>(null)
  const setMenu = useSetAtom(menuAtom)
  const [rename, setRename] = useAtom(renameAtom)
  const { info, onRename, title } = props
  useEffect(() => {
    if (!rename || rename !== info?.id) return
    setRename(null)
    if (onRename) setEditing(title ?? '')
  }, [rename, info, onRename, title, setRename])
  const save = () => {
    if (editing !== null && editing.trim() && editing.trim() !== props.title) props.onRename?.(editing.trim())
    setEditing(null)
  }
  const header = (toggle?: () => void) => (
    <header
      className={`view-header ${toggle ? 'pickable' : ''}`}
      onClick={toggle && ((ev) => !(ev.target as HTMLElement).closest('button, input, a, .menu') && toggle())}
    >
      <button
        data-ui
        className="back"
        title="Back"
        aria-label="Back"
        disabled={!props.canGoBack}
        onClick={props.onBack}
      >
        <ChevronLeft className="icon" />
      </button>
      <button data-ui className="back" title="Forward" aria-label="Forward" disabled={!w.canForward} onClick={w.forward}>
        <ChevronRight className="icon" />
      </button>
      {/* The item as its pill, in every view's header: its icon (a topic's status), then its title. */}
      {info && <ItemInfoIcon info={info} />}
      {editing !== null ? (
        <input
          className="view-title view-title-input"
          autoFocus
          value={editing}
          aria-label="Title"
          onChange={(e) => setEditing(e.target.value)}
          onFocus={(e) => e.target.select()}
          onBlur={save}
          onKeyDown={(e) => {
            if (e.key === 'Enter') {
              e.preventDefault()
              save()
            }
            if (e.key === 'Escape') {
              e.preventDefault()
              e.stopPropagation()
              setEditing(null)
            }
          }}
        />
      ) : (
        <h1
          className="view-title"
          onContextMenu={
            info &&
            ((e) => {
              e.preventDefault()
              setMenu({ x: e.clientX, y: e.clientY, id: info.id })
            })
          }
        >
          <span className="view-title-text">{props.title}</span>
          {toggle && <ChevronDown className="icon view-chevron" />}
        </h1>
      )}
      <div className="buttons">
        {/* The same buttons as Back and Forward. */}
        <button data-ui className="back" title="Next (Ctrl+Enter; Ctrl+Shift+Enter closes this first): the next thing assigned to you that you haven't looked at in the last half hour" aria-label="Next" onClick={() => void w.next()}>
          <SkipForward className="icon" />
        </button>
        {props.onPanel && (
          <button data-ui className="back" title="Its people, actions and pins" aria-label="Its people, actions and pins" onClick={props.onPanel}>
            <PanelRight className="icon" />
          </button>
        )}
      </div>
    </header>
  )
  const { menu } = props
  if (!menu) return header()
  return (
    <Dropdown menuClassName="popover" trigger={({ toggle }) => header(toggle)}>
      {(close) => menu(close, onRename && (() => setEditing(title ?? '')))}
    </Dropdown>
  )
}

type Act = (fn: () => Promise<unknown>) => Promise<void>

/**
 * Who to offer to hand a task to, the likeliest first: the bot that last wrote anything in it, whoever else has it,
 * then those the person signed in handed things to last, then the bots, then the named scripts, then the other people. Never the person
 * signed in; nobody in a bot's own chat.
 */
function likeliest(detail: ItemDetail, overview: Overview): Someone[] {
  if (overview.bots.some((b) => b.id === detail.item.id)) return []
  const here = detail.item.assignees
  const all = everyone(overview)
  const lastBot = detail.children.map((e) => e.createdBy).reverse().find((by) => by.startsWith('bot:'))?.slice(4)
  const ids = [
    ...new Set([...(lastBot ? [lastBot] : []), ...here, ...overview.recentAssignees,
      ...overview.bots.map((b) => b.id),
      ...overview.scripts.filter((s) => s.named).map((s) => s.id),
      ...overview.users.map((u) => u.id),
    ]),
  ]
  return ids.filter((id) => id !== overview.me.id).flatMap((id) => all.find((s) => s.id === id) ?? [])
}

/**
 * Who else has the item, over its chat's input: each as a card (their picture and name, which open them, and how they
 * stand on the right: a bot working and for how long, or starting soon). Not the person looking: it is theirs anyway.
 */
function Assignees({ item, overview, onOpen }: { item: Item; overview: Overview; onOpen: (id: string) => void }) {
  const others = item.assignees.filter((a) => a !== overview.me.id)
  if (!others.length) return null
  return (
    <div className="assignee-cards">
      {others.map((id) => {
        const bot = overview.bots.some((b) => b.id === id)
        const script = overview.scripts.some((s) => s.id === id)
        return (
          <button key={id} data-ui className="assignee-card" onClick={() => onOpen(id)}>
            {bot || !script ? <Avatar id={id} bot={bot} /> : <SquareCode className="icon t-script" />}
            <span className="assignee-name">{nameOf(overview, id)}</span>
            <StatusLine id={id} />
          </button>
        )
      })}
    </div>
  )
}

/** A task's chat and its input; `mobile` lays both out for a phone. */
function ItemView(props: { detail: ItemDetail; catalog: Catalog; act: Act; onOpen: (id: string) => void; mobile?: boolean; bare?: boolean }) {
  const { detail, catalog, act, onOpen, mobile = false, bare = false } = props
  const { item } = detail
  const w = useItems()
  const scroller = useRef<HTMLDivElement>(null)
  // New items arrive at the bottom, as in any chat.
  const count = detail.children.length
  useEffect(() => {
    scroller.current?.scrollTo({ top: scroller.current.scrollHeight })
  }, [count])
  // Pinned to the bottom while it is there: when the chat's box shrinks (the input grows a line) or its messages grow (a
  // card opens, an image loads), it stays at the bottom rather than the last message slipping under the input.
  useEffect(() => {
    const el = scroller.current
    if (!el) return
    let atBottom = true
    const onScroll = () => (atBottom = el.scrollHeight - el.scrollTop - el.clientHeight < 24)
    const keep = new ResizeObserver(() => {
      if (atBottom) el.scrollTop = el.scrollHeight
    })
    keep.observe(el)
    const chat = el.querySelector('.chat')
    if (chat) keep.observe(chat)
    el.addEventListener('scroll', onScroll, { passive: true })
    return () => {
      keep.disconnect()
      el.removeEventListener('scroll', onScroll)
    }
  }, [])
  // While the chat fills less than half the view, its title sits just above it too, to see at a glance.
  const [short, setShort] = useState(false)
  useEffect(() => {
    const el = scroller.current
    if (!el) return
    const chat = el.querySelector<HTMLElement>('.chat')
    if (!chat) return
    const seen = new ResizeObserver(() => setShort(chat.offsetHeight < el.clientHeight / 2))
    seen.observe(el)
    seen.observe(chat)
    return () => seen.disconnect()
  }, [item.id])
  // Whoever has it, unless it is you, says how it stands where their message will appear: a bot working or due to
  // wake, a script running or due to run. In a bot's own chat, the bot itself.
  // A file dropped on the chat is kept as a file item here; what is pasted on it (not in its input) is said here (`pasteHere`).
  const [dropping, setDropping] = useState(false)
  const egdb = useEgdb()
  const take = (files: File[]) => files.length > 0 && void act(() => uploadFiles(egdb, item.id, files))
  return (
    <div
      className={`item ${dropping ? 'dropping' : ''}`}
      {...pasteHere({ into: item.id })}
      onDragOver={(ev) => {
        if (![...ev.dataTransfer.types].includes('Files')) return
        ev.preventDefault()
        setDropping(true)
      }}
      onDragLeave={(ev) => !ev.currentTarget.contains(ev.relatedTarget as Node) && setDropping(false)}
      onDrop={(ev) => {
        setDropping(false)
        if (!ev.dataTransfer.files.length) return
        ev.preventDefault()
        take([...ev.dataTransfer.files])
      }}
    >
      {!bare && <FindLine />}
      <div className="chat-scroll" ref={scroller}>
        {short && !bare && <h2 className="chat-title">{item.title}</h2>}
        <Chat detail={detail} overview={w.overview} catalog={catalog} act={act} onOpen={onOpen} mentions={{ items: w.overview.items, recent: w.recent, bots: everyone(w.overview) }} mobile={mobile} />
        {w.loading && !bare && !detail.children.length && <div className="chat-note muted">Loading…</div>}
      </div>
      <Assignees item={item} overview={w.overview} onOpen={onOpen} />
      <div className="composer">
        <Composer
            key={item.id}
            draftKey={item.id}
            catalog={catalog}
            mention={{ items: w.overview.items.filter((i) => i.id !== item.id), recent: w.recent }}
            assignees={likeliest(detail, w.overview)}
            defaults={defaultActions(detail, w.overview).map((d) => ({ ...d, run: () => act(d.run) }))}
            mobile={mobile}
            onSend={async (preset, text) => {
              let ok = false
              await act(async () => {
                await api().send(item.id, preset, text)
                ok = true
              })
              return ok
            }}
          />
      </div>
    </div>
  )
}

/**
 * An item's views, the menu its header opens: its focus, comments, notes or assignments (the same for every type,
 * picked here, kept in this window by item), then Debug, and Rename for a topic.
 */
function viewMenu(shown: Display | 'debug', pick: (d: Display) => void, onDebug: () => void) {
  return (close: () => void, rename?: () => void) => (
    <>
      {DISPLAYS.map((d) => (
        <DropdownItem
          key={d.id}
          active={d.id === shown}
          onClick={() => {
            close()
            pick(d.id as Display)
          }}
        >
          {d.label}
        </DropdownItem>
      ))}
      <DropdownSeparator />
      <DropdownItem
        active={shown === 'debug'}
        onClick={() => {
          close()
          if (shown !== 'debug') onDebug()
        }}
      >
        Debug
      </DropdownItem>
      {rename && (
        <DropdownItem
          onClick={() => {
            close()
            rename()
          }}
        >
          Rename
        </DropdownItem>
      )}
    </>
  )
}

/** Changes made here that can't reach the backend yet: kept, and sent as soon as it is back (state/cache.ts). */
function Unsent() {
  const w = useItems()
  if (!w.offline || !w.unsent) return null
  return (
    <div className="view-note muted">
      Offline: {w.unsent} change{w.unsent === 1 ? '' : 's'} made here, sent when the connection is back.
    </div>
  )
}

/** How wide a margin's thread is, on a desktop. */
const PREVIEW_WIDTH = 380

/**
 * An item's other view (`previewAtom`, from a chat's or a tree's margin), the same view as the main one shows, and
 * nothing more: its chat with its input (to reply, or hand it to a bot), or its tree with its keys. On a desktop it
 * opens over the page, its top left at the right of the icon pressed, always as wide (as a document's comment thread
 * does), moving nothing under it; on a phone, beneath its row. While open it is a dialog:
 * the keys and the wheel are its, Escape shuts it (or, while typing, leaves the box first), and pressing anywhere
 * outside it (its row too) shuts it. What is opened from in it opens in the main view.
 */
function Preview({ mobile }: { mobile: boolean }) {
  const w = useItems()
  const [p, setP] = useAtom(previewAtom)
  const id = p?.id
  // Read from the window's egdb as it renders (state/detail.ts).
  const { detail: d } = useItemDetail(id ?? null, w.overview.me.id, w.overview)
  const panel = useRef<HTMLDivElement | null>(null)
  // Registered as a dialog once per opening; its views read it (`DialogContext`) to keep their keys.
  const close = useMemo(
    () => () => {
      const at = document.activeElement
      if (at instanceof HTMLElement && panel.current?.contains(at) && (at.isContentEditable || ['INPUT', 'TEXTAREA'].includes(at.tagName))) {
        at.blur()
        panel.current.focus()
      } else setP(null)
    },
    // eslint-disable-next-line react-hooks/exhaustive-deps
    [p?.id, p?.as],
  )
  useEffect(() => (p ? openModal(close) : undefined), [p, close])
  // Pressing outside shuts it. A press in it reaches React first (through portals too: the `@` finder), and says so.
  const inside = useRef(false)
  useEffect(() => {
    if (!p) return
    const down = (e: MouseEvent) => {
      const t = e.target as HTMLElement | null
      if (!inside.current && !t?.closest('.margin-link, .item-menu')) setP(null)
      inside.current = false
    }
    document.addEventListener('mousedown', down)
    return () => document.removeEventListener('mousedown', down)
  }, [p, setP])
  const { refs, floatingStyles, isPositioned } = useFloating({
    open: !!p,
    strategy: 'fixed',
    placement: mobile ? 'bottom-start' : 'right-start',
    middleware: [
      offset(mobile ? 4 : 6),
      // On a desktop it stays to the right, over the right pane if need be: only slid back as far as keeps it on the screen.
      ...(mobile ? [flip({ padding: 8 })] : []),
      shift({ padding: 8, crossAxis: true }),
      size({
        padding: 8,
        apply: ({ rects, availableHeight, elements }) => {
          Object.assign(elements.floating.style, {
            width: mobile ? `${rects.reference.width}px` : `${PREVIEW_WIDTH}px`,
            maxHeight: `${Math.max(220, Math.min(520, availableHeight))}px`,
          })
        },
      }),
    ],
    whileElementsMounted: autoUpdate,
  })
  useEffect(() => refs.setReference((mobile ? p?.anchor : p?.button) ?? null), [p?.anchor, p?.button, mobile, refs])
  // Unseen until it has its place and its size: loaded, then not resized for a moment (a tree's notes load in after it),
  // or at most a little while; so it shows once, where it ends up, rather than jumping and growing there.
  const [settled, setSettled] = useState(false)
  useEffect(() => {
    setSettled(false)
    const el = panel.current
    if (!d || !el) return
    let wait = window.setTimeout(() => setSettled(true), 60)
    const cap = window.setTimeout(() => setSettled(true), 300)
    const watch = new ResizeObserver(() => {
      window.clearTimeout(wait)
      wait = window.setTimeout(() => setSettled(true), 60)
    })
    watch.observe(el)
    return () => {
      watch.disconnect()
      window.clearTimeout(wait)
      window.clearTimeout(cap)
    }
  }, [d?.info.id, p?.id, p?.as])
  // The keys are its from the start: its input, for a chat; itself, for a tree.
  useEffect(() => {
    if (!d || !p) return
    const box = p.as === 'comments' ? panel.current?.querySelector<HTMLElement>('.composer .cm-content') : null
    ;(box ?? panel.current)?.focus()
  }, [d?.info.id, p?.as])
  if (!p) return null
  const open = (to: string) => {
    setP(null)
    w.open({ kind: 'event', id: to })
  }
  return createPortal(
    <DialogContext.Provider value={close}>
      <div
        ref={(el) => {
          panel.current = el
          refs.setFloating(el)
        }}
        role="dialog"
        tabIndex={-1}
        className={`margin-panel ${isPositioned && settled && d?.info.id === p.id ? '' : 'settling'}`}
        style={floatingStyles}
        onMouseDown={() => (inside.current = true)}
      >
        {!d ? (
          <div className="empty muted">Loading…</div>
        ) : p.as === 'pins' ? (
          <div className="pins-view">
            <Pins id={d.info.id} pins={d.pins} pinnedIn={d.pinnedIn} items={w.overview.items} recent={w.recent} act={w.act} onOpen={open} />
          </div>
        ) : p.as === 'notes' ? (
          <NotesView key={d.info.id} info={d.info} tasks={w.overview.items} recent={w.recent} bots={everyone(w.overview)} onOpen={open} onBack={() => setP(null)} bare />
        ) : d.item && w.catalog ? (
          <ItemView key={d.info.id} detail={d.item} catalog={w.catalog} act={w.act} onOpen={open} bare />
        ) : (
          <div className="empty muted">Nothing to show.</div>
        )}
      </div>
    </DialogContext.Provider>,
    document.body,
  )
}
