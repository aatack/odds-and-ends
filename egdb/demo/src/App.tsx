import { useVirtualizer, type Virtualizer } from '@tanstack/react-virtual'
import { f, op, pathKey, type Follow, type Path, type TreeRow } from 'egdb-client'
import { EgdbProvider, useEgdb, useFind, useUndo, useWalkList, useWrite } from 'egdb-client/react'
import { useAtomValue } from 'jotai/react'
import { useEffect, useMemo, useRef, useState, type CSSProperties, type ReactNode } from 'react'
import { roundTrip, setRoundTrip } from './delay'
import { LogPanel } from './log'
import { CachedStat, countReads, Reads, RenderStatItems, Stat, StatBar, useRenderStats, useRequestStats } from './stats'

const ROW = 26
const FOLLOW: Follow = { list: [['child', 'outbound', 'list'], ['child', 'outbound', 'task']] }
const ROOT: Path = ['root']
/** The fields shown beside each item's text, in both halves. Few items have them all. */
const COLUMNS: { key: string; width: number; align?: 'right' }[] = [
  { key: 'owner', width: 44 },
  { key: 'value', width: 54, align: 'right' },
  { key: 'unit', width: 42 },
  { key: 'priority', width: 52 },
  { key: 'due', width: 76 },
]
/** The room for a walk row's ＋ and ×, after its columns. */
const BUTTONS = 36
const CLIP: CSSProperties = { whiteSpace: 'nowrap', overflow: 'hidden', textOverflow: 'ellipsis' }

export function App() {
  return (
    <div style={{ display: 'flex', flexDirection: 'column', height: '100vh', font: '14px system-ui', color: '#292929' }}>
      <Toolbar />
      <div style={{ flex: 1, minHeight: 0, display: 'grid', gridTemplateColumns: 'minmax(0, 1fr) minmax(0, 1fr) auto', gridTemplateRows: 'minmax(0, 1fr)' }}>
        <div style={{ display: 'flex', flexDirection: 'column', minHeight: 0 }}>
          <CountedReads>{(reads) => <Outline reads={reads} />}</CountedReads>
        </div>
        <div style={{ display: 'flex', flexDirection: 'column', minHeight: 0, boxSizing: 'border-box', borderLeft: '1px solid #eee' }}>
          <CountedReads>{(reads) => <Tasks reads={reads} />}</CountedReads>
        </div>
        <LogPanel />
      </div>
    </div>
  )
}

/** Gives one half an `Egdb` that counts what that half reads. */
function CountedReads({ children }: { children: (reads: Reads) => ReactNode }) {
  const egdb = useEgdb()
  const { reads, counted } = useMemo(() => {
    const reads = new Reads()
    return { reads, counted: countReads(egdb, reads) }
  }, [egdb])
  return <EgdbProvider egdb={counted}>{children(reads)}</EgdbProvider>
}

function Search({ placeholder, text, onChange }: { placeholder: string; text: string; onChange: (text: string) => void }) {
  return (
    <input placeholder={placeholder} value={text} onChange={(e) => onChange(e.target.value)} style={{ flex: 1, minWidth: 0, padding: 6 }} />
  )
}

function Cells({ values }: { values: Record<string, unknown> | undefined }) {
  return COLUMNS.map(({ key, width, align }) => {
    const value = values?.[key]
    return (
      <span key={key} style={{ ...CLIP, flex: `0 0 ${width}px`, textAlign: align, fontSize: 12, color: '#666', fontVariantNumeric: 'tabular-nums' }}>
        {typeof value === 'number' ? value.toLocaleString() : typeof value === 'string' ? value : ''}
      </span>
    )
  })
}

/** The columns' names, above a scroller that has a stable scrollbar gutter: this keeps the same gutter, so that they line up. */
function Header({ after = 0 }: { after?: number }) {
  return (
    <div style={{ overflow: 'hidden', scrollbarGutter: 'stable', borderBottom: '1px solid #eee' }}>
      <div style={{ display: 'flex', gap: 6, padding: '2px 8px', fontSize: 12, color: '#888' }}>
        <span style={{ flex: 1, minWidth: 0 }}>text</span>
        {COLUMNS.map(({ key, width, align }) => (
          <span key={key} style={{ flex: `0 0 ${width}px`, textAlign: align }}>{key}</span>
        ))}
        {after > 0 && <span style={{ flex: `0 0 ${after}px` }} />}
      </div>
    </div>
  )
}

/** The settings and stats of the whole client. */
function Toolbar() {
  const egdb = useEgdb()
  const cache = useAtomValue(egdb.cacheAtom, { store: egdb.store })
  const requests = useRequestStats()
  const endpoints = Object.entries(requests.byEndpoint).sort(([, a], [, b]) => b - a)
  return (
    <div style={{ padding: 8, borderBottom: '1px solid #eee' }}>
      <StatBar>
        <DelaySetting />
        <Stat label="Entities in cache">{cache.base.size.toLocaleString()}</Stat>
        <Stat label="Requests" title="Sent since the page loaded, by endpoint">
          {requests.sent.toLocaleString()}
          {endpoints.length > 0 && ` (${endpoints.map(([name, n]) => `${name} ${n}`).join(', ')})`}
        </Stat>
        <Stat label="In flight">{requests.inFlight}</Stat>
        <Stat label="Failed">{requests.failed}</Stat>
        <Stat label="Last request" title="From sending it to having its whole answer, with the simulated delay">
          {requests.lastMs === null ? '–' : `${Math.round(requests.lastMs)} ms`}
        </Stat>
        <Stat label="Received" title="Response bodies, after decompression">{Math.round(requests.bytes / 1024).toLocaleString()} KB</Stat>
        <Stat label="Unsaved writes" title="Shown here, but not confirmed by the server yet">{cache.pending.length}</Stat>
        <button
          onClick={() => egdb.discardUnused()}
          title="Forget every cached entity that neither half needs for what it shows now. They load again when needed"
        >
          Discard unused
        </button>
      </StatBar>
    </div>
  )
}

function DelaySetting() {
  const [ms, setMs] = useState(() => String(roundTrip()))
  return (
    <label title="A round trip, added to every request">
      <span style={{ color: '#888' }}>Simulated delay</span>{' '}
      <input
        type="number"
        min={0}
        step={10}
        value={ms}
        onChange={(e) => {
          setMs(e.target.value)
          setRoundTrip(Number(e.target.value))
        }}
        style={{ width: 60, padding: 4 }}
      />{' '}
      ms
    </label>
  )
}

/** A checkbox, kept in local storage under `key`. */
function useAutoLoad(key: string) {
  const [auto, setAuto] = useState(() => localStorage.getItem(key) === 'true')
  const box = (
    <label title="Load more rows as you scroll near the end of those loaded, with no button">
      <input
        type="checkbox"
        checked={auto}
        onChange={(e) => {
          setAuto(e.target.checked)
          localStorage.setItem(key, String(e.target.checked))
        }}
        style={{ margin: 0, verticalAlign: 'middle' }}
      />{' '}
      <span style={{ color: '#888' }}>Load automatically</span>
    </label>
  )
  return [auto, box] as const
}

/** A whole number with its input, kept in local storage under `key`. */
function useNumber(key: string, initial: number, min: number, step: number) {
  const [text, setText] = useState(() => localStorage.getItem(key) ?? String(initial))
  const number = Number(text)
  const value = text.trim() === '' || !Number.isFinite(number) ? initial : Math.max(min, Math.floor(number))
  const input = (
    <input
      type="number"
      min={min}
      step={step}
      value={text}
      onChange={(e) => {
        setText(e.target.value)
        localStorage.setItem(key, e.target.value)
      }}
      style={{ width: 64, padding: 0, font: 'inherit' }}
    />
  )
  return [value, input] as const
}

/** The top of each half: its search box, then its stats. */
function ViewBar({ search, stats }: { search: ReactNode; stats: ReactNode }) {
  return (
    <div style={{ display: 'flex', flexDirection: 'column', gap: 6, padding: 8 }}>
      <div style={{ display: 'flex', gap: 6, height: 30 }}>{search}</div>
      {/* Room for two lines, so that the halves' columns stay level. */}
      <div style={{ minHeight: 40 }}>
        <StatBar>{stats}</StatBar>
      </div>
    </div>
  )
}

const CHUNK = 'egdb-demo.walk-chunk'
const CHECKPOINTS = 'egdb-demo.walk-checkpoint-every'
const PASSED = 'egdb-demo.walk-max-skipped'
const AUTO_WALK = 'egdb-demo.walk-auto'
const AUTO_FIND = 'egdb-demo.find-auto'
/** Rows the find lists at first, and adds at a time. */
const FIND_ROWS = 50

function Outline({ reads }: { reads: Reads }) {
  const [text, setText] = useState('')
  const writer = useWrite()
  const history = useUndo()
  const [collapsed, setCollapsed] = useState<Path[]>([])
  const [chunk, chunkBox] = useNumber(CHUNK, 1000, 1, 100)
  const [checkpointEvery, checkpointBox] = useNumber(CHECKPOINTS, 25, 1, 25)
  const [maxPassed, passedBox] = useNumber(PASSED, 20_000, 0, 1000)
  const [auto, autoBox] = useAutoLoad(AUTO_WALK)
  const measure = useRenderStats(reads)
  const scroller = useRef<HTMLDivElement>(null)
  const virtualizer = useRef<Virtualizer<HTMLDivElement, Element> | null>(null)
  const started = measure.start()
  const walk = useWalkList({
    root: ROOT,
    follow: FOLLOW,
    collapsed,
    include: text ? f.containsIgnoreCase('text', text) : undefined,
    size: 50,
    load: auto ? 'auto' : 'manual',
    chunk,
    checkpointEvery,
    maxPassed,
    // Rows came or went above the screen: scroll with them so nothing moves.
    onShift: (by, top) => {
      const v = virtualizer.current
      if (v) v.scrollToOffset(top === 0 ? 0 : (v.scrollOffset ?? 0) + by * ROW)
    },
  })
  const stats = measure.stop(started)
  virtualizer.current = useVirtualizer({
    count: walk.count,
    getScrollElement: () => scroller.current,
    estimateSize: () => ROW,
    overscan: 10,
    onChange: (v) => {
      if (v.range) walk.moveTo(v.range.startIndex)
    },
  })
  // A load by itself that got no further (it failed, say) leaves the button, to try again.
  const buttons = !auto || walk.before === 'failed' || walk.after === 'failed'
  const loading = walk.before === 'loading' || walk.after === 'loading'
  const first = virtualizer.current.range?.startIndex ?? 0
  const end = Math.min((virtualizer.current.range?.endIndex ?? -1) + 1, walk.count)
  const v = virtualizer.current
  const toggle = (path: Path) => {
    const key = pathKey(path)
    setCollapsed((c) => (c.some((p) => pathKey(p) === key) ? c.filter((p) => pathKey(p) !== key) : [...c, path]))
  }

  return (
    <>
      <ViewBar
        search={
          <>
            <Search placeholder="Walk: rows whose text contains…" text={text} onChange={setText} />
            <button disabled={history.undo === 0} onClick={() => void writer.undo()}>Undo</button>
            <button disabled={history.redo === 0} onClick={() => void writer.redo()}>Redo</button>
          </>
        }
        stats={
          <>
            <Stat label="Rows" title={`On screen, of those known so far. ${walk.rows.length} are calculated`}>
              {Math.min(first, walk.count).toLocaleString()}–{end.toLocaleString()} of {walk.count.toLocaleString()}
              {walk.after === 'end' ? '' : '+'}
            </Stat>
            <label title="How many entities of the tree each load of the walk asks for, whether or not they match the search">
              <span style={{ color: '#888' }}>Load</span> {chunkBox} at a time
            </label>
            {autoBox}
            <RenderStatItems stats={stats} />
            <CachedStat stats={stats} />
            <Stat label="Checkpoints" title="Hidden places the walk can carry on from, between the rows">
              {walk.size.checkpoints.toLocaleString()}
            </Stat>
            <label title="The most entities the walk passes over before it leaves a checkpoint">
              <span style={{ color: '#888' }}>every</span> {checkpointBox}
            </label>
            <label title="Ids of entities that the search hides, kept so that a row appears at once when one of them comes to match. 0 keeps none">
              <span style={{ color: '#888' }}>Skipped IDs</span> <span data-skipped>{walk.size.passed.toLocaleString()}</span> of at most {passedBox}
            </label>
            {loading && <span style={{ color: '#888' }}>loading</span>}
          </>
        }
      />
      <Header after={BUTTONS} />
      {['missing', 'loading', 'failed'].includes(walk.before) && buttons && (
        <div style={{ padding: '4px 8px', borderBottom: '1px solid #eee' }}>
          <button disabled={loading} onClick={() => void walk.load('before')}>
            {loading ? 'Loading…' : `Load ${chunk.toLocaleString()} above`}
          </button>
        </div>
      )}
      {/* The hook keeps rows still itself; the browser's scroll anchoring would fight it. */}
      <div ref={scroller} style={{ flex: 1, overflow: 'auto', scrollbarGutter: 'stable', overflowAnchor: 'none' }}>
        <div style={{ height: v.getTotalSize(), position: 'relative' }}>
          {v.getVirtualItems().map((item) => (
            <div key={item.index} style={{ position: 'absolute', top: item.start, height: ROW, left: 0, right: 0 }}>
              <Row row={walk.rowAt(item.index)} onToggle={toggle} expand={(p) => setCollapsed((c) => c.filter((x) => pathKey(x) !== pathKey(p)))} />
            </div>
          ))}
        </div>
        {walk.after !== 'more' && (
          <div style={{ padding: 8, color: '#888', fontSize: 12 }}>
            {walk.after === 'end' ? (
              'End of the tree'
            ) : !buttons ? (
              'Loading…'
            ) : (
              <button disabled={loading} onClick={() => void walk.load('after')}>
                {loading ? 'Loading…' : `Load ${chunk.toLocaleString()} more`}
              </button>
            )}
          </div>
        )}
      </div>
    </>
  )
}

function Row({ row, onToggle, expand }: { row: TreeRow | undefined; onToggle: (p: Path) => void; expand: (p: Path) => void }) {
  const writer = useWrite()
  const [editing, setEditing] = useState(false)
  if (!row) return <div style={{ padding: '4px 8px', color: '#ccc' }}>…</div>
  const text = typeof row.values?.text === 'string' ? row.values.text : ''
  const addChild = () => {
    const id = crypto.randomUUID()
    void writer.write([
      op.set(row.id, 'type', 'list'),
      op.set(id, 'type', 'task'),
      op.set(id, 'text', 'New item'),
      // A negative key sorts before the existing children, so the new row shows right under this one.
      op.link(row.id, id, 'child', { explicit: -Date.now() }),
    ])
    expand(row.path)
  }
  return (
    <div style={{ display: 'flex', alignItems: 'center', gap: 6, height: ROW, paddingLeft: 8 + row.depth * 18, paddingRight: 8 }} className="row">
      <span style={{ flex: '0 0 14px', color: '#999', userSelect: 'none' }} onClick={() => row.hasChildren && onToggle(row.path)}>
        {row.hasChildren ? (row.collapsed ? '▸' : '▾') : row.childrenLoading ? '·' : ''}
      </span>
      {row.status === 'loading' ? (
        <span style={{ color: '#bbb' }}>loading…</span>
      ) : editing ? (
        <input
          autoFocus
          style={{ flex: 1, minWidth: 0 }}
          defaultValue={text}
          onBlur={(e) => {
            setEditing(false)
            if (e.target.value !== text) void writer.set(row.id, 'text', e.target.value)
          }}
          onKeyDown={(e) => e.key === 'Enter' && (e.target as HTMLInputElement).blur()}
        />
      ) : (
        <span onDoubleClick={() => setEditing(true)} style={{ ...CLIP, flex: 1, minWidth: 0, color: row.values?.type === 'task' ? '#292929' : '#4b4b9b' }}>
          {text || <i style={{ color: '#bbb' }}>untitled</i>}
        </span>
      )}
      {row.status === 'ready' && (
        <>
          <Cells values={row.values} />
          <span style={{ flex: `0 0 ${BUTTONS}px`, textAlign: 'right', color: '#aaa', fontSize: 12 }}>
            <span onClick={addChild} title="Add a child">＋</span>{' '}
            {row.depth > 0 && <span onClick={() => void writer.archive(row.id)} title="Archive">×</span>}
          </span>
        </>
      )}
    </div>
  )
}

function Tasks({ reads }: { reads: Reads }) {
  const measure = useRenderStats(reads)
  const [text, setText] = useState('')
  const [limit, setLimit] = useState(FIND_ROWS)
  const [auto, autoBox] = useAutoLoad(AUTO_FIND)
  const scroller = useRef<HTMLDivElement>(null)
  const filter = text ? f.and(f.eq('type', 'task'), f.containsIgnoreCase('text', text)) : f.eq('type', 'task')
  const started = measure.start()
  const find = useFind({ filter, limit, pageSize: 100 })
  const stats = measure.stop(started)
  const virtualizer = useVirtualizer({
    count: find.rows.length,
    getScrollElement: () => scroller.current,
    estimateSize: () => ROW,
    overscan: 10,
  })
  const more = !find.done || find.total > find.rows.length
  // Within one step of the last row listed, list (and, if needed, fetch) the next.
  const near = (virtualizer.range?.endIndex ?? 0) >= find.rows.length - FIND_ROWS
  const grow = auto && more && near && !find.loading && !find.error
  useEffect(() => {
    if (grow) setLimit((l) => l + FIND_ROWS)
  }, [grow, limit])
  const search = (text: string) => {
    setText(text)
    // A new search starts at its top, not with as many rows as the last one had.
    setLimit(FIND_ROWS)
    scroller.current?.scrollTo({ top: 0 })
  }
  return (
    <>
      <ViewBar
        search={<Search placeholder="Find: tasks whose text contains…" text={text} onChange={search} />}
        stats={
          <>
            <Stat label="Rows" title="Listed below, of the matches known so far">
              {find.rows.length.toLocaleString()} of {find.total.toLocaleString()}
              {find.done ? '' : '+'}
            </Stat>
            {autoBox}
            <RenderStatItems stats={stats} />
            {find.loading && <span style={{ color: '#888' }}>loading</span>}
          </>
        }
      />
      <Header />
      <div ref={scroller} data-find style={{ flex: 1, overflow: 'auto', scrollbarGutter: 'stable' }}>
        <div style={{ height: virtualizer.getTotalSize(), position: 'relative' }}>
          {virtualizer.getVirtualItems().map((item) => {
            const row = find.rows[item.index]
            if (!row) return null
            return (
              <div
                key={row.id}
                className="found"
                style={{ position: 'absolute', top: item.start, left: 0, right: 0, height: ROW, padding: '0 8px', display: 'flex', alignItems: 'center', gap: 6 }}
              >
                <span style={{ ...CLIP, flex: 1, minWidth: 0 }}>{row.status === 'loading' ? '…' : String(row.values?.text ?? '')}</span>
                <Cells values={row.values} />
              </div>
            )
          })}
        </div>
        {more && (
          <div style={{ padding: 8, color: '#888', fontSize: 12 }}>
            {find.error ? (
              <button onClick={() => find.refresh()}>Loading failed: try again</button>
            ) : auto ? (
              'Loading…'
            ) : (
              <button onClick={() => setLimit((l) => l + FIND_ROWS)} disabled={find.loading}>
                More
              </button>
            )}
          </div>
        )}
      </div>
    </>
  )
}
