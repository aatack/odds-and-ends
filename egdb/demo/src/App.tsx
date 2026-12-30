import { useVirtualizer, type Virtualizer } from '@tanstack/react-virtual'
import { f, op, pathKey, type Follow, type Path, type TreeRow } from 'egdb-client'
import { useFind, useUndo, useWalk, useWrite } from 'egdb-client/react'
import { useRef, useState, type CSSProperties } from 'react'
import { roundTrip, setRoundTrip } from './delay'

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
      <DelaySetting />
      <div style={{ flex: 1, minHeight: 0, display: 'grid', gridTemplateColumns: 'minmax(0, 1fr) minmax(0, 1fr)', gridTemplateRows: 'minmax(0, 1fr)' }}>
        <div style={{ display: 'flex', flexDirection: 'column', minHeight: 0 }}>
          <Outline />
        </div>
        <div style={{ display: 'flex', flexDirection: 'column', minHeight: 0, boxSizing: 'border-box', borderLeft: '1px solid #eee' }}>
          <Tasks />
        </div>
      </div>
    </div>
  )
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

function DelaySetting() {
  const [ms, setMs] = useState(() => String(roundTrip()))
  return (
    <label style={{ display: 'flex', alignItems: 'center', gap: 6, padding: 8, borderBottom: '1px solid #eee' }}>
      Simulated network delay (round trip)
      <input
        type="number"
        min={0}
        step={10}
        value={ms}
        onChange={(e) => {
          setMs(e.target.value)
          setRoundTrip(Number(e.target.value))
        }}
        style={{ width: 70, padding: 4 }}
      />
      ms, added to every request
    </label>
  )
}

function Outline() {
  const [text, setText] = useState('')
  const writer = useWrite()
  const history = useUndo()
  const [collapsed, setCollapsed] = useState<Path[]>([])
  const scroller = useRef<HTMLDivElement>(null)
  const virtualizer = useRef<Virtualizer<HTMLDivElement, Element> | null>(null)
  const [range, setRange] = useState({ start: 0, end: 40 })
  const walk = useWalk({
    root: ROOT,
    follow: FOLLOW,
    collapsed,
    include: text ? f.containsIgnoreCase('text', text) : undefined,
    range,
    // Rows appeared or went above the anchor: scroll with them so nothing moves.
    onShift: (shift) => {
      const v = virtualizer.current
      if (v) v.scrollToOffset((v.scrollOffset ?? 0) + shift * ROW)
    },
  })
  virtualizer.current = useVirtualizer({
    count: walk.count,
    getScrollElement: () => scroller.current,
    estimateSize: () => ROW,
    overscan: 10,
    onChange: (v) => {
      const r = v.range
      if (!r) return
      setRange((p) => (p.start === r.startIndex && p.end === r.endIndex + 1 ? p : { start: r.startIndex, end: r.endIndex + 1 }))
    },
  })
  const v = virtualizer.current
  const toggle = (path: Path) => {
    const key = pathKey(path)
    setCollapsed((c) => (c.some((p) => pathKey(p) === key) ? c.filter((p) => pathKey(p) !== key) : [...c, path]))
  }

  return (
    <>
      <div style={{ display: 'flex', gap: 6, margin: 8 }}>
        <Search placeholder="Walk: rows whose text contains…" text={text} onChange={setText} />
        <button disabled={history.undo === 0} onClick={() => void writer.undo()}>Undo</button>
        <button disabled={history.redo === 0} onClick={() => void writer.redo()}>Redo</button>
      </div>
      <Header after={BUTTONS} />
      {/* The hook keeps rows still itself; the browser's scroll anchoring would fight it. */}
      <div ref={scroller} style={{ flex: 1, overflow: 'auto', scrollbarGutter: 'stable', overflowAnchor: 'none' }}>
        <div style={{ height: v.getTotalSize(), position: 'relative' }}>
          {v.getVirtualItems().map((item) => (
            <div key={item.index} style={{ position: 'absolute', top: item.start, height: ROW, left: 0, right: 0 }}>
              <Row row={walk.rowAt(item.index)} onToggle={toggle} expand={(p) => setCollapsed((c) => c.filter((x) => pathKey(x) !== pathKey(p)))} />
            </div>
          ))}
        </div>
      </div>
      <div style={{ padding: '4px 8px', fontSize: 12, color: '#888', borderTop: '1px solid #eee' }}>
        rows {range.start}–{range.end} of {walk.atEnd ? walk.count : `${walk.count}+`} · anchor row {walk.anchorIndex}:{' '}
        {walk.anchor.slice(1).join(' / ') || 'root'} · computed {walk.rows.length}
        {walk.loading ? ' · loading' : ''}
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

function Tasks() {
  const [text, setText] = useState('')
  const [limit, setLimit] = useState(50)
  const filter = text ? f.and(f.eq('type', 'task'), f.containsIgnoreCase('text', text)) : f.eq('type', 'task')
  const find = useFind({ filter, limit, pageSize: 100 })
  return (
    <>
      <div style={{ display: 'flex', margin: 8 }}>
        <Search placeholder="Find: tasks whose text contains…" text={text} onChange={setText} />
      </div>
      <div style={{ padding: '0 8px 8px', color: '#888' }}>
        Tasks{text ? ` containing “${text}”` : ''}: {find.done ? find.total : `${find.total}+`}
      </div>
      <Header />
      <div style={{ flex: 1, overflow: 'auto', scrollbarGutter: 'stable', padding: '0 8px' }}>
        {find.rows.map((row) => (
          <div key={row.id} style={{ display: 'flex', alignItems: 'center', gap: 6, height: ROW }}>
            <span style={{ ...CLIP, flex: 1, minWidth: 0 }}>{row.status === 'loading' ? '…' : String(row.values?.text ?? '')}</span>
            <Cells values={row.values} />
          </div>
        ))}
        {!find.done && (
          <button onClick={() => setLimit((l) => l + 50)} disabled={find.loading} style={{ margin: 8 }}>
            More
          </button>
        )}
      </div>
    </>
  )
}
