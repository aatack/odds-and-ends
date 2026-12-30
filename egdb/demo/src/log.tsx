// The log of calls to the backend: what each asked for, what came back, and how long it took.

import type { EgdbClient, Filter, FindOptions, FindPage, LinkGroup, LinkPair, Op, Path, Values, WalkPage, WalkRequest, WriteBatch, WriteResult } from 'egdb-client'
import { useState, useSyncExternalStore } from 'react'
import { measureDelay } from './delay'

export interface Call {
  id: number
  at: Date
  endpoint: string
  asked: string
  /** `undefined` until it comes back. */
  answer?: string
  failed?: boolean
  /** From sending it to having its answer read. */
  ms?: number
  /** How much of `ms` was the simulated delay. */
  delayMs?: number
}

/** The most calls kept. */
const KEPT = 500

/** Newest first. */
let calls: readonly Call[] = []
let made = 0
const listeners = new Set<() => void>()

function setCalls(next: readonly Call[]) {
  calls = next
  for (const listener of listeners) listener()
}

function subscribe(listener: () => void) {
  listeners.add(listener)
  return () => void listeners.delete(listener)
}

// --- summaries ---------------------------------------------------------------

const count = (n: number, one: string, many = `${one}s`) => `${n.toLocaleString()} ${n === 1 ? one : many}`

function some(ids: readonly string[]): string {
  return ids.length <= 3 ? ids.join(', ') : `${ids.slice(0, 3).join(', ')}, …`
}

function describeFilter(filter: Filter): string {
  if ('and' in filter) return filter.and.map(describeFilter).join(' and ')
  if ('or' in filter) return `(${filter.or.map(describeFilter).join(' or ')})`
  if ('eq' in filter) return `${filter.eq.key} = ${String(filter.eq.value)}`
  if ('contains_ignore_case' in filter) return `${filter.contains_ignore_case.key} contains "${filter.contains_ignore_case.value}"`
  return JSON.stringify(filter)
}

function describeOp(o: Op): string {
  return 'set' in o ? `set ${o.set.key} on ${o.set.entity}` : `link ${o.link.source} → ${o.link.destination}`
}

interface Summary {
  asked(...args: never[]): string
  answer(result: never): string
}

/** By client method, which has its endpoint's name. The first argument is the branch, except where there is none. */
const SUMMARIES: Record<string, Summary> = {
  walk: {
    asked: (_: string, { start, include, collapsed, options }: WalkRequest) =>
      [
        `${count(options?.steps ?? 0, 'entity', 'entities')} ${options?.direction === 'backward' ? 'before' : 'from'} ${(start as Path).join(' / ')}`,
        include && describeFilter(include),
        collapsed?.length && `${count(collapsed.length, 'folded row')} skipped`,
      ]
        .filter(Boolean)
        .join('; '),
    answer: (page: WalkPage) =>
      `${count(page.paths.length, 'path')}, ${count(Object.keys(page.cache.nodes).length, 'entity', 'entities')}${page.next ? '; more to walk' : '; reached the end'}`,
  },
  values: {
    asked: (_: string, ids: string[]) => `Values of ${count(ids.length, 'entity', 'entities')}: ${some(ids)}`,
    answer: (values: Record<string, Values>) => count(Object.keys(values).length, 'entity', 'entities'),
  },
  links: {
    asked: (_: string, ids: string[], groups: LinkPair[]) =>
      `${groups.map((g) => g.join(' ')).join(', ')} links of ${count(ids.length, 'entity', 'entities')}: ${some(ids)}`,
    answer: (links: Record<string, LinkGroup[]>) =>
      `${count(Object.values(links).flat().reduce((n, group) => n + group.links.length, 0), 'link')} of ${count(Object.keys(links).length, 'entity', 'entities')}`,
  },
  find: {
    asked: (_: string, filter: Filter, options?: FindOptions) =>
      `${describeFilter(filter)}; ${options?.cursor ? 'next' : 'first'} ${(options?.limit ?? 0).toLocaleString()}`,
    answer: (page: FindPage) => `${count(page.rows.length, 'item')}, ${page.scanned.toLocaleString()} scanned${page.next ? '; more to find' : '; no more'}`,
  },
  write: {
    asked: ({ ops }: WriteBatch) => `${count(ops.length, 'op')}: ${some(ops.map(describeOp))}`,
    answer: (r: WriteResult) => `Saved ${count(r.last_seq - r.first_seq + 1, 'event')}`,
  },
  undo: {
    asked: () => 'The newest batch',
    answer: (r: { events: number } | null) => (r ? `${count(r.events, 'event')} removed` : 'Nothing to undo'),
  },
  branches: { asked: () => 'All branches', answer: (all: unknown[]) => count(all.length, 'branch', 'branches') },
}

/** `client`, with each call to the backend logged. */
export function logCalls(client: EgdbClient): EgdbClient {
  return new Proxy(client, {
    get(target, key) {
      const value: unknown = Reflect.get(target, key, target)
      if (typeof value !== 'function') return value
      const run = value.bind(target) as (...args: unknown[]) => Promise<unknown>
      const summary = SUMMARIES[String(key)] ?? { asked: () => '', answer: () => 'Done' }
      return async (...args: unknown[]) => {
        const id = ++made
        setCalls([{ id, at: new Date(), endpoint: String(key), asked: summary.asked(...(args as never[])) }, ...calls].slice(0, KEPT))
        const start = performance.now()
        const { result: running, delay } = measureDelay(() => run(...args))
        const finish = (patch: Partial<Call>) => {
          const ms = performance.now() - start
          setCalls(calls.map((call) => (call.id === id ? { ...call, ...patch, ms, delayMs: delay() } : call)))
        }
        try {
          const result = await running
          finish({ answer: summary.answer(result as never) })
          return result
        } catch (error) {
          finish({ answer: error instanceof Error ? error.message : String(error), failed: true })
          throw error
        }
      }
    },
  })
}

// --- the panel ---------------------------------------------------------------

const time = (ms: number) => `${ms.toFixed(ms < 10 ? 1 : 0)} ms`

const OPEN = 'egdb-demo.log-open'

export function LogPanel() {
  const all = useSyncExternalStore(subscribe, () => calls)
  const [open, setOpen] = useState(() => localStorage.getItem(OPEN) !== 'false')
  const toggle = () => {
    localStorage.setItem(OPEN, String(!open))
    setOpen(!open)
  }
  const border = { borderLeft: '1px solid #eee', boxSizing: 'border-box' } as const
  if (!open) {
    return (
      <button onClick={toggle} title="Show the calls to the backend" style={{ ...border, width: 28, padding: '8px 0', background: 'none', borderWidth: '0 0 0 1px', writingMode: 'vertical-rl', textAlign: 'left', color: '#666', cursor: 'pointer' }}>
        ◂ Backend calls
      </button>
    )
  }
  return (
    <div data-log style={{ ...border, width: 320, display: 'flex', flexDirection: 'column', minHeight: 0, fontSize: 12 }}>
      <div style={{ display: 'flex', alignItems: 'center', gap: 6, padding: 8, height: 30, borderBottom: '1px solid #eee' }}>
        <span style={{ flex: 1 }} title={`Newest first; the last ${KEPT} are kept`}>Backend calls</span>
        <button onClick={() => setCalls([])}>Clear</button>
        <button onClick={toggle}>Collapse ▸</button>
      </div>
      <div style={{ flex: 1, overflow: 'auto' }}>
        {all.map((call) => (
          <div key={call.id} data-call={call.endpoint} style={{ padding: '4px 8px', borderBottom: '1px solid #f4f4f4', overflowWrap: 'anywhere' }}>
            <div style={{ display: 'flex', gap: 6, fontVariantNumeric: 'tabular-nums' }}>
              <b style={{ flex: 1 }}>{call.endpoint}</b>
              <span style={{ color: '#888' }}>{call.at.toLocaleTimeString([], { hour12: false })}</span>
              <span title="In total: from sending it to having its answer read" style={{ minWidth: 56, textAlign: 'right' }}>
                {call.ms === undefined ? '…' : time(call.ms)}
              </span>
            </div>
            {call.ms !== undefined && call.delayMs !== undefined && (
              <div data-split title="Work: the server, the real network and reading the answer. Delay: the simulated round trip, as long as it really took." style={{ color: '#888', textAlign: 'right', fontVariantNumeric: 'tabular-nums' }}>
                {time(call.ms - call.delayMs)} work + {time(call.delayMs)} delay
              </div>
            )}
            <div style={{ color: '#666' }}>{call.asked}</div>
            <div style={{ color: call.failed ? '#b00020' : '#292929' }}>{call.answer === undefined ? 'waiting' : `→ ${call.answer}`}</div>
          </div>
        ))}
      </div>
    </div>
  )
}
