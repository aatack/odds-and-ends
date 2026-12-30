// What the demo measures of the client: its requests, and what each half reads from the cache to render.

import { type Egdb, type EntityId, type EntityRecord, type EntityView } from 'egdb-client'
import { atom } from 'jotai/vanilla'
import { useRef, useSyncExternalStore, type ReactNode } from 'react'

// --- requests ----------------------------------------------------------------

export interface RequestStats {
  sent: number
  inFlight: number
  failed: number
  /** Bytes of response bodies, after decompression. */
  bytes: number
  /** How long the last request to finish took, in ms, with the simulated delay. */
  lastMs: number | null
  /** Requests sent, by the first part of their path. */
  byEndpoint: Readonly<Record<string, number>>
}

let requests: RequestStats = { sent: 0, inFlight: 0, failed: 0, bytes: 0, lastMs: null, byEndpoint: {} }
const listeners = new Set<() => void>()

function update(change: Partial<RequestStats>) {
  requests = { ...requests, ...change }
  for (const listener of listeners) listener()
}

function subscribe(listener: () => void) {
  listeners.add(listener)
  return () => void listeners.delete(listener)
}

export const useRequestStats = () => useSyncExternalStore(subscribe, () => requests)

/** `fetcher`, counting its requests. `base` is the API's path, left out of the endpoints' names. */
export function countRequests(fetcher: typeof fetch, base: string): typeof fetch {
  return async (input, init) => {
    const url = input instanceof Request ? input.url : String(input)
    const endpoint = url.slice(url.indexOf(base) + base.length).split(/[/?]/)[1] || '/'
    update({
      sent: requests.sent + 1,
      inFlight: requests.inFlight + 1,
      byEndpoint: { ...requests.byEndpoint, [endpoint]: (requests.byEndpoint[endpoint] ?? 0) + 1 },
    })
    const start = performance.now()
    let bytes = 0
    let ok = false
    try {
      const response = await fetcher(input, init)
      const body = await response.arrayBuffer()
      bytes = body.byteLength
      ok = response.ok
      return new Response(bytes > 0 ? body : null, response)
    } finally {
      update({
        inFlight: requests.inFlight - 1,
        failed: requests.failed + (ok ? 0 : 1),
        bytes: requests.bytes + bytes,
        lastMs: performance.now() - start,
      })
    }
  }
}

// --- reads -------------------------------------------------------------------

/** Counts the entities looked up in the cache through one half's `Egdb`. */
export class Reads {
  lookups = 0
  /** What the cache had for each; `undefined` for nothing. */
  readonly records = new Map<EntityId, EntityRecord | undefined>()
  /** The entities whose links were asked for, but lacked those that `lacksLinks` checks. */
  readonly lacking = new Set<EntityId>()

  /** `lacksLinks` says whether links that the half follows are not loaded for an entity. */
  constructor(private readonly lacksLinks: (record: EntityRecord) => boolean = () => false) {}

  reset() {
    this.lookups = 0
    this.records.clear()
    this.lacking.clear()
  }

  view(view: EntityView): EntityView {
    return {
      get: (id) => {
        this.lookups++
        const record = view.get(id)
        this.records.set(id, record)
        if (!record || !this.lacksLinks(record)) return record
        // Many entities are read only for their values: note those whose links are too.
        const { lacking } = this
        return {
          ...record,
          get links() {
            lacking.add(id)
            return record.links
          },
        }
      },
    }
  }
}

/**
 * The same `egdb`, with what the hooks read while rendering counted in `reads`: the
 * cache's view, and `findLoaded`. All else, including the loads that effects
 * start, goes to `egdb` itself and is not counted.
 */
export function countReads(egdb: Egdb, reads: Reads): Egdb {
  const viewAtom = atom((get) => reads.view(get(egdb.viewAtom)))
  const counted: Egdb = new Proxy(egdb, {
    get(target, key) {
      if (key === 'viewAtom') return viewAtom
      if (key === 'view') return () => reads.view(target.view())
      const value: unknown = Reflect.get(target, key, target)
      if (typeof value !== 'function') return value
      return value.bind(key === 'findLoaded' ? counted : target)
    },
  })
  return counted
}

export interface RenderStats {
  renders: number
  /** Of the last render that read the cache: many only reuse the rows of the one before. */
  entities: number
  /** Those of `entities` whose values were in the cache. */
  cached: number
  /** Those whose children were asked for, but were not in the cache. */
  childless: number
  lookups: number
  ms: number
}

/**
 * Measures the hooks called between `start` and `stop` in one render.
 * `folded` are entities whose children are not needed.
 */
export function useRenderStats(reads: Reads, folded?: ReadonlySet<EntityId>) {
  const stats = useRef<RenderStats>({ renders: 0, entities: 0, cached: 0, childless: 0, lookups: 0, ms: 0 })
  return {
    start() {
      reads.reset()
      return performance.now()
    },
    stop(started: number): RenderStats {
      const renders = stats.current.renders + 1
      if (reads.lookups === 0) return (stats.current = { ...stats.current, renders })
      const ms = performance.now() - started
      stats.current = {
        renders,
        entities: reads.records.size,
        cached: [...reads.records.values()].filter((record) => record?.values).length,
        childless: [...reads.lacking].filter((id) => !folded?.has(id)).length,
        lookups: reads.lookups,
        ms,
      }
      return stats.current
    },
  }
}

// --- drawing -----------------------------------------------------------------

export function StatBar({ children }: { children: ReactNode }) {
  return (
    <div style={{ display: 'flex', alignItems: 'baseline', flexWrap: 'wrap', gap: '2px 16px', fontSize: 12, whiteSpace: 'nowrap', fontVariantNumeric: 'tabular-nums' }}>
      {children}
    </div>
  )
}

export function Stat({ label, title, children }: { label: string; title?: string; children: ReactNode }) {
  return (
    <span title={title} data-stat={label}>
      <span style={{ color: '#888' }}>{label}</span> <span>{children}</span>
    </span>
  )
}

/** How far the walk's scan has got: how much of what it read was loaded, and what it still waits for. */
export function ScanStatItems({ stats }: { stats: RenderStats }) {
  // Rounded down, so that 100% means all of them.
  const percent = stats.entities > 0 ? Math.floor((100 * stats.cached) / stats.entities) : 100
  const toLoad = stats.entities - stats.cached + stats.childless
  return (
    <>
      <Stat label="In cache" title="Of the entities read, those already loaded. What loads can lead to more entities to read, so this can go down">
        {stats.cached.toLocaleString()} ({percent}%)
      </Stat>
      <Stat
        label="Still to load"
        title={`${(stats.entities - stats.cached).toLocaleString()} entities read but not in the cache, and ${stats.childless.toLocaleString()} lists reached whose children are not. At 0, the scan for the rows on screen is finished. It is not the number of entities left: each list can hold many more`}
      >
        {toLoad.toLocaleString()}
      </Stat>
    </>
  )
}

/** The stats that both halves show of their last render. */
export function RenderStatItems({ stats }: { stats: RenderStats }) {
  return (
    <>
      <Stat label="Entities read" title={`Different entities read from the cache by the last render that read any (${stats.lookups.toLocaleString()} lookups)`}>
        {stats.entities.toLocaleString()}
      </Stat>
      <Stat label="Calculated in" title="Time in the hook, in the last render that read the cache">{stats.ms.toFixed(1)} ms</Stat>
      <Stat label="Renders" title="Renders of this half since the page loaded; many reuse rows already calculated">{stats.renders.toLocaleString()}</Stat>
    </>
  )
}
