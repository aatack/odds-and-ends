// What the app shows of the backend's overview (who is signed in, the bots and people, and what only the backend's
// memory holds), kept here rather than asked for each time it is drawn, as the backend last said it. A view draws
// whatever is here at once, and the backend is asked in the background: after a change it says, and every change made
// here. On the phone (a browser) it is also kept in local storage, so the app opens onto what it last showed. The lists
// and an item's details are not here: they are read from the window's egdb (state/items.ts, state/detail.ts), where
// a change made here shows at once.
//
// Changes made here go in the outbox (`withOptimism`, on api()'s calls): the call answered at once, and sent to the
// backend in order behind. One the backend refuses is taken off, and says why (`onError`). One that
// can't reach it (offline, or the backend restarting) is sent again until it lands, kept across
// reloads on the phone; what it adds carries an id chosen here, so sending it twice adds it once. Most are sent as
// egdb ops through the window's egdb (`writeVia`, `state/ops.ts`), so they are on its undo stack.

import type { BackendOverview, WorkflowsAPI } from '../../../shared/types'
import { isOffline } from '../transport'

export interface Shown {
  overview: BackendOverview | null
  /** Changes made here the backend has not taken yet. */
  unsent: number
  /** The last try to send them could not reach the backend. */
  offline: boolean
  /** Who may hold items (people, bots, scripts with tasks), as the window last read them from egdb (`setHolders`). */
  holders?: ReadonlySet<string>
}

/** A change made here, as sent: a call of WorkflowsAPI's, by name. */
export interface Write {
  method: string
  args: unknown[]
}

const EMPTY_OVERVIEW: BackendOverview = { me: { id: '', name: '' } }
/** Where it is kept, in a browser. */
const KEEP_KEY = 'workflows.cache'
const OUTBOX_KEY = 'workflows.outbox'
/** Waits between tries to send, once the backend can't be reached. */
const RETRY_MS = [1000, 2000, 5000, 10_000]

export class Cache {
  /** What the backend last said. */
  private server: Omit<Shown, 'unsent' | 'offline'> = { overview: null }
  /** Changes made here: sent in order; each kept until a refresh begun after it landed has landed. */
  private outbox: { write: Write; settled: number | null }[] = []
  private sending = false
  private offline = false
  private tries = 0
  private retryTimer: ReturnType<typeof setTimeout> | null = null
  private holders: ReadonlySet<string> = new Set()
  private shown: Shown = { ...this.server, unsent: 0, offline: false }
  private listeners = new Set<() => void>()
  private errorListeners = new Set<(message: string) => void>()
  /** Every fetch is numbered; `landed` is the number of the last full refresh to land. */
  private seq = 0
  private landed = 0
  private running: Promise<void> | null = null
  private again = false
  private user: string | null = null
  private keepTimer: ReturnType<typeof setTimeout> | null = null
  /**
   * Sends a write another way (the window's egdb, as ops: `state/ops.ts`), given what was shown before it; false: as
   * the backend's own call. Set by the App while its egdb is there.
   */
  writeVia: ((w: Write, before: Shown) => Promise<boolean>) | null = null

  constructor(
    private api: () => WorkflowsAPI,
    /** Kept across reloads (the phone): local storage. */
    private keep: Storage | null,
  ) {}

  // ---- reading ----

  subscribe = (fn: () => void): (() => void) => {
    this.listeners.add(fn)
    return () => this.listeners.delete(fn)
  }
  get = (): Shown => this.shown
  overview = (): BackendOverview => this.shown.overview ?? EMPTY_OVERVIEW
  /** What went wrong with a change made here, once the backend refused it. */
  onError = (fn: (message: string) => void): (() => void) => {
    this.errorListeners.add(fn)
    return () => this.errorListeners.delete(fn)
  }

  /** Who may hold items, as the window reads them from egdb: what the outbox's changes check who they name against. Draws nothing. */
  setHolders(ids: Iterable<string>): void {
    this.holders = new Set(ids)
    this.shown = { ...this.shown, holders: this.holders }
  }
  private emit(): void {
    this.shown = { ...this.server, unsent: this.outbox.filter((o) => o.settled === null).length, offline: this.offline, holders: this.holders }
    for (const fn of this.listeners) fn()
    this.scheduleKeep()
  }

  // ---- who, and what is on screen ----

  /** The person signed in: what was kept for them is shown until the backend answers, and what they had not sent is sent. */
  setUser(user: string | null): void {
    if (user === this.user) return
    this.user = user
    this.server = { overview: null }
    this.outbox = []
    if (user && this.keep) {
      try {
        const kept = JSON.parse(this.keep.getItem(KEEP_KEY) ?? 'null') as ({ user: string } & Shown) | null
        if (kept?.user === user) this.server = { overview: kept.overview }
        const unsent = JSON.parse(this.keep.getItem(OUTBOX_KEY) ?? 'null') as { user: string; writes: Write[] } | null
        if (unsent?.user === user) this.outbox = unsent.writes.map((write) => ({ write, settled: null }))
      } catch {
        // Nothing usable kept.
      }
    }
    this.emit()
    void this.send()
  }

  // ---- asking the backend ----

  /** The overview, afresh; asked again once more if something changes meanwhile. */
  refresh = (): Promise<void> => {
    // A refresh is a sign the backend is there: what waits to be sent goes now.
    if (this.offline) this.retryNow()
    if (this.running) {
      this.again = true
      return this.running
    }
    this.running = this.run().finally(() => (this.running = null))
    return this.running
  }

  private async run(): Promise<void> {
    try {
      do {
        this.again = false
        const n = ++this.seq
        const overview = await this.api().overview()
        this.server = { ...this.server, overview }
        this.landed = n
        this.outbox = this.outbox.filter((o) => o.settled === null || o.settled >= this.landed)
        this.emit()
      } while (this.again)
    } catch {
      // Offline, or the backend is restarting: what is here stays shown, and the next change asks again.
    }
  }

  private scheduleKeep(): void {
    if (!this.keep || !this.user || this.keepTimer) return
    this.keepTimer = setTimeout(() => {
      this.keepTimer = null
      if (!this.keep || !this.user) return
      try {
        // What is not sent yet first: it is what matters.
        this.keep.setItem(OUTBOX_KEY, JSON.stringify({ user: this.user, writes: this.outbox.filter((o) => o.settled === null).map((o) => o.write) }))
        if (!this.server.overview) return
        this.keep.setItem(KEEP_KEY, JSON.stringify({ user: this.user, overview: this.server.overview }))
      } catch {
        // Full: it is only a head start.
      }
    }, 500)
  }

  // ---- changes made here ----

  /** Sends the write after any before it. */
  write(write: Write): void {
    this.outbox.push({ write, settled: null })
    this.emit()
    void this.send()
  }

  /** Sends what waits, in order, one at a time. */
  private async send(): Promise<void> {
    if (this.sending || !this.user) return
    this.sending = true
    let any = false
    try {
      for (let o = this.outbox.find((x) => x.settled === null); o; o = this.outbox.find((x) => x.settled === null)) {
        const call = (this.api() as unknown as Record<string, (...a: unknown[]) => Promise<unknown>>)[o.write.method]
        try {
          if (!(this.writeVia && (await this.writeVia(o.write, this.get())))) await call(...o.write.args)
          any = true
          o.settled = this.seq
          this.offline = false
          this.tries = 0
        } catch (e) {
          if (isOffline(e) || (e as { kind?: string }).kind === 'network') {
            // Kept, and tried again in a while (or as soon as the backend is heard from).
            this.offline = true
            this.emit()
            this.retryTimer ??= setTimeout(() => this.retryNow(), RETRY_MS[Math.min(this.tries++, RETRY_MS.length - 1)])
            return
          }
          this.outbox = this.outbox.filter((x) => x !== o)
          const message = (e as Error).message.replace(/^Error invoking remote method '\w+': (Error: )?/, '')
          for (const fn of this.errorListeners) fn(describe(o.write, message))
        }
        this.emit()
      }
    } finally {
      this.sending = false
    }
    if (any) void this.refresh()
  }

  private retryNow(): void {
    if (this.retryTimer) clearTimeout(this.retryTimer)
    this.retryTimer = null
    void this.send()
  }

  /** The person signed in, as the overview says (the kept one, before the backend answers). */
  me(): string {
    return this.server.overview?.me.id || this.user || ''
  }

}

/** What a refused change says: which it was (a message, its text) and why. */
function describe(w: Write, why: string): string {
  if (w.method === 'send' && typeof w.args[2] === 'string' && w.args[2]) return `Not sent (“${w.args[2]}”): ${why}`
  return why
}

/** A new id, in a secure context or not (the phone over plain http has no randomUUID). */
export const uuid = (): string =>
  typeof crypto.randomUUID === 'function'
    ? crypto.randomUUID()
    : '10000000-1000-4000-8000-100000000000'.replace(/[018]/g, (c) => (Number(c) ^ (crypto.getRandomValues(new Uint8Array(1))[0] & (15 >> (Number(c) / 4)))).toString(16))

/** The calls that go through the outbox: answered at once, sent behind. */
const OUTBOX = ['send', 'create', 'drop', 'assign', 'setOwner', 'rename', 'setValue', 'pin'] as const

/**
 * WorkflowsAPI with its common changes answered at once and sent behind (through `cache`'s outbox): sending in a chat,
 * making a topic, dropping, assigning, owning, renaming, picking a view, pinning. Each answers at once
 * (`create` with the id it will have); what the backend refuses comes back through `cache.onError`. Everything else
 * is as it was.
 */
export function withOptimism(api: WorkflowsAPI, cache: Cache): WorkflowsAPI {
  const queued = Object.fromEntries(
    OUTBOX.map((method) => [
      method,
      async (...args: unknown[]) => {
        // What it adds has an id chosen here, so sending it again adds nothing.
        if (method === 'send' && !args[3]) args = [args[0], args[1], args[2], uuid()]
        if (method === 'create' && !args[2]) args = [args[0], args[1] ?? null, uuid()]
        cache.write({ method, args })
        if (method === 'create') return args[2]
      },
    ]),
  )
  return {
    ...api,
    ...(queued as unknown as Partial<WorkflowsAPI>),
    setUser: (u) => {
      api.setUser(u)
      cache.setUser(u)
    },
  }
}
