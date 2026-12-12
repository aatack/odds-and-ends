// The store: an egdb server, read and written through egdb-client's `Egdb`
// (its cache). `loadStore` loads everything into that cache; `EgdbSink` is how
// the engine reads it (`view`) and writes it (`put`, as ops, in order); and
// `startEgdb` runs an egdb-server of the backend's own on a file.

import type { LogEntry, LogQuery } from '../shared/types'
import { spawn, type ChildProcess } from 'node:child_process'
import { existsSync } from 'node:fs'
import { resolve } from 'node:path'
import { Egdb, EgdbClient, UNDO_WINDOW_MS, type EntityRecord, type EntityView, type LinkPair, type Op, type WriteResult } from 'egdb-client'
import { inspectItem, readLog } from '../shared/history'
import { ITEM_TYPES } from './itemTypes'
import type { Inspection, Landed, LinkView } from './store'

/** Bytes per request, about: egdb-server takes requests of 2 MB at most, so `Egdb` sends a big change in several. */
const MAX_BYTES = 1_000_000

/**
 * The branch the store lives on: this id, the same in every source (each source is an egdb file of its own), made the
 * first time. egdb's branches have no names: the id is how it is found again. Other branches (data stores, forks) sit
 * beside it.
 */
export const STORE_BRANCH = '5e1d29bd-f4fb-407d-977f-71ffd751c9b5'
/** What a source made before branches had ids of their own called its branch: that branch is kept, as it is. */
const OLDER_NAME = 'workflows'

/** The store's branch: `STORE_BRANCH`, or an older source's (named `workflows`), or else made now as `STORE_BRANCH`. */
export async function storeBranch(client: EgdbClient): Promise<string> {
  const all = await client.branches()
  if (all.some((b) => b.id === STORE_BRANCH)) return STORE_BRANCH
  const older = all.find((b) => b.name === OLDER_NAME && !b.archived)
  return older?.id ?? (await client.createBranch(STORE_BRANCH, []))
}

/** Bytes an op may be at most: egdb-server takes requests of 2 MB at most, so one bigger can never land. */
const MAX_OP_BYTES = 1_900_000

/** The link groups the backend's `Egdb` holds for every item: the app's links, both ways. */
export const LOADED_GROUPS = (['comments', 'notes', 'pins', 'assignees', 'owns'] as const).flatMap((t) => [[t, 'outbound'], [t, 'inbound']] as const) satisfies readonly LinkPair[]

/** A write made while a `batch` runs: its ops and author, and what egdb answers for the write it was joined into. */
interface Put {
  ops: Op[]
  author: string
  sent: Promise<WriteResult | null>
}

/**
 * The engine's way to the store: egdb-client's `Egdb` (its cache, which shows each write at once, then the server). It
 * reads it (`view`) and writes it as ops (`put`), sent in order (`ordered`), a big one split (`maxBytes`), and what a
 * `batch` writes together (egdb's `batch`). A write that fails is sent again, after a while, until it lands; an op too
 * big for egdb on its own is left out, and said so.
 */
export class EgdbSink {
  /** Writes not landed yet, retries included. */
  private pending = new Set<Promise<unknown>>()
  /** The last write that failed, while its ops wait to go again. */
  error: string | null = null
  /** The highest seq a write of this sink has landed at. */
  private landedSeq = 0
  /** The seq the newest write so far lands at, once it has (writes go in order, so the ones before it have landed too). */
  private tail: Promise<number> = Promise.resolve(0)
  /** The batches written lately (undo's window), by their first seq: their ops, so an undo knows what it touched. */
  private recent = new Map<number, { ops: Op[]; author: string; wrote: number }>()

  /** While a `batch` runs: what it has written, so that it knows where each joined write lands. */
  private puts: Put[] | null = null
  /** While `landing` runs: where each of its writes will have landed. */
  private landings: Promise<Landed | null>[] | null = null

  constructor(
    readonly egdb: Egdb,
    private onError: (message: string) => void = (m) => console.error(m),
  ) {}

  /** The store as the engine reads it: egdb's cache, with what is written and not landed yet (a running `batch`'s too). */
  view(): EntityView {
    return this.egdb.view()
  }

  /** Writes ops as `author` at `at`: with the rest of the `batch` running, or else as a batch of its own. */
  put(ops: Op[], author: string, at: number): void {
    const kept = this.fitting(ops)
    if (!kept.length) return
    if (!this.puts) return void this.batch(() => this.put(kept, author, at))
    this.puts.push({ ops: kept, author, sent: this.send(kept, author, at) })
  }

  /**
   * Runs `fn`, writing what it wrote together (egdb's `batch`): what one author wrote in a row goes as one write (at the
   * first's time), so an undo takes it off whole. What it writes reads back at once, within it too.
   */
  batch<T>(fn: () => T): T {
    if (this.puts) return fn()
    const puts: Put[] = (this.puts = [])
    try {
      return this.egdb.batch(fn)
    } finally {
      this.puts = null
      const runs: Put[][] = []
      for (const p of puts) {
        const last = runs.at(-1)
        if (last && last[0].author === p.author) last.push(p)
        else runs.push([p])
      }
      for (const run of runs) this.landed(run)
    }
  }

  /**
   * Runs `fn` (which writes through `batch`), and answers what it answers with where its write landed in egdb: one
   * batch, which an undo can name; null when it wrote nothing, or more than one batch (another author's too).
   */
  landing<T>(fn: () => T): { value: T; landed: Promise<Landed | null> } {
    const outer = this.landings
    this.landings = []
    const mine = this.landings
    let value: T
    try {
      value = fn()
    } finally {
      this.landings = outer
    }
    const landed = Promise.all(mine).then((all) => (all.length === 1 ? all[0] : null))
    return { value, landed }
  }

  /** Sends ops to egdb as they are, as a batch of their own (or with the `batch` running); `put` is the engine's way. */
  write(ops: Op[], author: string, at: number): Promise<Landed | null> {
    const kept = this.fitting(ops)
    if (!kept.length) return Promise.resolve(null)
    if (this.puts) {
      this.put(kept, author, at)
      return this.puts.at(-1)!.sent.then(() => null)
    }
    const { landed } = this.landing(() => this.put(kept, author, at))
    return landed
  }

  /** The ops egdb can take: one too big on its own is left out, and said so. */
  private fitting(ops: Op[]): Op[] {
    return ops.filter((o) => {
      const bytes = Buffer.byteLength(JSON.stringify(o))
      if (bytes <= MAX_OP_BYTES) return true
      this.onError(`Left out an op too big for egdb (${bytes} bytes): ${JSON.stringify(o).slice(0, 200)}`)
      return false
    })
  }

  /** Where a run of one author's writes, joined into one by egdb's `batch`, lands: kept for undo, and told to `landing`. */
  private landed(run: Put[]): void {
    const ops = run.flatMap((p) => p.ops)
    // Split into several batches: no one batch is it, so an undo can't name it.
    const split = Buffer.byteLength(JSON.stringify(ops)) > MAX_BYTES
    const all = Promise.all(run.map((p) => p.sent))
    this.tail = all.then((wrote) => (this.landedSeq = Math.max(this.landedSeq, ...wrote.map((w) => w?.last_seq ?? 0))))
    const landed = all.then((wrote) => {
      const w = wrote[0]
      // Each part went as the one joined write, unless one failed and was sent again on its own.
      if (!w || w.first_seq > w.last_seq || split || wrote.some((x) => x?.first_seq !== w.first_seq)) return null
      this.remember(w.first_seq, ops, run[0].author)
      return { first: w.first_seq, last: w.last_seq, timestamp: w.timestamp }
    })
    this.pending.add(landed)
    void landed.finally(() => this.pending.delete(landed))
    this.landings?.push(landed)
  }

  private async send(ops: Op[], author: string, at: number): Promise<WriteResult | null> {
    let wait = 250
    for (;;) {
      try {
        const wrote = await this.egdb.write(ops, { author, timestamp: at })
        this.error = null
        return wrote
      } catch (e) {
        this.error = `Could not write to egdb: ${(e as Error).message}`
        this.onError(this.error)
        await new Promise((r) => setTimeout(r, wait))
        wait = Math.min(wait * 2, 10_000)
      }
    }
  }

  /**
   * Where the branch stands now, as far as this backend knows (what it has written, and what the feed has brought), and
   * where it will stand once what it has written so far has landed: what comes after is newer than now.
   */
  position(): { seq: number; landed: Promise<number> } {
    const seq = () => Math.max(this.landedSeq, this.egdb.store.get(this.egdb.headAtom) ?? 0)
    return { seq: seq(), landed: this.tail.then(seq, seq) }
  }

  async flush(): Promise<void> {
    while (this.pending.size) await Promise.allSettled([...this.pending])
  }

  /** Keeps a batch's ops for undo's window, and forgets those older. */
  private remember(first: number, ops: Op[], author: string): void {
    const now = Date.now()
    for (const [seq, b] of this.recent) if (now - b.wrote > UNDO_WINDOW_MS) this.recent.delete(seq)
    this.recent.set(first, { ops: [...ops], author, wrote: now })
  }

  /**
   * Takes `author`'s newest batch off egdb, if it is the one starting at `seq` (egdb refuses otherwise, and when it is
   * older than its undo window), and reads each entity it touched into the cache again. Answers the seqs it took off;
   * null: nothing to undo. Only a batch written since the backend started can be: its ops say what it touched.
   */
  async undo(author: string, seq: number): Promise<[number, number] | null> {
    await this.flush()
    const batch = this.recent.get(seq)
    if (!batch || batch.author !== author) throw new Error('That change was not written by this backend lately, so it cannot be undone here.')
    const { client, branch } = this.egdb
    const outcome = await client.undo(branch, author, seq)
    if (!outcome) return null
    this.recent.delete(seq)
    const ids = [...new Set(batch.ops.flatMap((o) => ('set' in o ? [o.set.entity] : [o.link.source, o.link.destination])))]
    // egdb's cache reads them again, as egdb now holds them, with who made each.
    await this.egdb.load(ids, LOADED_GROUPS, { force: true })
    await this.egdb.loadSetBy({ keys: ['type'], entities: ids })
    return outcome.removed
  }

  async log(query: LogQuery): Promise<LogEntry[]> {
    // What was written just now is in it.
    await this.flush()
    return readLog(this.egdb, query)
  }

  async inspect(id: string): Promise<Inspection> {
    // What was written just now is in it.
    await this.flush()
    return inspectItem(this.egdb, id)
  }
}


/**
 * The store, loaded from egdb into the backend's `Egdb`: every entity with a type, with its links (`LOADED_GROUPS`) and
 * who made it, and each item type's `owns` links (the scripts a type owns). A source written by an earlier build (its
 * items' params in one value) is refused: start a new one.
 */
export async function loadStore(client: EgdbClient, onError?: (message: string) => void): Promise<{ sink: EgdbSink }> {
  const branch = await storeBranch(client)
  // egdb's cache, in the backend: everything is loaded into it now, and every write goes through it.
  const egdb = new Egdb({ client, branch, author: 'system', ordered: true, readBack: false, maxBytes: MAX_BYTES, onError: (e) => onError?.(`egdb: ${(e as Error)?.message ?? e}`) })
  const itemIds = await egdb.loadAll({ not_null: { key: 'type' } }, LOADED_GROUPS)
  const view = egdb.view()
  const types = new Set<string>(ITEM_TYPES.map((t) => t.type))
  for (const id of itemIds) {
    const x = view.get(id)?.values ?? {}
    if ('params' in x && 'created_by' in x) throw new Error('This source was made by an earlier build of the app, which kept items differently: start a new source.')
    types.add(String(x.type))
  }
  const sink = new EgdbSink(egdb, onError)
  // Who made each item, and when (who set its `type`), into the cache (`set`), where the shared model reads it.
  await egdb.loadSetBy({ keys: ['type'] })
  // The scripts each item type owns (`typeScripts`): a type's name is an entity with no values, so loadAll misses it.
  await egdb.load([...types], [['owns', 'outbound']])
  return { sink }
}

/** Where to find an egdb-server binary: EGDB_SERVER, else the repository's release build, else the PATH. */
export function egdbServerPath(): string {
  if (process.env.EGDB_SERVER) return process.env.EGDB_SERVER
  // From src/engine (tsx) or out/main (the build): the repository's egdb is a few folders up.
  for (const up of ['../../../../egdb', '../../../egdb', '../../egdb']) {
    const built = resolve(__dirname, up, 'target/release/egdb-server')
    if (existsSync(built)) return built
  }
  return 'egdb-server'
}

export interface EgdbProcess {
  url: string
  child: ChildProcess
  stop: () => void
}

/** Runs an egdb-server on `file`, on a free loopback port, behind a token, and answers once it listens. */
export function startEgdb(file: string, token: string, bin = egdbServerPath()): Promise<EgdbProcess> {
  return new Promise((done, fail) => {
    const child = spawn(bin, [file, '--addr', '127.0.0.1:0'], { env: { ...process.env, EGDB_TOKEN: token }, stdio: ['ignore', 'pipe', 'pipe'] })
    let out = ''
    let err = ''
    const timer = setTimeout(() => fail(new Error(`egdb-server did not start: ${err || out}`)), 15_000)
    child.on('error', (e) => {
      clearTimeout(timer)
      fail(new Error(`Could not run ${bin}: ${e.message}. Build it with \`npm run egdb:build\`, or set EGDB_SERVER.`))
    })
    child.on('exit', (code) => {
      clearTimeout(timer)
      fail(new Error(`egdb-server stopped (${code}): ${err.trim() || out.trim()}`))
    })
    child.stderr.setEncoding('utf8').on('data', (c: string) => (err += c))
    child.stdout.setEncoding('utf8').on('data', (c: string) => {
      out += c
      const m = /listening on (http:\/\/[^\s]+)/.exec(out)
      if (!m) return
      clearTimeout(timer)
      done({ url: m[1], child, stop: () => child.kill('SIGINT') })
    })
  })
}

/** An egdb-server on `file`, and the store in it. */
export async function openStore(file: string, token: string, onError?: (message: string) => void) {
  const egdb = await startEgdb(file, token)
  const client = new EgdbClient({ url: egdb.url, token })
  try {
    const { sink } = await loadStore(client, onError)
    // egdb's cache follows the change feed: what is written elsewhere reaches it too (a new entity, whole).
    const unfollow = sink.egdb.follow({ loadNew: LOADED_GROUPS })
    const stop = egdb.stop
    return { sink, client, egdb: { ...egdb, stop: () => (unfollow(), stop()) } }
  } catch (e) {
    egdb.stop()
    throw e
  }
}
