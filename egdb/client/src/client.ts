// A thin typed client over the egdb HTTP API: one method per endpoint.
// No caching and no state. The React layer builds on it; it is also usable on
// its own (in Node, a worker, or a script).

import type {
  BranchId,
  BranchInfo,
  Direction,
  EntityId,
  ErrorKind,
  EventPage,
  FindPage,
  FindQuery,
  Link,
  LinkChange,
  LinkEventsQuery,
  LinkGroup,
  LinkPair,
  ParentRef,
  ProveRequest,
  Scope,
  UndoOutcome,
  ValueChange,
  ValueEventsQuery,
  Values,
  WalkRequest,
  WalkResult,
  WriteBatch,
  WriteResult,
} from './types.js'

export interface ClientOptions {
  /** The server's base URL, for example `http://127.0.0.1:7878` or `/api`. */
  url: string
  /** Sent as `Authorization: Bearer <token>` when set. */
  token?: string
  /** A `fetch` to use in place of the global one. */
  fetch?: typeof fetch
}

/** An error the server returned, or a failure to reach it (`kind: 'network'`). */
export class EgdbError extends Error {
  constructor(
    readonly kind: ErrorKind | 'network',
    message: string,
    readonly status?: number,
  ) {
    super(message)
    this.name = 'EgdbError'
  }
}

export class EgdbClient {
  readonly url: string
  private readonly token?: string
  private readonly fetcher: typeof fetch

  constructor(options: ClientOptions) {
    this.url = options.url.replace(/\/+$/, '')
    this.token = options.token
    this.fetcher = options.fetch ?? ((...args) => globalThis.fetch(...args))
  }

  private async call<T>(method: 'GET' | 'POST', path: string, body?: unknown): Promise<T> {
    const headers: Record<string, string> = {}
    if (body !== undefined) headers['content-type'] = 'application/json'
    if (this.token) headers.authorization = `Bearer ${this.token}`
    let response: Response
    try {
      response = await this.fetcher(`${this.url}${path}`, {
        method,
        headers,
        body: body === undefined ? undefined : JSON.stringify(body),
      })
    } catch (error) {
      throw new EgdbError('network', error instanceof Error ? error.message : String(error))
    }
    const text = await response.text()
    const json = text ? JSON.parse(text) : null
    if (!response.ok) {
      throw new EgdbError(json?.error ?? 'internal', json?.message ?? response.statusText, response.status)
    }
    return json as T
  }

  health(): Promise<{ ok: boolean }> {
    return this.call('GET', '/health')
  }

  // --- writes ---------------------------------------------------------------

  write(batch: WriteBatch): Promise<WriteResult> {
    return this.call('POST', '/write', batch)
  }

  /**
   * Undo the author's newest batch on the branch; `null` when there is none.
   * With `seq`, only when that batch starts at `seq` (refused otherwise).
   */
  undo(branch: BranchId, author: string, seq?: number): Promise<UndoOutcome | null> {
    return this.call('POST', '/undo', seq === undefined ? { branch, author } : { branch, author, seq })
  }

  // --- reads ----------------------------------------------------------------

  /** Value events, the first of the two reads everything is built on: a page at a time. */
  async valueEvents(scope: ScopeArg, query: ValueEventsQuery): Promise<EventPage<ValueChange>> {
    const page = await this.call<EventPage<Omit<ValueChange, 'kind'>>>('POST', '/value_events', { ...scopeOf(scope), ...query })
    return { ...page, events: page.events.map((e) => ({ kind: 'value', ...e })) }
  }

  /** Link events, the second: a page at a time. */
  async linkEvents(scope: ScopeArg, query: LinkEventsQuery): Promise<EventPage<LinkChange>> {
    const page = await this.call<EventPage<Omit<LinkChange, 'kind'>>>('POST', '/link_events', { ...scopeOf(scope), ...query })
    return { ...page, events: page.events.map((e) => ({ kind: 'link', ...e })) }
  }

  values(scope: ScopeArg, entities: readonly EntityId[], keys?: readonly string[]): Promise<Record<EntityId, Values>> {
    return this.call('POST', '/values', { ...scopeOf(scope), entities, ...(keys && { keys }) })
  }

  /** Live links of each entity in one direction, by link type. */
  linksByType(
    scope: ScopeArg,
    entities: readonly EntityId[],
    direction: Direction,
    linkTypes?: readonly string[],
  ): Promise<Record<EntityId, Record<string, Link[]>>> {
    return this.call('POST', '/links', { ...scopeOf(scope), entities, direction, ...(linkTypes && { link_types: linkTypes }) })
  }

  /** Live links of each entity, in the asked-for groups: one read per direction. */
  async links(scope: ScopeArg, entities: readonly EntityId[], groups: readonly LinkPair[]): Promise<Record<EntityId, LinkGroup[]>> {
    const out: Record<EntityId, LinkGroup[]> = Object.fromEntries(entities.map((e) => [e, []]))
    for (const direction of ['outbound', 'inbound'] as const) {
      const types = [...new Set(groups.filter((g) => g[1] === direction).map((g) => g[0]))]
      if (types.length === 0) continue
      const got = await this.linksByType(scope, entities, direction, types)
      for (const e of entities) {
        for (const t of types) out[e]!.push({ link_type: t, direction, links: got[e]?.[t] ?? [] })
      }
    }
    return out
  }

  find(scope: ScopeArg, query: FindQuery, after: EntityId | null | undefined, limit: number): Promise<FindPage> {
    return this.call('POST', '/find', { ...scopeOf(scope), ...query, ...(after && { after }), limit })
  }

  walk(scope: ScopeArg, request: WalkRequest): Promise<WalkResult> {
    return this.call('POST', '/walk', { ...scopeOf(scope), ...request })
  }

  /** A shortest path from `start` to `target` along the rules, or null. */
  async prove(scope: ScopeArg, request: ProveRequest): Promise<EntityId[] | null> {
    return (await this.call<{ path: EntityId[] | null }>('POST', '/prove', { ...scopeOf(scope), ...request })).path
  }

  /** The branch's last seq. With `after` and `wait` (ms), held until it moves from `after`. */
  async head(branch: BranchId, after?: number, wait?: number): Promise<number> {
    return (await this.call<{ head: number }>('POST', '/head', { branch, ...(after !== undefined && { after }), ...(wait !== undefined && { wait }) })).head
  }

  // --- branches -------------------------------------------------------------

  branches(): Promise<BranchInfo[]> {
    return this.call('GET', '/branches')
  }

  /**
   * Makes a branch under the id the caller chose (a UUID: `crypto.randomUUID()` for a fresh one); an id already in
   * use is refused. A branch has no name: its id is how it is found again. Answers the id.
   */
  async createBranch(id: BranchId, parents: readonly ParentRef[] = []): Promise<BranchId> {
    return (await this.call<{ branch: BranchId }>('POST', '/create_branch', { id, parents })).branch
  }

  /** Makes a branch under the id the caller chose that sees what `from` sees now, and nothing written after. */
  async fork(from: BranchId, id: BranchId): Promise<BranchId> {
    return (await this.call<{ branch: BranchId }>('POST', '/fork', { from, id })).branch
  }

  async merge(into: BranchId, from: BranchId): Promise<void> {
    await this.call('POST', '/merge', { into, from })
  }

  async setParents(branch: BranchId, parents: readonly ParentRef[]): Promise<void> {
    await this.call('POST', '/set_parents', { branch, parents })
  }

  async archiveBranch(branch: BranchId, archived: boolean): Promise<void> {
    await this.call('POST', '/archive_branch', { branch, archived })
  }
}

/** A branch (now), or a scope. */
export type ScopeArg = BranchId | Scope

function scopeOf(scope: ScopeArg): Scope {
  return typeof scope === 'string' ? { branch: scope } : scope
}
