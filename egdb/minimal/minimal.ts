export type EntityId = string
export type BranchId = string
export type Json = null | boolean | number | string | Json[] | { [key: string]: Json }

export type BranchRange = { branch: BranchId; minSeq?: number; maxSeq?: number }
export type Branches = [BranchRange, ...BranchRange[]]
export type Cursor = { branch: BranchId; seq: number }
export type Page<T> = { events: T[]; next: Cursor | null }

// Values are raw JSON text, so filters on them match the stored string exactly.
export type ValueEvent = { branch: BranchId; seq: number; entity: EntityId; key: string; value: string; user: string }
export type LinkEvent = {
  branch: BranchId
  seq: number
  source: EntityId
  destination: EntityId
  linkType: string
  order: number | string | null
  user: string
}

export type ValueHistoryQuery = {
  entities: EntityId[] | null
  keys: string[] | null
  values: string[] | null
  users: string[] | null
  branches: Branches
  limit: number
  after?: Cursor | null
}

export type LinkHistoryQuery = {
  sources: EntityId[] | null
  destinations: EntityId[] | null
  linkTypes: string[] | null
  users: string[] | null
  branches: Branches
  limit: number
  after?: Cursor | null
}

// Events come ordered by the branch's position in `branches`, then by seq.
export type ValueHistory = (query: ValueHistoryQuery) => Promise<Page<ValueEvent>>
export type LinkHistory = (query: LinkHistoryQuery) => Promise<Page<LinkEvent>>
export type Source = { valueHistory: ValueHistory; linkHistory: LinkHistory }

export type Values = Record<EntityId, Record<string, Json>>
export type Links = Record<EntityId, Record<string, EntityId[]>>

const PAGE = 1000

async function readAll<Q extends { limit: number; after?: Cursor | null }, T>(read: (q: Q) => Promise<Page<T>>, query: Omit<Q, 'limit' | 'after'>) {
  const events: T[] = []
  let after: Cursor | null = null
  do {
    const page: Page<T> = await read({ ...query, limit: PAGE, after } as Q)
    events.push(...page.events)
    after = page.next
  } while (after)
  return events
}

const byBranchThenSeq = (branches: Branches) => {
  const position = new Map(branches.map((b, i) => [b.branch, i]))
  return (a: { branch: BranchId; seq: number }, b: { branch: BranchId; seq: number }) =>
    position.get(a.branch)! - position.get(b.branch)! || a.seq - b.seq
}

export async function values(
  source: Source,
  query: { entities: EntityId[] | null; keys: string[] | null; branches: Branches },
): Promise<Values> {
  const events = await readAll(source.valueHistory, { ...query, values: null, users: null })
  const result: Values = {}
  for (const e of events.sort(byBranchThenSeq(query.branches))) (result[e.entity] ??= {})[e.key] = JSON.parse(e.value)
  for (const entity of Object.values(result)) for (const key of Object.keys(entity)) if (entity[key] === null) delete entity[key]
  return result
}

export async function links(
  source: Source,
  query: { sources?: EntityId[]; destinations?: EntityId[]; linkTypes: string[] | null; branches: Branches },
): Promise<Links> {
  const outbound = query.sources !== undefined
  if (outbound === (query.destinations !== undefined)) throw new Error('links takes either sources or destinations, not both')
  const events = await readAll(source.linkHistory, {
    sources: query.sources ?? null,
    destinations: query.destinations ?? null,
    linkTypes: query.linkTypes,
    users: null,
    branches: query.branches,
  })
  const latest = new Map<string, LinkEvent>()
  for (const e of events.sort(byBranchThenSeq(query.branches))) latest.set(JSON.stringify([e.source, e.linkType, e.destination]), e)
  const live = [...latest.values()].filter((e) => e.order !== null).sort((a, b) => (a.order! < b.order! ? -1 : a.order! > b.order! ? 1 : 0))
  const result: Links = {}
  for (const e of live) {
    const [mine, other] = outbound ? [e.source, e.destination] : [e.destination, e.source]
    ;((result[mine] ??= {})[e.linkType] ??= []).push(other)
  }
  return result
}

export async function find(
  source: Source,
  query: {
    branches: Branches
    filters: Record<string, Json[]>
    users: string[] | null
    limit: number
    after?: Cursor | null
    confirm?: boolean
  },
): Promise<{ entities: EntityId[]; next: Cursor | null }> {
  const keys = Object.keys(query.filters)
  const page = await source.valueHistory({
    entities: null,
    keys,
    values: Object.values(query.filters).flat().map((v) => JSON.stringify(v)),
    users: query.users,
    branches: query.branches,
    limit: query.limit,
    after: query.after,
  })
  const candidates = [...new Set(page.events.map((e) => e.entity))]
  if (!query.confirm) return { entities: candidates, next: page.next }
  const current = await values(source, { entities: candidates, keys, branches: query.branches })
  const holds = (id: EntityId) =>
    keys.every((k) => query.filters[k].some((v) => JSON.stringify(v) === JSON.stringify(current[id]?.[k] ?? null)))
  return { entities: candidates.filter(holds), next: page.next }
}

export type LinkRule = { sourceType: string; linkType: string; destinationType: string }

export async function walk(
  source: Source,
  query: { root: EntityId; branches: Branches; links: LinkRule[]; depth: number; width: number; collapse?: EntityId[]; typeKey?: string },
): Promise<{ entities: EntityId[]; types: Record<EntityId, Json>; links: Links }> {
  const types: Record<EntityId, Json> = {}
  const loadTypes = async (ids: EntityId[]) => {
    const key = query.typeKey ?? 'type'
    const found = await values(source, { entities: ids, keys: [key], branches: query.branches })
    for (const id of ids) types[id] = found[id]?.[key] ?? null
  }
  await loadTypes([query.root])
  const linkTypes = [...new Set(query.links.map((r) => r.linkType))]
  const allowed = (from: EntityId, linkType: string, to: EntityId) =>
    query.links.some((r) => r.sourceType === types[from] && r.linkType === linkType && r.destinationType === types[to])
  const reached = new Set([query.root])
  const seen = new Set(query.collapse ?? [])
  const permitted: Links = {}
  let frontier = [query.root]
  for (let level = 0; level < query.depth && frontier.length; level++) {
    for (const id of frontier) seen.add(id)
    const found = await links(source, { sources: frontier, linkTypes, branches: query.branches })
    const others = Object.values(found).flatMap((byType) => Object.values(byType).flat())
    await loadTypes([...new Set(others)].filter((id) => !(id in types)))
    const children: EntityId[] = []
    for (const from of frontier) {
      for (const [linkType, tos] of Object.entries(found[from] ?? {})) {
        const kept = tos.filter((to) => allowed(from, linkType, to))
        if (kept.length) (permitted[from] ??= {})[linkType] = kept
        children.push(...kept)
      }
    }
    for (const id of children) reached.add(id)
    frontier = [...new Set(children)].filter((id) => !seen.has(id)).slice(0, query.width)
  }
  return { entities: [...reached], types: Object.fromEntries([...reached].map((id) => [id, types[id]])), links: permitted }
}
