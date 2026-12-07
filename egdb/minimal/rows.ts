import type { Branches, Cursor, LinkEvent, LinkHistory, Source, ValueEvent, ValueHistory } from './minimal.ts'

export type RowsOptions = {
  url: string
  projectId: string
  apiKey: string
  customer: string
  fetch?: typeof fetch
}

type Row = {
  diff_type: string
  entity_id: string | null
  source_id: string | null
  destination_id: string | null
  key: string
  value: string | null
  sort_key: string | null
  branch_id: string | null
  seq_id: string
  user_id: string | null
  ai_agent_id: string | null
}

type RowsQuery = {
  diff_types: string[]
  entity_ids?: string[]
  keys?: string[]
  values?: string[]
  user_ids?: string[]
  source_ids?: string[]
  destination_ids?: string[]
  branches: Branches
  limit: number
  after?: Cursor | null
}

async function readRows(options: RowsOptions, query: RowsQuery): Promise<{ rows: Row[]; next: Cursor | null }> {
  const response = await (options.fetch ?? fetch)(`${options.url}/project/${options.projectId}/diff/rows`, {
    method: 'POST',
    headers: { 'content-type': 'application/json', 'X-API-Key': options.apiKey, customer: options.customer },
    body: JSON.stringify({
      ...query,
      branches: query.branches.map((b) => ({
        branch_id: b.branch,
        ...(b.minSeq === undefined ? {} : { min_seq: String(b.minSeq) }),
        ...(b.maxSeq === undefined ? {} : { max_seq: String(b.maxSeq) }),
      })),
      after: query.after ? { branch_id: query.after.branch, seq_id: String(query.after.seq) } : undefined,
    }),
  })
  if (!response.ok) throw new Error(`diff rows: ${response.status} ${await response.text()}`)
  const page = (await response.json()) as { rows: Row[]; next: { branch_id: string; seq_id: string } | null }
  return { rows: page.rows, next: page.next && { branch: page.next.branch_id, seq: Number(page.next.seq_id) } }
}

const orNothing = <T>(list: T[] | null) => list ?? undefined

// The base branch's rows have no branch ID; the cursor and the caller's branch list call it 'master'.
const branchOf = (row: Row) => row.branch_id ?? 'master'
const userOf = (row: Row) => row.user_id ?? row.ai_agent_id ?? ''

// Most values are stored as JSON, but some (and every Create's type name) are plain text.
const asJson = (value: string | null) => {
  if (value === null) return 'null'
  try {
    JSON.parse(value)
    return value
  } catch {
    return JSON.stringify(value)
  }
}

// A filter on `"x"` must also match a plain-text `x`, because events are compared once normalised.
const withPlainText = (values: string[]) =>
  values.flatMap((v) => {
    const plain = asJson(v) === v ? JSON.parse(v) : null
    return typeof plain === 'string' ? [v, plain] : [v]
  })

export const rowsValueHistory =
  (options: RowsOptions): ValueHistory =>
  async (q) => {
    const page = await readRows(options, {
      diff_types: ['Value', 'Create'],
      entity_ids: orNothing(q.entities),
      keys: orNothing(q.keys),
      values: q.values ? withPlainText(q.values) : undefined,
      user_ids: orNothing(q.users),
      branches: q.branches,
      limit: q.limit,
      after: q.after,
    })
    const events = page.rows.map(
      (row): ValueEvent => ({ branch: branchOf(row), seq: Number(row.seq_id), entity: row.entity_id!, key: row.key, value: asJson(row.value), user: userOf(row) }),
    )
    return { events, next: page.next }
  }

// A reorder without a sort key leaves the order as it was, so it is not an event here.
const orderOf = (row: Row) => (row.diff_type === 'LinkRemove' ? null : (row.sort_key ?? ''))

export const rowsLinkHistory =
  (options: RowsOptions): LinkHistory =>
  async (q) => {
    const page = await readRows(options, {
      diff_types: ['LinkAdd', 'LinkRemove', 'Reorder'],
      source_ids: orNothing(q.sources),
      destination_ids: orNothing(q.destinations),
      keys: orNothing(q.linkTypes),
      user_ids: orNothing(q.users),
      branches: q.branches,
      limit: q.limit,
      after: q.after,
    })
    const events = page.rows
      .filter((row) => !(row.diff_type === 'Reorder' && !row.sort_key))
      .map(
        (row): LinkEvent => ({
          branch: branchOf(row),
          seq: Number(row.seq_id),
          source: row.source_id!,
          destination: row.destination_id!,
          linkType: row.key,
          order: orderOf(row),
          user: userOf(row),
        }),
      )
    return { events, next: page.next }
  }

export const rowsSource = (options: RowsOptions): Source => ({ valueHistory: rowsValueHistory(options), linkHistory: rowsLinkHistory(options) })
