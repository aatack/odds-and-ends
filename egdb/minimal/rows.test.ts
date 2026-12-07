import assert from 'node:assert/strict'
import { test } from 'node:test'
import { find, links, values, walk } from './minimal.ts'
import type { Branches } from './minimal.ts'
import { rowsSource } from './rows.ts'

type Row = Record<string, string | null>
let seq = 0
const row = (diff_type: string, fields: Row, branch_id: string | null = null): Row => ({
  diff_type,
  entity_id: null,
  source_id: null,
  destination_id: null,
  value: null,
  sort_key: null,
  user_id: 'u1',
  ai_agent_id: null,
  branch_id,
  seq_id: String(++seq),
  key: '',
  ...fields,
})

// Answers the rows endpoint as it is specified: filters by exact match, then pages in branch-list order and seq order.
function server(rows: Row[], seen: { headers?: unknown; bodies: unknown[] }) {
  return (async (url: string, init: { headers: unknown; body: string }) => {
    assert.equal(url, 'https://example.test/api/project/p1/diff/rows')
    seen.headers = init.headers
    const q = JSON.parse(init.body)
    seen.bodies.push(q)
    const has = (list: string[] | undefined, v: string | null) => !list || list.includes(v as string)
    const index = (b: string) => q.branches.findIndex((x: { branch_id: string }) => x.branch_id === b)
    const matching = rows
      .filter((r) => {
        const b = q.branches[index(r.branch_id ?? 'master')]
        return b && (!b.min_seq || +r.seq_id! >= +b.min_seq) && (!b.max_seq || +r.seq_id! <= +b.max_seq)
      })
      .filter((r) => has(q.diff_types, r.diff_type) && has(q.entity_ids, r.entity_id) && has(q.keys, r.key) && has(q.values, r.value))
      .filter((r) => has(q.user_ids, r.user_id) && has(q.source_ids, r.source_id) && has(q.destination_ids, r.destination_id))
      .sort((a, b) => index(a.branch_id ?? 'master') - index(b.branch_id ?? 'master') || +a.seq_id! - +b.seq_id!)
      .filter((r) => !q.after || index(r.branch_id ?? 'master') > index(q.after.branch_id) || (index(r.branch_id ?? 'master') === index(q.after.branch_id) && +r.seq_id! > +q.after.seq_id))
    const page = matching.slice(0, q.limit)
    const last = page[page.length - 1]
    const next = matching.length > q.limit ? { branch_id: last.branch_id ?? 'master', seq_id: last.seq_id } : null
    return new Response(JSON.stringify({ rows: page, next }), { status: 201 })
  }) as unknown as typeof fetch
}

const rows = [
  row('Create', { entity_id: 's', key: 'entity_type', value: 'system' }),
  row('Create', { entity_id: 'r', key: 'entity_type', value: 'requirement' }),
  row('Create', { entity_id: 't', key: 'entity_type', value: 'test' }),
  row('Value', { entity_id: 's', key: 'name', value: '"Rover"' }),
  row('Value', { entity_id: 's', key: 'note', value: 'not json' }),
  row('LinkAdd', { source_id: 's', destination_id: 'r', key: 'links', sort_key: 'a1' }),
  row('LinkAdd', { source_id: 's', destination_id: 't', key: 'links', sort_key: 'a0' }),
  row('LinkAdd', { source_id: 's', destination_id: 'x', key: 'links', sort_key: 'a2' }),
  row('LinkRemove', { source_id: 's', destination_id: 'x', key: 'links' }),
  row('Reorder', { source_id: 's', destination_id: 'r', key: 'links', sort_key: 'Zz' }),
  row('Reorder', { source_id: 's', destination_id: 't', key: 'links' }),
  row('Value', { entity_id: 's', key: 'name', value: '"Rover 2"' }, 'b1'),
]
const options = (seen: { headers?: unknown; bodies: unknown[] }) => ({ url: 'https://example.test/api', projectId: 'p1', apiKey: 'k', customer: 'c', fetch: server(rows, seen) })
const both: Branches = [{ branch: 'master' }, { branch: 'b1' }]

test('values: rows become JSON values, the base branch is master, and later branches win', async () => {
  const seen: { headers?: unknown; bodies: unknown[] } = { bodies: [] }
  const s = rowsSource(options(seen))
  assert.deepEqual(await values(s, { entities: ['s'], keys: null, branches: both }), { s: { entity_type: 'system', name: 'Rover 2', note: 'not json' } })
  assert.deepEqual(seen.headers, { 'content-type': 'application/json', 'X-API-Key': 'k', customer: 'c' })
  assert.deepEqual(await values(s, { entities: ['s'], keys: ['name'], branches: [{ branch: 'master', maxSeq: 4 }] }), { s: { name: 'Rover' } })
  assert.deepEqual((seen.bodies.at(-1) as { branches: unknown }).branches, [{ branch_id: 'master', max_seq: '4' }])
})

test('values: pages through the cursor', async () => {
  const seen: { headers?: unknown; bodies: unknown[] } = { bodies: [] }
  const page = await rowsSource(options(seen)).valueHistory({ entities: null, keys: null, values: null, users: null, branches: both, limit: 2 })
  assert.deepEqual(page.next, { branch: 'master', seq: 2 })
  const rest = await rowsSource(options(seen)).valueHistory({ entities: null, keys: null, values: null, users: null, branches: both, limit: 10, after: page.next })
  assert.deepEqual(rest.events.map((e) => e.seq), [3, 4, 5, 12])
  assert.deepEqual((seen.bodies.at(-1) as { after: unknown }).after, { branch_id: 'master', seq_id: '2' })
})

test('links: removals drop links, reorders move them, and a reorder without a key changes nothing', async () => {
  const s = rowsSource(options({ bodies: [] }))
  assert.deepEqual(await links(s, { sources: ['s'], linkTypes: ['links'], branches: both }), { s: { links: ['r', 't'] } })
  assert.deepEqual(await links(s, { destinations: ['r'], linkTypes: null, branches: both }), { r: { links: ['s'] } })
})

test('find and walk run on the rows', async () => {
  const s = rowsSource(options({ bodies: [] }))
  const found = await find(s, { branches: both, filters: { entity_type: ['requirement', 'test'] }, users: null, limit: 10, confirm: true })
  assert.deepEqual(found.entities, ['r', 't'])
  const rules = [{ sourceType: 'system', linkType: 'links', destinationType: 'requirement' }]
  const walked = await walk(s, { root: 's', branches: both, links: rules, depth: 2, width: 10, typeKey: 'entity_type' })
  assert.deepEqual(new Set(walked.entities), new Set(['s', 'r']))
})
