// Fill an egdb server's empty database with an outline to try the demo on:
//   node seed.mjs [url] [entities]
// It makes the demo's branch and writes an uneven tree of lists and tasks under
// `root`. The same size always gives the same data.

// It calls the HTTP API directly, so it needs no build of the client.

const url = process.argv[2] ?? 'http://127.0.0.1:7878'
const size = Number(process.argv[3] ?? 200_000)
if (!Number.isInteger(size) || size < 1) throw new Error('entities must be a whole number above 0')
const call = async (path, body) => {
  const response = await fetch(url + path, body ? { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify(body) } : {})
  if (!response.ok) throw new Error(`${path}: ${await response.text()}`)
  return response.json()
}
const op = {
  set: (entity, key, value) => ({ set: { entity, key, value } }),
  link: (source, destination, link_type, sort) => ({ link: { source, destination, link_type, sort } }),
}

// The same id as in src/main.tsx.
const branch = '00000000-0000-4000-8000-000000000001'
const branches = await call('/branches')
if (!branches.some((b) => b.id === branch)) await call('/create_branch', { id: branch, parents: [] })
else if ((await call('/values', { branch, entities: ['root'] })).root?.type) {
  console.log('This database is already seeded: start the server on a new file for a different size.')
  process.exit(0)
}

// A small seeded generator (mulberry32), so that runs compare.
let state = 1
const random = () => {
  state = (state + 0x6d2b79f5) | 0
  let t = Math.imul(state ^ (state >>> 15), 1 | state)
  t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t
  return ((t ^ (t >>> 14)) >>> 0) / 4294967296
}
const pick = (list) => list[Math.floor(random() * list.length)]

const verbs = ['Plan', 'Draft', 'Review', 'Ship', 'Fix', 'Design', 'Test', 'Measure', 'Rewrite', 'Document', 'Approve', 'Compare']
const areas = ['billing', 'search', 'onboarding', 'mobile', 'reporting', 'hiring', 'security', 'pricing', 'support', 'infrastructure']
const things = ['budget', 'roadmap', 'interviews', 'migration', 'dashboard', 'contract', 'prototype', 'checklist', 'release', 'survey', 'backlog', 'workshop']
const people = ['ana', 'ben', 'chen', 'dara', 'eli', 'fay']
const statuses = ['todo', 'todo', 'doing', 'blocked', 'done', 'done']
const sentences = [
  'Waiting on numbers from finance before this can move.',
  'Agreed in the last meeting; the open question is who owns it.',
  'The first version was too slow with large accounts.',
  'Keep the scope small and follow up next quarter.',
  'See the earlier notes for the options we ruled out.',
]

let batch = [op.set('root', 'type', 'list'), op.set('root', 'text', 'Everything')]
const flush = async () => {
  await call('/write', { branch, author: 'seed', ops: batch })
  batch = []
}

// Breadth first: each list gets 3 to 30 children, until there are enough entities.
let count = 1
const lists = ['root']
for (let next = 0; next < lists.length && count < size; next++) {
  const parent = lists[next]
  const children = Math.min(size - count, 3 + Math.floor(random() * 28))
  for (let i = 0; i < children; i++) {
    const id = `e${count++}`
    // No new lists once those waiting will use up the rest, so that few are left empty.
    const list = (i === 0 || random() < 0.35) && count + (lists.length - next) * 16 < size
    batch.push(
      op.set(id, 'type', list ? 'list' : 'task'),
      op.set(id, 'text', list ? `${pick(areas)} ${pick(things)} ${count}` : `${pick(verbs)} the ${pick(areas)} ${pick(things)} ${count}`),
      op.link(parent, id, 'child', { explicit: i }),
    )
    if (list) lists.push(id)
    else batch.push(op.set(id, 'status', pick(statuses)), op.set(id, 'assignee', pick(people)))
    if (random() < 0.3) batch.push(op.set(id, 'notes', Array.from({ length: 1 + Math.floor(random() * 5) }, () => pick(sentences)).join(' ')))
    if (batch.length > 3000) await flush()
  }
}
if (batch.length > 0) await flush()
console.log(`branch ${branch}: ${count} entities under root, ${lists.length} of them lists`)
