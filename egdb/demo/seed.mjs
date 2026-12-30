// Fill an egdb server's empty database with an outline to try the demo on:
//   node seed.mjs [url] [entities] [--add | --fields]
// It makes the demo's branch and writes an uneven tree of lists and tasks under
// `root`. The same size always gives the same data. With --add, it writes that
// many more under the same root, and leaves what is there alone.
// With --fields, it adds no entities: it gives those already seeded their fields
// (owner, value, unit, priority, due), if they were seeded before it wrote them.

// It calls the HTTP API directly, so it needs no build of the client.

const add = process.argv.includes('--add')
const fieldsOnly = process.argv.includes('--fields')
const args = process.argv.slice(2).filter((arg) => !arg.startsWith('--'))
const url = args[0] ?? 'http://127.0.0.1:7878'
const size = Number(args[1] ?? 200_000)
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
const exists = async (id) => Boolean((await call('/values', { branch, entities: [id] }))[id]?.type)
const seeded = await exists('root')
if (seeded && !add && !fieldsOnly) {
  console.log('This database is already seeded: pass --add to add more, or start the server on a new file.')
  process.exit(0)
}

// A small seeded generator (mulberry32), so that runs compare.
const generator = (state) => () => {
  state = (state + 0x6d2b79f5) | 0
  let t = Math.imul(state ^ (state >>> 15), 1 | state)
  t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t
  return ((t ^ (t >>> 14)) >>> 0) / 4294967296
}

const people = ['ana', 'ben', 'chen', 'dara', 'eli', 'fay']
// Each unit, with the most a value in it may be and its decimal places.
const units = [['kg', 500, 1], ['hours', 80, 1], ['£', 50_000, 0], ['%', 100, 0], ['mm', 2_000, 0], ['users', 10_000, 0]]
const priorities = ['low', 'medium', 'medium', 'high']
const fields = ['owner', 'value', 'unit', 'priority', 'due']

// Some of the fields for an entity, from its id alone: the same whenever they are written.
// About half have an owner, 45% a value (most of those with a unit), 35% a priority and 30% a due date.
const fieldOps = (id) => {
  let hash = 2166136261
  for (const char of id) hash = Math.imul(hash ^ char.charCodeAt(0), 16777619)
  const random = generator(hash)
  const pick = (list) => list[Math.floor(random() * list.length)]
  const ops = []
  if (random() < 0.5) ops.push(op.set(id, 'owner', pick(people)))
  if (random() < 0.45) {
    const [unit, most, places] = pick(units)
    ops.push(op.set(id, 'value', Number((random() * most).toFixed(places))))
    if (random() < 0.85) ops.push(op.set(id, 'unit', unit))
  }
  if (random() < 0.35) ops.push(op.set(id, 'priority', pick(priorities)))
  if (random() < 0.3) ops.push(op.set(id, 'due', new Date(Date.UTC(2027, 0, 1 + Math.floor(random() * 365))).toISOString().slice(0, 10)))
  return ops
}

if (fieldsOnly) {
  let given = 0
  // Entities that have any of the fields already are left alone, so this can be run again.
  for (let run = 0; ; run++) {
    const prefix = run ? `r${run}-e` : 'e'
    let found = 0
    for (let first = 1; ; first += 1000) {
      const ids = Array.from({ length: 1000 }, (_, i) => `${prefix}${first + i}`)
      const values = await call('/values', { branch, entities: ids })
      const there = ids.filter((id) => values[id]?.type)
      if (there.length === 0) break
      found += there.length
      const without = there.filter((id) => fields.every((field) => values[id][field] === undefined))
      const ops = without.flatMap(fieldOps)
      if (ops.length > 0) await call('/write', { branch, author: 'seed', ops })
      given += without.filter((id) => fieldOps(id).length > 0).length
    }
    if (found === 0) break
  }
  console.log(`branch ${branch}: gave fields to ${given} entities`)
  process.exit(0)
}

// Each run after the first has its own ids (e1, then r1-e1, r2-e1…).
let run = 0
if (seeded) do run++
while (await exists(`r${run}-e1`))
const prefix = run ? `r${run}-e` : 'e'

const random = generator(1 + run)
const pick = (list) => list[Math.floor(random() * list.length)]

const verbs = ['Plan', 'Draft', 'Review', 'Ship', 'Fix', 'Design', 'Test', 'Measure', 'Rewrite', 'Document', 'Approve', 'Compare']
const areas = ['billing', 'search', 'onboarding', 'mobile', 'reporting', 'hiring', 'security', 'pricing', 'support', 'infrastructure']
const things = ['budget', 'roadmap', 'interviews', 'migration', 'dashboard', 'contract', 'prototype', 'checklist', 'release', 'survey', 'backlog', 'workshop']
const statuses = ['todo', 'todo', 'doing', 'blocked', 'done', 'done']
const sentences = [
  'Waiting on numbers from finance before this can move.',
  'Agreed in the last meeting; the open question is who owns it.',
  'The first version was too slow with large accounts.',
  'Keep the scope small and follow up next quarter.',
  'See the earlier notes for the options we ruled out.',
]

let batch = seeded ? [] : [op.set('root', 'type', 'list'), op.set('root', 'text', 'Everything')]
const flush = async () => {
  await call('/write', { branch, author: 'seed', ops: batch })
  batch = []
}

// Breadth first: each list gets 3 to 30 children, until there are enough entities.
// `count` starts at 1 for the root, which an added run doesn't write.
let count = 1
const end = seeded ? size + 1 : size
const lists = ['root']
for (let next = 0; next < lists.length && count < end; next++) {
  const parent = lists[next]
  const children = Math.min(end - count, 3 + Math.floor(random() * 28))
  for (let i = 0; i < children; i++) {
    const id = `${prefix}${count++}`
    // No new lists once those waiting will use up the rest, so that few are left empty.
    const list = (i === 0 || random() < 0.35) && count + (lists.length - next) * 16 < end
    batch.push(
      op.set(id, 'type', list ? 'list' : 'task'),
      op.set(id, 'text', list ? `${pick(areas)} ${pick(things)} ${count}` : `${pick(verbs)} the ${pick(areas)} ${pick(things)} ${count}`),
      op.link(parent, id, 'child', { explicit: run * 1000 + i }),
    )
    if (list) lists.push(id)
    else batch.push(op.set(id, 'status', pick(statuses)), op.set(id, 'assignee', pick(people)))
    if (random() < 0.3) batch.push(op.set(id, 'notes', Array.from({ length: 1 + Math.floor(random() * 5) }, () => pick(sentences)).join(' ')))
    batch.push(...fieldOps(id))
    if (batch.length > 3000) await flush()
  }
}
if (batch.length > 0) await flush()
console.log(`branch ${branch}: ${seeded ? `${count - 1} more` : count} entities under root, ${lists.length - (seeded ? 1 : 0)} of them lists`)
