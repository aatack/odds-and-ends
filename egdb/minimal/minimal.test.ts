import assert from 'node:assert/strict'
import { test } from 'node:test'
import { find, links, values, walk } from './minimal.ts'
import type { Branches, Cursor, LinkEvent, Page, Source, ValueEvent } from './minimal.ts'

// An in-memory stand-in for the history tables, as the notes describe them.
function history<T extends { branch: string; seq: number; user: string }>(all: T[], keep: (e: T) => boolean) {
  return async (q: { users: string[] | null; branches: Branches; limit: number; after?: Cursor | null }): Promise<Page<T>> => {
    const branches = q.branches
    const position = (e: { branch: string; seq: number }) => [branches.findIndex((b) => b.branch === e.branch), e.seq]
    const before = (a: number[], b: number[]) => a[0] < b[0] || (a[0] === b[0] && a[1] <= b[1])
    const rows = all
      .filter((e) => branches.some((b) => b.branch === e.branch && e.seq >= (b.minSeq ?? -Infinity) && e.seq <= (b.maxSeq ?? Infinity)))
      .filter((e) => !q.users || q.users.includes(e.user))
      .filter(keep)
      .sort((a, b) => (before(position(a), position(b)) ? -1 : 1))
      .filter((e) => !q.after || !before(position(e), position(q.after)))
    const events = rows.slice(0, q.limit)
    const last = events[events.length - 1]
    return { events, next: rows.length > q.limit ? { branch: last.branch, seq: last.seq } : null }
  }
}

function source(vs: Omit<ValueEvent, 'user'>[], ls: Omit<LinkEvent, 'user'>[] = []): Source {
  const valueEvents = vs.map((e) => ({ user: 'u', ...e }))
  const linkEvents = ls.map((e) => ({ user: 'u', ...e }))
  return {
    valueHistory: async (q) =>
      history(valueEvents, (e) => (!q.entities || q.entities.includes(e.entity)) && (!q.keys || q.keys.includes(e.key)) && (!q.values || q.values.includes(e.value)))(q),
    linkHistory: async (q) =>
      history(
        linkEvents,
        (e) =>
          (!q.sources || q.sources.includes(e.source)) &&
          (!q.destinations || q.destinations.includes(e.destination)) &&
          (!q.linkTypes || q.linkTypes.includes(e.linkType)),
      )(q),
  }
}

let seq = 0
const set = (entity: string, key: string, value: unknown, branch = 'main') => ({ branch, seq: ++seq, entity, key, value: JSON.stringify(value) })
const link = (source: string, linkType: string, destination: string, order: number | null, branch = 'main') => ({ branch, seq: ++seq, source, destination, linkType, order })
const main: Branches = [{ branch: 'main' }]

test('values: later branches win, then later seqs; null drops the key', async () => {
  const s = source([set('a', 'name', 'A'), set('a', 'name', 'A2'), set('a', 'gone', 1), set('a', 'gone', null), set('a', 'name', 'B', 'feature'), set('b', 'name', 'X')])
  assert.deepEqual(await values(s, { entities: ['a'], keys: null, branches: [{ branch: 'main' }, { branch: 'feature' }] }), { a: { name: 'B' } })
  assert.deepEqual(await values(s, { entities: ['a'], keys: null, branches: [{ branch: 'feature' }, { branch: 'main' }] }), { a: { name: 'A2' } })
  assert.deepEqual(await values(s, { entities: null, keys: ['name'], branches: [{ branch: 'main', maxSeq: seq - 5 }] }), { a: { name: 'A' } })
})

test('values: reads every page', async () => {
  const s = source(Array.from({ length: 2500 }, (_, i) => set(`e${i % 3}`, 'n', i)))
  assert.deepEqual(await values(s, { entities: null, keys: null, branches: main }), { e0: { n: 2499 }, e1: { n: 2497 }, e2: { n: 2498 } })
})

test('links: removed links are gone, lists follow link order, and either direction', async () => {
  const s = source([], [link('p', 'child', 'x', 2), link('p', 'child', 'y', 1), link('p', 'child', 'z', 3), link('p', 'child', 'z', null), link('q', 'child', 'x', 1)])
  assert.deepEqual(await links(s, { sources: ['p'], linkTypes: null, branches: main }), { p: { child: ['y', 'x'] } })
  assert.deepEqual(await links(s, { destinations: ['x'], linkTypes: ['child'], branches: main }), { x: { child: ['q', 'p'] } })
  await assert.rejects(links(s, { sources: ['p'], destinations: ['x'], linkTypes: null, branches: main }))
  await assert.rejects(links(s, { linkTypes: null, branches: main }))
})

test('find: candidates are any past match; confirm keeps current ones; pages by cursor', async () => {
  const s = source([set('r1', 'type', 'requirement'), set('s1', 'type', 'system'), set('r2', 'type', 'requirement'), set('r2', 'type', 'test'), set('t1', 'type', 'test')])
  const filters = { type: ['requirement', 'system'] }
  assert.deepEqual((await find(s, { branches: main, filters, users: null, limit: 10 })).entities, ['r1', 's1', 'r2'])
  assert.deepEqual((await find(s, { branches: main, filters, users: null, limit: 10, confirm: true })).entities, ['r1', 's1'])
  const first = await find(s, { branches: main, filters, users: null, limit: 2 })
  assert.deepEqual(first.entities, ['r1', 's1'])
  const second = await find(s, { branches: main, filters, users: null, limit: 2, after: first.next })
  assert.deepEqual([second.entities, second.next], [['r2'], null])
})

test('walk: follows matching rules, expands each entity once, keeps collapsed ones unexpanded', async () => {
  const s = source(
    [set('x', 'type', 'test'), set('s', 'type', 'system'), set('s2', 'type', 'system'), set('r', 'type', 'requirement'), set('r2', 'type', 'requirement'), set('c', 'type', 'system'), set('c2', 'type', 'system')],
    [link('s', 'down', 's2', 1), link('s', 'down', 'r', 2), link('r', 'down', 'r2', 1), link('s2', 'down', 's', 1), link('s', 'down', 'c', 3), link('c', 'down', 'c2', 1), link('s', 'down', 'x', 4)],
  )
  const rules = [
    { sourceType: 'system', linkType: 'down', destinationType: 'system' },
    { sourceType: 'system', linkType: 'down', destinationType: 'requirement' },
  ]
  const got = await walk(s, { root: 's', branches: main, links: rules, depth: 5, width: 10, collapse: ['c'] })
  assert.deepEqual(new Set(got.entities), new Set(['s', 's2', 'r', 'c']))
  assert.equal(got.types.r, 'requirement')
  assert.ok(!('x' in got.types) && !got.links.s.down.includes('x'), 'nothing reached by an excluded link is returned')
  assert.deepEqual(got.links.r, undefined, 'r was expanded, but its only link is excluded')
  const narrow = await walk(s, { root: 's', branches: main, links: rules, depth: 1, width: 1 })
  assert.deepEqual(new Set(narrow.entities), new Set(['s', 's2', 'r', 'c']))
  const clipped = await walk(s, { root: 's', branches: main, links: rules, depth: 2, width: 1 })
  assert.deepEqual(new Set(clipped.entities), new Set(['s', 's2', 'r', 'c']))
  const deep = await walk(s, { root: 's', branches: main, links: rules, depth: 2, width: 3 })
  assert.deepEqual(new Set(deep.entities), new Set(['s', 's2', 'r', 'c', 'c2']))
})
