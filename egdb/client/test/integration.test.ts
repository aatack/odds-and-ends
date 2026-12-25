import { afterAll, beforeAll, describe, expect, it } from 'vitest'
import { f } from '../src/filter.js'
import { op } from '../src/ops.js'
import { Egdb } from '../src/store.js'
import type { WalkQuery } from '../src/walk.js'
import { computeWindow } from '../src/walk.js'
import { haveServer, startServer, treeOps, treeOrder, type Running } from './server.js'

const query: WalkQuery = { follow: { list: [['child', 'outbound']] } }

describe.skipIf(!haveServer)('against egdb-server', () => {
  let server: Running
  let branch: string

  beforeAll(async () => {
    server = await startServer()
    branch = await server.client.createBranch(crypto.randomUUID())
    await server.client.write({ branch, author: 'test', ops: treeOps(4, 6) })
  })
  afterAll(() => server?.stop())

  /** Preload until the window has nothing missing; returns the rounds it took. */
  async function settle(egdb: Egdb, request: Parameters<typeof computeWindow>[1]) {
    for (let round = 0; round < 100; round++) {
      const w = computeWindow(egdb.view(), request)
      if (!w.missing.forward && !w.missing.backward) return { window: w, round }
      if (w.missing.forward) await egdb.preloadWalk(request.root, request.query, w.missing.forward, 'forward')
      if (w.missing.backward) await egdb.preloadWalk(request.root, request.query, w.missing.backward, 'backward')
    }
    throw new Error('did not settle')
  }

  /** The rows of `request` from a cache that holds the whole tree. */
  async function reference(request: Parameters<typeof computeWindow>[1]) {
    const whole = new Egdb({ client: server.client, branch, author: 'test' })
    await whole.loadAll(f.notNull('type'), [['child', 'outbound']])
    return computeWindow(whole.view(), request).rows
  }

  it('walks the tree in order, forward and backward, in few round trips', async () => {
    const order = treeOrder(4, 6)
    expect(order.length).toBeGreaterThan(300)
    const egdb = new Egdb({ client: server.client, branch, author: 'test' })
    const { window, round } = await settle(egdb, { root: ['root'], query, offset: 0, limit: 150, lookahead: 50 })
    expect(window.rows.map((r) => r.path.join('/'))).toEqual(order.slice(0, 150))
    expect(round).toBeLessThanOrEqual(3)

    // From an anchor deep in the tree, both ways, with a fresh cache.
    const at = 250
    const fresh = new Egdb({ client: server.client, branch, author: 'test' })
    const deep = await settle(fresh, {
      root: ['root'],
      anchor: order[at]!.split('/'),
      query,
      offset: -60,
      limit: 120,
      lookahead: 20,
    })
    expect(deep.window.rows.map((r) => r.path.join('/'))).toEqual(order.slice(at - 60, at + 60))
    expect(deep.window.first).toBe(-60)
  })

  it('a server walk gives a frontier of values and links', async () => {
    const walk = await server.client.walk(branch, { start: ['root'], links: query.follow, width: 3, depth: 2, keys: ['type'] })
    expect(walk.values.root).toEqual({ type: 'list' })
    expect(walk.links.root![0]!.links.map((l) => l.destination)).toEqual(['root.0', 'root.1', 'root.2', 'root.3', 'root.4', 'root.5'])
    // Three reached a round go on: root, then root.0, root.1 and root.2 (a task, which follows nothing).
    expect(Object.keys(walk.links).sort()).toEqual(['root', 'root.0', 'root.1'])
  })

  it('proves a path, and none past max_depth or along links not followed', async () => {
    const order = treeOrder(4, 6)
    const target = order.filter((p) => p.split('/').length === 5).at(-1)!.split('/')
    const proved = await server.client.prove(branch, { start: 'root', target: target.at(-1)!, links: query.follow, max_depth: 10 })
    expect(proved).toEqual(target)
    expect(await server.client.prove(branch, { start: 'root', target: target.at(-1)!, links: query.follow, max_depth: 3 })).toBeNull()
    const elsewhere = { list: [['other', 'outbound']] } as const
    expect(await server.client.prove(branch, { start: 'root', target: target.at(-1)!, links: elsewhere, max_depth: 10 })).toBeNull()
  })

  it('matches a whole cache with collapsed rows and filters', async () => {
    const collapsed = [['root', 'root.0'], ['root', 'root.1', 'root.1.0']]
    const descend = f.ne('text', 'item root.3')
    const include = f.eq('type', 'task')
    const request = { root: ['root'], query: { ...query, descend, include, collapsed }, offset: 0, limit: 100_000, lookahead: 0 }
    const expected = await reference(request)
    expect(expected.length).toBeGreaterThan(10)
    const egdb = new Egdb({ client: server.client, branch, author: 'test' })
    const { window } = await settle(egdb, request)
    expect(window.rows.map((r) => r.path.join('/'))).toEqual(expected.map((r) => r.path.join('/')))
  })

  it('matches a whole cache with a wildcard follow key and include_ancestors', async () => {
    const follow = { '*': [['child', 'outbound']] } as const
    const include = f.in('text', ['item root.1.0.1', 'item root.3.0', 'item root.3.4.1'])
    const request = { root: ['root'], query: { follow, include, includeAncestors: true }, offset: 0, limit: 100_000, lookahead: 0 }
    const expected = await reference(request)
    expect(expected.length).toBeGreaterThan(3)
    expect(expected.filter((r) => r.matched)).toHaveLength(3)
    const egdb = new Egdb({ client: server.client, branch, author: 'test' })
    const { window } = await settle(egdb, request)
    expect(window.rows.map((r) => r.path.join('/'))).toEqual(expected.map((r) => r.path.join('/')))
    expect(window.rows.map((r) => r.matched)).toEqual(expected.map((r) => r.matched))
  })

  it('shows a write at once, keeps it when the server confirms, and drops a refused one', async () => {
    const egdb = new Egdb({ client: server.client, branch, author: 'test' })
    const request = { root: ['root'], query, offset: 0, limit: 5, lookahead: 0 }
    await settle(egdb, request)
    const writing = egdb.write([
      op.set('fresh', 'type', 'task'),
      op.set('fresh', 'text', 'new'),
      op.link('root', 'fresh', 'child', { explicit: -1 }),
    ])
    expect(computeWindow(egdb.view(), request).rows[1]).toMatchObject({ id: 'fresh', status: 'ready' })
    await writing
    const after = computeWindow(egdb.view(), request)
    expect(after.rows[1]).toMatchObject({ id: 'fresh', values: { type: 'task', text: 'new' } })
    expect(egdb.store.get(egdb.cacheAtom).pending).toHaveLength(0)

    const bad = new Egdb({ client: server.client, branch: '00000000-0000-7000-8000-000000000000', author: 'x', onError: () => {} })
    await expect(bad.write(op.set('a', 'b', 1))).rejects.toMatchObject({ kind: 'unknown_branch' })
    expect(bad.store.get(bad.cacheAtom).pending).toHaveLength(0)
  })

  it('pages a find', async () => {
    const egdb = new Egdb({ client: server.client, branch, author: 'test' })
    const filter = f.eq('type', 'list')
    await egdb.findMore('lists', filter, { pageSize: 10 }, 25)
    const state = egdb.store.get(egdb.findsAtom).get('lists')!
    expect(state.ids.length).toBe(30)
    expect(state.done).toBe(false)
    expect(egdb.view().get(state.ids[0]!)?.values?.type).toBe('list')
  })

  it('reads value and link events, newest first, by author', async () => {
    await server.client.write({ branch, author: 'logger', ops: [op.set('logged', 'text', 'one'), op.link('logged', 'other', 'ref')] })
    await server.client.write({ branch, author: 'logger', ops: [op.set('logged', 'text', null), op.unlink('logged', 'other', 'ref')] })
    const values = await server.client.valueEvents(branch, { authors: ['logger'], order: 'seq_desc', limit: 10 })
    expect(values.events.map((e) => e.value)).toEqual([null, 'one'])
    expect(values.events.every((e) => e.kind === 'value')).toBe(true)
    const links = await server.client.linkEvents(branch, { authors: ['logger'], order: 'seq_desc', limit: 10 })
    expect(links.events.map((e) => e.sort === null)).toEqual([true, false])
    const latest = await server.client.valueEvents(branch, { authors: ['logger'], latest: true, limit: 10 })
    expect(latest.events.map((e) => e.value)).toEqual([null])
  })

  it('pages value and link events through ranges, and reads a branch as it was', async () => {
    const first = await server.client.write({ branch, author: 'historian', ops: [op.set('hist', 'n', 1), op.link('hist', 'hist2', 'ref')] })
    await new Promise((r) => setTimeout(r, 5))
    await server.client.write({ branch, author: 'historian', ops: [op.set('hist', 'n', 2)] })
    const scope = { ranges: [{ branch, min: first.first_seq }] }
    const one = await server.client.valueEvents(scope, { entities: ['hist'], limit: 1 })
    expect(one.events.map((e) => e.value)).toEqual([1])
    const rest = await server.client.valueEvents(scope, { entities: ['hist'], limit: 5, after: one.next })
    expect(rest.events.map((e) => e.value)).toEqual([2])
    expect(rest.next).toBeNull()
    const links = await server.client.linkEvents(scope, { sources: ['hist'], limit: 5 })
    expect(links.events.map((e) => [e.destination, e.link_type])).toEqual([['hist2', 'ref']])
    expect(await server.client.values({ branch, at: first.timestamp }, ['hist'])).toEqual({ hist: { n: 1 } })
    expect(await server.client.values(branch, ['hist'])).toEqual({ hist: { n: 2 } })
  })

  it('follows the feed: writes from elsewhere land on what is loaded, with no reads', async () => {
    await server.client.write({ branch, author: 'test', ops: [op.set('followed', 'text', 'before'), op.set('kid', 'type', 'task'), op.set('kid2', 'type', 'task'), op.link('followed', 'kid', 'child')] })
    const egdb = new Egdb({ client: server.client, branch, author: 'test' })
    await egdb.load(['followed'], [['child', 'outbound']])
    const stop = egdb.follow({ wait: 2000 })
    try {
      // Wait until it has a cursor.
      for (let i = 0; i < 100 && egdb.store.get(egdb.headAtom) === null; i++) await new Promise((r) => setTimeout(r, 20))
      const values = server.client.values.bind(server.client)
      let reads = 0
      server.client.values = (...args) => {
        reads++
        return values(...args)
      }
      // Another writer: a value, a new link, and a value on an entity not loaded.
      await server.client.write({
        branch,
        author: 'elsewhere',
        ops: [op.set('followed', 'text', 'after'), op.link('followed', 'kid2', 'child'), op.set('unloaded', 'text', 'x')],
      })
      for (let i = 0; i < 100 && egdb.view().get('followed')?.values?.text !== 'after'; i++) await new Promise((r) => setTimeout(r, 20))
      const record = egdb.view().get('followed')!
      expect(record.values?.text).toBe('after')
      expect(record.links['child\u0000outbound']!.map((l) => l.destination)).toEqual(['kid', 'kid2'])
      expect(egdb.view().get('unloaded')).toBeUndefined()
      expect(reads).toBe(0)
      expect(egdb.writtenSince(0).has('followed')).toBe(true)
    } finally {
      stop()
      server.client.values = Object.getPrototypeOf(server.client).values
    }
  })
})

