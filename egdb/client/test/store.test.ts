import { afterAll, beforeAll, describe, expect, it, vi } from 'vitest'
import { f } from '../src/filter.js'
import { op } from '../src/ops.js'
import { Egdb, splitOps } from '../src/store.js'
import { UNDO_WINDOW_MS, type Filter, type LinkPair } from '../src/types.js'
import type { EntityRecord } from '../src/cache.js'
import { haveServer, startServer, treeOps, type Running } from './server.js'

/** One live value via POST /values; null if the key is missing (as `/value` used to answer). */
async function value(client: Running['client'], branch: string, entity: string, key: string) {
  return (await client.values(branch, [entity]))[entity]?.[key] ?? null
}


describe('splitOps', () => {
  it('cuts ops into runs of about maxBytes, in order, a big op alone', () => {
    const ops = Array.from({ length: 10 }, (_, i) => op.set(`e${i}`, 'text', 'x'.repeat(i === 4 ? 500 : 10)))
    const runs = splitOps(ops, 200)
    expect(runs.flat()).toEqual(ops)
    expect(runs.length).toBeGreaterThan(2)
    expect(runs.some((r) => r.length === 1 && r[0] === ops[4])).toBe(true)
    expect(splitOps([], 200)).toEqual([[]])
  })
})

describe('findLoaded on a large cache', () => {
  it('finds by an indexed value fast, and follows changes and pending writes', async () => {
    const egdb = new Egdb({ client: {} as never, branch: 'b', author: 'test' })
    const base = new Map<string, EntityRecord>()
    for (let i = 0; i < 40_000; i++) {
      const id = `e${i}`
      const type = i % 100 === 0 ? 'user' : i % 4 === 0 ? 'topic' : 'comment'
      base.set(id, { id, values: { type, text: `x ${i}`, ...(i % 7 === 0 && { tags: { b: 1, a: [2] } }) }, links: {} })
    }
    const atom = (egdb as unknown as { cacheAtom: Parameters<typeof egdb.store.set>[0] }).cacheAtom
    egdb.store.set(atom as never, { base, pending: [] } as never)
    const users = egdb.findLoaded(f.eq('type', 'user'))
    expect(users).toHaveLength(400)
    const start = performance.now()
    for (let i = 0; i < 100; i++) egdb.findLoaded(f.eq('type', 'user'))
    const each = (performance.now() - start) / 100
    expect(each).toBeLessThan(1)
    // in, and, object values (key order doesn't matter), and a full scan agree with the index.
    const scan = (filter: Filter) => egdb.findLoaded(f.or(filter, f.or()))
    for (const filter of [
      f.in('type', ['user', 'nobody']),
      f.and(f.containsIgnoreCase('text', '9'), f.eq('type', 'user')),
      f.eq('tags', { a: [2], b: 1 }),
    ]) {
      expect(egdb.findLoaded(filter)).toEqual(scan(filter))
      expect(egdb.findLoaded(filter).length).toBeGreaterThan(0)
    }
    // A pending write counts at once; a changed base is indexed again.
    void egdb.write(op.set('e1', 'type', 'user')).catch(() => undefined)
    expect(egdb.findLoaded(f.eq('type', 'user'))).toContain('e1')
    expect(egdb.findLoaded(f.eq('type', 'comment'))).not.toContain('e1')
    const next = new Map(base)
    next.set('e2', { id: 'e2', values: { type: 'user' }, links: {} })
    egdb.store.set(atom as never, { base: next, pending: [] } as never)
    expect(egdb.findLoaded(f.eq('type', 'user'))).toContain('e2')
    expect(egdb.findLoaded(f.eq('type', 'user'))).not.toContain('e1')
  })
})

describe.skipIf(!haveServer)('Egdb against egdb-server', () => {
  let server: Running
  let branch: string
  const groups: LinkPair[] = [
    ['child', 'outbound'],
    ['child', 'inbound'],
  ]

  beforeAll(async () => {
    server = await startServer()
    branch = await server.client.createBranch(crypto.randomUUID())
    await server.client.write({ branch, author: 'test', ops: treeOps(3, 4) })
  })
  afterAll(() => server?.stop())

  const fresh = (options: Partial<ConstructorParameters<typeof Egdb>[0]> = {}) =>
    new Egdb({ client: server.client, branch, author: 'test', ...options })
  const authorOf = async (entity: string) =>
    (await server.client.log(branch, { entities: [entity], limit: 1 })).events[0]?.event.author

  it('writes as another author, and undoes per author', async () => {
    const egdb = fresh()
    await egdb.write(op.set('au.1', 'text', 'mine'))
    const later = Date.now() + 60_000
    await egdb.write(op.set('au.2', 'text', 'bob'), { author: 'bob', timestamp: later })
    expect(await authorOf('au.1')).toBe('test')
    expect(await authorOf('au.2')).toBe('bob')
    const bobs = (await server.client.log(branch, { entities: ['au.2'], limit: 1 })).events[0]!
    expect(bobs.event.timestamp).toBe(later)
    // The default undo is the constructor's author's newest, not bob's newer one.
    expect(await egdb.undo()).not.toBeNull()
    expect(await value(server.client, branch, 'au.1', 'text')).toBeNull()
    expect(await value(server.client, branch, 'au.2', 'text')).toBe('bob')
    expect(await egdb.undo({ author: 'bob' })).not.toBeNull()
    expect(await value(server.client, branch, 'au.2', 'text')).toBeNull()
  })

  it('with ordered, writes land in the order they were made', async () => {
    const egdb = fresh({ ordered: true })
    const sent = Array.from({ length: 30 }, (_, i) => egdb.write(op.set('ord.1', 'n', i)))
    const results = await Promise.all(sent)
    for (let i = 1; i < results.length; i++) expect(results[i]!.first_seq).toBeGreaterThan(results[i - 1]!.last_seq)
    expect(await value(server.client, branch, 'ord.1', 'n')).toBe(29)
  })

  it('splits a big write into batches, and undoes them all', async () => {
    // Count the requests.
    const sizes: number[] = []
    const client = Object.create(server.client) as typeof server.client
    client.write = (batch) => {
      sizes.push(batch.ops.length)
      return server.client.write(batch)
    }
    const egdb = fresh({ client, maxBytes: 300 })
    const ops = Array.from({ length: 20 }, (_, i) => op.set(`big.${i}`, 'text', `value ${i}`.padEnd(40, '.')))
    const result = await egdb.write(ops)
    expect(result.last_seq - result.first_seq + 1).toBe(20)
    expect(sizes.length).toBeGreaterThan(2)
    expect(sizes.reduce((a, b) => a + b, 0)).toBe(20)
    expect(await value(server.client, branch, 'big.19', 'text')).toMatch(/^value 19/)
    const undone = await egdb.undo()
    expect(undone?.events).toBe(20)
    expect(await value(server.client, branch, 'big.0', 'text')).toBeNull()
    expect(await value(server.client, branch, 'big.19', 'text')).toBeNull()
  })

  it('loadAll loads every match with its link groups', async () => {
    const egdb = fresh()
    const ids = await egdb.loadAll(f.eq('type', 'list'), groups, { pageSize: 3, batch: 2 })
    const all = await server.client.find(branch, f.eq('type', 'list'), { limit: 10_000 })
    expect(new Set(ids)).toEqual(new Set(all.rows.map((r) => r.id)))
    const view = egdb.view()
    for (const id of ids) {
      expect(view.get(id)?.values?.type).toBe('list')
      expect(view.get(id)?.links['child\u0000outbound']).toBeDefined()
    }
    expect(view.get('root')!.links['child\u0000outbound']!.map((l) => l.destination)).toContain('root.0')
  })

  it('follow with loadNew loads entities made elsewhere', async () => {
    const egdb = fresh()
    await egdb.loadAll(f.eq('type', 'list'), groups)
    const stop = egdb.follow({ wait: 200, loadNew: groups })
    try {
      await new Promise((r) => setTimeout(r, 300))
      await server.client.write({
        branch,
        author: 'elsewhere',
        ops: [op.set('new.1', 'type', 'list'), op.set('new.1', 'text', 'made elsewhere'), op.link('root', 'new.1', 'child')],
      })
      for (let i = 0; i < 100 && !egdb.view().get('new.1')?.links['child\u0000inbound']; i++) await new Promise((r) => setTimeout(r, 50))
      const record = egdb.view().get('new.1')!
      expect(record.values).toMatchObject({ type: 'list', text: 'made elsewhere' })
      expect(record.links['child\u0000inbound']!.map((l) => l.source)).toEqual(['root'])
      expect(egdb.view().get('root')!.links['child\u0000outbound']!.map((l) => l.destination)).toContain('new.1')
    } finally {
      stop()
    }
  })

  it('forgets batches older than the undo window', async () => {
    const egdb = fresh()
    const now = Date.now()
    const clock = vi.spyOn(Date, 'now').mockReturnValue(now)
    try {
      await egdb.write(op.set('old.1', 'text', 'a'))
      await egdb.write(op.set('old.1', 'text', 'b'))
      expect(egdb.store.get(egdb.undoAtom)).toEqual({ undo: 2, redo: 0 })
      clock.mockReturnValue(now + UNDO_WINDOW_MS + 1)
      await egdb.write(op.set('old.1', 'text', 'c'))
      expect(egdb.store.get(egdb.undoAtom)).toEqual({ undo: 1, redo: 0 })
    } finally {
      clock.mockRestore()
    }
  })

  it('load reads only what the cache lacks, unless forced', async () => {
    let reads = 0
    const client = Object.create(server.client) as typeof server.client
    client.values = (...args) => (reads++, server.client.values(...args))
    const egdb = fresh({ client })
    await egdb.load(['root'], groups)
    expect(reads).toBe(1)
    await egdb.load(['root'], groups)
    await egdb.load(['root'])
    expect(reads).toBe(1)
    // A group not loaded yet is read.
    await egdb.load(['root'], [['other', 'outbound']])
    expect(reads).toBe(2)
    await egdb.load(['root'], groups, { force: true })
    expect(reads).toBe(3)
  })

  it('with readBack false, a landed write goes into the cache with no reads', async () => {
    let reads = 0
    const client = Object.create(server.client) as typeof server.client
    client.values = (...args) => (reads++, server.client.values(...args))
    client.links = (...args) => (reads++, server.client.links(...args))
    const egdb = fresh({ client, readBack: false })
    await egdb.load(['root'], groups)
    reads = 0
    const result = await egdb.write([op.set('rb.1', 'type', 'list'), op.set('rb.1', 'text', 'x'), op.link('root', 'rb.1', 'child')])
    expect(reads).toBe(0)
    const state = egdb.store.get(egdb.cacheAtom)
    expect(state.pending).toEqual([])
    expect(state.base.get('rb.1')!.values).toMatchObject({ type: 'list', text: 'x' })
    const link = state.base.get('root')!.links['child\u0000outbound']!.find((l) => l.destination === 'rb.1')!
    // The cache's link matches the server's, sort included.
    const served = (await server.client.links(branch, ['root'], [['child', 'outbound']]))['root']![0]!.links.find((l) => l.destination === 'rb.1')!
    expect(link.sort).toBe(served.sort)
    expect(served.event.timestamp).toBe(result.timestamp)
    // Undo still works, and reads back.
    expect(await egdb.undo()).not.toBeNull()
    expect(egdb.view().get('rb.1')?.values?.text).toBeUndefined()
  })

  it("a write's links and values carry its event, pending and once landed", async () => {
    const egdb = fresh({ readBack: false })
    await egdb.load(['root'], groups)
    const ops = [op.set('ev.1', 'type', 'list'), op.set('ev.1', 'text', 'x'), op.link('root', 'ev.1', 'child')]
    let sent!: ReturnType<Egdb['write']>
    sent = egdb.write(ops, { author: 'bob' })
    const linkOf = () => egdb.view().get('root')!.links['child\u0000outbound']!.find((l) => l.destination === 'ev.1')!
    // Pending: the author and the local time, seq 0.
    expect(linkOf().event).toMatchObject({ author: 'bob', seq: 0, branch })
    expect(egdb.view().get('ev.1')!.set?.text).toMatchObject({ author: 'bob', seq: 0 })
    const result = await sent
    // Landed: the server's seq per op, and its time.
    expect(linkOf().event).toEqual({ branch, author: 'bob', seq: result.first_seq + 2, timestamp: result.timestamp })
    const set = egdb.view().get('ev.1')!.set!
    expect(set.type).toEqual({ branch, author: 'bob', seq: result.first_seq, timestamp: result.timestamp })
    expect(set.text!.seq).toBe(result.first_seq + 1)
    // As the server has them.
    const served = (await server.client.links(branch, ['root'], [['child', 'outbound']]))['root']![0]!.links.find((l) => l.destination === 'ev.1')!
    expect(linkOf().event).toEqual(served.event)
    // A clear drops the key's event.
    await egdb.write(op.set('ev.1', 'text', null))
    expect(egdb.view().get('ev.1')!.set?.text).toBeUndefined()
  })

  it('the feed and loadSetBy say who set each value', async () => {
    const egdb = fresh()
    await egdb.loadAll(f.eq('type', 'list'), groups)
    expect(egdb.view().get('root.0')!.set).toBeUndefined()
    await egdb.loadSetBy({ keys: ['type'], pageSize: 5 })
    expect(egdb.view().get('root.0')!.set?.type).toMatchObject({ author: 'test' })
    expect(egdb.view().get('root.0')!.set?.text).toBeUndefined()
    await egdb.loadSetBy({ entities: ['root.1'] })
    expect(egdb.view().get('root.1')!.set?.text).toMatchObject({ author: 'test' })
    const stop = egdb.follow({ wait: 200 })
    try {
      await new Promise((r) => setTimeout(r, 300))
      const result = await server.client.write({ branch, author: 'elsewhere', ops: [op.set('root.0', 'text', 'changed')] })
      for (let i = 0; i < 100 && egdb.view().get('root.0')!.set?.text?.author !== 'elsewhere'; i++) await new Promise((r) => setTimeout(r, 50))
      expect(egdb.view().get('root.0')!.set?.text).toEqual({ branch, author: 'elsewhere', seq: result.first_seq, timestamp: result.timestamp })
      // An older event read later does not replace it.
      await egdb.loadSetBy({ entities: ['root.0'], keys: ['text'] })
      expect(egdb.view().get('root.0')!.set?.text?.author).toBe('elsewhere')
    } finally {
      stop()
    }
  })

  it('findLoaded gives what find would, from the cache', async () => {
    const egdb = fresh()
    await egdb.loadAll(f.notNull('type'), groups)
    for (const [filter, order] of [
      [f.eq('type', 'list'), undefined],
      [f.eq('type', 'task'), { value_asc: 'text' }],
      [f.containsIgnoreCase('text', 'ROOT.1'), { value_desc: 'text' }],
    ] as const) {
      const served = await server.client.find(branch, filter, { limit: 10_000, ...(order && { order }) })
      expect(egdb.findLoaded(filter, { ...(order && { order }) })).toEqual(served.rows.map((r) => r.id))
    }
    // has_link reads the loaded link groups.
    for (const filter of [
      f.hasLink('child', 'outbound'),
      f.hasLink('child', 'inbound'),
      f.and(f.eq('type', 'task'), f.not(f.hasLink('child', 'outbound'))),
      f.or(f.eq('type', 'list'), f.hasLink('child', 'inbound')),
    ]) {
      const served = await server.client.find(branch, filter, { limit: 10_000 })
      expect(served.rows.length).toBeGreaterThan(0)
      expect(egdb.findLoaded(filter)).toEqual(served.rows.map((r) => r.id))
    }
    const [leaf] = egdb.findLoaded(f.and(f.notNull('type'), f.not(f.hasLink('child', 'outbound'))))
    void egdb.write([op.link(leaf!, 'fl.2', 'child'), op.set('fl.2', 'type', 'task')])
    expect(egdb.findLoaded(f.hasLink('child', 'outbound'))).toContain(leaf)
    // A group that isn't loaded: not found.
    expect(egdb.findLoaded(f.hasLink('other', 'outbound'))).toEqual([])
    // Pending writes count; what is not loaded is not found.
    const fresh2 = fresh()
    expect(fresh2.findLoaded(f.eq('type', 'list'))).toEqual([])
    void egdb.write(op.set('fl.1', 'type', 'odd'))
    expect(egdb.findLoaded(f.eq('type', 'odd'))).toEqual(['fl.1'])
    expect(egdb.findLoaded(f.eq('type', 'odd'), { include_archived: true })).toEqual(['fl.1'])
  })

  it('batch shows its writes at once and sends them as one write, undone whole', async () => {
    const egdb = fresh({ ordered: true })
    await egdb.loadAll(f.notNull('type'), groups)
    const sends = vi.spyOn(server.client, 'write')
    const at = Date.now() - 1000
    let inner: Promise<unknown>[] = []
    const answer = egdb.batch(() => {
      const a = egdb.write(op.set('bt.s', 'type', 'script'), { timestamp: at })
      // Reads later in the same batch see it: values, findLoaded and has_link.
      expect(egdb.view().get('bt.s')?.values).toEqual({ type: 'script' })
      expect(egdb.findLoaded(f.eq('type', 'script'))).toEqual(['bt.s'])
      const b = egdb.write([op.set('bt.t', 'type', 'task'), op.link('bt.t', 'bt.s', 'child')])
      const c = egdb.batch(() => egdb.write(op.set('bt.t', 'text', 'nested')))
      expect(egdb.findLoaded(f.hasLink('child', 'outbound'))).toContain('bt.t')
      expect(sends).not.toHaveBeenCalled()
      inner = [a, b, c]
      return 42
    })
    expect(answer).toBe(42)
    const results = await Promise.all(inner)
    const calls = sends.mock.calls.map((c) => c[0])
    sends.mockRestore()
    expect(calls).toHaveLength(1)
    expect(calls[0]!.ops).toHaveLength(4)
    expect(calls[0]!.timestamp).toBe(at)
    expect(new Set(results.map((r) => JSON.stringify(r))).size).toBe(1)
    expect(await value(server.client, branch, 'bt.t', 'text')).toBe('nested')
    // One undo takes the whole batch off.
    expect(await egdb.undo()).not.toBeNull()
    for (const [entity, key] of [['bt.s', 'type'], ['bt.t', 'type'], ['bt.t', 'text']] as const) {
      expect(await value(server.client, branch, entity, key)).toBeNull()
    }
  })

  it('batch joins runs of one author, and sends what was held when fn throws', async () => {
    const egdb = fresh()
    const sends = vi.spyOn(server.client, 'write')
    let held: Promise<unknown>[] = []
    expect(() =>
      egdb.batch(() => {
        held = [
          egdb.write(op.set('bt.1', 'n', 1)),
          egdb.write(op.set('bt.1', 'n', 2)),
          egdb.write(op.set('bt.2', 'n', 1), { author: 'bob' }),
          egdb.write(op.set('bt.3', 'n', 1)),
        ]
        throw new Error('boom')
      }),
    ).toThrow('boom')
    await Promise.all(held)
    const calls = sends.mock.calls.map((c) => [c[0].author, c[0].ops.length])
    sends.mockRestore()
    expect(calls).toEqual([
      ['test', 2],
      ['bob', 1],
      ['test', 1],
    ])
    expect(await value(server.client, branch, 'bt.1', 'n')).toBe(2)
    expect(await authorOf('bt.2')).toBe('bob')
    // An empty batch sends nothing.
    expect(egdb.batch(() => 'x')).toBe('x')
  })
})
