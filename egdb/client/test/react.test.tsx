// @vitest-environment jsdom
import { act, renderHook, waitFor } from '@testing-library/react'
import type { ReactNode } from 'react'
import { afterAll, beforeAll, describe, expect, it } from 'vitest'
import { f } from '../src/filter.js'
import { op } from '../src/ops.js'
import { EgdbProvider, useFind, useUndo, useWalk, useWalkList, useWrite } from '../src/react/index.js'
import { Egdb } from '../src/store.js'
import type { WalkQuery } from '../src/walk.js'
import { haveServer, startServer, treeOps, type Running } from './server.js'

const query: WalkQuery = { follow: { list: [['child', 'outbound', 'list'], ['child', 'outbound', 'task']] } }

describe.skipIf(!haveServer)('hooks', () => {
  let server: Running
  let branch: string
  let order: string[]

  beforeAll(async () => {
    server = await startServer()
    branch = await server.client.createBranch(crypto.randomUUID())
    await server.client.write({ branch, author: 'test', ops: treeOps(5, 6) })
    const all = await server.client.walk(branch, { start: ['root'], follow: query.follow, options: { steps: 100_000 } })
    order = all.paths.map((p) => p.join('/'))
    expect(order.length).toBeGreaterThan(1000)
  })
  afterAll(() => server?.stop())

  const wrapper = (egdb: Egdb) =>
    function Wrapper({ children }: { children?: ReactNode }) {
      return <EgdbProvider egdb={egdb}>{children}</EgdbProvider>
    }
  const fresh = () => new Egdb({ client: server.client, branch, author: 'test' })

  it('useWalk renders at once, fills in, and shows writes at once', async () => {
    const egdb = fresh()
    const { result } = renderHook(
      () => ({ walk: useWalk({ root: ['root'], follow: query.follow, limit: 40 }), writer: useWrite() }),
      { wrapper: wrapper(egdb) },
    )
    expect(result.current.walk.rows[0]).toMatchObject({ id: 'root', status: 'loading' })
    await waitFor(() => expect(result.current.walk.loading).toBe(false))
    expect(result.current.walk.rows.map((r) => r.path.join('/'))).toEqual(order.slice(0, 40))

    let done!: Promise<unknown>
    act(() => {
      done = result.current.writer.write([op.set('root.0', 'text', 'renamed'), op.unlink('root', 'root.1', 'child')])
    })
    // Before the server answers.
    expect(result.current.walk.rows[1]!.values?.text).toBe('renamed')
    expect(result.current.walk.rows.some((r) => r.id === 'root.1')).toBe(false)
    await act(() => done)
    expect(result.current.walk.rows[1]!.values?.text).toBe('renamed')
    await act(() => egdb.write(op.link('root', 'root.1', 'child', { explicit: 1 })))
  })

  it('folding redraws from the cache, with no request', async () => {
    const egdb = fresh()
    let collapsed: string[][] = []
    const { result, rerender } = renderHook(
      () => useWalk({ root: ['root'], follow: query.follow, collapsed, limit: 30 }),
      { wrapper: wrapper(egdb) },
    )
    await waitFor(() => expect(result.current.loading).toBe(false))
    let calls = 0
    const walk = egdb.client.walk.bind(egdb.client)
    egdb.client.walk = (...args) => (calls++, walk(...args))
    collapsed = [['root', 'root.0']]
    rerender()
    expect(result.current.rows.map((r) => r.id).slice(0, 3)).toEqual(['root', 'root.0', 'root.1'])
    expect(result.current.rows[1]!.collapsed).toBe(true)
    // The rows past the old window may need a preload (the walk's cache holds
    // only the entities on its paths); the fold itself did not.
    await waitFor(() => expect(result.current.rows.length).toBe(30))
    expect(calls).toBeLessThanOrEqual(1)
  })

  it('useWalk with a range keeps the anchor near the range and rebases at the top', async () => {
    const egdb = fresh()
    let range = { start: 0, end: 30 }
    const shifts: number[] = []
    const { result, rerender } = renderHook(
      () => useWalk({ root: ['root'], follow: query.follow, range, onShift: (s) => shifts.push(s) }),
      { wrapper: wrapper(egdb) },
    )
    await waitFor(() => expect(result.current.loading).toBe(false))
    expect(result.current.rowAt(0)!.id).toBe('root')
    const paths = (from: number, to: number) =>
      Array.from({ length: to - from }, (_, i) => result.current.rowAt(from + i)?.path.join('/'))

    // Scrolling inside a chunk calculates nothing again.
    const rows = result.current.rows
    range = { start: 2, end: 30 }
    rerender()
    expect(result.current.rows).toBe(rows)

    // Scroll down in steps, as a table would.
    for (let start = 20; start <= 600; start += 20) {
      range = { start, end: start + 30 }
      rerender()
      await waitFor(() => expect(result.current.loading).toBe(false))
    }
    await waitFor(() => expect(paths(600, 630)).toEqual(order.slice(600, 630)))
    expect(result.current.anchorIndex).toBeGreaterThan(400)
    expect(result.current.count).toBeGreaterThan(630)

    // Fold a big subtree far above the screen: the rows on screen stay where they are.
    const before = paths(600, 630)
    const anchorIndex = result.current.anchorIndex
    const { result: folded, rerender: refold } = renderHook(
      () =>
        useWalk({
          root: ['root'],
          follow: query.follow,
          collapsed: [['root', 'root.0']],
          range,
          initialAnchor: { path: result.current.anchor, index: anchorIndex },
          onShift: (s) => shifts.push(s),
        }),
      { wrapper: wrapper(egdb) },
    )
    await waitFor(() => expect(folded.current.loading).toBe(false))
    expect(Array.from({ length: 30 }, (_, i) => folded.current.rowAt(600 + i)?.path.join('/'))).toEqual(before)

    // Scroll back to the top: the folded rows are gone, so indices shift up to 0.
    for (let start = 580; start >= 0; start -= 20) {
      range = { start, end: start + 30 }
      refold()
      await waitFor(() => expect(folded.current.loading).toBe(false))
      if (shifts.length > 0) break
    }
    expect(shifts.length).toBeGreaterThan(0)
    expect(shifts[0]).toBeLessThan(0)
  })

  it('renumbers many rows above the anchor in one shift', async () => {
    // Load the whole tree first, so every row above the anchor is known.
    const egdb = new Egdb({ client: server.client, branch, author: 'test', preloadSteps: 100_000 })
    await egdb.preloadWalk(['root'], query, ['root'], 'forward')
    const shifts: number[] = []
    const anchor = order[1500]!.split('/')
    // A table scrolls with each shift, as the demo does.
    let range = { start: 0, end: 30 }
    const { result, rerender } = renderHook(
      () =>
        useWalk({
          root: ['root'],
          follow: query.follow,
          range,
          initialAnchor: { path: anchor, index: 0 },
          maxShift: 5000,
          onShift: (s) => {
            shifts.push(s)
            range = { start: range.start + s, end: range.end + s }
          },
        }),
      { wrapper: wrapper(egdb) },
    )
    await waitFor(() => expect(shifts.length).toBeGreaterThan(0))
    expect(result.current.anchorIndex).toBe(1500)
    expect(shifts).toEqual([1500])
    rerender()
    expect(result.current.rowAt(1500)?.path).toEqual(anchor)
  })

  it('goes back to the top when too many rows turn up above row 0', async () => {
    const egdb = new Egdb({ client: server.client, branch, author: 'test', preloadSteps: 100_000 })
    await egdb.preloadWalk(['root'], query, ['root'], 'forward')
    const shifts: number[] = []
    const { result } = renderHook(
      () =>
        useWalk({
          root: ['root'],
          follow: query.follow,
          range: { start: 10, end: 40 },
          initialAnchor: { path: order[1500]!.split('/'), index: 10 },
          onShift: (s) => shifts.push(s),
        }),
      { wrapper: wrapper(egdb) },
    )
    await waitFor(() => expect(result.current.anchor).toEqual(['root']))
    expect(result.current.anchorIndex).toBe(0)
    expect(shifts).toEqual([-10])
    expect(result.current.rowAt(10)?.path.join('/')).toBe(order[10])
  })

  it('clearing a filter keeps the row that was on top', async () => {
    const egdb = new Egdb({ client: server.client, branch, author: 'test' })
    const target = order[300]!.split('/')
    await egdb.write(op.set(target.at(-1)!, 'text', 'giraffe'))
    let include: ReturnType<typeof f.eq> | undefined = f.containsIgnoreCase('text', 'giraffe')
    let range = { start: 0, end: 30 }
    const shifts: number[] = []
    const { result, rerender } = renderHook(
      () =>
        useWalk({
          root: ['root'],
          follow: query.follow,
          include,
          range,
          onShift: (s) => {
            shifts.push(s)
            range = { start: range.start + s, end: range.end + s }
          },
        }),
      { wrapper: wrapper(egdb) },
    )
    await waitFor(() => expect(result.current.rowAt(0)?.path).toEqual(target))
    include = undefined
    rerender()
    await waitFor(() => expect(shifts.length).toBeGreaterThan(0))
    await waitFor(() => expect(result.current.loading).toBe(false))
    rerender()
    expect(shifts).toEqual([300])
    expect(range.start).toBe(300)
    expect(result.current.rowAt(300)?.path).toEqual(target)
  })

  it('redo sends an undone batch again', async () => {
    const egdb = fresh()
    const { result } = renderHook(
      () => ({ walk: useWalk({ root: ['root'], follow: query.follow, limit: 3 }), writer: useWrite(), history: useUndo() }),
      { wrapper: wrapper(egdb) },
    )
    await waitFor(() => expect(result.current.walk.loading).toBe(false))
    const text = () => result.current.walk.rows[1]!.values?.text
    const original = text()
    await act(() => result.current.writer.set('root.0', 'text', 'v1'))
    await act(() => result.current.writer.set('root.0', 'text', 'v2'))
    expect(result.current.history).toEqual({ undo: 2, redo: 0 })
    await act(() => result.current.writer.undo())
    await act(() => result.current.writer.undo())
    expect(text()).toBe(original)
    expect(result.current.history).toEqual({ undo: 0, redo: 2 })
    let redone!: Promise<unknown>
    act(() => {
      redone = result.current.writer.redo()!
    })
    expect(text()).toBe('v1') // optimistic
    await act(() => redone)
    await act(() => result.current.writer.redo()!)
    expect(text()).toBe('v2')
    expect(result.current.history).toEqual({ undo: 2, redo: 0 })
    // A new write clears what can be redone.
    await act(() => result.current.writer.undo())
    await act(() => result.current.writer.set('root.0', 'text', original as string))
    expect(result.current.history).toEqual({ undo: 2, redo: 0 })
  })

  it('undo shows at once, and redo puts links back in their places', async () => {
    const egdb = fresh()
    const { result } = renderHook(
      () => ({ walk: useWalk({ root: ['root'], follow: query.follow, limit: 3 }), writer: useWrite(), history: useUndo() }),
      { wrapper: wrapper(egdb) },
    )
    await waitFor(() => expect(result.current.walk.loading).toBe(false))
    const children = () => egdb.view().get('root')!.links['child\u0000outbound']!.map((l) => [l.destination, l.sort])
    const before = children()
    const text = () => result.current.walk.rows[1]!.values?.text
    const original = text()

    // Undo before the write is even confirmed: both show at once, in order.
    let undone!: Promise<unknown>
    act(() => {
      void result.current.writer.write([op.set('root.0', 'text', 'gone'), op.unlink('root', 'root.2', 'child')])
      undone = result.current.writer.undo()
    })
    expect(text()).toBe(original)
    expect(children()).toEqual(before)
    expect(result.current.history).toEqual({ undo: 0, redo: 1 })
    await act(() => undone)
    expect(text()).toBe(original)
    expect(children()).toEqual(before)
    await act(() => egdb.refresh())
    expect(children()).toEqual(before)

    // A link added at the end comes back at the same sort on redo, not at a new time.
    await act(() => result.current.writer.write([op.set('late', 'type', 'list'), op.link('root', 'late', 'child')]))
    const added = children().find(([id]) => id === 'late')!
    act(() => {
      undone = result.current.writer.undo()
    })
    expect(children().some(([id]) => id === 'late')).toBe(false)
    let redone!: Promise<unknown>
    act(() => {
      redone = result.current.writer.redo()!
    })
    expect(children().some(([id]) => id === 'late')).toBe(true)
    await act(() => Promise.all([undone, redone]))
    await act(() => egdb.refresh())
    expect(children().find(([id]) => id === 'late')).toEqual(added)
    await act(() => result.current.writer.write([op.unlink('root', 'late', 'child'), op.archive('late')]))
  })

  it("undo never removes the same author's newer batch from another client", async () => {
    const mine = fresh()
    const theirs = fresh()
    await mine.load(['undo.n'])
    await mine.write(op.set('undo.n', 'text', 'mine'))
    await theirs.write(op.set('undo.m', 'text', 'theirs'))
    const undone = mine.undo()
    expect(mine.view().get('undo.n')!.values?.text).toBeUndefined() // optimistic
    await expect(undone).rejects.toThrow(/newest batch/)
    // Refused: the batch shows again, and can still be undone once theirs is.
    expect(mine.view().get('undo.n')!.values?.text).toBe('mine')
    expect(mine.store.get(mine.undoAtom)).toEqual({ undo: 1, redo: 0 })
    expect((await server.client.values(branch, ['undo.m']))['undo.m']?.text).toBe('theirs')
    await theirs.undo()
    await mine.undo()
    expect((await server.client.values(branch, ['undo.n']))['undo.n']?.text).toBeUndefined()
  })

  it('useFind pages and takes in local writes', async () => {
    const egdb = fresh()
    const { result } = renderHook(
      () => ({ find: useFind({ filter: f.eq('type', 'list'), limit: 10, pageSize: 5 }), writer: useWrite() }),
      { wrapper: wrapper(egdb) },
    )
    await waitFor(() => expect(result.current.find.rows).toHaveLength(10))
    expect(result.current.find.rows.every((r) => r.values?.type === 'list')).toBe(true)
    const first = result.current.find.rows[0]!.id
    const writes: Promise<unknown>[] = []
    act(() => {
      writes.push(result.current.writer.write([op.set('!first', 'type', 'list')]))
    })
    expect(result.current.find.rows[0]!.id).toBe('!first')
    act(() => {
      writes.push(result.current.writer.set(first, 'type', 'task'))
    })
    expect(result.current.find.rows.some((r) => r.id === first)).toBe(false)
    await act(() => Promise.all(writes))
    expect(result.current.find.rows[0]!.id).toBe('!first')
    expect(result.current.find.rows.some((r) => r.id === first)).toBe(false)
  })

  it('useFind shows what the cache holds before the server answers, then fills in', async () => {
    const egdb = fresh()
    const all = await egdb.loadAll(f.eq('type', 'list'), [], { order: 'entity_id' })
    const held = all.slice(0, 3)
    const cached = fresh()
    await cached.load(held)
    const { result } = renderHook(() => useFind({ filter: f.eq('type', 'list'), limit: 100_000 }), { wrapper: wrapper(cached) })
    expect(result.current.rows.map((r) => r.id)).toEqual(held)
    await waitFor(() => expect(result.current.done).toBe(true))
    expect(result.current.rows.map((r) => r.id)).toEqual(all)
    const { result: off } = renderHook(() => useFind({ filter: f.eq('type', 'list'), fromCache: false }), { wrapper: wrapper(fresh()) })
    expect(off.current.rows).toEqual([])
  })

  it('discardUnused forgets what no hook reads, and it loads again when needed', async () => {
    // A branch of its own: the tests above change the tree.
    const own = await server.client.createBranch(crypto.randomUUID())
    await server.client.write({ branch: own, author: 'test', ops: treeOps(5, 6) })
    const egdb = new Egdb({ client: server.client, branch: own, author: 'test' })
    let range = { start: 0, end: 30 }
    let type = 'list'
    let limit = 5
    const { result, rerender } = renderHook(
      () => ({
        walk: useWalk({ root: ['root'], follow: query.follow, range }),
        find: useFind({ filter: f.eq('type', type), limit, pageSize: 10 }),
      }),
      { wrapper: wrapper(egdb) },
    )
    const size = () => egdb.store.get(egdb.cacheAtom).base.size
    const settled = () =>
      waitFor(() => {
        expect(result.current.walk.loading || result.current.find.loading).toBe(false)
        expect(result.current.find.rows).toHaveLength(limit)
      })
    await settled()
    type = 'task'
    rerender()
    await settled()
    // A write that undo can reach stays, though nothing shows it.
    await act(() => egdb.write(op.set('discard.1', 'text', 'x')))
    await act(async () => void (await egdb.loadAll(f.notNull('type'), [['child', 'outbound']])))
    expect(size()).toBeGreaterThanOrEqual(order.length)

    let requests = 0
    for (const name of ['walk', 'find', 'values', 'links'] as const) {
      const call = egdb.client[name].bind(egdb.client) as (...args: unknown[]) => unknown
      egdb.client[name] = ((...args: unknown[]) => (requests++, call(...args))) as never
    }
    const before = { walk: result.current.walk.rows, find: result.current.find.rows }
    const held = size()
    let gone = 0
    act(() => void (gone = egdb.discardUnused()))
    expect(gone).toBe(held - size())
    expect(size()).toBeLessThan(400)
    expect(egdb.view().get('discard.1')?.values?.text).toBe('x')
    // The same rows, with nothing to load; and a second press finds nothing more.
    expect(result.current.walk.rows).toEqual(before.walk)
    expect(result.current.find.rows).toEqual(before.find)
    act(() => void (gone = egdb.discardUnused()))
    expect(gone).toBe(0)
    await act(() => new Promise((r) => setTimeout(r, 50)))
    expect(requests).toBe(0)

    // More rows of the find, the earlier find, and rows further down the walk all load.
    limit = 25
    rerender()
    await settled()
    expect(result.current.find.rows.every((r) => r.status === 'ready')).toBe(true)
    type = 'list'
    range = { start: 180, end: 210 }
    rerender()
    await settled()
    expect(requests).toBeGreaterThan(0)
    expect(result.current.find.rows.every((r) => r.values?.type === 'list')).toBe(true)
    await waitFor(() => expect(result.current.walk.rowAt(209)?.path.join('/')).toBe(order[209]))
  })

  it('a manual walk with autoLoad loads by itself near the end of the data, one load at a time, and stops when one fails', async () => {
    const own = await server.client.createBranch(crypto.randomUUID())
    await server.client.write({ branch: own, author: 'test', ops: treeOps(5, 6) })
    const egdb = new Egdb({ client: server.client, branch: own, author: 'test' })
    const steps: unknown[] = []
    let running = 0
    let most = 0
    let broken = true
    const walk = egdb.client.walk.bind(egdb.client)
    egdb.client.walk = async (b, request) => {
      steps.push(request.options?.steps)
      most = Math.max(most, ++running)
      try {
        if (broken) throw new Error('down')
        return await walk(b, request)
      } finally {
        running--
      }
    }
    try {
      let range = { start: 0, end: 30 }
      let include: ReturnType<typeof f.eq> | undefined
      let autoLoad: number | undefined
      const { result, rerender } = renderHook(
        () =>
          useWalk({
            root: ['root'],
            follow: query.follow,
            range,
            include,
            manual: true,
            autoLoad,
            onShift: (s) => (range = { start: Math.max(0, range.start + s), end: Math.max(0, range.start + s) + 30 }),
          }),
        { wrapper: wrapper(egdb) },
      )
      const now = () => result.current
      const idle = () => act(() => new Promise((r) => setTimeout(r, 60)))
      await idle()
      expect(steps).toEqual([])

      // The server is down: one try, then it waits to be asked.
      autoLoad = 100
      rerender()
      await idle()
      expect(steps).toEqual([100])
      expect(now()).toMatchObject({ stalled: true, loading: false, more: { forward: true } })
      broken = false
      await act(() => now().loadMore(100))
      await idle()

      // As far as the rows near the screen need, and no further.
      expect(now()).toMatchObject({ stalled: false, loading: false, more: { forward: false } })
      const sent = steps.length
      expect(sent).toBeLessThan(6)
      const goTo = (start: number) => {
        range = { start, end: start + 30 }
        rerender()
      }
      for (let start = 40; start <= 400; start += 40) {
        goTo(start)
        await waitFor(() => expect(now().rowAt(start + 29)?.path.join('/')).toBe(order[start + 29]))
      }
      expect(steps.length).toBeGreaterThan(sent)

      // Upwards too, after a discard.
      await idle()
      act(() => void egdb.discardUnused())
      for (let start = 360; start >= 0; start -= 40) {
        goTo(start)
        await waitFor(() => expect(now().rowAt(start)?.path.join('/')).toBe(order[start]))
      }

      // A search with no match goes through the whole tree, then ends.
      include = f.eq('text', 'no such text')
      autoLoad = 1000
      rerender()
      await waitFor(() => expect(now()).toMatchObject({ count: 0, atEnd: true, loading: false, stalled: false }), { timeout: 5000 })
      expect(most).toBe(1)
    } finally {
      egdb.client.walk = walk
    }
  })

  it('useWalkList: a window that moves over the walk, loads, searches, folds and survives a discard', async () => {
    const own = await server.client.createBranch(crypto.randomUUID())
    await server.client.write({ branch: own, author: 'test', ops: treeOps(5, 6) })
    const egdb = new Egdb({ client: server.client, branch: own, author: 'test' })
    let most = 0
    let running = 0
    let calls = 0
    let broken = false
    const walk = egdb.client.walk.bind(egdb.client)
    egdb.client.walk = async (...args) => {
      calls++
      most = Math.max(most, ++running)
      try {
        if (broken) throw new Error('down')
        return await walk(...args)
      } finally {
        running--
      }
    }
    try {
      let params: Partial<Parameters<typeof useWalkList>[0]> = { load: 'manual', chunk: 100 }
      let scrolled = 0
      const { result, rerender } = renderHook(
        () => useWalkList({ root: ['root'], follow: query.follow, size: 30, margin: 10, onShift: (by) => (scrolled += by), ...params }),
        { wrapper: wrapper(egdb) },
      )
      const now = () => result.current
      const set = (next: typeof params) => ((params = { ...params, ...next }), rerender())
      const at = (index: number) => now().rowAt(index)?.path.join('/')
      const idle = () => act(() => new Promise((r) => setTimeout(r, 60)))

      await idle()
      expect(calls).toBe(0)
      expect(now()).toMatchObject({ count: 0, before: 'end', after: 'missing' })
      await act(() => now().load('after'))
      await idle()
      expect(calls).toBe(1)
      // Loaded, but only worked out as far as the window needs.
      expect(now().after).toBe('more')
      act(() => now().moveTo(50))
      expect(now().after).toBe('missing')
      expect(now().count).toBeGreaterThanOrEqual(100)
      act(() => now().moveTo(0))
      expect(now().rows.map((r) => r.path.join('/'))).toEqual(order.slice(0, now().rows.length))

      // A failed load is not repeated until asked.
      broken = true
      set({ load: 'auto' })
      act(() => now().moveTo(70))
      await idle()
      expect(calls).toBe(2)
      expect(now().after).toBe('failed')
      broken = false
      await act(() => now().load('after'))
      await idle()

      for (let index = 100; index <= 400; index += 50) {
        act(() => (index % 100 ? now().move(50) : now().moveTo(index)))
        await waitFor(() => expect([at(index), at(index + 29)]).toEqual([order[index], order[index + 29]]))
      }

      // A discard keeps the rows on screen; the ones above load again.
      await idle()
      scrolled = 0
      act(() => void egdb.discardUnused())
      expect(scrolled).toBeLessThan(0)
      expect(at(400 + scrolled)).toBe(order[400])
      for (let i = 0; i < 40 && now().before !== 'end'; i++) {
        scrolled = 0
        act(() => now().moveTo(1))
        await idle()
        // As a table does once it has scrolled.
        act(() => now().moveTo(1 + scrolled))
      }
      act(() => now().moveTo(0))
      await waitFor(() => expect(at(0)).toBe('root'))
      expect(now().rows.map((r) => r.path.join('/'))).toEqual(order.slice(0, now().rows.length))

      // Folding needs no load, and keeps what follows.
      const fold = ['root', 'root.0']
      set({ collapsed: [fold] })
      expect([at(1), at(2)]).toEqual(['root/root.0', 'root/root.1'])
      set({ collapsed: [] })
      expect(at(2)).toBe(order[2])

      // A search starts at the top; taking it off keeps the first row's place.
      const match = order[300]!.split('/')
      set({ include: f.eq('text', `item ${match[match.length - 1]}`), chunk: 1000 })
      await waitFor(() => expect(now()).toMatchObject({ count: 1, before: 'end', after: 'end' }))
      expect(at(0)).toBe(order[300])
      // An entity that the search passed over shows as soon as it matches.
      const hidden = order[500]!.split('/')
      act(() => void egdb.write(op.set(hidden[hidden.length - 1]!, 'text', `item ${match[match.length - 1]}`)))
      expect(now().count).toBe(2)
      expect(at(1)).toBe(order[500])
      act(() => now().moveTo(1))
      scrolled = 0
      set({ include: undefined })
      await idle()
      expect(at(1 + scrolled)).toBe(order[500])

      set({ include: f.eq('text', 'never') })
      await waitFor(() => expect(now()).toMatchObject({ count: 0, after: 'end' }))
      expect(now().size.checkpoints).toBeGreaterThan(10)
      expect(most).toBe(1)
    } finally {
      egdb.client.walk = walk
    }
  })

  it('a manual walk loads only when asked, a stretch at a time, and ends where the data does', async () => {
    const own = await server.client.createBranch(crypto.randomUUID())
    await server.client.write({ branch: own, author: 'test', ops: treeOps(5, 6) })
    const egdb = new Egdb({ client: server.client, branch: own, author: 'test' })
    const steps: unknown[] = []
    const walk = egdb.client.walk.bind(egdb.client)
    egdb.client.walk = (b, request) => (steps.push(request.options?.steps), walk(b, request))
    try {
      let range = { start: 0, end: 30 }
      let include: ReturnType<typeof f.eq> | undefined
      let collapsed: string[][] = []
      const { result, rerender } = renderHook(
        () => ({
          walk: useWalk({
            root: ['root'],
            follow: query.follow,
            range,
            include,
            collapsed,
            manual: true,
            onShift: (s) => (range = { start: Math.max(0, range.start + s), end: Math.max(0, range.start + s) + 30 }),
          }),
          writer: useWrite(),
        }),
        { wrapper: wrapper(egdb) },
      )
      const now = () => result.current.walk
      const idle = () => act(() => new Promise((r) => setTimeout(r, 40)))
      const paths = () => now().rows.map((r) => r.path.join('/'))
      await idle()
      expect(steps).toEqual([])
      expect(now()).toMatchObject({ count: 0, atEnd: false, loading: false, more: { forward: true, backward: false } })

      await act(() => now().loadMore(100))
      await idle()
      expect(steps).toEqual([100])
      expect(now().loading).toBe(false)
      const goTo = (start: number) => {
        range = { start, end: start + 30 }
        rerender()
      }
      goTo(80)
      const loaded = now().count
      expect(loaded).toBeGreaterThanOrEqual(100)
      expect(loaded).toBeLessThan(110)
      expect(now().more.forward).toBe(true)
      expect(paths()).toEqual(order.slice(now().first, loaded))
      // Known from anywhere, until the data changes.
      goTo(0)
      expect(now().count).toBe(loaded)
      await idle()
      expect(steps).toEqual([100])

      // Further, from a scrolled place.
      goTo(80)
      await act(() => now().loadMore(300))
      goTo(350)
      goTo(370)
      await idle()
      expect(steps).toEqual([100, 300])
      expect(paths()).toEqual(order.slice(now().first, now().first + now().rows.length))
      expect(now().rowAt(370)?.path.join('/')).toBe(order[370])

      // After a discard, what is above loads only when asked, at the same indexes.
      act(() => void egdb.discardUnused())
      goTo(260)
      goTo(240)
      expect(now().more.backward).toBe(true)
      await idle()
      expect(steps).toHaveLength(2)
      await act(() => now().loadMore(1000, 'backward'))
      goTo(200)
      expect(now().rowAt(200)?.path.join('/')).toBe(order[200])

      // A search with no match so far: no rows, and still nothing by itself.
      include = f.eq('text', 'no such text')
      rerender()
      await idle()
      expect(now()).toMatchObject({ count: 0, more: { forward: true } })
      expect(steps).toHaveLength(3)
      for (let i = 0; i < 50 && now().more.forward; i++) await act(() => now().loadMore(1000))
      expect(now()).toMatchObject({ count: 0, atEnd: true, more: { forward: false, backward: false } })

      // Rows count from the top again, though the range has not moved.
      expect(now().anchorIndex).toBe(0)

      // All of it is loaded; a write then leaves no gap.
      include = undefined
      goTo(0)
      await act(() => result.current.writer.write([op.set('new', 'type', 'task'), op.link('root', 'new', 'child', { explicit: -1 })]))
      await idle()
      expect(now().rowAt(1)?.id).toBe('new')
      const sent = steps.length
      // A task given a child becomes a list, and its links are known.
      await act(() => result.current.writer.write([op.set('new', 'type', 'list'), op.set('new2', 'type', 'task'), op.link('new', 'new2', 'child')]))
      await idle()
      expect(now().rowAt(2)?.id).toBe('new2')
      expect(now().rowAt(29)).toBeDefined()
      collapsed = [['root', 'new']]
      rerender()
      expect(now().rowAt(2)?.id).not.toBe('new2')
      expect(steps).toHaveLength(sent)
    } finally {
      egdb.client.walk = walk
    }
  })
})
