import { describe, expect, it } from 'vitest'
import { groupKey, type EntityRecord } from '../src/cache.js'
import { f } from '../src/filter.js'
import { WalkList, type WalkListOptions } from '../src/list.js'
import type { Path } from '../src/types.js'
import { computeWindow, type WalkQuery } from '../src/walk.js'

const child = groupKey('child', 'outbound')
const follow: WalkQuery['follow'] = { list: [['child', 'outbound', 'list'], ['child', 'outbound', 'task']] }

/** A cache whose records are replaced when they change, as the real one's are. */
class Tree {
  base = new Map<string, EntityRecord>()
  set(id: string, type: string, text: string, kids: string[]) {
    const links = kids.map((k, i) => ({ source: id, destination: k, link_type: 'child', sort: i, event: null }))
    this.base = new Map(this.base).set(id, { id, values: { type, text }, links: { [child]: links } })
  }
  kids(id: string) {
    return this.base.get(id)!.links[child]!.map((l) => l.destination)
  }
  change(id: string, to: { type?: string; text?: string; kids?: string[] }) {
    const { values } = this.base.get(id)!
    this.set(id, to.type ?? (values!.type as string), to.text ?? (values!.text as string), to.kids ?? this.kids(id))
  }
}

function random(seed: number) {
  return () => {
    seed = (seed * 1664525 + 1013904223) >>> 0
    return seed / 2 ** 32
  }
}

function grow(next: () => number, size: number) {
  const tree = new Tree()
  const kids = new Map<string, string[]>([['root', []]])
  const lists = ['root']
  for (let i = 0; i < size; i++) {
    const id = `n${i}`
    kids.get(lists[Math.floor(next() * lists.length)]!)!.push(id)
    kids.set(id, [])
    if (next() < 0.4) lists.push(id)
  }
  for (const [id, k] of kids) tree.set(id, lists.includes(id) ? 'list' : next() < 0.1 ? 'note' : 'task', next() < 0.05 ? 'hit' : 'no', k)
  return tree
}

const truth = (tree: Tree, query: WalkQuery) =>
  computeWindow(tree.base, { root: ['root'], query, offset: 0, limit: 1e6, maxSteps: Infinity }).rows.map((r) => r.key)
const keys = (list: WalkList) => list.rows(0, list.count).map((r) => r.key)

describe('WalkList', () => {
  const cases: [string, WalkQuery['include'], WalkListOptions][] = [
    ['all rows', undefined, {}],
    ['a search', f.eq('text', 'hit'), {}],
    ['a search with few checkpoints', f.eq('text', 'hit'), { checkpointEvery: 1000 }],
    ['a search with many checkpoints', f.eq('text', 'hit'), { checkpointEvery: 1 }],
  ]
  for (const [name, include, options] of cases) {
    it(`${name}: equals a fresh walk after any edits, folds and moves`, () => {
      for (let seed = 1; seed <= 25; seed++) {
        const next = random(seed)
        const pick = <T,>(from: readonly T[]) => from[Math.floor(next() * from.length)]!
        const tree = grow(next, 300)
        const ids = [...tree.base.keys()].filter((id) => id !== 'root')
        // Unlimited ids kept, except for steps that pass over more linked entities of other types than a step holds.
        const list = new WalkList(['root'], { follow, include }, { maxPassed: Infinity, ...options })
        let collapsed: Path[] = []
        for (let round = 0; round < 60; round++) {
          for (let n = Math.floor(next() * 3); n >= 0; n--) {
            const id = pick(ids)
            const dice = next()
            if (dice < 0.3) tree.change(id, { text: next() < 0.5 ? 'hit' : 'no' })
            else if (dice < 0.5) tree.change(id, { type: pick(['list', 'task', 'note']) })
            else if (dice < 0.75) {
              // Move a child (with its subtree) somewhere else, perhaps under itself.
              const from = [...tree.base.keys()].find((p) => tree.kids(p).includes(id))
              if (from) tree.change(from, { kids: tree.kids(from).filter((k) => k !== id) })
              const to = pick(['root', ...ids])
              const kids = tree.kids(to)
              kids.splice(Math.floor(next() * (kids.length + 1)), 0, id)
              tree.change(to, { kids })
            } else if (collapsed.length > 0 && dice < 0.85) collapsed = collapsed.filter((p) => p !== pick(collapsed))
            else {
              const row = pick(list.count > 0 ? list.rows(0, list.count) : [null])
              if (row && row.depth > 0) collapsed = [...collapsed, row.path]
            }
          }
          const want = truth(tree, { follow, include, collapsed })
          const whole = next() < 0.3
          list.refresh(tree.base, collapsed, 20, whole ? Infinity : 20)
          const upTo = whole ? want.length : Math.min(want.length, list.top + 20)
          expect(keys(list).slice(0, upTo), `seed ${seed} round ${round}`).toEqual(want.slice(0, upTo))
          if (whole) expect(list.after).toBe('end')
          list.moveTo(Math.floor(next() * list.count))
        }
      }
    })
  }

  it('starts anywhere, and finds the rows above', () => {
    const tree = grow(random(7), 400)
    const all = truth(tree, { follow })
    for (const at of [1, 30, 200, all.length - 1]) {
      const list = new WalkList(['root'], { follow }, {}, all[at]!.split('\u0000'))
      for (let i = 0; i < 100 && list.before !== 'end'; i++) {
        list.refresh(tree.base, [], 20, 20)
        if (i === 0) expect([list.path(list.top)!.join('\u0000'), list.shift]).toEqual([all[at], Math.min(at, 20)])
        list.moveTo(0)
      }
      list.refresh(tree.base, [], 20, Infinity)
      expect(keys(list)).toEqual(all)
    }
  })

  it('keeps the first row on screen in place when rows come and go above it', () => {
    const tree = grow(random(3), 300)
    const list = new WalkList(['root'], { follow })
    list.refresh(tree.base, [], 20, 150)
    list.moveTo(100)
    const row = list.path(100)
    tree.set('new', 'task', '', [])
    tree.change('root', { kids: ['new', ...tree.kids('root')] })
    list.refresh(tree.base, [], 20, 20)
    expect(list).toMatchObject({ top: 101, shift: 1 })
    expect(list.path(101)).toEqual(row)
  })

  it('goes as far as the data, and on from there when more arrives', () => {
    for (const include of [undefined, f.eq('text', 'hit'), f.eq('text', 'never')]) {
      const tree = grow(random(5), 1000)
      const order = truth(tree, { follow }).map((k) => k.split('\u0000').pop()!)
      const want = truth(tree, { follow, include })
      const full = tree.base
      const list = new WalkList(['root'], { follow, include })
      let reads = 0
      let most = 0
      let loaded = 0
      for (let i = 0; i < 1000; i++) {
        const has = new Set(order.slice(0, loaded))
        // Children's values come with their parent, as `preloadWalk` loads them.
        for (const id of [...has]) for (const l of full.get(id)!.links[child]!) has.add(l.destination)
        const part = new Map([...full].filter(([id]) => has.has(id)).map(([id, r]) => [id, loaded > 0 && order.indexOf(id) >= loaded ? partly(id, r) : r]))
        reads = 0
        list.refresh({ get: (id) => (reads++, part.get(id)), peek: (id) => part.get(id) }, [], 20, Infinity)
        most = Math.max(most, reads)
        if (list.after === 'end') break
        loaded += 50
      }
      expect(list.after).toBe('end')
      expect(keys(list)).toEqual(want)
      // Each load costs about what it brought, not all that was scanned before.
      expect(most).toBeLessThan(800)
    }
  })

  it('a gap above the screen does not hide the rows, and one below ends them', () => {
    const tree = grow(random(3), 300)
    const list = new WalkList(['root'], { follow })
    list.refresh(tree.base, [], 20, Infinity)
    const count = list.count
    const kids = tree.kids('root')
    tree.change('root', { kids: ['unloaded', ...kids] })
    list.moveTo(50)
    list.refresh(tree.base, [], 20, 20)
    expect(list.count).toBe(count)
    expect(list.before).toMatchObject({ direction: 'forward', at: ['root', 'unloaded'] })
    list.moveTo(0)
    expect(list.count).toBe(1)
    expect(list.after).toMatchObject({ at: ['root', 'unloaded'] })
    tree.set('unloaded', 'task', '', [])
    list.refresh(tree.base, [], 20, 20)
    list.refresh(tree.base, [], 20, Infinity)
    expect(keys(list)).toEqual(truth(tree, { follow }))
  })

  it('keeps no more ids than it may, and still shows changes to its rows', () => {
    const tree = grow(random(9), 5000)
    const include = f.eq('text', 'hit')
    for (const maxPassed of [0, 100]) {
      const list = new WalkList(['root'], { follow, include }, { maxPassed, checkpointEvery: 200 })
      list.refresh(tree.base, [], 20, Infinity)
      expect(keys(list)).toEqual(truth(tree, { follow, include }))
      expect(list.size.passed).toBeLessThanOrEqual(maxPassed)
      const gone = list.path(5)!
      tree.change(gone[gone.length - 1]!, { text: 'no' })
      list.refresh(tree.base, [], 20, Infinity)
      expect(keys(list)).toEqual(truth(tree, { follow, include }))
    }
  })

  it('trims to the rows near the screen, and finds the rest again', () => {
    const tree = grow(random(11), 600)
    const all = truth(tree, { follow })
    const list = new WalkList(['root'], { follow })
    list.refresh(tree.base, [], 20, Infinity)
    list.moveTo(200)
    const row = list.path(200)
    const ids = list.trim(20, 40)
    expect(list).toMatchObject({ top: 20, shift: -180 })
    expect(list.path(20)).toEqual(row)
    expect(ids.size).toBeLessThan(200)
    const part = new Map([...tree.base].filter(([id]) => ids.has(id)))
    list.refresh(part, [], 20, 40)
    expect(list.count).toBe(60)
    expect(list.path(20)).toEqual(row)
    list.refresh(tree.base, [], Infinity, Infinity)
    expect(keys(list)).toEqual(all)
  })
})

/** An entity whose values are loaded, but not its links. */
function partly(id: string, record: EntityRecord): EntityRecord {
  return { id, values: record.values, links: {} }
}
