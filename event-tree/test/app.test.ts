import type { EntityRecord, Op } from 'egdb-client'
import { groupKey } from 'egdb-client'
import { beforeEach, describe, expect, test } from 'vitest'
import { answerOps } from '../src/answers'
import { layer, type Box } from '../src/layout'
import { decision, isGroup, layerOf, modelOf, openUnder, reachable, setModel, setNow, textOf, tree, visible, waysTo } from '../src/model'
import { inOrder, withoutLoops } from '../src/order'

/** The records that a set of writes makes, as the client's cache would hold them. */
function recordsOf(ops: Op[], records = new Map<string, EntityRecord>()) {
  const get = (id: string) => records.get(id) ?? { id, values: {}, links: {} }
  for (const o of ops) {
    if ('set' in o) {
      const r = get(o.set.entity)
      const values = { ...r.values, [o.set.key]: o.set.value }
      if (o.set.value === null) delete values[o.set.key]
      records.set(r.id, { ...r, values })
    } else {
      const { source, destination, link_type } = o.link
      const r = get(source)
      const key = groupKey(link_type, 'outbound')
      const links = [...(r.links[key] ?? []), { source, destination, link_type, sort: 0, event: null }]
      records.set(source, { ...r, links: { ...r.links, [key]: links } })
    }
  }
  return records
}
const node = (id: string, type: string, at: number, says: [number, string][], more: Record<string, string[] | number> = {}): Op[] =>
  Object.entries({ type, name: id, at, says, ...more }).map(([key, value]) => ({ set: { entity: id, key, value } }))
const link = (source: string, link_type: string, destination: string): Op => ({ link: { source, destination, link_type } })

// A strut is too weak, so it is made thicker. The battery it holds is in both groups
const sample: Op[] = [
  { set: { entity: 'app', key: 'type', value: 'app' } },
  { set: { entity: 'app', key: 'root', value: 'top' } },
  ...node('top', 'item', 0, [[10, 'The strut is too weak.'], [30, 'The strut is thicker.']]),
  ...node('strut', 'item', 0, [[10, 'The strut is too weak.']]),
  ...node('mount', 'item', 0, [[10, 'The mount needs a check.']]),
  ...node('battery', 'item', 10, [[10, 'Ana chose a heavier battery.']]),
  ...node('stress', 'item', 20, [[20, 'Ben found that the strut is over its limit.'], [30, 'Ben found that the old strut was over its limit.']]),
  ...node('redesign', 'item', 30, [[30, 'Cat made the strut thicker.']]),
  ...node('test', 'decision', 30, [[30, 'Ben needs to test the strut.']], { who: ['Ben'] }),
  link('top', 'event', 'strut'), link('top', 'event', 'mount'),
  link('strut', 'event', 'battery'), link('strut', 'event', 'stress'), link('strut', 'event', 'redesign'), link('strut', 'event', 'test'),
  link('mount', 'event', 'battery'),
  link('battery', 'effect', 'stress'), link('battery', 'effect', 'redesign'), link('stress', 'effect', 'redesign'), link('redesign', 'effect', 'test'),
]
beforeEach(() => {
  setModel(modelOf(recordsOf(sample).values()))
  setNow(Infinity)
})

describe('the tree on a day', () => {
  test('shows only what had started, with the text of that day', () => {
    setNow(25)
    expect(visible('strut')).toEqual(['battery', 'stress'])
    expect(textOf('stress')).toBe('Ben found that the strut is over its limit.')
    expect(reachable('top/strut/redesign')).toBe(false)
    setNow(Infinity)
    expect(textOf('stress')).toBe('Ben found that the old strut was over its limit.')
    expect(reachable('top/strut/redesign')).toBe(true)
  })
  test('an item in two places has two paths', () => {
    expect(waysTo('battery').sort()).toEqual(['top/mount/battery', 'top/strut/battery'])
  })
  test('rows follow their causes, and an arrow joins those that are not neighbors', () => {
    const { order, split, arrows } = layerOf('strut')
    expect(order).toEqual(['battery', 'stress', 'redesign', 'test'])
    expect(split).toEqual([false, false, false, false])
    expect(arrows).toEqual([{ a: 'battery', from: 0, to: [2], lane: 0 }])
  })
  test('an item inside itself, or an unsafe ID, does no harm', () => {
    setModel(modelOf(recordsOf([...sample, link('strut', 'event', 'top'), ...node('"><b>', 'item', 1, [[1, 'x']]), link('top', 'event', '"><b>')]).values()))
    expect(visible('top')).toEqual(['strut', 'mount'])
    expect(isGroup('strut')).toBe(true)
  })
})

describe('an answer', () => {
  const answer = (option: Parameters<typeof answerOps>[1], draft = {}) => answerOps(decision('test')!, option, { on: 0, picks: [], ...draft }, 40)
  const apply = (ops: Op[]) => setModel(modelOf(recordsOf([...sample, ...ops]).values()))

  test('takes the place of its decision, and leads to the next one', () => {
    const { ops, undo, added } = answer({ label: 'Ask', event: 'Ben asked {person} to test it', person: 'Who?', next: { who: '{person}', name: 'Test', text: '{person} needs to test it.' } }, { person: 'Cat' })
    apply(ops)
    expect(openUnder('strut').map((d) => [d.who, d.says[0][1]])).toEqual([[['Cat'], 'Cat needs to test it.']])
    expect(textOf(added!)).toBe('Ben asked Cat to test it')
    expect(layerOf('strut').order.slice(-2)).toEqual([added, openUnder('strut')[0].id])
    expect(tree().effects.get('redesign')).toContain(added)
    // The past still shows the question
    setNow(35)
    expect(visible('strut')).toContain('test')
    setNow(Infinity)
    apply([...ops, ...undo])
    expect(visible('strut')).toEqual(['battery', 'stress', 'redesign', 'test'])
  })
  test('can only move the date it is expected by', () => {
    const { ops, added } = answer({ label: 'Not yet', date: 'When?', keep: true }, { date: '2027-01-05' })
    apply(ops)
    expect(added).toBeUndefined()
    expect(decision('test')!.due).toBe(Date.UTC(2027, 0, 5))
  })
})

describe('order and layout', () => {
  test('lines that would close a loop are left out', () => {
    expect(withoutLoops([{ a: 'a', b: 'b' }, { a: 'b', b: 'c' }, { a: 'c', b: 'a' }])).toEqual([{ a: 'a', b: 'b' }, { a: 'b', b: 'c' }])
  })
  test.each([12, 60])('a layer of %i items keeps every item, with causes first', (n) => {
    const ids = Array.from({ length: n }, (_, i) => `i${i}`)
    const lines = ids.slice(2).map((b, i) => ({ a: ids[i], b }))
    const order = inOrder([...ids].reverse(), lines, (id) => Number(id.slice(1)))
    expect([...order].sort()).toEqual([...ids].sort())
    for (const { a, b } of lines) expect(order.indexOf(a)).toBeLessThan(order.indexOf(b))
  })
  test('cards do not overlap', () => {
    const boxes = Array.from({ length: 9 }, (_, i): Box => ({ id: `${i}`, at: i, w: 236, h: 60 + i * 17, group: false, x: 0, y: 0, col: -1, edge: 0 }))
    layer(boxes, [['0', '1'], ['0', '2'], ['1', '3'], ['2', '3'], ['0', '3'], ['4', '5']].map(([a, b]) => ({ a, b })), 800)
    for (const a of boxes) for (const b of boxes) if (a !== b) expect(a.x + a.w <= b.x || b.x + b.w <= a.x || a.y + a.h <= b.y || b.y + b.h <= a.y).toBe(true)
  })
})
