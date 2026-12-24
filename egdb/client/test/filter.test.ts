import { describe, expect, it } from 'vitest'
import { decide, f, matches } from '../src/filter.js'
import { localize } from '../src/find.js'
import { groupKey, viewOf, type CachedLink, type EntityRecord } from '../src/cache.js'

const v = { type: 'task', title: 'Write REPORT', score: 70, done: false, tags: ['a'] }

describe('matches', () => {
  it('follows the server rules', () => {
    expect(matches(f.eq('type', 'task'), 'x', v)).toBe(true)
    expect(matches(f.eq('missing', null), 'x', v)).toBe(true)
    expect(matches(f.ne('missing', 1), 'x', v)).toBe(true)
    expect(matches(f.gt('score', 50), 'x', v)).toBe(true)
    expect(matches(f.gt('title', 50), 'x', v)).toBe(false)
    expect(matches(f.lt('done', 1), 'x', v)).toBe(false)
    expect(matches(f.contains('title', 'report'), 'x', v)).toBe(false)
    expect(matches(f.containsIgnoreCase('title', 'report'), 'x', v)).toBe(true)
    expect(matches(f.prefix('title', 'Write'), 'x', v)).toBe(true)
    expect(matches(f.in('score', [1, 70]), 'x', v)).toBe(true)
    expect(matches(f.eq('tags', ['a']), 'x', v)).toBe(true)
    expect(matches(f.and(f.notNull('type'), f.not(f.isNull('score'))), 'x', v)).toBe(true)
    expect(matches(f.or(f.isNull('type'), f.lt('score', 0)), 'x', v)).toBe(false)
  })

  it('reads links for has_link, with three values when a group is not loaded', () => {
    const links = (t: string) => (t === 'yes' ? true : t === 'no' ? false : undefined)
    const has = (t: string) => f.hasLink(t, 'outbound')
    expect(decide(has('yes'), 'x', v, links)).toBe(true)
    expect(decide(has('no'), 'x', v, links)).toBe(false)
    expect(decide(has('unloaded'), 'x', v, links)).toBeUndefined()
    expect(decide(f.not(has('unloaded')), 'x', v, links)).toBeUndefined()
    expect(decide(f.and(has('unloaded'), has('no')), 'x', v, links)).toBe(false)
    expect(decide(f.and(has('unloaded'), has('yes')), 'x', v, links)).toBeUndefined()
    expect(decide(f.or(has('unloaded'), has('yes')), 'x', v, links)).toBe(true)
    expect(decide(f.or(has('unloaded'), f.eq('type', 'note')), 'x', v, links)).toBeUndefined()
    expect(matches(has('unloaded'), 'x', v, links)).toBe(false)
    // Without links (a walk's filters), has_link is refused.
    expect(() => matches(has('yes'), 'x', v)).toThrow(/only in find/)
  })
})

describe('localize', () => {
  const record = (id: string, values: Record<string, string | number>): [string, EntityRecord] => [id, { id, values, links: {} }]
  const view = viewOf({
    base: new Map([
      record('a', { type: 'task', score: 1 }),
      record('b', { type: 'task', score: 5 }),
      record('c', { type: 'note', score: 3 }),
      record('d', { type: 'task', score: 3 }),
    ]),
    pending: [],
  })
  const filter = f.eq('type', 'task')

  it('drops written rows that no longer match and adds new matches in order', () => {
    expect(localize(view, { ids: ['a', 'b', 'c'], done: true, filter, written: new Set(['c', 'd']) })).toEqual(['a', 'b', 'd'])
    expect(
      localize(view, { ids: ['b', 'a'], done: true, filter, order: { value_desc: 'score' }, written: new Set(['d']) }),
    ).toEqual(['b', 'd', 'a'])
  })

  it('leaves a match past the last fetched row to the next page', () => {
    expect(localize(view, { ids: ['a', 'b'], done: false, filter, written: new Set(['d']) })).toEqual(['a', 'b'])
  })

  it('shows the cache\'s own matches where the server has not answered yet', () => {
    const none = new Set<string>()
    // No page yet: the cache's matches, as they are.
    expect(localize(view, { ids: [], done: false, filter, written: none, loaded: ['a', 'b', 'd'] })).toEqual(['a', 'b', 'd'])
    // Past the last row fetched, a cached match shows in order; before it, the server's answer stands.
    expect(localize(view, { ids: ['b'], done: false, filter, written: none, loaded: ['a', 'd'] })).toEqual(['b', 'd'])
    // Once done, only the server's answer and local writes.
    expect(localize(view, { ids: ['b'], done: true, filter, written: none, loaded: ['a', 'd'] })).toEqual(['b'])
    // A cached id that the cache itself doesn't match is left out.
    expect(localize(view, { ids: [], done: false, filter, written: none, loaded: ['c'] })).toEqual([])
  })

  it('decides has_link from the loaded link groups, and keeps the server\'s answer where a group is not loaded', () => {
    const link = (source: string, destination: string): CachedLink => ({ source, destination, link_type: 'assignees', sort: 1, event: null })
    const out = groupKey('assignees', 'outbound')
    const rec = (id: string, values: Record<string, string>, links: Record<string, CachedLink[]> = {}, local = false): [string, EntityRecord] => [
      id,
      { id, values, links, ...(local && { local }) },
    ]
    const base = new Map([
      rec('u', { type: 'user' }),
      rec('gone', {}), // has no type, and a link to it still counts
      rec('a', { type: 'topic' }, { [out]: [link('a', 'u')] }), // listed, still has one
      rec('b', { type: 'topic' }, { [out]: [] }), // listed, lost it here
      rec('c', { type: 'topic' }, { [out]: [link('c', 'u')] }), // gained one here
      rec('d', { type: 'topic' }), // group not loaded, listed
      rec('e', { type: 'topic' }), // group not loaded, not listed
      rec('g', { type: 'topic' }, { [out]: [link('g', 'gone')] }), // only to an untyped entity: still a link
      rec('n', { type: 'topic' }, {}, true), // new here: no links
    ])
    const view = viewOf({ base, pending: [] })
    const has = f.hasLink('assignees', 'outbound')
    const written = new Set(['a', 'b', 'c', 'd', 'e', 'g', 'n'])
    expect(localize(view, { ids: ['a', 'b', 'd'], done: true, filter: has, written })).toEqual(['a', 'c', 'd', 'g'])
    expect(localize(view, { ids: ['g'], done: true, filter: has, written })).toEqual(['a', 'c', 'g'])
    const without = f.and(f.eq('type', 'topic'), f.not(has))
    expect(localize(view, { ids: ['e'], done: true, filter: without, written })).toEqual(['b', 'e', 'n'])
  })
})
