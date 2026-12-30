import { op, type Op } from 'egdb-client'
import { dateText } from './dates'
import { newId } from './ids'
import { tree, type Decision, type Option } from './model'

/** What a person has filled in for a decision so far. */
export interface Draft {
  on: number | null
  picks: number[]
  person?: string
  date?: string
  text?: string
  draft?: string
}

export const both = (a: readonly string[]) => (a.length < 3 ? a.join(' and ') : `${a.slice(0, -1).join(', ')} and ${a.at(-1)}`)
export const optionsOf = (d: Decision): Option[] =>
  d.options.length ? d.options : [{ label: 'It’s done', button: 'It’s done', event: `${both(d.who)} did this: ${d.says.at(-1)![1]}` }]
export const needsMore = (o: Option) => !!(o.person || o.date || o.text || o.draft || o.pick)
export const isReady = (o: Option, f: Draft) =>
  !!((!o.person || f.person) && (!o.date || f.date) && (!o.text || f.text?.trim()) && (!o.draft || (f.draft ?? o.draft).trim()) && (!o.pick || f.picks.length))

/**
 * The writes for an answer. The decision ends, and an event takes its place in
 * the same layers with the same causes. What it leads to is the next decision.
 * `undo` has the writes that take it back, so that other windows see that too.
 */
export function answerOps(d: Decision, o: Option, f: Draft, at = Date.now()): { ops: Op[]; undo: Op[]; says: string; added?: string } {
  const fill = (s: string) => s.replace(/\{(person|text)\}/g, (_, key: 'person' | 'text') => f[key]?.trim() ?? '')
  if (o.keep) {
    const due = Date.parse(f.date!)
    return { ops: [op.set(d.id, 'due', due)], undo: [op.set(d.id, 'due', d.due ?? null)], says: `Expected by ${dateText(due)}` }
  }
  const { homes, effects } = tree()
  const places = homes.get(d.id) ?? []
  const causes = [...effects].filter(([, to]) => to.includes(d.id)).map(([from]) => from)
  const added = newId()
  const name = fill(o.event ?? o.label)
  const more = [f.text?.trim(), o.draft && (f.draft ?? o.draft).trim(), ...f.picks.map((n) => o.pick?.[n])].filter(Boolean).join('. ')
  const ops = [
    op.set(added, 'type', 'item'),
    op.set(added, 'name', name),
    op.set(added, 'tool', 'answer'),
    op.set(added, 'who', both(d.who)),
    op.set(added, 'at', at),
    op.set(added, 'says', [[at, more ? `${name}: ${more}` : name]]),
    ...places.map((home) => op.link(home, added, 'event')),
    ...causes.map((cause) => op.link(cause, added, 'effect')),
    op.set(d.id, 'end', at),
    op.set(d.id, 'answer', added),
  ]
  const undo = [op.archive(added), op.set(d.id, 'end', null), op.set(d.id, 'answer', null)]
  if (o.next) {
    const next = newId()
    ops.push(
      op.set(next, 'type', 'decision'),
      op.set(next, 'name', o.next.name),
      op.set(next, 'who', [fill(o.next.who)]),
      op.set(next, 'at', at),
      op.set(next, 'says', [[at, fill(o.next.text)]]),
      ...places.map((home) => op.link(home, next, 'event')),
      op.link(added, next, 'effect'),
    )
    undo.push(op.archive(next))
  }
  return { ops, undo, says: name, added }
}
