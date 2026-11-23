// A calendar read from an iCal feed: Google Calendar's "secret address in iCal format", which needs no Cloud project
// and no OAuth. The feed is the whole calendar (one calendar, the person's own), fetched and held for a minute; repeating
// events are expanded here (ical.js), in the time zones the feed gives. Events answer in the same shape as the API's
// (calendar.ts), with Google's ids: an event's UID without `@google.com`, and an occurrence of a repeating one
// `<id>_<its start, UTC, as 20261124T090000Z>` (an all-day one `<id>_20261124`).

import ICAL from 'ical.js'
import type { Engine } from './engine'

/** How long a fetched feed is used before it is fetched again. */
const HOLD_MS = 60_000
/** At most this many occurrences of one repeating event are walked (a daily event over ~50 years). */
const MAX_WALK = 20_000

export interface Feed {
  /** The calendar's name: for a Google primary calendar, the person's email address. */
  name: string | undefined
  timeZone: string | undefined
  events: ICAL.Event[]
}

const held = new WeakMap<Engine, { url: string; until: number; feed: Feed }>()

export async function readFeed(engine: Engine, url: string): Promise<Feed> {
  const h = held.get(engine)
  if (h && h.url === url && h.until > engine.now()) return h.feed
  const res = await engine.fetch(url.replace(/^webcal:/, 'https:'))
  if (!res.ok)
    throw new Error(`The iCal address answered ${res.status}. If you made a new secret address, put the new one on the Integrations page (Google Calendar).`)
  const comp = new ICAL.Component(ICAL.parse(await res.text()))
  for (const tz of comp.getAllSubcomponents('vtimezone')) ICAL.TimezoneService.register(tz)
  // A repeating event's changed occurrences are VEVENTs of their own with its UID and a RECURRENCE-ID: put each on its event.
  const byUid = new Map<string, ICAL.Event>()
  const exceptions: ICAL.Event[] = []
  for (const v of comp.getAllSubcomponents('vevent')) {
    const e = new ICAL.Event(v)
    if (e.isRecurrenceException()) exceptions.push(e)
    else byUid.set(e.uid, e)
  }
  for (const x of exceptions) {
    const master = byUid.get(x.uid)
    if (master) master.relateException(x)
    else byUid.set(`${x.uid} ${x.recurrenceId}`, x)
  }
  const feed: Feed = {
    name: str(comp.getFirstPropertyValue('x-wr-calname')),
    timeZone: str(comp.getFirstPropertyValue('x-wr-timezone')),
    events: [...byUid.values()],
  }
  held.set(engine, { url, until: engine.now() + HOLD_MS, feed })
  return feed
}

const str = (v: unknown) => (v === null || v === undefined || v === '' ? undefined : String(v))

/** One occurrence: the event (or the changed occurrence) and its own start and end. */
export interface Occurrence {
  id: string
  event: ICAL.Event
  start: ICAL.Time
  end: ICAL.Time
  recurringEventId?: string
}

/** A time as a Date: an all-day date as midnight UTC (as a bare date is everywhere else), not this machine's midnight. */
const ms = (t: ICAL.Time) => (t.isDate ? new Date(Date.UTC(t.year, t.month - 1, t.day)) : t.toJSDate())

const baseId = (uid: string) => uid.replace(/@google\.com$/, '')
const stamp = (t: ICAL.Time) => (t.isDate ? t.toICALString() : t.convertToZone(ICAL.Timezone.utcTimezone).toICALString().replace(/Z?$/, 'Z'))

/** The occurrences that overlap [from, to), soonest first, cancelled ones left out. */
export function occurrences(feed: Feed, from: Date, to: Date): Occurrence[] {
  const out: Occurrence[] = []
  const overlaps = (s: ICAL.Time, e: ICAL.Time) => ms(s) < to && ms(e ?? s) > from
  for (const ev of feed.events) {
    if (!ev.startDate) continue
    if (!ev.isRecurring()) {
      if (ev.component.getFirstPropertyValue('status') !== 'CANCELLED' && overlaps(ev.startDate, ev.endDate))
        out.push({ id: ev.isRecurrenceException() ? `${baseId(ev.uid)}_${stamp(ev.recurrenceId)}` : baseId(ev.uid), event: ev, start: ev.startDate, end: ev.endDate })
      continue
    }
    const it = ev.iterator()
    for (let n = 0, t = it.next(); t && n < MAX_WALK; n++, t = it.next()) {
      if (ms(t) >= to) break
      const d = ev.getOccurrenceDetails(t)
      if (d.item.component.getFirstPropertyValue('status') === 'CANCELLED') continue
      if (overlaps(d.startDate, d.endDate))
        out.push({ id: `${baseId(ev.uid)}_${stamp(d.recurrenceId)}`, event: d.item, start: d.startDate, end: d.endDate, recurringEventId: baseId(ev.uid) })
    }
  }
  return out.sort((a, b) => ms(a.start).getTime() - ms(b.start).getTime())
}

/** The event (or one occurrence) with this id: Google's event id, or an occurrence's `<id>_<start>`. */
export function findOccurrence(feed: Feed, id: string): Occurrence | undefined {
  // Google's own ids can hold `_` (a series split in two is `<id>_R<when>`): the whole id is an event's first, else
  // what follows the last `_` is the occurrence.
  const whole = feed.events.find((e) => baseId(e.uid) === id && !e.isRecurrenceException())
  if (whole) return { id, event: whole, start: whole.startDate, end: whole.endDate }
  const cut = id.lastIndexOf('_')
  if (cut < 0) return undefined
  const [base, at] = [id.slice(0, cut), id.slice(cut + 1)]
  const ev = feed.events.find((e) => baseId(e.uid) === base && !e.isRecurrenceException())
    ?? feed.events.find((e) => baseId(e.uid) === base && stamp(e.recurrenceId) === at)
  if (!ev) return undefined
  if (!ev.isRecurring()) return { id, event: ev, start: ev.startDate, end: ev.endDate }
  const target = at.length === 8 ? `${at.slice(0, 4)}-${at.slice(4, 6)}-${at.slice(6)}` : `${at.slice(0, 4)}-${at.slice(4, 6)}-${at.slice(6, 8)}T${at.slice(9, 11)}:${at.slice(11, 13)}:${at.slice(13, 15)}Z`
  const until = new Date(target).getTime()
  if (Number.isNaN(until)) return undefined
  const it = ev.iterator()
  for (let n = 0, t = it.next(); t && n < MAX_WALK; n++, t = it.next()) {
    if (stamp(t) === at) {
      const d = ev.getOccurrenceDetails(t)
      return { id, event: d.item, start: d.startDate, end: d.endDate, recurringEventId: base }
    }
    if (ms(t).getTime() > until) break
  }
  return undefined
}

const when = (t: ICAL.Time | undefined) => (!t ? undefined : t.isDate ? t.toString() : t.toJSDate().toISOString())

/** An occurrence in the shape the API's events answer (calendar.ts `eventOf`); `me` is the feed's owner's email. */
export function eventFromFeed(o: Occurrence, me: string | undefined, full: boolean) {
  const c = o.event.component
  const attendees = o.event.attendees.map((a) => ({
    email: String(a.getFirstValue() ?? '').replace(/^mailto:/i, ''),
    name: str(a.getParameter('cn')),
    response: { ACCEPTED: 'accepted', DECLINED: 'declined', TENTATIVE: 'tentative', 'NEEDS-ACTION': 'needsAction' }[String(a.getParameter('partstat') ?? '').toUpperCase()],
    optional: a.getParameter('role') === 'OPT-PARTICIPANT' || undefined,
  }))
  const organizer = str(c.getFirstPropertyValue('organizer'))?.replace(/^mailto:/i, '')
  const description = str(o.event.description)
  const meet = description?.match(/https:\/\/meet\.google\.com\/[a-z-]+/)?.[0]
  const out: Record<string, unknown> = {
    id: o.id,
    summary: str(o.event.summary),
    start: when(o.start),
    end: when(o.end),
    allDay: o.start.isDate,
    status: str(c.getFirstPropertyValue('status'))?.toLowerCase(),
    location: str(o.event.location),
    organizer,
    meet,
    myResponse: me ? attendees.find((a) => a.email.toLowerCase() === me.toLowerCase())?.response : undefined,
    attendees: attendees.length || undefined,
    recurringEventId: o.recurringEventId,
  }
  if (full) {
    out.description = description
    out.attendees = attendees.length ? attendees.map((a) => ({ ...a, organizer: a.email === organizer || undefined })) : undefined
    out.recurrence = o.recurringEventId ? c.getAllProperties('rrule').map((p) => `RRULE:${p.getFirstValue()}`) : undefined
    out.created = when(c.getFirstPropertyValue('created') as ICAL.Time | undefined)
    out.updated = when(c.getFirstPropertyValue('last-modified') as ICAL.Time | undefined)
  }
  return Object.fromEntries(Object.entries(out).filter(([, v]) => v !== undefined))
}

/** Whether an occurrence makes its owner busy: not marked free (TRANSP:TRANSPARENT), and not declined. */
export function busy(o: Occurrence, me: string | undefined): boolean {
  if (o.event.component.getFirstPropertyValue('transp') === 'TRANSPARENT') return false
  const mine = me && o.event.attendees.find((a) => String(a.getFirstValue()).replace(/^mailto:/i, '').toLowerCase() === me.toLowerCase())
  return !mine || String(mine.getParameter('partstat')).toUpperCase() !== 'DECLINED'
}

/** Words to find an occurrence by: its title, description, location and attendees. */
export const searchText = (o: Occurrence) =>
  [o.event.summary, o.event.description, o.event.location, ...o.event.attendees.map((a) => `${a.getFirstValue()} ${a.getParameter('cn') ?? ''}`)].join(' ').toLowerCase()
