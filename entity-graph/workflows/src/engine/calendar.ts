// Google Calendar, read only, from the calendar's secret iCal address (ical.ts): an Integration (integrations.ts) in the
// shape every integration takes. No Cloud project and no OAuth: the address is the one setup value, kept as a secret.
// It is the person's own calendar alone, so there is no one else's free/busy. Nothing here can change a calendar.

import { z } from 'zod'
import type { Engine } from './engine'
import type { Action, Integration } from './integrations'
import { busy, eventFromFeed, findOccurrence, occurrences, readFeed, searchText } from './ical'

const ID = 'google_calendar'
/** Google Calendar's settings, where each calendar's "Integrate calendar" section has its secret address. */
const SETTINGS = 'https://calendar.google.com/calendar/r/settings'

const NOT_SET = 'Google Calendar is not set up: put your secret iCal address on the Integrations page (Google Calendar).'
const ONLY_OWN = 'Only your own calendar can be read (from its secret iCal address).'

async function feed(engine: Engine) {
  const url = engine.settings.integrationValue(ID, 'ical_url', true)
  if (!url) throw new Error(NOT_SET)
  return readFeed(engine, url)
}

/** A time given as a date or an ISO time; a bare date is midnight UTC. */
function time(t: unknown): Date | undefined {
  if (t === undefined || t === null || t === '') return undefined
  const d = new Date(String(t))
  if (Number.isNaN(d.getTime())) throw new Error(`Not a time: ${String(t)}. Give an ISO time (2026-11-24T09:00:00Z) or a date.`)
  return d
}

/** The range asked for: `from` (now if left out) to `to` (`days` after `from` if left out). */
function range(engine: Engine, a: Record<string, unknown>, days: number) {
  const from = time(a.from) ?? new Date(engine.now())
  return { from, to: time(a.to) ?? new Date(from.getTime() + days * 86_400_000) }
}

const own = (id: unknown, me: string | undefined) =>
  id === undefined || id === null || id === 'primary' || (!!me && String(id).toLowerCase() === me.toLowerCase())

const calendarId = z.string().default('primary').describe('"primary" (the default): your own calendar, the only one there is.')

const read: Action[] = [
  {
    name: 'calendar_list',
    unsafe: false,
    description: 'The calendar that can be read: your own (its name is your email address), and its time zone.',
    input: {},
    run: async (_a, { engine }) => {
      const f = await feed(engine)
      return [{ id: 'primary', name: f.name, primary: true, access: 'reader', timeZone: f.timeZone }]
    },
  },
  {
    name: 'calendar_events',
    unsafe: false,
    description:
      'Events on your calendar between two times, soonest first, with repeating events expanded. Left out, `from` is now and `to` a week later. Narrow with `search` (words in the title, description, location or attendees). Answers each event in brief: calendar_event has the rest.',
    input: {
      calendar: calendarId,
      from: z.string().optional().describe('An ISO time or date. Now if left out.'),
      to: z.string().optional().describe('An ISO time or date. A week after `from` if left out.'),
      search: z.string().optional(),
      limit: z.number().int().min(1).max(250).default(50),
    },
    run: async (a, { engine }) => {
      const { from, to } = range(engine, a, 7)
      const f = await feed(engine)
      if (!own(a.calendar, f.name)) throw new Error(ONLY_OWN)
      const words = String(a.search ?? '').toLowerCase().split(/\s+/).filter(Boolean)
      const all = occurrences(f, from, to).filter((o) => words.every((w) => searchText(o).includes(w)))
      const limit = Number(a.limit ?? 50)
      return { timeZone: f.timeZone, events: all.slice(0, limit).map((o) => eventFromFeed(o, f.name, false)), more: all.length > limit ? true : undefined }
    },
  },
  {
    name: 'calendar_event',
    unsafe: false,
    description: 'One event in full: its description, attendees and their answers, video link and how it repeats.',
    input: { calendar: calendarId, id: z.string().describe("The event's id (from calendar_events).") },
    run: async (a, { engine }) => {
      const f = await feed(engine)
      if (!own(a.calendar, f.name)) throw new Error(ONLY_OWN)
      const o = findOccurrence(f, String(a.id))
      if (!o) throw new Error(`No event ${String(a.id)} in your calendar.`)
      return eventFromFeed(o, f.name, true)
    },
  },
  {
    name: 'calendar_freebusy',
    unsafe: false,
    description:
      "When you are busy between two times: your busy ranges (events marked free, and ones you declined, left out). Only your own: not colleagues'. Left out, `from` is now and `to` a day later.",
    input: {
      calendars: z.array(z.string()).default(['primary']).describe('"primary" (or your email address) is you, the only one there is.'),
      from: z.string().optional(),
      to: z.string().optional(),
    },
    run: async (a, { engine }) => {
      const { from, to } = range(engine, a, 1)
      const f = await feed(engine)
      const ids = (a.calendars as string[] | undefined) ?? ['primary']
      const when = (t: { isDate: boolean; toString(): string; toJSDate(): Date }) => (t.isDate ? t.toString() : t.toJSDate().toISOString())
      return Object.fromEntries(
        ids.map((id) => [
          id,
          own(id, f.name)
            ? occurrences(f, from, to).filter((o) => busy(o, f.name)).map((o) => ({ start: when(o.start), end: when(o.end) }))
            : { error: ONLY_OWN },
        ]),
      )
    },
  },
]

export const googleCalendar: Integration = {
  id: ID,
  name: 'Google Calendar',
  description: 'Your own calendar, read only: events and when you are busy, from its secret iCal address.',
  auth: {
    kind: 'token',
    instructions: `Open [Google Calendar's settings](${SETTINGS}), click your calendar under **Settings for my calendars** (on the left), then **Integrate calendar**. Copy **Secret address in iCal format**, and put it below. If it is not there, your org's admin has turned it off.`,
  },
  setup: [{ key: 'ical_url', label: 'Secret iCal address', instructions: 'It starts with `https://calendar.google.com/calendar/ical/` and ends in `basic.ics`.', secret: true }],
  tools: read,
  triggers: [],
  status: async (engine) => `Reading ${(await feed(engine)).name ?? 'your calendar'}`,
}
