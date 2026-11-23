// Google Calendar, from a stand-in for its secret iCal address: its shape (read only, one secret setup value), repeating
// events expanded in the feed's time zone with Google's ids, changed and skipped occurrences, search, and free/busy.

import assert from 'node:assert/strict'
import { mkdtempSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { Admin } from '../src/engine/admin.ts'
import { Engine } from '../src/engine/engine.ts'
import { egdbStore, haveEgdb, stopEgdbStores } from './egdbStore.mts'

if (!haveEgdb()) {
  console.log('calendar: skipped (no egdb-server binary: npm run egdb:build)')
  process.exit(0)
}

const ICS_URL = 'https://calendar.google.com/calendar/ical/alex%40example.com/private-abc/basic.ics'
// A weekly standup (one week skipped, one moved), a one-off all-day event, one marked free, and one declined.
const ICS = `BEGIN:VCALENDAR
X-WR-CALNAME:alex@example.com
X-WR-TIMEZONE:Europe/London
BEGIN:VTIMEZONE
TZID:Europe/London
BEGIN:STANDARD
TZOFFSETFROM:+0100
TZOFFSETTO:+0000
DTSTART:19701025T020000
RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU
END:STANDARD
BEGIN:DAYLIGHT
TZOFFSETFROM:+0000
TZOFFSETTO:+0100
DTSTART:19700329T010000
RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU
END:DAYLIGHT
END:VTIMEZONE
BEGIN:VEVENT
DTSTART;TZID=Europe/London:20260601T090000
DTEND;TZID=Europe/London:20260601T091500
RRULE:FREQ=WEEKLY;BYDAY=MO
EXDATE;TZID=Europe/London:20261116T090000
UID:std1_R20260601T090000@google.com
SUMMARY:Standup
DESCRIPTION:Join: https://meet.google.com/abc-defg-hij
ORGANIZER:mailto:b@example.com
ATTENDEE;CN=B;PARTSTAT=ACCEPTED:mailto:b@example.com
ATTENDEE;PARTSTAT=TENTATIVE:mailto:alex@example.com
END:VEVENT
BEGIN:VEVENT
DTSTART;TZID=Europe/London:20261124T100000
DTEND;TZID=Europe/London:20261124T101500
RECURRENCE-ID;TZID=Europe/London:20261123T090000
UID:std1_R20260601T090000@google.com
SUMMARY:Standup (moved)
END:VEVENT
BEGIN:VEVENT
DTSTART;VALUE=DATE:20261125
DTEND;VALUE=DATE:20261126
UID:day1@google.com
SUMMARY:Offsite
LOCATION:London
END:VEVENT
BEGIN:VEVENT
DTSTART:20261126T120000Z
DTEND:20261126T130000Z
UID:lunch@google.com
SUMMARY:Lunch
TRANSP:TRANSPARENT
END:VEVENT
BEGIN:VEVENT
DTSTART:20261126T150000Z
DTEND:20261126T160000Z
UID:no@google.com
SUMMARY:Declined thing
ATTENDEE;PARTSTAT=DECLINED:mailto:alex@example.com
END:VEVENT
END:VCALENDAR`.replace(/\n/g, '\r\n')

const calls: { url: string }[] = []
const google = async (input: string | URL | Request) => {
  const url = String(input)
  calls.push({ url })
  if (url === ICS_URL) return new Response(ICS, { status: 200, headers: { 'content-type': 'text/calendar' } })
  return new Response('Not Found', { status: 404 })
}

let now = 1_800_000_000_000
const engine = new Engine({ exec: async () => '', fetch: google as typeof fetch, now: () => now, dataDir: mkdtempSync(join(tmpdir(), 'calendar-')), db: (await egdbStore()).sink })
await engine.signIn('alex')
const admin = new Admin(engine, { operator: () => ({ url: '', error: null }) } as never)
const bot = { engine, author: 'bot' as const, actor: 'bot', itemId: null, runId: null }
const view = async () => (await admin.integrations()).registered.find((i) => i.id === 'google_calendar')!

// Its shape: reads only, one secret setup value; not set up, each tool says so.
let v = await view()
assert.equal(v.write.length, 0)
assert.deepEqual(v.read.map((t) => t.name), ['calendar_list', 'calendar_events', 'calendar_event', 'calendar_freebusy'])
assert.equal(v.checks, true)
assert.equal((await admin.integrationStatus('google_calendar')).ok, false)
await assert.rejects(engine.callAction('calendar_list', {}, bot), /not set up/)
admin.setIntegrationValue('google_calendar', 'ical_url', ICS_URL)
v = await view()
assert.deepEqual(v.setup.map((f) => [f.key, f.set, f.value]), [['ical_url', true, null]])
assert.match(v.auth.instructions, /https:\/\/calendar\.google\.com\/calendar\/r\/settings/)

assert.deepEqual(await admin.integrationStatus('google_calendar'), { ok: true, detail: 'Reading alex@example.com' })
assert.deepEqual(await engine.callAction('calendar_list', {}, bot), [{ id: 'primary', name: 'alex@example.com', primary: true, access: 'reader', timeZone: 'Europe/London' }])
const week = (await engine.callAction('calendar_events', { from: '2026-11-15', to: '2026-12-01' }, bot)) as { events: Record<string, unknown>[] }
assert.deepEqual(
  week.events.map((e) => [e.id, e.summary, e.start]),
  [
    ['std1_R20260601T090000_20261123T090000Z', 'Standup (moved)', '2026-11-24T10:00:00.000Z'],
    ['day1', 'Offsite', '2026-11-25'],
    ['lunch', 'Lunch', '2026-11-26T12:00:00.000Z'],
    ['no', 'Declined thing', '2026-11-26T15:00:00.000Z'],
    ['std1_R20260601T090000_20261130T090000Z', 'Standup', '2026-11-30T09:00:00.000Z'],
  ],
)
const june = (await engine.callAction('calendar_events', { from: '2026-06-01', to: '2026-06-02' }, bot)) as { events: Record<string, unknown>[] }
assert.deepEqual(june.events[0], { id: 'std1_R20260601T090000_20260601T080000Z', summary: 'Standup', start: '2026-06-01T08:00:00.000Z', end: '2026-06-01T08:15:00.000Z', allDay: false, organizer: 'b@example.com', meet: 'https://meet.google.com/abc-defg-hij', myResponse: 'tentative', attendees: 2, recurringEventId: 'std1_R20260601T090000' })
const found = (await engine.callAction('calendar_events', { from: '2026-11-15', to: '2026-12-01', search: 'london', limit: 1 }, bot)) as { events: Record<string, unknown>[]; more?: boolean }
assert.deepEqual([found.events.map((e) => e.id), found.more], [['day1'], undefined])
assert.equal(((await engine.callAction('calendar_events', { from: '2026-11-15', to: '2026-12-01', limit: 2 }, bot)) as { more?: boolean }).more, true)
const occ = (await engine.callAction('calendar_event', { id: 'std1_R20260601T090000_20261130T090000Z' }, bot)) as Record<string, unknown>
assert.equal(occ.description, 'Join: https://meet.google.com/abc-defg-hij')
assert.deepEqual(occ.recurrence, ['RRULE:FREQ=WEEKLY;BYDAY=MO'])
assert.deepEqual(JSON.parse(JSON.stringify(occ.attendees)), [{ email: 'b@example.com', name: 'B', response: 'accepted', organizer: true }, { email: 'alex@example.com', response: 'tentative' }])
assert.equal(((await engine.callAction('calendar_event', { id: 'std1_R20260601T090000_20261123T090000Z' }, bot)) as Record<string, unknown>).summary, 'Standup (moved)')
assert.equal(((await engine.callAction('calendar_event', { id: 'day1' }, bot)) as Record<string, unknown>).allDay, true)
await assert.rejects(engine.callAction('calendar_event', { id: 'nope' }, bot), /No event nope/)
await assert.rejects(engine.callAction('calendar_events', { calendar: 'b@example.com' }, bot), /Only your own calendar/)
assert.deepEqual(await engine.callAction('calendar_freebusy', { calendars: ['primary', 'b@example.com'], from: '2026-11-26', to: '2026-11-27' }, bot), {
  primary: [],
  'b@example.com': { error: 'Only your own calendar can be read (from its secret iCal address).' },
})
assert.deepEqual(await engine.callAction('calendar_freebusy', { calendars: ['alex@example.com'], from: '2026-11-24', to: '2026-11-25' }, bot), {
  'alex@example.com': [{ start: '2026-11-24T10:00:00.000Z', end: '2026-11-24T10:15:00.000Z' }],
})
assert.equal(calls.filter((c) => c.url === ICS_URL).length, 1) // held for a minute
await assert.rejects(engine.callAction('calendar_events', { from: 'soon' }, bot), /Not a time/)
now += 61_000
await engine.callAction('calendar_list', {}, bot)
assert.equal(calls.filter((c) => c.url === ICS_URL).length, 2)

// A wrong address says so; removing it, the tools say it is not set up.
admin.setIntegrationValue('google_calendar', 'ical_url', 'https://calendar.google.com/calendar/ical/x/private-old/basic.ics')
await assert.rejects(engine.callAction('calendar_list', {}, bot), /answered 404/)
admin.setIntegrationValue('google_calendar', 'ical_url', null)
await assert.rejects(engine.callAction('calendar_list', {}, bot), /not set up/)

await stopEgdbStores()
console.log('calendar: ok')
