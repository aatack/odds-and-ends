// Google Calendar, through a stand-in for Google: its shape (read only), Connect's OAuth round trip on loopback, the
// access token refreshed and reused, and the reads' answers.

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

const realFetch = fetch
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
UID:std1@google.com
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
UID:std1@google.com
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
const calls: { url: string; method: string; body?: string; auth?: string }[] = []
let tokenRefreshes = 0
const json = (status: number, body: unknown) => new Response(JSON.stringify(body), { status, headers: { 'content-type': 'application/json' } })
const google = async (input: string | URL | Request, init?: RequestInit) => {
  const url = String(input)
  const body = init?.body === undefined ? undefined : String(init.body)
  calls.push({ url, method: init?.method ?? 'GET', body, auth: (init?.headers as Record<string, string> | undefined)?.authorization })
  if (url === ICS_URL) return new Response(ICS, { status: 200, headers: { 'content-type': 'text/calendar' } })
  if (url === 'https://oauth2.googleapis.com/token') {
    const form = new URLSearchParams(body)
    if (form.get('grant_type') === 'authorization_code') {
      assert.equal(form.get('code'), 'the-code')
      assert.ok(form.get('code_verifier'))
      return json(200, { access_token: 'a0', refresh_token: 'r1', expires_in: 3600 })
    }
    assert.equal(form.get('refresh_token'), 'r1')
    tokenRefreshes++
    return json(200, { access_token: `a${tokenRefreshes}`, expires_in: 3600 })
  }
  const path = url.replace('https://www.googleapis.com/calendar/v3', '').split('?')[0]
  if (path === '/calendars/primary') return json(200, { id: 'alex@example.com' })
  if (path === '/users/me/calendarList') return json(200, { items: [{ id: 'alex@example.com', summary: 'Alex', primary: true, accessRole: 'owner' }] })
  if (path === '/calendars/primary/events')
    return json(200, {
      timeZone: 'Europe/London',
      items: [{ id: 'e1', summary: 'Standup', start: { dateTime: '2026-11-24T09:00:00Z' }, end: { dateTime: '2026-11-24T09:15:00Z' }, attendees: [{ email: 'alex@example.com', self: true, responseStatus: 'accepted' }, { email: 'b@example.com' }], etag: 'x' }],
    })
  if (path === '/calendars/primary/events/e1')
    return json(200, { id: 'e1', summary: 'Standup', description: 'Daily', start: { date: '2026-11-24' }, end: { date: '2026-11-25' }, attendees: [{ email: 'b@example.com', displayName: 'B', responseStatus: 'tentative' }] })
  if (path === '/freeBusy') return json(200, { calendars: { 'b@example.com': { busy: [{ start: 's', end: 'e' }] }, 'x@else.com': { errors: [{ reason: 'notFound' }] } } })
  return json(404, { error: { message: 'Not Found' } })
}

let now = 1_800_000_000_000
const engine = new Engine({ exec: async () => '', fetch: google as typeof fetch, now: () => now, dataDir: mkdtempSync(join(tmpdir(), 'calendar-')), db: (await egdbStore()).sink })
await engine.signIn('alex')
const admin = new Admin(engine, { operator: () => ({ url: '', error: null }) } as never)
const bot = { engine, author: 'bot' as const, actor: 'bot', itemId: null, runId: null }
const view = async () => (await admin.integrations()).registered.find((i) => i.id === 'google_calendar')!

// Its shape: reads only, Connect, setup with the secret kept hidden.
let v = await view()
assert.equal(v.connectable, true)
assert.equal(v.write.length, 0)
assert.deepEqual(v.read.map((t) => t.name), ['calendar_list', 'calendar_events', 'calendar_event', 'calendar_freebusy'])
assert.equal(v.status!.ok, false)
await assert.rejects(engine.callAction('calendar_list', {}, bot), /not connected/)
await assert.rejects(admin.connectIntegration('google_calendar'), /client ID and client secret/)

// The simple way: the secret iCal address, with no OAuth. Repeating events expanded, in the feed's zone, Google's ids.
admin.setIntegrationValue('google_calendar', 'ical_url', ICS_URL)
v = await view()
assert.deepEqual(v.status, { ok: true, detail: 'Reading alex@example.com from its iCal address' })
assert.deepEqual(await engine.callAction('calendar_list', {}, bot), [{ id: 'primary', name: 'alex@example.com', primary: true, access: 'reader', timeZone: 'Europe/London' }])
const week = (await engine.callAction('calendar_events', { from: '2026-11-15', to: '2026-12-01' }, bot)) as { events: Record<string, unknown>[] }
assert.deepEqual(
  week.events.map((e) => [e.id, e.summary, e.start]),
  [
    ['std1_20261123T090000Z', 'Standup (moved)', '2026-11-24T10:00:00.000Z'],
    ['day1', 'Offsite', '2026-11-25'],
    ['lunch', 'Lunch', '2026-11-26T12:00:00.000Z'],
    ['no', 'Declined thing', '2026-11-26T15:00:00.000Z'],
    ['std1_20261130T090000Z', 'Standup', '2026-11-30T09:00:00.000Z'],
  ],
)
const june = (await engine.callAction('calendar_events', { from: '2026-06-01', to: '2026-06-02' }, bot)) as { events: Record<string, unknown>[] }
assert.deepEqual(june.events[0], { id: 'std1_20260601T080000Z', summary: 'Standup', start: '2026-06-01T08:00:00.000Z', end: '2026-06-01T08:15:00.000Z', allDay: false, organizer: 'b@example.com', meet: 'https://meet.google.com/abc-defg-hij', myResponse: 'tentative', attendees: 2, recurringEventId: 'std1' })
const found = (await engine.callAction('calendar_events', { from: '2026-11-15', to: '2026-12-01', search: 'london', limit: 1 }, bot)) as { events: Record<string, unknown>[]; more?: boolean }
assert.deepEqual([found.events.map((e) => e.id), found.more], [['day1'], undefined])
assert.equal(((await engine.callAction('calendar_events', { from: '2026-11-15', to: '2026-12-01', limit: 2 }, bot)) as { more?: boolean }).more, true)
const occ = (await engine.callAction('calendar_event', { id: 'std1_20261130T090000Z' }, bot)) as Record<string, unknown>
assert.equal(occ.description, 'Join: https://meet.google.com/abc-defg-hij')
assert.deepEqual(occ.recurrence, ['RRULE:FREQ=WEEKLY;BYDAY=MO'])
assert.deepEqual(JSON.parse(JSON.stringify(occ.attendees)), [{ email: 'b@example.com', name: 'B', response: 'accepted', organizer: true }, { email: 'alex@example.com', response: 'tentative' }])
assert.equal(((await engine.callAction('calendar_event', { id: 'std1_20261123T090000Z' }, bot)) as Record<string, unknown>).summary, 'Standup (moved)')
assert.equal(((await engine.callAction('calendar_event', { id: 'day1' }, bot)) as Record<string, unknown>).allDay, true)
await assert.rejects(engine.callAction('calendar_event', { id: 'nope' }, bot), /No event nope/)
await assert.rejects(engine.callAction('calendar_events', { calendar: 'b@example.com' }, bot), /only your own calendar/)
assert.deepEqual(await engine.callAction('calendar_freebusy', { calendars: ['primary', 'b@example.com'], from: '2026-11-26', to: '2026-11-27' }, bot), {
  primary: [],
  'b@example.com': { error: 'The iCal address has only your own calendar: for others, set up OAuth and Connect on the Integrations page (Google Calendar).' },
})
assert.deepEqual(await engine.callAction('calendar_freebusy', { calendars: ['alex@example.com'], from: '2026-11-24', to: '2026-11-25' }, bot), {
  'alex@example.com': [{ start: '2026-11-24T10:00:00.000Z', end: '2026-11-24T10:15:00.000Z' }],
})
assert.equal(calls.filter((c) => c.url === ICS_URL).length, 1) // held for a minute
admin.setIntegrationValue('google_calendar', 'client_id', 'cid.apps.googleusercontent.com')
admin.setIntegrationValue('google_calendar', 'client_secret', 'GOCSPX-s')
v = await view()
assert.deepEqual(v.setup.map((f) => [f.key, f.set, f.value]), [['ical_url', true, null], ['client_id', true, 'cid.apps.googleusercontent.com'], ['client_secret', true, null], ['refresh_token', false, null]])

// Connect: the address asks for read only, offline, with PKCE; Google's redirect to loopback keeps the refresh token.
const url = new URL(await admin.connectIntegration('google_calendar'))
assert.equal(url.origin + url.pathname, 'https://accounts.google.com/o/oauth2/v2/auth')
assert.equal(url.searchParams.get('scope'), 'https://www.googleapis.com/auth/calendar.readonly')
assert.equal(url.searchParams.get('access_type'), 'offline')
assert.equal(url.searchParams.get('code_challenge_method'), 'S256')
const redirect = url.searchParams.get('redirect_uri')!
assert.match(redirect, /^http:\/\/127\.0\.0\.1:\d+\/$/)
assert.equal((await realFetch(`${redirect}?state=wrong&code=the-code`)).status, 400)
const back = await realFetch(`${redirect}?state=${url.searchParams.get('state')}&code=the-code`)
assert.equal(back.status, 200, await back.clone().text())
assert.equal(engine.settings.integrationValue('google_calendar', 'refresh_token', true), 'r1')

// Status and reads: one access token, reused until it is nearly an hour old.
v = await view()
assert.deepEqual(v.status, { ok: true, detail: 'Connected as alex@example.com' })
assert.deepEqual(await engine.callAction('calendar_list', {}, bot), [{ id: 'alex@example.com', name: 'Alex', primary: true, access: 'owner', timeZone: undefined }])
const events = (await engine.callAction('calendar_events', { search: 'stand' }, bot)) as { events: Record<string, unknown>[] }
assert.deepEqual(events.events[0], { id: 'e1', summary: 'Standup', start: '2026-11-24T09:00:00Z', end: '2026-11-24T09:15:00Z', allDay: false, myResponse: 'accepted', attendees: 2 })
const q = new URL(calls.at(-1)!.url).searchParams
assert.equal(q.get('singleEvents'), 'true')
assert.equal(q.get('q'), 'stand')
assert.equal(q.get('timeMin'), new Date(now).toISOString())
assert.equal(q.get('timeMax'), new Date(now + 7 * 86_400_000).toISOString())
assert.equal(calls.at(-1)!.auth, 'Bearer a1')
assert.equal(tokenRefreshes, 1)
const one = (await engine.callAction('calendar_event', { id: 'e1' }, bot)) as Record<string, unknown>
assert.equal(one.allDay, true)
assert.equal(one.description, 'Daily')
assert.deepEqual(JSON.parse(JSON.stringify(one.attendees)), [{ email: 'b@example.com', name: 'B', response: 'tentative' }])
const busy = await engine.callAction('calendar_freebusy', { calendars: ['b@example.com', 'x@else.com'], from: '2026-11-24' }, bot)
assert.deepEqual(busy, { 'b@example.com': [{ start: 's', end: 'e' }], 'x@else.com': { error: 'notFound' } })
assert.equal(JSON.parse(calls.at(-1)!.body!).timeMin, '2026-11-24T00:00:00.000Z')
assert.equal(calls.at(-1)!.method, 'POST')
await assert.rejects(engine.callAction('calendar_events', { from: 'soon' }, bot), /Not a time/)
assert.equal(tokenRefreshes, 1)
now += 3600_000
await engine.callAction('calendar_list', {}, bot)
assert.equal(tokenRefreshes, 2)

// Disconnecting is removing the refresh token: the iCal address is read again; without it, neither.
admin.setIntegrationValue('google_calendar', 'refresh_token', null)
assert.equal(((await engine.callAction('calendar_list', {}, bot)) as { id: string }[])[0].id, 'primary')
admin.setIntegrationValue('google_calendar', 'ical_url', null)
await assert.rejects(engine.callAction('calendar_list', {}, bot), /not connected/)

await stopEgdbStores()
console.log('calendar: ok')
