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
const calls: { url: string; method: string; body?: string; auth?: string }[] = []
let tokenRefreshes = 0
const json = (status: number, body: unknown) => new Response(JSON.stringify(body), { status, headers: { 'content-type': 'application/json' } })
const google = async (input: string | URL | Request, init?: RequestInit) => {
  const url = String(input)
  const body = init?.body === undefined ? undefined : String(init.body)
  calls.push({ url, method: init?.method ?? 'GET', body, auth: (init?.headers as Record<string, string> | undefined)?.authorization })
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
admin.setIntegrationValue('google_calendar', 'client_id', 'cid.apps.googleusercontent.com')
admin.setIntegrationValue('google_calendar', 'client_secret', 'GOCSPX-s')
v = await view()
assert.deepEqual(v.setup.map((f) => [f.key, f.set, f.value]), [['client_id', true, 'cid.apps.googleusercontent.com'], ['client_secret', true, null], ['refresh_token', false, null]])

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

// Disconnecting is removing the refresh token.
admin.setIntegrationValue('google_calendar', 'refresh_token', null)
await assert.rejects(engine.callAction('calendar_list', {}, bot), /not connected/)

await stopEgdbStores()
console.log('calendar: ok')
