// Google Calendar, read only: an Integration (integrations.ts) in the shape every integration takes, read one of two ways.
// - The secret iCal address (ical.ts): no Cloud project and no OAuth; one calendar (the person's own), no free/busy of
//   others. The simple way, and the one used when both are set up... unless Connect has been done, which wins.
// - Google's Calendar API as the person who connected it: OAuth with the person's own Desktop client (its ID and secret
//   in setup), PKCE and a loopback redirect; the refresh token is kept as a secret setup value. The only scope asked
//   for is `calendar.readonly`.
// Every tool is a read either way, so nothing here can change a calendar.

import { createHash, randomBytes } from 'node:crypto'
import { createServer } from 'node:http'
import { z } from 'zod'
import type { Engine } from './engine'
import type { Action, Integration } from './integrations'
import { busy, eventFromFeed, findOccurrence, occurrences, readFeed, searchText } from './ical'

const ID = 'google_calendar'
const SCOPE = 'https://www.googleapis.com/auth/calendar.readonly'
const AUTH_URL = 'https://accounts.google.com/o/oauth2/v2/auth'
const TOKEN_URL = 'https://oauth2.googleapis.com/token'
const API = 'https://www.googleapis.com/calendar/v3'
/** How long a Connect waits for the person to approve in the browser. */
const CONNECT_MS = 5 * 60_000

const client = (engine: Engine) => {
  const id = engine.settings.integrationValue(ID, 'client_id')
  const secret = engine.settings.integrationValue(ID, 'client_secret', true)
  if (!id || !secret) throw new Error('Set the client ID and client secret on the Integrations page (Google Calendar), then Connect.')
  return { id, secret }
}

/**
 * How the calendar is read: the API once connected (a refresh token), else the secret iCal address, else neither (an
 * error saying how to set one up).
 */
function mode(engine: Engine): { api: true } | { ical: string } {
  if (engine.settings.integrationValue(ID, 'refresh_token', true)) return { api: true }
  const ical = engine.settings.integrationValue(ID, 'ical_url', true)
  if (ical) return { ical }
  throw new Error('Google Calendar is not connected: put the secret iCal address on the Integrations page (Google Calendar), or set up OAuth and press Connect.')
}

const NOT_IN_FEED = 'The iCal address has only your own calendar: for others, set up OAuth and Connect on the Integrations page (Google Calendar).'
const own = (id: unknown) => id === undefined || id === null || id === 'primary'

/** Access tokens, per engine (in memory only): each lasts an hour, so it is asked for again a minute before then. */
const access = new WeakMap<Engine, { token: string; refresh: string; until: number }>()

async function accessToken(engine: Engine): Promise<string> {
  const refresh = engine.settings.integrationValue(ID, 'refresh_token', true)
  if (!refresh) throw new Error('Google Calendar is not connected: press Connect on the Integrations page.')
  const held = access.get(engine)
  if (held && held.refresh === refresh && held.until > engine.now()) return held.token
  const { id, secret } = client(engine)
  const res = await engine.fetch(TOKEN_URL, {
    method: 'POST',
    headers: { 'content-type': 'application/x-www-form-urlencoded' },
    body: new URLSearchParams({ client_id: id, client_secret: secret, refresh_token: refresh, grant_type: 'refresh_token' }),
  })
  const body = (await res.json().catch(() => ({}))) as { access_token?: string; expires_in?: number; error?: string; error_description?: string }
  if (!res.ok || !body.access_token)
    throw new Error(`Google refused the refresh token (${body.error ?? res.status}${body.error_description ? `: ${body.error_description}` : ''}). Connect again on the Integrations page.`)
  access.set(engine, { token: body.access_token, refresh, until: engine.now() + ((body.expires_in ?? 3600) - 60) * 1000 })
  return body.access_token
}

/** One call of the Calendar API: a GET of `path` with `query`, or a POST of `body`. */
async function gcal(engine: Engine, path: string, query: Record<string, unknown> = {}, body?: unknown): Promise<any> {
  const params = new URLSearchParams()
  for (const [k, v] of Object.entries(query)) if (v !== undefined && v !== null && v !== '') params.set(k, String(v))
  const qs = params.toString()
  const url = `${API}${path}${qs ? `?${qs}` : ''}`
  const res = await engine.fetch(url, {
    method: body === undefined ? 'GET' : 'POST',
    headers: { authorization: `Bearer ${await accessToken(engine)}`, ...(body === undefined ? {} : { 'content-type': 'application/json' }) },
    ...(body === undefined ? {} : { body: JSON.stringify(body) }),
  })
  const json = (await res.json().catch(() => ({}))) as any
  if (!res.ok) throw new Error(`Google Calendar ${path}: ${json?.error?.message ?? res.status}`)
  return json
}

const enc = encodeURIComponent

/** A time given as a date or an ISO time, as the API wants it (RFC 3339); a bare date is midnight UTC. */
function rfc3339(t: unknown): string | undefined {
  if (t === undefined || t === null || t === '') return undefined
  const d = new Date(String(t))
  if (Number.isNaN(d.getTime())) throw new Error(`Not a time: ${String(t)}. Give an ISO time (2026-11-24T09:00:00Z) or a date.`)
  return d.toISOString()
}

/** An event as the tools answer it: what a bot needs, without Google's etags and colours. */
function eventOf(e: any, full: boolean) {
  const when = (t: any) => t?.dateTime ?? t?.date
  const out: Record<string, unknown> = {
    id: e.id,
    summary: e.summary,
    start: when(e.start),
    end: when(e.end),
    allDay: !!e.start?.date,
    status: e.status,
    location: e.location,
    organizer: e.organizer?.email,
    link: e.htmlLink,
    meet: e.hangoutLink ?? e.conferenceData?.entryPoints?.find((p: any) => p.entryPointType === 'video')?.uri,
    myResponse: e.attendees?.find((a: any) => a.self)?.responseStatus,
    attendees: e.attendees?.length,
    recurringEventId: e.recurringEventId,
  }
  if (full) {
    out.description = e.description
    out.attendees = e.attendees?.map((a: any) => ({ email: a.email, name: a.displayName, response: a.responseStatus, optional: a.optional || undefined, organizer: a.organizer || undefined }))
    out.attachments = e.attachments?.map((a: any) => ({ title: a.title, url: a.fileUrl }))
    out.recurrence = e.recurrence
    out.created = e.created
    out.updated = e.updated
  }
  return Object.fromEntries(Object.entries(out).filter(([, v]) => v !== undefined))
}

const calendarId = z.string().default('primary').describe('The calendar: its id (from calendar_list), or "primary" (the default) for your own.')

const read: Action[] = [
  {
    name: 'calendar_list',
    unsafe: false,
    description: "The calendars you can see (your own, ones you subscribe to, shared ones): each one's id, name and your access to it.",
    input: {},
    run: async (_a, { engine }) => {
      const m = mode(engine)
      if ('ical' in m) {
        const f = await readFeed(engine, m.ical)
        return [{ id: 'primary', name: f.name, primary: true, access: 'reader', timeZone: f.timeZone }]
      }
      const r = await gcal(engine, '/users/me/calendarList', { maxResults: 250 })
      return (r.items ?? []).map((c: any) => ({ id: c.id, name: c.summaryOverride ?? c.summary, primary: c.primary || undefined, access: c.accessRole, timeZone: c.timeZone }))
    },
  },
  {
    name: 'calendar_events',
    unsafe: false,
    description:
      'Events on a calendar between two times, soonest first, with repeating events expanded. Left out, `from` is now and `to` a week later. Narrow with `search` (words in the title, description, location or attendees). Answers each event in brief: calendar_event has the rest.',
    input: {
      calendar: calendarId,
      from: z.string().optional().describe('An ISO time or date. Now if left out.'),
      to: z.string().optional().describe('An ISO time or date. A week after `from` if left out.'),
      search: z.string().optional(),
      limit: z.number().int().min(1).max(250).default(50),
    },
    run: async (a, { engine }) => {
      const from = rfc3339(a.from) ?? new Date(engine.now()).toISOString()
      const to = rfc3339(a.to) ?? new Date(new Date(from).getTime() + 7 * 86_400_000).toISOString()
      const m = mode(engine)
      if ('ical' in m) {
        if (!own(a.calendar)) throw new Error(NOT_IN_FEED)
        const f = await readFeed(engine, m.ical)
        const words = String(a.search ?? '').toLowerCase().split(/\s+/).filter(Boolean)
        const all = occurrences(f, new Date(from), new Date(to)).filter((o) => words.every((w) => searchText(o).includes(w)))
        const limit = Number(a.limit ?? 50)
        return { timeZone: f.timeZone, events: all.slice(0, limit).map((o) => eventFromFeed(o, f.name, false)), more: all.length > limit ? true : undefined }
      }
      const r = await gcal(engine, `/calendars/${enc(String(a.calendar ?? 'primary'))}/events`, {
        timeMin: from,
        timeMax: to,
        q: a.search,
        singleEvents: true,
        orderBy: 'startTime',
        maxResults: a.limit ?? 50,
      })
      return { timeZone: r.timeZone, events: (r.items ?? []).map((e: any) => eventOf(e, false)), more: r.nextPageToken ? true : undefined }
    },
  },
  {
    name: 'calendar_event',
    unsafe: false,
    description: 'One event in full: its description, attendees and their answers, attachments, video link and how it repeats.',
    input: { calendar: calendarId, id: z.string().describe("The event's id (from calendar_events).") },
    run: async (a, { engine }) => {
      const m = mode(engine)
      if ('ical' in m) {
        if (!own(a.calendar)) throw new Error(NOT_IN_FEED)
        const f = await readFeed(engine, m.ical)
        const o = findOccurrence(f, String(a.id))
        if (!o) throw new Error(`No event ${String(a.id)} in your calendar.`)
        return eventFromFeed(o, f.name, true)
      }
      return eventOf(await gcal(engine, `/calendars/${enc(String(a.calendar ?? 'primary'))}/events/${enc(String(a.id))}`), true)
    },
  },
  {
    name: 'calendar_freebusy',
    unsafe: false,
    description:
      "When people (or calendars) are busy between two times: each one's busy ranges. Works for colleagues whose calendars you can see as free/busy. Left out, `from` is now and `to` a day later.",
    input: {
      calendars: z.array(z.string()).default(['primary']).describe('Email addresses or calendar ids; "primary" is you.'),
      from: z.string().optional(),
      to: z.string().optional(),
    },
    run: async (a, { engine }) => {
      const from = rfc3339(a.from) ?? new Date(engine.now()).toISOString()
      const to = rfc3339(a.to) ?? new Date(new Date(from).getTime() + 86_400_000).toISOString()
      const ids = (a.calendars as string[] | undefined) ?? ['primary']
      const m = mode(engine)
      if ('ical' in m) {
        const f = await readFeed(engine, m.ical)
        const mine = (id: string) => own(id) || (!!f.name && id.toLowerCase() === f.name.toLowerCase())
        return Object.fromEntries(
          ids.map((id) => [
            id,
            mine(id)
              ? occurrences(f, new Date(from), new Date(to)).filter((o) => busy(o, f.name)).map((o) => ({ start: when(o.start), end: when(o.end) }))
              : { error: NOT_IN_FEED },
          ]),
        )
      }
      const r = await gcal(engine, '/freeBusy', {}, { timeMin: from, timeMax: to, items: ids.map((id) => ({ id })) })
      return Object.fromEntries(
        Object.entries(r.calendars ?? {}).map(([id, c]: [string, any]) => [id, c.errors?.length ? { error: c.errors.map((e: any) => e.reason).join(', ') } : c.busy ?? []]),
      )
    },
  },
]

/**
 * Connect: starts a listener on a free loopback port and answers Google's sign-in page for it (PKCE, offline access,
 * consent asked for, so a refresh token comes back every time). Once the person approves, Google sends the browser
 * back to the listener with a code, which is swapped for the refresh token, kept as a secret. One at a time.
 */
let connecting: { close: () => void } | null = null

async function connect(engine: Engine): Promise<{ url: string; done: Promise<void> }> {
  const { id, secret } = client(engine)
  connecting?.close()
  const verifier = randomBytes(32).toString('base64url')
  const challenge = createHash('sha256').update(verifier).digest('base64url')
  const state = randomBytes(16).toString('base64url')
  let finish!: (e?: Error) => void
  const done = new Promise<void>((resolve, reject) => (finish = (e) => (e ? reject(e) : resolve())))
  const server = createServer(async (req, res) => {
    const url = new URL(req.url ?? '/', 'http://127.0.0.1')
    if (url.pathname !== '/') return void res.writeHead(404).end()
    const say = (code: number, text: string) => res.writeHead(code, { 'content-type': 'text/plain; charset=utf-8' }).end(text)
    if (url.searchParams.get('state') !== state) return say(400, 'This sign-in is not the one the app started. Press Connect again.')
    const error = url.searchParams.get('error')
    const code = url.searchParams.get('code')
    try {
      if (error || !code) throw new Error(`Google said: ${error ?? 'no code'}.`)
      const r = await engine.fetch(TOKEN_URL, {
        method: 'POST',
        headers: { 'content-type': 'application/x-www-form-urlencoded' },
        body: new URLSearchParams({ client_id: id, client_secret: secret, code, code_verifier: verifier, grant_type: 'authorization_code', redirect_uri: redirect }),
      })
      const body = (await r.json().catch(() => ({}))) as { refresh_token?: string; error?: string; error_description?: string }
      if (!r.ok || !body.refresh_token) throw new Error(`Google gave no refresh token (${body.error ?? r.status}${body.error_description ? `: ${body.error_description}` : ''}).`)
      engine.settings.setIntegrationValue(ID, 'refresh_token', body.refresh_token, true)
      access.delete(engine)
      say(200, 'Google Calendar is connected. You can close this tab and go back to the app.')
      finish()
    } catch (e) {
      say(500, `Not connected: ${(e as Error).message}`)
      finish(e as Error)
    }
    close()
  })
  await new Promise<void>((resolve, reject) => server.once('error', reject).listen(0, '127.0.0.1', resolve))
  const port = (server.address() as { port: number }).port
  const redirect = `http://127.0.0.1:${port}/`
  const timer = setTimeout(() => {
    finish(new Error('Nobody approved within five minutes.'))
    close()
  }, CONNECT_MS)
  const close = () => {
    clearTimeout(timer)
    server.close()
    if (connecting === handle) connecting = null
  }
  const handle = { close }
  connecting = handle
  done.catch(() => {})
  const url = `${AUTH_URL}?${new URLSearchParams({
    client_id: id,
    redirect_uri: redirect,
    response_type: 'code',
    scope: SCOPE,
    access_type: 'offline',
    prompt: 'consent',
    code_challenge: challenge,
    code_challenge_method: 'S256',
    state,
  })}`
  return { url, done }
}

const when = (t: { isDate: boolean; toString(): string; toJSDate(): Date }) => (t.isDate ? t.toString() : t.toJSDate().toISOString())

const ICAL_STEPS = `**The simple way** (no Cloud project): in [Google Calendar](https://calendar.google.com/) → Settings → your calendar (under "Settings for my calendars") → Integrate calendar → **Secret address in iCal format**: copy it, and put it below. Only your own calendar, and no one else's free/busy. If it is not there, your org's admin has turned it off: use OAuth.`

const STEPS = `1. In the [Google Cloud console](https://console.cloud.google.com/), make a project (with your work account if your org lets you; else a personal one).
2. Turn on the **Google Calendar API** for it (APIs & Services → Library).
3. Set the **OAuth consent screen** (Google Auth Platform → Branding / Audience): **Internal** for a work project; for a personal one, **External** and then **Publish** it (In production), since a token made while it is Testing lasts only 7 days. Add the scope \`calendar.readonly\`.
4. Make an **OAuth client** (Clients → Create) of type **Desktop app**, and put its ID and secret below.
5. Press **Connect**, and approve in the browser. A personal project shows "Google hasn't verified this app" once: Advanced → continue. If Google says "access blocked", your org's admin has blocked apps it has not approved, and only they can let it through.`

export const googleCalendar: Integration = {
  id: ID,
  name: 'Google Calendar',
  description: "Your calendars and events, and free/busy, read only: from your calendar's secret iCal address, or through the Google Calendar API.",
  auth: { kind: 'oauth', instructions: `${ICAL_STEPS}\n\n**With OAuth** (every calendar you can see, and colleagues' free/busy), through an OAuth client of your own. Once connected, it is used instead of the iCal address:\n\n${STEPS}` },
  setup: [
    { key: 'ical_url', label: 'Secret iCal address', instructions: 'The simple way: the address from Settings → Integrate calendar (it ends in `basic.ics`).', secret: true },
    { key: 'client_id', label: 'Client ID', instructions: "The Desktop app OAuth client's ID (it ends in `.apps.googleusercontent.com`)." },
    { key: 'client_secret', label: 'Client secret', instructions: "The same client's secret (it starts with `GOCSPX-`).", secret: true },
    { key: 'refresh_token', label: 'Refresh token', instructions: 'Kept by **Connect**: there is no need to paste one. Remove it to disconnect.', secret: true },
  ],
  tools: read,
  triggers: [],
  connect,
  status: async (engine) => {
    const ical = engine.settings.integrationValue(ID, 'ical_url', true)
    if (!engine.settings.integrationValue(ID, 'refresh_token', true)) {
      if (ical) return `Reading ${(await readFeed(engine, ical)).name ?? 'your calendar'} from its iCal address`
      throw new Error(engine.settings.integrationValue(ID, 'client_id') ? 'Not connected: press Connect.' : 'Not set up.')
    }
    const me = await gcal(engine, '/calendars/primary')
    return `Connected as ${me.id}`
  },
}
