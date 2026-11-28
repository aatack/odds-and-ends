// The app's configuration, kept in a file of its own beside the store (`<source>.data/settings.json`), not in it:
// the backend reads it with no window open, and it is configuration, not data. Secrets go through `Secrets`, which the
// backend backs with a key of its own (src/backend/secrets.ts). Older builds kept settings in the store (`wf.setting`
// entities); the first time there is no file, they are copied into it, and the store's are left as they are.
// The integrations are kept here for when their types come back: nothing uses them yet.

import { randomBytes, randomUUID } from 'node:crypto'
import { existsSync, mkdirSync, readFileSync, renameSync, writeFileSync } from 'node:fs'
import { dirname } from 'node:path'

export interface Secrets {
  encrypt: (plain: string) => string
  decrypt: (stored: string) => string
}

/** For the tests, and wherever no keyring is available. */
export const plainSecrets: Secrets = { encrypt: (s) => `plain:${s}`, decrypt: (s) => s.replace(/^plain:/, '') }

export interface SlackWorkspace {
  id: string
  name: string
  team: string
  user: string
  userId: string
  token: string
  /** Its address, e.g. https://acme.slack.com/: how a message's link is matched to it. */
  url?: string
}

/** Not the older app's (47390), so that the two can run side by side. */
export const DEFAULT_MCP_PORT = 47391

/** The phone listener's port, unless the settings say otherwise: one that lasts, for `tailscale serve` to point at. */
export const DEFAULT_PHONE_PORT = 47392

/** How many bots may run at once, unless the `bots.max_running` setting says otherwise. */
export const MAX_BOTS = 6
/** How many scripts may run at once, unless the `scripts.max_running` setting says otherwise. */
export const MAX_SCRIPTS = 8
/** A bot woken this long after its last run ended starts a fresh session (its cache is cold anyway), with a recap. */
export const IDLE_MINUTES = 30

/**
 * The settings bots may read and change (the `settings` and `set_setting` tools), with the integrations' setup
 * values that are not secret. Only these: no secret, and nothing of how the app is reached (the MCP and phone
 * listeners, the tailnet), which stay the person's, on their own pages.
 */
export const TUNABLE: { key: string; description: string; default: number }[] = [
  { key: 'bots.max_running', description: 'How many bots may run at once.', default: MAX_BOTS },
  { key: 'scripts.max_running', description: 'How many scripts may run at once.', default: MAX_SCRIPTS },
  {
    key: 'bots.idle_minutes',
    description: 'A bot woken this many minutes after its last run ended starts a fresh session, with a recap.',
    default: IDLE_MINUTES,
  },
]

/** Keys an older build kept among its settings that are the store's own (where its migration got to), not settings. */
const STORE_KEYS = new Set(['migration.links_until'])

export class Settings {
  private values: Map<string, unknown>

  /** `file`: where they are kept; with none (the tests), in memory only. */
  constructor(
    /** An older build's settings, as they were in the store (`EgdbSink.settings`). */
    stored: ReadonlyMap<string, unknown>,
    private secrets: Secrets = plainSecrets,
    private file: string | null = null,
  ) {
    const kept = file ? read(file) : null
    this.values = kept ?? new Map([...stored].filter(([k]) => !STORE_KEYS.has(k)))
    if (file && !kept) this.save()
  }

  get<T>(key: string, fallback: T): T {
    return this.values.has(key) && this.values.get(key) !== null ? (this.values.get(key) as T) : fallback
  }

  /** Sets a setting (null forgets it). `by`, who changed it, is not kept: the file holds only what they are now. */
  set(key: string, value: unknown, _by?: string): void {
    if (value === null || value === undefined) this.values.delete(key)
    else this.values.set(key, value)
    this.save()
  }

  /** Written whole, to a file beside it and then moved over it, so a crash leaves the old one or the new. */
  private save(): void {
    if (!this.file) return
    mkdirSync(dirname(this.file), { recursive: true })
    const tmp = `${this.file}.tmp`
    writeFileSync(tmp, `${JSON.stringify(Object.fromEntries(this.values), null, 2)}\n`, { mode: 0o600 })
    renameSync(tmp, this.file)
  }

  // ---- deepgram (transcribing what is said into the chat input) ----

  /** The Deepgram API key: the one kept here (encrypted), else the backend's DEEPGRAM_API_KEY; null with neither. */
  deepgramKey(): { key: string; from: 'settings' | 'env' } | null {
    const stored = this.get<string | null>('deepgram.key', null)
    const kept = stored ? this.readSecret(stored) : ''
    if (kept) return { key: kept, from: 'settings' }
    return process.env.DEEPGRAM_API_KEY ? { key: process.env.DEEPGRAM_API_KEY, from: 'env' } : null
  }

  /** Keeps a Deepgram key (encrypted), or forgets it (null). */
  setDeepgramKey(key: string | null): void {
    this.set('deepgram.key', key?.trim() ? this.secrets.encrypt(key.trim()) : null)
  }

  // ---- integrations' setup values (Integration.setup): `integration.<id>.<key>`, a secret encrypted ----

  integrationValue(id: string, key: string, secret = false): string | null {
    const stored = this.get<string | null>(`integration.${id}.${key}`, null)
    if (!stored) return null
    return secret ? this.readSecret(stored) || null : stored
  }

  /** Sets a setup value, or (null, or nothing) removes it. */
  setIntegrationValue(id: string, key: string, value: string | null, secret = false, by?: string): void {
    const v = value?.trim()
    this.set(`integration.${id}.${key}`, v ? (secret ? this.secrets.encrypt(v) : v) : null, by)
  }

  // ---- slack ----

  slackWorkspaces(): SlackWorkspace[] {
    return this.get<(Omit<SlackWorkspace, 'token'> & { token: string })[]>('slack.workspaces', []).map((w) => ({
      ...w,
      token: this.readSecret(w.token),
    }))
  }

  /** A secret as plain text; empty when it can't be read.  */
  private readSecret(stored: string): string {
    try {
      return this.secrets.decrypt(stored)
    } catch {
      return ''
    }
  }

  addSlackWorkspace(w: Omit<SlackWorkspace, 'id'>): SlackWorkspace {
    const added = { ...w, id: randomUUID() }
    const stored = this.get<SlackWorkspace[]>('slack.workspaces', []).filter((x) => x.team !== w.team)
    this.set('slack.workspaces', [...stored, { ...added, token: this.secrets.encrypt(w.token) }])
    return added
  }

  /** Keeps a workspace's address, for one added before addresses were kept. */
  setSlackUrl(id: string, url: string): void {
    this.set('slack.workspaces', this.get<SlackWorkspace[]>('slack.workspaces', []).map((w) => (w.id === id ? { ...w, url } : w)))
  }

  removeSlackWorkspace(id: string): void {
    this.set('slack.workspaces', this.get<SlackWorkspace[]>('slack.workspaces', []).filter((w) => w.id !== id))
  }

  // ---- the operator's MCP endpoint ----

  mcpToken(): string {
    const token = this.get<string | null>('mcp.token', null)
    return token ?? this.regenerateMcpToken()
  }

  regenerateMcpToken(): string {
    const token = randomBytes(24).toString('base64url')
    this.set('mcp.token', token)
    return token
  }

  mcpPort(): number {
    return this.get('mcp.port', DEFAULT_MCP_PORT)
  }

  // ---- the phone: its listener's token (encrypted, as a secret), its port, and whether the tailnet is let in ----

  phoneToken(): string {
    const stored = this.get<string | null>('phone.token', null)
    return (stored && this.readSecret(stored)) || this.regeneratePhoneToken()
  }

  regeneratePhoneToken(): string {
    const token = randomBytes(24).toString('base64url')
    this.set('phone.token', this.secrets.encrypt(token))
    return token
  }

  /** Keeps a given phone token (encrypted, as `regeneratePhoneToken` keeps the one it makes): for the headless backend. */
  setPhoneToken(token: string): void {
    this.set('phone.token', this.secrets.encrypt(token))
  }

  phonePort(): number {
    return this.get('phone.port', DEFAULT_PHONE_PORT)
  }

  /** Sets the phone listener's port, checking its range: for the headless backend (the app uses `Admin.setPhonePort`). */
  setPhonePort(port: number): void {
    if (!Number.isInteger(port) || port < 1024 || port > 65535) throw new Error('The phone port must be a number from 1024 to 65535.')
    this.set('phone.port', port)
  }

  /** The HTTPS port `tailscale serve` takes the phone listener to, on the tailnet. */
  phoneTailnetPort(): number {
    return this.get('phone.tailnetPort', 8443)
  }

  /** Off by default: only this machine reaches the phone listener. */
  phoneTailnet(): boolean {
    return this.get('phone.tailnet', false)
  }

  /**
   * Lets what comes through the tailnet in, or keeps it out: only the setting, no `tailscale serve` (the app's
   * `Admin.setPhoneTailnet` runs that; the headless backend's install script does, so here it is the setting alone).
   */
  setPhoneTailnet(on: boolean): void {
    this.set('phone.tailnet', on)
  }
}

/**
 * The settings in a file, or null when there is none. One that can't be read as a JSON object is moved aside (to
 * `<file>.unreadable-<time>`), so it is never written over, and the settings start again from the store's.
 */
function read(file: string): Map<string, unknown> | null {
  if (!existsSync(file)) return null
  try {
    const got = JSON.parse(readFileSync(file, 'utf8')) as unknown
    if (got && typeof got === 'object' && !Array.isArray(got)) return new Map(Object.entries(got))
  } catch {
    // moved aside below
  }
  const aside = `${file}.unreadable-${Date.now()}`
  renameSync(file, aside)
  console.error(`The settings file could not be read; it is kept as ${aside}.`)
  return null
}

/** Checks a Slack user token and answers whose it is. */
export async function slackAuthTest(
  token: string,
  fetchFn: typeof fetch = fetch,
): Promise<{ team: string; user: string; userId: string; url?: string }> {
  const res = await fetchFn('https://slack.com/api/auth.test', {
    method: 'POST',
    headers: { Authorization: `Bearer ${token}` },
  })
  const body = (await res.json()) as { ok: boolean; error?: string; team?: string; user?: string; user_id?: string; url?: string }
  if (!body.ok) throw new Error(`Slack refused the token: ${body.error ?? res.status}`)
  return { team: body.team ?? '', user: body.user ?? '', userId: body.user_id ?? '', ...(body.url ? { url: body.url } : {}) }
}
