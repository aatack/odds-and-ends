// The phone: the backend's two listeners (the app's, and the phone's with its own token, the built app, and the
// tailnet's gate) and the renderer's HTTP transport against them, on an engine with an in-memory store. Also the
// QR code the Phone page draws, against qrencode where there is one.

import assert from 'node:assert/strict'
import { execFileSync } from 'node:child_process'
import { mkdirSync, mkdtempSync, writeFileSync } from 'node:fs'
import { createServer, request } from 'node:http'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { handlers } from '../src/backend/api.ts'
import { Changes, handler, listen, startPhone, tokenMatches } from '../src/backend/http.ts'
import { Admin } from '../src/engine/admin.ts'
import { Engine } from '../src/engine/engine.ts'
import { egdbStore, haveEgdb, stopEgdbStores } from './egdbStore.mts'
import type { Mcp } from '../src/engine/mcp.ts'
import { encodeQr } from '../src/renderer/src/helpers/qr.ts'
import { Cache, withOptimism } from '../src/renderer/src/state/cache.ts'
import { httpApi, Offline, TOKEN_KEY, type KeptStrings } from '../src/renderer/src/transport.ts'
import type { Item, ItemInfoDetail, Overview, WorkflowsAPI } from '../src/shared/types.ts'

const dir = mkdtempSync(join(tmpdir(), 'workflows-phone-'))
// A stand-in for tailscale: what it serves, by HTTPS port.
const served = new Map<string, string>()
// A folder served too, as real Tailscale then refuses any change to a non-root user, operator or not.
let folder: string | null = null
let hideFolder = false
const exec = async (cmd: string, args: string[]) => {
  if (cmd === 'tailscale' && args[0] === 'status')
    return JSON.stringify({
      Self: { DNSName: 'laptop.tail1234.ts.net.' },
      Peer: { a: { HostName: 'pixel', OS: 'android', Online: true }, b: { HostName: 'desk', OS: 'linux', Online: true } },
    })
  if (cmd === 'tailscale' && args[0] === 'serve' && args[1] === 'status')
    return JSON.stringify({
      TCP: Object.fromEntries([...served.keys()].map((p) => [p, { HTTPS: true }])),
      ...(folder && !hideFolder ? { Web: { 'laptop.tail1234.ts.net:443': { Handlers: { '/': { Path: folder } } } } } : {}),
    })
  if (cmd === 'tailscale' && args[0] === 'serve' && folder)
    throw new Error("sending serve config: 401 Unauthorized: must be root, or be an operator and able to run 'sudo tailscale' to serve a path or Unix socket")
  if (cmd === 'tailscale' && args[0] === 'serve' && args.at(-1) === 'off') {
    served.delete(args[1].replace('--https=', ''))
    return ''
  }
  if (cmd === 'tailscale' && args[0] === 'serve') {
    served.set(args[2].replace('--https=', ''), args[3])
    return ''
  }
  throw new Error(`no ${cmd}`)
}
if (!haveEgdb()) {
  console.log('phone: skipped (no egdb-server binary: npm run egdb:build)')
  process.exit(0)
}
const engine = new Engine({ exec, dataDir: dir, store: (await egdbStore()).store })
await engine.signIn('human')
const admin = new Admin(engine, {} as Mcp)
const source = join(dir, 'tasks.sqlite')
const api = (me: string) => handlers(engine, admin, me, source) as unknown as Record<string, (...args: unknown[]) => unknown>
const changes = new Changes(engine)

// The app's own listener, as the backend runs it.
const desk = createServer(handler({ engine, calls: api, changes, token: () => 'desk-token' }))
const deskUrl = `http://127.0.0.1:${await listen(desk, 0)}`

// The phone's, on any free port, serving a stand-in build.
const built = join(dir, 'renderer')
mkdirSync(join(built, 'assets'), { recursive: true })
writeFileSync(join(built, 'index.html'), '<!doctype html><title>YAWN</title>')
writeFileSync(join(built, 'assets', 'app-1234.js'), 'console.log(1)')
writeFileSync(join(dir, 'secret.txt'), 'not for the phone')
engine.settings.set('phone.port', 0)
const phone = await startPhone({ engine, calls: api, changes, files: built })
admin.phone = phone
const phoneUrl = phone.status().url.replace(/\/$/, '')
assert.equal(phone.status().error, null)

const token = engine.settings.phoneToken()
assert.equal(engine.settings.phoneToken(), token, 'the phone token lasts')
assert.ok(engine.store.settings.get('phone.token') !== token, 'and is kept as a secret, not as it is')

const rpc = (base: string, method: string, args: unknown[] = [], headers: Record<string, string> = {}) =>
  fetch(`${base}/rpc/${method}`, { method: 'POST', headers: { 'content-type': 'application/json', 'x-workflows-user': 'human', ...headers }, body: JSON.stringify(args) })
const bearer = (t: string) => ({ authorization: `Bearer ${t}` })

// ---- 1. The token ----
{
  assert.equal((await rpc(phoneUrl, 'overview')).status, 401, 'no token, no answer')
  assert.equal((await rpc(phoneUrl, 'overview', [], bearer('wrong'))).status, 401, 'a wrong token, no answer')
  assert.equal((await rpc(phoneUrl, 'overview', [], bearer(token + 'x'))).status, 401, 'nor one a character longer')
  assert.equal((await rpc(phoneUrl, 'overview', [], bearer('desk-token'))).status, 401, "the app's token is not the phone's")
  assert.equal((await rpc(deskUrl, 'overview', [], bearer(token))).status, 401, "nor the phone's the app's")
  const ok = await rpc(phoneUrl, 'overview', [], bearer(token))
  assert.equal(ok.status, 200)
  assert.equal(((await ok.json()) as { result: { me: { id: string } } }).result.me.id, 'human')
  assert.equal((await fetch(`${phoneUrl}/events`)).status, 401, 'changes need the token too')

  // What changes how the phone is reached is the app's alone.
  for (const method of ['phone', 'setPhoneTailnet', 'setPhonePort', 'regeneratePhoneToken']) {
    const res = await rpc(phoneUrl, method, [true], bearer(token))
    assert.equal(res.status, 404, `${method} is refused to the phone`)
  }
  const view = ((await (await rpc(deskUrl, 'phone', [], bearer('desk-token'))).json()) as { result: Record<string, unknown> }).result
  assert.equal(view.token, token)
  assert.equal(view.tailnet, false, 'the tailnet is not let in until it is said')
  assert.equal(view.phoneUrl, 'https://laptop.tail1234.ts.net:8443/')
  assert.match(String(view.serveCommand), /^tailscale serve --bg --https=8443 http:\/\/127\.0\.0\.1:\d+$/)

  // A new token: the old one stops working at once.
  await rpc(deskUrl, 'regeneratePhoneToken', [], bearer('desk-token'))
  const fresh = engine.settings.phoneToken()
  assert.notEqual(fresh, token)
  assert.equal((await rpc(phoneUrl, 'overview', [], bearer(token))).status, 401)
  assert.equal((await rpc(phoneUrl, 'overview', [], bearer(fresh))).status, 200)

  const req = (authorization?: string) => ({ headers: authorization ? { authorization } : {} }) as Parameters<typeof tokenMatches>[0]
  assert.equal(tokenMatches(req('Bearer abc'), 'abc'), true)
  assert.equal(tokenMatches(req('Bearer abcd'), 'abc'), false, 'lengths that differ are compared without throwing')
  assert.equal(tokenMatches(req('abc'), 'abc'), false)
  assert.equal(tokenMatches(req(), ''), false, 'an empty token matches nothing')
  assert.equal(tokenMatches(req('Bearer '), ''), false)
}

// ---- 2. The tailnet: what comes through `tailscale serve` only while it is let in ----
{
  const t = engine.settings.phoneToken()
  const forwarded = { 'x-forwarded-for': '100.101.102.103', ...bearer(t) }
  assert.equal((await rpc(phoneUrl, 'overview', [], forwarded)).status, 403, 'refused from the tailnet by default')
  assert.equal((await fetch(`${phoneUrl}/`, { headers: { 'tailscale-user-login': 'a@b.c' } })).status, 403, 'the app itself too')
  // fetch will not set Host, so this one goes by hand.
  const hosted = await new Promise<number>((resolve, reject) =>
    request(`${phoneUrl}/health`, { headers: { host: 'laptop.tail1234.ts.net:8443' } }, (res) => {
      res.resume()
      resolve(res.statusCode ?? 0)
    })
      .on('error', reject)
      .end(),
  )
  assert.equal(hosted, 403, 'and a host that is not this machine')
  assert.equal((await rpc(deskUrl, 'setPhoneTailnet', [true], bearer('desk-token'))).status, 200)
  assert.match(String(served.get('8443')), /^http:\/\/127\.0\.0\.1:\d+$/, 'the app has Tailscale serve it')
  assert.equal(((await (await rpc(deskUrl, 'phone', [], bearer('desk-token'))).json()) as { result: { serving: boolean } }).result.serving, true)
  assert.equal((await rpc(phoneUrl, 'overview', [], forwarded)).status, 200, 'answered once it is let in')
  assert.equal((await rpc(phoneUrl, 'overview', [], { 'x-forwarded-for': '100.1.2.3' })).status, 401, 'still with the token')
  await rpc(deskUrl, 'setPhoneTailnet', [false], bearer('desk-token'))
  assert.equal(served.size, 0, 'and stop')
  assert.equal((await rpc(phoneUrl, 'overview', [], forwarded)).status, 403, 'and refused again once it is not')
  // A folder served elsewhere: the page names it, and the failure says how to remove it rather than to be operator.
  folder = '/home/me/site'
  const blocked = (await (await rpc(deskUrl, 'phone', [], bearer('desk-token'))).json()) as { result: { servedFolders: { removeCommand: string }[] } }
  assert.deepEqual(blocked.result.servedFolders.map((f) => f.removeCommand), ['sudo tailscale serve --https=443 --set-path=/ off'])
  assert.deepEqual((blocked.result as unknown as { phones: unknown }).phones, [{ name: 'pixel', os: 'android', online: true }], 'the phones on the tailnet')
  const refused = (await (await rpc(deskUrl, 'setPhoneTailnet', [true], bearer('desk-token'))).json()) as { error: string }
  assert.match(refused.error, /already serves a folder here \(\/home\/me\/site at https:\/\/laptop\.tail1234\.ts\.net:443\/\)/)
  assert.match(refused.error, /sudo tailscale serve --https=443 --set-path=\/ off/)
  assert.equal(engine.settings.phoneTailnet(), false, 'and it stays off')
  // A folder Tailscale won't say it serves: the failure still says operator is not enough, and gives the sudo command.
  hideFolder = true
  const unseen = (await (await rpc(deskUrl, 'setPhoneTailnet', [true], bearer('desk-token'))).json()) as { error: string }
  assert.match(unseen.error, /being operator is not enough/)
  assert.match(unseen.error, /sudo tailscale serve --bg --https=8443 http:\/\/127\.0\.0\.1:\d+/)
  hideFolder = false
  folder = null
  // The app's own listener is reached only from this machine, as before: it has no tailnet gate, as nothing forwards to it.
  assert.equal((await rpc(deskUrl, 'overview', [], { 'x-forwarded-for': '1.2.3.4', ...bearer('desk-token') })).status, 200)
}

// ---- 3. The built app, to whoever asks on this machine; nothing beside it ----
{
  const page = await fetch(`${phoneUrl}/`)
  assert.equal(page.status, 200)
  assert.match(await page.text(), /YAWN/)
  const js = await fetch(`${phoneUrl}/assets/app-1234.js`)
  assert.match(js.headers.get('content-type') ?? '', /javascript/)
  assert.match(js.headers.get('cache-control') ?? '', /immutable/)
  assert.match(await (await fetch(`${phoneUrl}/some/view`)).text(), /YAWN/, 'a path that names no file is the page')
  assert.equal((await fetch(`${phoneUrl}/missing.js`)).status, 404)
  const raw = (path: string) =>
    new Promise<{ status: number; body: string }>((resolve, reject) =>
      request(`${phoneUrl}${path}`, (res) => {
        let body = ''
        res.setEncoding('utf8').on('data', (c: string) => (body += c))
        res.on('end', () => resolve({ status: res.statusCode ?? 0, body }))
      })
        .on('error', reject)
        .end(),
    )
  for (const path of ['/../secret.txt', '/%2e%2e/secret.txt', '/a%2f..%2f..%2fsecret.txt', '/assets/..%2f..%2fsecret.txt']) {
    const res = await raw(path)
    assert.ok(res.status === 403 || res.status === 404, `nothing outside the build: ${path} → ${res.status}`)
    assert.ok(!res.body.includes('not for the phone'), path)
  }
  assert.equal((await raw('/a%2f..%2f..%2fsecret.txt')).status, 403, 'refused, once decoded')
  assert.equal((await fetch(`${deskUrl}/`)).status, 401, "the app's listener serves no files")
}

// ---- 4. The transport, against the phone's listener ----
{
  const kept = new Map<string, string>()
  const storage: KeptStrings = { getItem: (k) => kept.get(k) ?? null, setItem: (k, v) => void kept.set(k, v), removeItem: (k) => void kept.delete(k) }
  let refused = 0
  const http = httpApi({ base: phoneUrl, storage, onRefused: () => refused++, retryMs: 50 })

  http.setToken!('not it')
  await assert.rejects(http.openSource(''), /token is wrong/, 'a wrong token is refused as the source is opened')
  assert.equal(refused, 1)
  assert.equal(http.token!(), null, 'and forgotten')

  http.setToken!(` ${engine.settings.phoneToken()} `)
  assert.equal(kept.get(TOKEN_KEY), engine.settings.phoneToken(), 'kept trimmed')
  assert.equal(await http.openSource(''), source, 'the source is the backend’s')
  await assert.rejects(http.overview(), /Sign in first/, 'calls are as someone')
  const me = await http.signIn('human')
  http.setUser(me.id)
  assert.equal((await http.overview()).me.id, 'human')
  await assert.rejects(http.phone(), /No method/, 'the phone page is not the phone’s')

  // Changes: once as it connects, then as things change.
  let heard = 0
  const stop = http.onChange(() => heard++)
  for (let i = 0; i < 100 && heard < 1; i++) await new Promise((r) => setTimeout(r, 20))
  assert.equal(heard, 1, 'heard as it connects')
  const id = await http.create('From the phone', null)
  for (let i = 0; i < 100 && heard < 2; i++) await new Promise((r) => setTimeout(r, 20))
  assert.ok(heard >= 2, 'heard as something changes')
  assert.equal((await http.detail(id))?.item.title, 'From the phone')
  stop()

  await http.closeSource()
  assert.equal(http.token!(), null, 'disconnecting forgets the token')
}

// ---- 4b. Gzip: what the phone's listener answers, when asked; the app's listener as before ----
{
  const raw = (url: string, t: string) =>
    new Promise<string | undefined>((resolve, reject) =>
      request(`${url}/rpc/catalog`, { method: 'POST', headers: { 'accept-encoding': 'gzip', 'x-workflows-user': 'human', ...bearer(t) } }, (res) => {
        res.resume()
        resolve(res.headers['content-encoding'])
      })
        .on('error', reject)
        .end('[]'),
    )
  assert.equal(await raw(phoneUrl, engine.settings.phoneToken()), 'gzip', "the phone's answers are gzipped")
  assert.equal(await raw(deskUrl, 'desk-token'), undefined, "the app's are not")
}

// ---- 5. The phone's port: taken, it says so rather than failing the backend ----
{
  const blocker = createServer()
  const taken = await listen(blocker, 0)
  await rpc(deskUrl, 'setPhonePort', [taken], bearer('desk-token'))
  assert.match(phone.status().error ?? '', /taken/)
  const bad = (await (await rpc(deskUrl, 'setPhonePort', [80], bearer('desk-token'))).json()) as { error?: string }
  assert.match(bad.error ?? '', /1024 to 65535/)
  blocker.close()
}

// ---- 6. The QR code: the same modules as qrencode's, for one of the eight masks ----
let qrencode = true
try {
  execFileSync('qrencode', ['-V'], { stdio: 'ignore' })
} catch {
  qrencode = false
}
if (qrencode) {
  for (const text of ['hi', 'https://laptop.tail1234.ts.net:8443/#token=abcdefghijklmnopqrstuvwxyz012345', 'x'.repeat(200), 'é€ ' + 'y'.repeat(400)]) {
    const theirs = execFileSync('qrencode', ['-l', 'M', '-8', '-m', '0', '-t', 'ASCII', text], { encoding: 'utf8' })
      .split('\n')
      .filter(Boolean)
      .map((line) => [...line].filter((_, i) => i % 2 === 0).map((c) => c === '#'))
    assert.equal(encodeQr(text).length, theirs.length, `the same version for ${text.length} characters`)
    assert.ok(
      [0, 1, 2, 3, 4, 5, 6, 7].some((m) => JSON.stringify(encodeQr(text, m)) === JSON.stringify(theirs)),
      `the same code for ${text.length} characters`,
    )
  }
} else console.log('phone: the QR check skipped (no qrencode)')

// ---- 7. The cache: drawn at once, the backend behind; changes in an outbox, kept until they land ----
{
  const item = (id: string, over: Partial<Item> = {}): Item => ({
    id, type: 'topic', title: id, parentId: null, open: true, closed: false, owner: 'human', blockers: [], assignees: ['human'],
    withYou: true, bot: null, since: 0, createdAt: 0, ...over,
  })
  let server: Overview = { me: { id: 'human', name: 'human' }, items: [item('a'), item('b')], bots: [], users: [], recentAssignees: [], scripts: [] }
  const detailOf = (id: string): ItemInfoDetail | null => {
    const it = server.items.find((i) => i.id === id)
    if (!it) return null
    return {
      info: { id, closed: it.closed, params: { text: id }, summary: id } as unknown as ItemInfoDetail['info'],
      parent: null, pins: [], pinnedIn: [], typeScripts: [],
      item: { item: it, parent: null, children: [] },
    }
  }
  let gate: Promise<void> | null = null
  let mode: 'ok' | 'refuse' | 'offline' = 'ok'
  const calls: string[] = []
  const sent: unknown[][] = []
  const fake = {
    overview: async () => (calls.push('overview'), structuredClone(server)),
    itemInfoDetail: async (id: string) => (calls.push(`detail ${id}`), detailOf(id)),
    setUser: () => {},
    close: async (id: string) => {
      await gate
      if (mode === 'offline') throw new Offline('no network')
      if (mode === 'refuse') throw new Error('refused')
      sent.push(['close', id])
      server = { ...server, items: server.items.map((i) => (i.id === id ? { ...i, closed: true, assignees: [], withYou: false } : i)) }
    },
    create: async (title: string, parentId: string | null, id: string) => {
      sent.push(['create', title, parentId, id])
      if (!server.items.some((i) => i.id === id)) server = { ...server, items: [...server.items, item(id, { title, withYou: false, assignees: [] })] }
      return id
    },
  } as unknown as WorkflowsAPI
  const kept = new Map<string, string>()
  const storage = { getItem: (k: string) => kept.get(k) ?? null, setItem: (k: string, v: string) => void kept.set(k, v), removeItem: (k: string) => void kept.delete(k) } as Storage
  const settle = (ms = 20) => new Promise((r) => setTimeout(r, ms))
  const cache = new Cache(() => fake, storage)
  const api = withOptimism(fake, cache)
  const errors: string[] = []
  cache.onError((m) => errors.push(m))
  api.setUser('human')
  assert.equal(cache.get().overview, null, 'nothing kept yet')
  cache.show('a')
  await cache.refresh()
  assert.equal(cache.get().overview?.items.length, 2)
  assert.ok(cache.get().details.a, 'the item on screen fetched with it')
  await settle()
  assert.ok(cache.get().details.b, 'and those waiting on the person, ahead')
  calls.length = 0
  cache.show('b')
  assert.deepEqual(calls, [], 'opened from what is here')
  // A close: answered and drawn at once, while the backend is slow.
  let open!: () => void
  gate = new Promise((r) => (open = r))
  await api.close('b')
  assert.equal(cache.get().details.b?.item?.item.closed, true, 'closed at once')
  assert.equal(cache.get().overview?.items.find((i) => i.id === 'b')?.withYou, false, 'and off the list at once')
  assert.equal(cache.get().unsent, 1, 'not sent yet')
  open()
  gate = null
  await settle()
  assert.deepEqual(sent.at(-1), ['close', 'b'])
  assert.equal(cache.get().details.b?.item?.item.closed, true, 'and still, once the backend has it')
  assert.equal(cache.get().unsent, 0)
  // One the backend refuses is taken back, and says why.
  mode = 'refuse'
  await api.close('a')
  assert.equal(cache.get().details.a?.item?.item.closed, true)
  await settle()
  assert.equal(cache.get().details.a?.item?.item.closed, false, 'a refused change is taken back')
  assert.deepEqual(errors, ['refused'])
  // Offline: kept, drawn, and kept across a reload, then sent once the backend is back.
  mode = 'offline'
  await api.close('a')
  const made = await api.create('New one', null)
  assert.match(made, /^[0-9a-f-]{36}$/, 'a new topic has its id at once')
  assert.ok(cache.get().details[made], 'and its view, so it opens at once')
  await settle()
  assert.equal(cache.get().offline, true)
  assert.equal(cache.get().unsent, 2)
  assert.equal(cache.get().details.a?.item?.item.closed, true, 'still drawn while offline')
  await settle(600)
  const reloaded = new Cache(() => fake, storage)
  withOptimism(fake, reloaded)
  mode = 'ok'
  reloaded.setUser('human')
  assert.equal(reloaded.get().overview?.items.length, 3, 'opens onto what was kept, the new topic with it')
  await settle(50)
  assert.deepEqual(sent.slice(-2), [['close', 'a'], ['create', 'New one', null, made]], 'sent in order once back')
  assert.equal(reloaded.get().unsent, 0)
  const other = new Cache(() => fake, storage)
  other.setUser('someone')
  assert.equal(other.get().overview, null, "and not someone else's")
}

// ---- 8. Ids chosen by the app: sent twice, added once ----
{
  const id = '0b5c1e57-3f0e-4a4b-9d0e-6b8f2c1a9e10'
  assert.equal((await rpc(deskUrl, 'create', ['Made on the phone', null, id], bearer('desk-token')).then((r) => r.json()) as { result: string }).result, id)
  await rpc(deskUrl, 'create', ['Made on the phone', null, id], bearer('desk-token'))
  assert.equal(engine.store.ofType('topic').filter((r) => r.params.text === 'Made on the phone').length, 1, 'made once')
  const comment = '7d3f0c2a-5b6e-4c1d-8a9f-0e1d2c3b4a59'
  await rpc(deskUrl, 'send', [id, 'note', 'Said once', comment], bearer('desk-token'))
  await rpc(deskUrl, 'send', [id, 'note', 'Said once', comment], bearer('desk-token'))
  assert.equal(engine.store.children(id, 'comments').filter((r) => r.id === comment).length, 1, 'said once')
  // Any id the app chooses is taken as it is.
  assert.equal((await (await rpc(deskUrl, 'create', ['x', null, 'not-a-uuid'], bearer('desk-token'))).json() as { result: string }).result, 'not-a-uuid')
}

phone.close()
desk.close()
changes.close()
await stopEgdbStores()
console.log('phone: ok')
process.exit(0)
