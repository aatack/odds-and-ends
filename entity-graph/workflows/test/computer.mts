// Computers, from a stand-in provider: computer_start makes the item (its id the provider's, with its stream URL) and
// nothing else; the tools act on it and answer its screen as an image (with red dots where asked); its state is read
// from the provider, never stored; pause, resume and stop; and the MCP server sends a screenshot as an image.

import assert from 'node:assert/strict'
import { mkdtempSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { PNG } from 'pngjs'
import { Client } from '@modelcontextprotocol/sdk/client/index.js'
import { StreamableHTTPClientTransport } from '@modelcontextprotocol/sdk/client/streamableHttp.js'
import { Admin } from '../src/engine/admin.ts'
import { COMPUTERS_ID, E2B_KEYS, SCREEN, type ComputerAction, type ComputerProvider, type ComputerStatus } from '../src/engine/computer.ts'
import { Engine } from '../src/engine/engine.ts'
import { startMcp } from '../src/engine/mcp.ts'
import { handlers } from '../src/backend/api.ts'
import { egdbStore, haveEgdb, stopEgdbStores } from './egdbStore.mts'

if (!haveEgdb()) {
  console.log('computer: skipped (no egdb-server binary: npm run egdb:build)')
  process.exit(0)
}

// A blank screen, as a PNG.
const blank = () => {
  const img = new PNG({ width: SCREEN[0], height: SCREEN[1] })
  img.data.fill(40)
  return new Uint8Array(PNG.sync.write(img))
}
const did: ComputerAction[] = []
const states = new Map<string, ComputerStatus['state']>()
let made = 0
const fake: ComputerProvider = {
  start: async () => {
    const id = `sbx-${++made}`
    states.set(id, 'running')
    return { id, streamUrl: `https://6080-${id}.e2b.app/vnc.html?password=x` }
  },
  status: async (id) => ({ state: states.get(id) ?? 'stopped', endsAt: states.get(id) === 'running' ? 1_000 : null }),
  pause: async (id) => void states.set(id, 'paused'),
  resume: async (id) => {
    states.set(id, 'running')
    return { streamUrl: `https://6080-${id}.e2b.app/vnc.html?password=y` }
  },
  stop: async (id) => void states.delete(id),
  streamHeaders: async (id) => {
    if (states.get(id) !== 'running') throw new Error(`Computer ${id} is ${states.get(id) ?? 'stopped'}.`)
    return { 'e2b-traffic-access-token': `token-${id}` }
  },
  screenshot: async (id) => {
    if (states.get(id) !== 'running') throw new Error(`Computer ${id} is ${states.get(id) ?? 'stopped'}.`)
    return blank()
  },
  act: async (_id, a) => void did.push(a),
  run: async (_id, command) => ({ stdout: `ran ${command}`, stderr: '', exit_code: 0 }),
  readFile: async () => 'hello',
  writeFile: async () => {},
}

const engine = new Engine({ exec: async () => '', dataDir: mkdtempSync(join(tmpdir(), 'computer-')), db: (await egdbStore()).sink, computers: () => fake })
await engine.signIn('alex')
const ctx = { engine, author: 'bot' as const, actor: 'bot', itemId: null, runId: null }
const call = (name: string, args: Record<string, unknown>) => engine.callAction(name, args, ctx)

// The integration: one secret setup value, with the link to make it.
const admin = new Admin(engine, { operator: () => ({ url: '', error: null }) } as never)
const page = (await admin.integrations()).registered.find((i) => i.id === COMPUTERS_ID)!
assert.deepEqual(page.setup.map((f) => [f.key, f.secret]), [['e2b_api_key', true]])
assert.ok(page.auth.instructions.includes(E2B_KEYS) && page.setup[0].instructions.includes(E2B_KEYS), 'links to where an E2B key is made')
assert.deepEqual(page.write.map((t) => t.name).sort(), ['computer_resume', 'computer_start'], 'what spends money is a write')

// Start: the item, by the provider's id, with its stream URL, in no topic; nothing else.
const { id } = (await call('computer_start', { name: 'Try it' })) as { id: string }
assert.equal(id, 'sbx-1')
const info = engine.info(id)!
assert.deepEqual([info.type, info.params.name, info.params.provider, info.params.stream_url, info.parentId], ['computer', 'Try it', 'e2b', 'https://6080-sbx-1.e2b.app/vnc.html?password=x', null])
assert.ok(!('state' in info.params) && !('sandbox_id' in info.params) && !('timeout_minutes' in info.params), 'its state is not stored')

// Screenshot, with dots: red at each point, the rest as it was.
const shot = (await call('computer_screenshot', { computer_id: id, dots: [[100, 200]] })) as { image: { data: string; mimeType: string }; width: number }
assert.equal(shot.image.mimeType, 'image/png')
assert.equal(shot.width, SCREEN[0])
const img = PNG.sync.read(Buffer.from(shot.image.data, 'base64'))
const px = (x: number, y: number) => [...img.data.subarray((img.width * y + x) * 4, (img.width * y + x) * 4 + 3)]
assert.deepEqual([px(100, 200), px(300, 300)], [[255, 0, 0], [40, 40, 40]])

// Act: the steps, in order, then the screen.
const acted = (await call('computer_act', { computer_id: id, actions: [{ click: [10, 20] }, { type: 'hi' }, { key: 'ctrl+s' }] })) as { image: unknown }
assert.deepEqual(did, [{ click: [10, 20] }, { type: 'hi' }, { key: 'ctrl+s' }])
assert.ok(acted.image)
await assert.rejects(call('computer_act', { computer_id: id, actions: [{ teleport: [1, 2] }] }), 'an unknown step is refused')
did.length = 0
await call('computer_act', { computer_id: id, actions: [{ click: [5, 6], hold: 'ctrl' }] })
assert.deepEqual(did, [{ click: [5, 6], hold: 'ctrl' }], 'a ctrl+click')
assert.deepEqual(await call('computer_run', { computer_id: id, command: 'ls' }), { stdout: 'ran ls', stderr: '', exit_code: 0 })
await assert.rejects(call('computer_screenshot', { computer_id: 'not-a-computer' }), /not a computer/)

// State, from the provider, through the window's call; pause, resume (a new stream URL is written) and stop.
const api = handlers(engine, admin, 'alex') as unknown as { computer: (id: string, act?: 'pause' | 'resume' | 'stop') => Promise<ComputerStatus> }
assert.deepEqual(await api.computer(id), { state: 'running', endsAt: 1_000 })
// Its stream's headers: asked of the provider, never stored on the item.
assert.deepEqual(await (api as unknown as { computerHeaders: (id: string) => Promise<unknown> }).computerHeaders(id), { id, headers: { 'e2b-traffic-access-token': 'token-sbx-1' } })
assert.ok(!JSON.stringify(engine.info(id)!.params).includes('token-'), 'the token is not stored')
assert.equal((await api.computer(id, 'pause')).state, 'paused')
await assert.rejects(call('computer_screenshot', { computer_id: id }), /paused/)
assert.equal(await call('computer_resume', { computer_id: id }), 'Resumed.')
assert.equal(engine.info(id)!.params.stream_url, 'https://6080-sbx-1.e2b.app/vnc.html?password=y')
assert.equal((await api.computer(id, 'stop')).state, 'stopped')
assert.ok(engine.info(id), 'a stopped computer keeps its item')

// Over MCP, a screenshot is an image, with the rest as text.
const { id: second } = (await call('computer_start', {})) as { id: string }
const mcp = await startMcp(engine)
const bot = await engine.saveAgent({ name: 'Driver', instructions: '', provider: 'claude', model: '' })
const runId = engine.startRun(bot, [])
const client = new Client({ name: 'test', version: '0' })
await client.connect(new StreamableHTTPClientTransport(new URL(mcp.runUrl(runId))))
const r = (await client.callTool({ name: 'computer_screenshot', arguments: { computer_id: second } })) as { content: { type: string; mimeType?: string; text?: string }[] }
assert.deepEqual(r.content.map((c) => c.type), ['image', 'text'])
assert.equal(r.content[0].mimeType, 'image/png')
assert.deepEqual(JSON.parse(r.content[1].text!), { width: SCREEN[0], height: SCREEN[1] })
await client.close()
await engine.endRun(runId, { exitCode: 0, error: 'done' })
mcp.close()

await stopEgdbStores()
console.log('computer: ok')
process.exit(0)
