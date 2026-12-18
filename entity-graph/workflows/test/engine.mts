import { randomUUID } from 'node:crypto'
// The engine, the MCP server and the bots' runner, end to end, against an
// in-memory store, and stand-in bots that call the real MCP server over HTTP
// and return structured output.

import assert from 'node:assert/strict'
import { existsSync, mkdtempSync, readdirSync, readFileSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { Client } from '@modelcontextprotocol/sdk/client/index.js'
import { StreamableHTTPClientTransport } from '@modelcontextprotocol/sdk/client/streamableHttp.js'
import { z } from 'zod'
import Ajv from 'ajv'
import { Admin } from '../src/engine/admin.ts'
import { CYCLE_MINUTES, DEFAULT_MODEL, Engine, MAX_SCRIPTS, type BotOutput, type BotUpdate } from '../src/engine/engine.ts'
import { catalog, startMcp } from '../src/engine/mcp.ts'
import { botOutputSchema } from '../src/engine/schema.ts'
import { runScript } from '../src/engine/script.ts'
import { guide } from '../src/shared/paradigm.ts'
import { trustFolders, trustTargets } from '../src/engine/trust.ts'
import { ASK, BotRunner, isOffline, limitedUntil, MAX_BOTS, promptFor, type SpawnBot } from '../src/engine/workers.ts'
import { cardText, focusText, pillText } from '../src/engine/views.ts'
import type { ItemInfo } from '../src/shared/types.ts'
import { walk } from '../src/shared/walk.ts'
import { others } from '../src/shared/model.ts'
import { egdbStore, haveEgdb, stopEgdbStores } from './egdbStore.mts'
import { EgdbSink } from '../src/engine/egdb.ts'

/** Nobody owns it and nobody has it: what dropping leaves. */
const dropped = (e: { owner: (id: string) => string | null; assignees: (id: string) => string[] }, id: string) => !e.owner(id) && !e.assignees(id).length

/** An item and what is in its notes, each once, depth first: by egdb's walk, as the window reads a tree. */
const notesTree = (e: Engine, id: string) =>
  [...new Set(walk({ values: (i) => e.egdb.view().get(i)?.values, out: (i) => e.notes(i).map((n) => n.id) }, id, { follow: ['notes'] }).map((r) => r.id))].map((i) => e.info(i)!)

const MINUTE = 60_000
let clock = 1_000_000

// ---- claude, for what the engine asks of it outside bots' runs ----
let generateArgs: string[] = []
const exec = async (cmd: string, args: string[]) => {
  assert.equal(cmd, 'claude')
  if (args[0] === '-p') {
    generateArgs = args
    return '```js\nreturn `Hello ${context.item.title}`\n```\n'
  }
  return '2.1.309 (Claude Code)\n'
}

if (!haveEgdb()) {
  console.log('engine: skipped (no egdb-server binary: npm run egdb:build)')
  process.exit(0)
}
const dataDir = mkdtempSync(join(tmpdir(), 'workflows-test-'))
const engine = new Engine({ exec, now: () => clock, dataDir, db: (await egdbStore()).sink })
// An unsafe action, for the tests alone: the app has none of its own for now.
const posted: unknown[] = []
engine.actions.push({
  name: 'post_somewhere',
  unsafe: true,
  description: 'Posts outside the app (a stand-in).',
  input: { text: z.string() },
  run: async (a) => {
    posted.push(a.text)
    return { posted: a.text }
  },
})
engine.settings.set('mcp.port', 0)
const mcp = await startMcp(engine)
// The person the tests act as (Engine.me, when nobody is said: the first person).
await engine.signIn('human')

// ---- bots: each run plays the next behaviour over MCP and returns its output ----
type Call = (name: string, args?: Record<string, unknown>) => Promise<string>
type Run = { call: Call; prompt: string; full: string; system: string; schema: Record<string, unknown>; sessionId: string; resume: boolean; model: string; cwd: string }
const behaviours: ((run: Run) => Promise<BotOutput | null>)[] = []
/** Runs no test expected: their failure lands in an item, so they are checked for here too. */
const unexpected: string[] = []
const connect = async (url: string, headers: Record<string, string> = {}) => {
  const client = new Client({ name: 'test', version: '0' })
  await client.connect(new StreamableHTTPClientTransport(new URL(url), { requestInit: { headers } }))
  const call: Call = async (name, args = {}) => {
    const r = (await client.callTool({ name, arguments: args })) as { content: { text: string }[]; isError?: boolean }
    if (r.isError) throw new Error(r.content[0].text)
    return r.content[0].text
  }
  return { client, call }
}
/** A fresh session's recap of what it did lately (from egdb's edit log), taken out: the tests read the rest of a prompt. */
const RECAP = /\[a fresh session: what you have been doing lately, from the edit log\]\n\n[^]*?\n\n---\n\n/
const spawnFake: SpawnBot = ({ prompt: full, system, schema, mcpUrl, sessionId, resume, model, cwd, onOutput }) => {
  const prompt = full.replace(RECAP, '')
  const behaviour = behaviours.shift()
  if (!behaviour) unexpected.push(prompt)
  assert.ok(behaviour, `a bot ran that no test expected:\n${prompt}`)
  const done = (async () => {
    const { client, call } = await connect(mcpUrl)
    const out = await behaviour({ call, prompt, full, system, schema, sessionId, resume, model, cwd }).catch((e: Error) => {
      if (process.env.DEBUG_BOTS) console.error('a fake run failed:', e.message, '\n--- its prompt ---\n' + prompt)
      throw e
    })
    await client.close()
    onOutput(JSON.stringify({ type: 'assistant', message: { content: [{ type: 'text', text: 'Thinking out loud.' }] } }) + '\n')
    onOutput(JSON.stringify({ type: 'result', total_cost_usd: 0.01, num_turns: 3, structured_output: out ?? undefined }) + '\n')
    return { exitCode: 0 }
  })()
  return { done, kill: () => {} }
}
/** Whether the fake machine reaches the internet, and how often the runner has checked. */
let online = true
let checks = 0
const runner = new BotRunner(engine, mcp.runUrl, { claude: spawnFake }, async () => (checks++, online))

/** Until no bot is running, and none is due. */
const settle = async () => {
  for (let i = 0; i < 300; i++) {
    await engine.idle()
    await new Promise((r) => setTimeout(r, 5))
    runner.fill()
    const due = engine.agents().some((a) => a.wakesAt !== null && a.wakesAt <= clock && !runner.pausedUntil(a.provider) && !engine.offlineUntil())
    if (!runner.busy().length && !due) return engine.idle()
  }
  throw new Error(`still busy: ${JSON.stringify(runner.busy())}`)
}
const tick = async () => {
  await engine.tick()
  await settle()
}
const item = (id: string) => engine.get(id)!
/** A run's output: one update for each item given. */
/** A Snooze script, as one would be made in the app: "[id]() 2h" keeps a topic till then (its state on the topic), then hands it back. */
const SNOOZE_SOURCE = `if (!item) return
const now = Date.parse(context.now)
const v = item.values
if (!v.sleepUntil) {
  const m = (await mentions(item.id))[0]
  const n = parseFloat(m?.text) || 1
  const unit = { m: 6e4, h: 36e5, d: 864e5 }[(m?.text.match(/[mhd]/) || ['h'])[0]]
  await tools.set_value({ item_id: item.id, key: 'sleepUntil', value: now + n * unit })
  await tools.set_value({ item_id: item.id, key: 'snoozedBy', value: m?.by ?? null })
} else if (v.sleepUntil <= now) {
  await tools.set_value({ item_id: item.id, key: 'sleepUntil', value: null })
  return { assign: [{ item: item.id, to: [v.snoozedBy] }] }
}`
const out = (...updates: BotUpdate[]): BotOutput => ({ updates })
const last = (id: string, type: string) => engine.children(id).filter((e) => e.type === type).at(-1)!

// The types there are; those from before are gone.
assert.deepEqual(engine.itemTypes.map((t) => t.type), ['topic', 'script', 'link', 'github_pr', 'file', 'slack_message', 'slack_channel', 'bot', 'user', 'computer', 'widget'])
// A widget: its source calls only its queries; its HTML's calls reach its queries and tools; card says where it is drawn.
{
  const [w] = await engine.addItems(null, [{ type: 'widget', params: {
    name: 'Counter',
    queries: { title: 'return (await tools.get_item({ item_id: args.id })).item.title' },
    tools: { rename: 'await tools.set_value({ item_id: item.id, key: "name", value: args.to }); return "ok"' },
    source: 'return `${card ? "small" : "big"}: ${await queries.title({ id: item.id })}`',
  } }], 'human')
  assert.equal(engine.info(w)!.summary, 'Counter', 'its pill is its name')
  assert.equal((await engine.renderWidget(w, 'human', { card: true })).value, 'small: Counter')
  assert.equal((await engine.renderWidget(w, 'human')).value, 'big: Counter')
  await engine.setValue(w, 'source', 'return tools.get_item({ item_id: item.id })', 'human')
  await assert.rejects(engine.renderWidget(w, 'human'), /calls only its queries/, 'no tools while drawing')
  await engine.setValue(w, 'source', 'return queries.rename({ to: "x" })', 'human')
  await assert.rejects(engine.renderWidget(w, 'human'), /no query rename/, 'its tools are not queries')
  assert.equal(await engine.widgetCall(w, 'tool', 'rename', { to: 'Renamed' }, 'human'), 'ok')
  assert.equal(engine.info(w)!.summary, 'Renamed')
  await assert.rejects(engine.widgetCall(w, 'tool', 'nothing', {}, 'human'), /no tool nothing/)
}
// Any other type is kept and shown as any item is, with whatever values it was given.
{
  const x = (await engine.create('x'))!
  const [m] = await engine.addItems(x, [{ type: 'message' as 'note', params: { text: 'Hi', extra: 1 } }])
  assert.deepEqual([engine.info(m)!.type, engine.info(m)!.summary, engine.info(m)!.params.extra], ['message', 'Hi', 1])
  // So are values a type doesn't list, a display it doesn't name, and a topic with no text.
  const [n] = await engine.addItems(x, [{ type: 'topic', params: { text: 'Kept', colour: 'red', display: 'focus' } }, { type: 'topic', params: {} }])
  assert.deepEqual([engine.info(n)!.params.colour, engine.info(n)!.params.display], ['red', 'focus'])
}
for (const i of engine.listed().filter((i) => i.type === 'topic')) await engine.drop(i.id)

// The bots. Threepio does most things; a new bot runs on opus and waits a minute, unless it says otherwise.
await assert.rejects(engine.send((await engine.create('Too soon'))!, 'note', '  '), /Nothing to send/)
const threepio = await engine.saveAgent({ name: 'Threepio', instructions: 'You speak six million languages.', provider: 'claude', model: '' })
assert.deepEqual([engine.agent(threepio)!.model, DEFAULT_MODEL], ['opus', 'opus'])
assert.equal(engine.info(threepio)!.type, 'bot')
const toBot = (id: string, text: string) => engine.send(id, `assign:${threepio}`, text)
for (const i of engine.listed().filter((i) => i.type === 'topic')) await engine.drop(i.id)

// ---- 1. A new item is its maker's, and their turn ----
const id = (await engine.create('Answer the PR'))!
assert.deepEqual(engine.children(id), [])
assert.deepEqual(item(id).assignees, ['human'])
assert.ok(item(id).withYou)
assert.equal(engine.next(), id)
assert.equal(engine.next([id]), null)

// ---- 2. Handed to a bot with a note; the bot acts outside the app itself (unsafe tools are a bot's too, for now) ----
let session = ''
behaviours.push(async ({ call, prompt, full, system, schema, sessionId, resume, model, cwd }) => {
  session = sessionId
  assert.equal(resume, false)
  assert.equal(model, 'opus')
  assert.match(system, /You are @Threepio/)
  assert.match(system, /six million languages/, "the bot's own instructions are its system prompt")
  assert.ok(cwd.startsWith(join(dataDir, 'bots', 'threepio-')) && existsSync(cwd), 'a folder of its own, under the data folder')
  // A fresh session first reads what it did lately, from egdb's edit log: here, only that the item was given to it.
  assert.match(full, new RegExp(`^\\[a fresh session: what you have been doing lately[^]*human gave you "Answer the PR" \\[${id}\\]\n\n---\n\n`))
  assert.ok(full.endsWith(prompt) && prompt.startsWith(`${ASK}\n\n---\n\n[current topic ID: ${id}]\n\n[new to you: Answer the PR]`))
  assert.match(prompt, /^human: Reply to the PR, please$/m, "a person's words as they are, after their name")
  assert.ok(JSON.stringify(schema).includes('"enum":["topic"]'), 'a bot may add child tasks')
  assert.ok(JSON.stringify(schema).includes('"enum":["bot"]'), 'and bots')
  assert.equal(JSON.parse(await call('get_item', { item_id: id })).item.id, id)
  await call('post_somewhere', { text: 'Thanks!' })
  // It has the same tools as anyone connected, so it may act on other items too, as itself.
  const other = (await engine.create('Elsewhere'))!
  await call('add_items', { item_id: other, items: [{ type: 'note', params: { text: 'from a bot' } }] })
  assert.equal(engine.children(other)[0].createdBy, `bot:${threepio}`)
  await engine.drop(other)
  return out({
    item: id,
    message: 'Posted a reply.',
  })
})
await toBot(id, 'Reply to the PR, please')
assert.deepEqual(engine.children(id).map((e) => [e.type, e.createdBy]), [['topic', 'human']], 'assignment is a link, not an item')
assert.deepEqual(item(id).assignees, [threepio], 'handing it to the bot took it off the sender')
assert.deepEqual(engine.assignedTo(threepio), [id], "the bot's items: its assigned_to links, followed backwards")
await settle()
assert.deepEqual(posted, ['Thanks!'], 'the bot ran the unsafe tool itself')
assert.deepEqual(item(id).assignees, ['human'], 'a run that hands nothing on gives the item back to its owner')
assert.ok(item(id).withYou)
assert.equal(last(id, 'topic').params.text, 'Posted a reply.')
assert.equal(last(id, 'topic').createdBy, `bot:${threepio}`)
assert.deepEqual(engine.agent(threepio)!.lastRun!.items, [id], 'the runner keeps its last run')
assert.ok(engine.agent(threepio)!.lastRun!.endedAt)

// ---- 3. A script may run an unsafe action too ----
posted.length = 0
await engine.callAction('post_somewhere', { text: 'x' }, { engine, author: 'bot', actor: 'script', itemId: id, runId: null })
assert.deepEqual(posted, ['x'])
posted.length = 0

// ---- 4. A bot that adds a wait keeps the item; the wait resolving is news, heard of in time ----
behaviours.push(async ({ prompt, sessionId, resume, call }) => {
  assert.equal(resume, true)
  assert.equal(sessionId, session, 'one session for the bot, across its runs')
  assert.match(prompt, /\[topic: Answer the PR\]/)
  assert.doesNotMatch(prompt, /Reply to the PR, please/, 'what the session has seen is not sent again')
  // It makes a script that checks CI, and hands it the task: the script hands it back when CI passes.
  const { ids } = JSON.parse(await call('add_items', { items: [{ type: 'script', params: { name: 'CI', cycle_minutes: 1 / 60, source: `if (!item.values.ci_checked) { await tools.set_value({ item_id: item.id, key: 'ci_checked', value: true }); return null }
await tools.set_value({ item_id: item.id, key: 'ci_checked', value: null })
return { messages: [{ item: item.id, text: 'CI passed' }], assign: [{ item: item.id, to: ['Threepio'] }] }` } }] }))
  return out({ item: id, assign: [ids[0]] })
})
await toBot(id, 'Wait for CI')
await settle()
const ci = engine.holder('CI')!
assert.deepEqual(item(id).assignees, [ci], 'the script has the task now, and the bot has let go of it')
assert.equal(item(id).withYou, false)
behaviours.push(async ({ prompt }) => {
  assert.match(prompt, /CI passed/)
  return out({ item: id, message: 'All green.', assign: ['human'] })
})
clock += 1000
await tick()
clock += 1000
await tick()
await settle()
assert.deepEqual(item(id).assignees, ['human'])
await engine.drop(id)
assert.ok(dropped(engine, id))
assert.ok(!dropped(engine, ci), 'a script lasts: neither handing its topics on nor its task closing ends it')

// ---- 5. Child tasks: a bot splits work off and gives it to itself; the child blocks nothing ----
const parent = (await engine.create('Parent'))!
behaviours.push(async () =>
  out({
    item: parent,
    // A task's first items by their old name, `items`, are taken too.
    items: [{ type: 'task', params: { title: 'Child', events: [{ type: 'note', params: { text: 'Do the child' } }], assignees: ['Threepio'] } }],
  }),
)
behaviours.push(async ({ prompt }) => {
  assert.match(prompt, /\[new to you: Child\]/)
  assert.match(prompt, /Do the child/)
  const kid = engine.children(parent).find((e) => e.type === 'topic')!.id
  return out({ item: kid, message: 'Child done.', close: true })
})
await toBot(parent, 'Split it')
await settle()
assert.ok(item(parent).withYou, 'so the parent went back to its owner')
clock += CYCLE_MINUTES * MINUTE
await settle()
const kid = engine.children(parent).find((e) => e.type === 'topic')!.id
assert.ok(dropped(engine, kid))
// Closing a task leaves the tasks in it as they are.
const [loose] = await engine.addItems(parent, [{ type: 'topic', params: { text: 'Still open', assignees: [engine.me()] } }])
await engine.drop(parent)
assert.ok(dropped(engine, parent) && !dropped(engine, loose))
await engine.drop(loose)
// A bot can also add an item that sits in no item: it blocks nothing, and it is nobody's unless the bot says (given to
// nobody, it is no task: not in the lists).
{
  const host = (await engine.create('Host'))!
  behaviours.push(async () => out({ item: host, items: [{ type: 'task', params: { title: 'Unrelated', detached: true } }] }))
  await toBot(host, 'x')
  await settle()
  const loose = engine.get(engine.egdb.findLoaded({ eq: { key: 'text', value: 'Unrelated' } })[0])!
  assert.equal(loose.parentId, null)
  assert.deepEqual(loose.assignees, [], 'a bot decides who has what it makes')
  assert.equal(loose.owner, null)
  assert.ok(!engine.listed().some((i) => i.id === loose.id))
  assert.ok(item(host).withYou)
  await engine.drop(host)
}

// A bot can say something in a task it doesn't have: by its update, or by add_items. Who has that task is left alone.
{
  const host = (await engine.create('Host'))!
  const other = (await engine.create('Other'))!
  behaviours.push(async ({ call }) => {
    await call('add_items', { item_id: other, items: [{ type: 'note', params: { text: 'By the tool.' } }] })
    return out({ item: host, message: 'Told them.' }, { item: other, message: 'By the update.' })
  })
  await toBot(host, 'Tell the other task')
  await settle()
  assert.deepEqual(
    engine.children(other).filter((e) => e.type === 'topic').map((e) => [e.params.text, e.createdBy]),
    [['By the tool.', `bot:${threepio}`], ['By the update.', `bot:${threepio}`]],
  )
  assert.ok(item(other).withYou, 'a task the bot was not given stays with whoever had it')
  await engine.drop(host)
  await engine.drop(other)
}

// A bot that hands a task on with the assign tool, and says so in its update too, lets go of it: its own calls are not news.
{
  const handed = (await engine.create('Handed'))!
  behaviours.push(async ({ call }) => {
    await call('assign', { item_id: handed, to: engine.me() })
    await call('assign', { item_id: handed, to: threepio, on: false })
    return out({ item: handed, message: 'Summarised.', assign: [engine.me()] })
  })
  await toBot(handed, 'Summarise this')
  await settle()
  assert.equal(behaviours.length, 0)
  assert.deepEqual(engine.assignees(handed), [engine.me()], 'the bot did not give it back to itself')
  await engine.drop(handed)
}

// What a person says while a run goes on isn't lost: the run's update can't hand that task away, and the bot wakes for it.
{
  const busy = (await engine.create('Busy'))!
  behaviours.push(async () => {
    await engine.send(busy, 'note', 'Also do the other thing')
    return out({ item: busy, message: 'Done the first thing.', assign: [engine.me()] })
  })
  behaviours.push(async ({ prompt }) => {
    assert.deepEqual(engine.assignees(busy).sort(), [engine.me(), threepio].sort(), 'it kept the task, beside who it gave it to')
    assert.match(prompt, /Also do the other thing/)
    assert.doesNotMatch(prompt, /Done the first thing/, 'what it said itself is not news to it')
    return out({ item: busy, message: 'Done the other thing.', assign: [engine.me()] })
  })
  await toBot(busy, 'Do the first thing')
  await settle()
  assert.equal(behaviours.length, 0, 'what a person said while it ran is due at once: the run never saw it')
  assert.deepEqual(engine.assignees(busy), [engine.me()], 'with nothing new, its update hands the task on')
  await engine.drop(busy)
}

// Limits: at most `bots.max_running` bots run at once, and `scripts.max_running` scripts; the rest wait their turn.
{
  engine.settings.set('bots.max_running', 1)
  const other = await engine.saveAgent({ name: 'Other', instructions: '', provider: 'claude', model: '' })
  const [t1, t2] = [(await engine.create('One'))!, (await engine.create('Two'))!]
  const seen: number[] = []
  for (const _ of [1, 2])
    behaviours.push(async ({ prompt }) => {
      seen.push(runner.busy().length)
      const t = /One/.test(prompt) ? t1 : t2
      return out({ item: t, assign: [engine.me()] })
    })
  await engine.send(t1, `assign:${threepio}`, 'x')
  await engine.send(t2, `assign:${other}`, 'y')
  await settle()
  assert.deepEqual(seen, [1, 1], 'one at a time')
  engine.settings.set('bots.max_running', MAX_BOTS)
  await engine.deleteAgent(other)
  // A bot cancelled since can still be handed a task (it just never runs on it).
  behaviours.push(async () => out({ item: t1, message: 'Over to Other', assign: [other] }))
  await engine.send(t1, `assign:${threepio}`, 'z')
  await settle()
  const said = engine.children(t1).map((e) => String(e.params.text ?? ''))
  assert.ok(said.includes('Over to Other'), 'the message lands')
  assert.ok(!said.some((t) => /failed/.test(t)), 'nothing failed: ' + said.join(' / '))
  assert.deepEqual(engine.assignees(t1), [other], 'the cancelled bot has it')
  await engine.assign(t1, other, false)
  await engine.assign(t1, 'Other', true)
  assert.deepEqual(engine.assignees(t1), [other], 'by its name too')
  // A script it makes in the same update can have the task, by its name.
  behaviours.push(async () => out({ item: t1, items: [{ type: 'script', params: { name: 'Watch t1', source: 'return null' } }], assign: ['Watch t1'] }))
  await engine.send(t1, `assign:${threepio}`, 'w')
  await settle()
  const watcher = engine.children(t1).find((e) => e.type === 'script' && e.params.name === 'Watch t1')
  assert.ok(watcher, 'the script is made')
  assert.deepEqual(engine.assignees(t1), [watcher!.id], 'and has the task')
  await engine.assign(t1, watcher!.id, false)
  await engine.assign(t1, engine.me(), true)
  engine.settings.set('scripts.max_running', 1)
  const [s1, s2] = await engine.addItems(null, [
    { type: 'script', params: { source: 'return null' } },
    { type: 'script', params: { source: 'return null' } },
  ])
  await engine.assign(t1, s1, true)
  await engine.assign(t2, s2, true)
  // Given in the same millisecond, they go in egdb's order, once it has them (before that, by id).
  await engine.db.flush()
  clock += 1
  await engine.checkDue()
  await engine.idle()
  assert.deepEqual([engine.info(s1)!.runs, engine.info(s2)!.runs], [1, 0], 'one script at a time; the other waits for the next turn')
  await engine.checkDue()
  await engine.idle()
  assert.equal(engine.info(s2)!.runs, 1)
  engine.settings.set('scripts.max_running', MAX_SCRIPTS)
  await engine.drop(t1)
  await engine.drop(t2)
}

// Given a topic again by another script (a topic action handing it to Merge, say), a script is due on it at once.
{
  const [t] = await engine.addItems(null, [{ type: 'topic', params: { text: 'Handed between scripts' } }])
  const [hold] = await engine.addItems(null, [{ type: 'script', params: { source: 'return null', cycle_minutes: 30 } }])
  await engine.assign(t, hold, true)
  clock += 1
  await engine.checkDue()
  await engine.idle()
  assert.equal(engine.info(hold)!.runs, 1)
  await engine.assign(t, hold, false, 'script')
  await engine.assign(t, hold, true, 'script')
  await engine.idle()
  await engine.db.flush()
  clock += 1
  assert.ok(engine.due(hold)!.at <= clock, 'a script giving it is someone else giving it')
  await engine.drop(t)
}

// Closing is plain: owner and assignees off (a topic's open, its checkbox, untouched). Reopening: owned by and assigned to who did it.
{
  const t = (await engine.create('Reopen me'))!
  await engine.assign(t, threepio, true)
  const said = engine.children(t).length
  await engine.drop(t)
  assert.ok(dropped(engine, t))
  assert.deepEqual([engine.owner(t), engine.assignees(t)], [null, []])
  assert.equal(engine.children(t).length, said, 'closing says nothing')
  await engine.assign(t, 'human', true)
  assert.ok(!dropped(engine, t) && item(t).withYou)
  assert.deepEqual([engine.owner(t), engine.assignees(t)], [engine.me(), [engine.me()]], 'whoever reopened it has it; not who had it before')
  assert.equal(engine.children(t).length, said, 'reopening says nothing')
  assert.equal((await engine.inspect(t)).values.open, undefined, 'a task has no checkbox unless given one')
  await engine.drop(t)
}

// Pins: what is useful in actioning an item is pinned to it. They show beside it, not in its chat, and stay where they sit.
{
  const from = (await engine.create('Discussion'))!
  await engine.send(from, 'note', 'We should fix the export')
  const said = last(from, 'topic').id
  const [made] = await engine.addItems(null, [{ type: 'task', params: { title: 'Fix the export' } }])
  await engine.callAction('pin', { item_id: made, item_ids: [said] }, { engine, author: 'bot', actor: `bot:${threepio}`, itemId: made, runId: null })
  // link_items, the old name, pins too.
  await engine.callAction('link_items', { item_id: from, item_ids: [made] }, { engine, author: 'bot', actor: `bot:${threepio}`, itemId: from, runId: null })
  assert.deepEqual(engine.info(made)!.pins, [said], 'the new task has what it came from pinned')
  assert.deepEqual(engine.info(made)!.pinnedIn, [from], 'and is pinned where it came from')
  assert.ok(!engine.detail(made)!.children.some((e) => e.id === said), 'a pin is not in the chat')
  assert.equal(engine.info(said)!.parentId, from, 'what is pinned stays where it sits')
  assert.deepEqual(engine.itemInfoDetail(made)!.pins.map((p) => p.id), [said])
  assert.deepEqual(engine.itemInfoDetail(said)!.pinnedIn.map((p) => p.id), [made])
  // Pinning twice, or to itself, does nothing; unpinning takes it off.
  await engine.pin(made, [said, made])
  assert.deepEqual(engine.info(made)!.pins, [said])
  await engine.pin(made, [said], false)
  assert.deepEqual([engine.info(made)!.pins, engine.info(said)!.pinnedIn], [[], []])
  // A subtask (a topic given to someone) is pinned to the task it is made in; anything added with `pin` too, and a link
  // may sit in no task.
  const [sub, pr] = await engine.addItems(
    from,
    [{ type: 'task', params: { title: 'Sub', assignees: [engine.me()] } }, { type: 'link', params: { url: 'https://github.com/o/r/pull/1' }, pin: true }],
    `bot:${threepio}`,
    'bot',
  )
  const [loose] = await engine.addItems(from, [{ type: 'note', params: { text: 'not pinned' } }])
  // Pinned in the same millisecond: egdb's order says which came first, once it has them.
  await engine.db.flush()
  assert.deepEqual(engine.info(from)!.pins, [made, sub, pr])
  assert.ok(!engine.info(from)!.pins.includes(loose))
  assert.equal(engine.info(pr)!.parentId, null, 'a link added with pin is pinned, not said in the chat')
  const [detachedSub] = await engine.addItems(from, [{ type: 'task', params: { title: 'Elsewhere', detached: true }, pin: true }])
  assert.equal(engine.info(detachedSub)!.parentId, null)
  assert.deepEqual(engine.info(detachedSub)!.pinnedIn, [from], 'a detached task added with pin is pinned where it was added')
  await engine.addItems(null, [{ type: 'link', params: { url: 'https://example.com/preview' } }])
  await engine.drop(from)
  await engine.drop(made)
}

// Notes: a set of notes is a topic in no item that shows its notes, pinned where it was made; its tree is its notes links.
{
  const t = (await engine.create('Notes here'))!
  const root = engine.newNotes('Plan', t, 'alex')
  assert.equal(engine.info(root)!.parentId, null, 'a set of notes sits in no item')
  assert.deepEqual(engine.info(t)!.pins, [root], 'and is pinned where it was made')
  assert.ok(!engine.detail(t)!.children.some((c) => c.id === root), 'not in its chat')
  const [a, b] = await engine.addItems(root, [{ type: 'note', params: { text: 'A' } }, { type: 'note', params: { text: 'B', section: true } }], 'alex', 'human', 'notes')
  const [a1] = await engine.addItems(a, [{ type: 'note', params: { text: 'A1', open: true } }], 'alex', 'human', 'notes')
  assert.deepEqual(notesTree(engine, root).map((i) => [i.params.text, i.parentId]), [['Plan', null], ['A', root], ['A1', a], ['B', root]])
  assert.deepEqual([engine.info(b)!.params.section, engine.info(a1)!.params.open], [true, true], 'a heading and a checkbox are kept as they are added')
  // Moving: to the end of where it goes; out of everything with null. Inside itself is allowed: the walks stop at a loop.
  await engine.moveItem(a1, b, 'alex')
  assert.deepEqual(notesTree(engine, root).map((i) => i.params.text), ['Plan', 'A', 'B', 'A1'])
  await engine.moveItem(b, a1, 'alex')
  assert.deepEqual(notesTree(engine, b).map((i) => i.params.text), ['B', 'A1'], 'a loop is walked once')
  assert.deepEqual(notesTree(engine, root).map((i) => i.params.text), ['Plan', 'A'], 'and is in nothing else')
  {
    // Drawn per path: an item in two places shows in both (A > B > C, A > C), and a loop (C > A) stops where it closes.
    const fake = (id: string, text: string): ItemInfo => ({ ...engine.info(root)!, id, type: 'topic', params: { text } })
    const rows: Record<string, string[]> = { A: ['B', 'C'], B: ['C'], C: ['A'] }
    const reader = { info: (i: string) => fake(i, i), children: () => [], notes: (i: string) => (rows[i] ?? []).map((k) => fake(k, k)) }
    assert.deepEqual(focusText(reader, 'A')!.split('\n').filter((l) => /^\s*- /.test(l)), ['- B', '  - C', '- C'])
  }
  await engine.moveItem(b, root, 'alex')
  await engine.moveItem(a1, b, 'alex')
  await engine.moveItem(a, null, 'alex')
  assert.deepEqual(notesTree(engine, root).map((i) => i.params.text), ['Plan', 'B', 'A1'])
  assert.equal(engine.info(a)!.parentId, null)
  await engine.setValue(a1, 'open', false, 'alex')
  assert.equal(engine.info(a1)!.params.open, false)
  // A checkbox (open) is only that: one given to nobody is nobody's, and no task; ticking a task's keeps who owns and has it.
  const me = engine.me()
  const [box] = await engine.addItems(root, [{ type: 'topic', params: { text: 'Box', open: true } }], me, 'human', 'notes')
  assert.deepEqual([engine.owner(box), engine.assignees(box), dropped(engine, box)], [null, [], true])
  const [owned] = await engine.addItems(root, [{ type: 'topic', params: { text: 'Owned', open: true, assignees: [me] } }], me, 'human', 'notes')
  assert.deepEqual([engine.owner(owned), engine.assignees(owned)], [me, [me]])
  await engine.setValue(owned, 'open', false, me)
  assert.deepEqual([engine.info(owned)!.params.open, dropped(engine, owned), engine.owner(owned), engine.assignees(owned)], [false, false, me, [me]])
  await engine.setOpen(owned, null, me)
  assert.deepEqual([engine.info(owned)!.params.open, dropped(engine, owned), engine.owner(owned)], [undefined, false, me])
  // Given to someone, a topic nobody owned becomes a task, owned by whoever gave it.
  await engine.assign(box, threepio, true, me)
  assert.deepEqual([engine.owner(box), dropped(engine, box)], [me, false])
  await engine.drop(box)
  await engine.moveItem(box, null, me)
  await engine.moveItem(owned, null, me)
  // Anything else in a note is a leaf of its tree.
  const [inner] = await engine.addItems(b, [{ type: 'task', params: { title: 'Do it' } }], 'alex', 'human', 'notes')
  await engine.addItems(inner, [{ type: 'note', params: { text: 'in the task' } }], 'alex')
  assert.deepEqual(notesTree(engine, root).map((i) => i.id), [root, b, a1, inner])
  // A bot reads it at its focus (get_item): its tree under its pill as nested bullets, with ids in a column on the left,
  // and after each row what it holds that the tree leaves out (its comments and pins).
  const ctx = { engine, author: 'bot' as const, actor: 'bot', itemId: null, runId: null }
  const got = (await engine.callAction('get_item', { item_id: root }, ctx)) as { focus: string; pinnedIn: { id: string }[] }
  const w = Math.max(b.length, a1.length, inner.length)
  assert.equal(got.focus, `[topic] Plan (${root})\n${b.padEnd(w)}  - # B\n${a1.padEnd(w)}    - [x] A1\n${inner.padEnd(w)}    - [ ] Do it [1 comment]`)
  assert.equal(focusText(engine, root)!.split('\n').at(-1), '  - [ ] Do it', 'counts are an option')
  assert.deepEqual(got.pinnedIn.map((p) => p.id), [t])
  await engine.addItems(a1, Array.from({ length: 5 }, (_, i) => ({ type: 'note' as const, params: { text: `n${i}` } })), 'alex', 'human', 'notes')
  // Notes: the first `limit` rows, then what is left out, with the offset to ask for it; and from an offset on.
  assert.match(focusText(engine, root, { limit: 4 })!, /\.\.\. 4 more rows below \(offset 4 for them\)$/)
  const from = focusText(engine, root, { offset: 6, limit: 4 })!
  assert.match(from, /\.\.\. 6 rows above, left out/)
  assert.match(from, /- \[ \] Do it$/)
  // A script opens on its chat (a `display` value says nothing): with no messages but notes, it reads as its notes.
  const [scr] = await engine.addItems(null, [{ type: 'script', params: { name: 'Waiter', source: 'return {}', display: 'focus' } }], 'alex')
  await engine.addItems(scr, [{ type: 'topic', params: { text: 'Wait for a reply' } }], 'alex', 'human', 'notes')
  assert.equal(focusText(engine, scr)!, 'Waiter\n- Wait for a reply')
  // A pill is its short title, cut with an ellipsis; a card all the text it holds.
  assert.equal(pillText({ ...engine.info(inner)!, summary: 'x'.repeat(80) }), `${'x'.repeat(59)}…`)
  assert.equal(cardText({ ...engine.info(inner)!, params: { text: 'One.\n\nTwo.', open: true } }), '[ ] One.\n\nTwo.')
  assert.equal(engine.view(inner + 'x', 'focus'), null)
  // The smaller sizes, and a task at its focus: the cards of what is in it.
  assert.deepEqual(await engine.callAction('get_item', { item_id: inner, size: 'pill' }, ctx), { text: `[topic] Do it (${inner})` })
  const said = engine.children(inner)[0].id
  assert.equal(engine.view(inner, 'focus'), `[topic] [ ] Do it (${inner})\n${said}  alex: in the task`)
  // A message's focus: all its text, not its pill, then its notes, all the way down.
  const long = `${'word '.repeat(30)}end.\n\nSecond paragraph.`
  const [msg] = await engine.addItems(inner, [{ type: 'note', params: { text: long } }], 'alex')
  const [n1] = await engine.addItems(msg, [{ type: 'note', params: { text: 'a note' } }], 'alex', 'human', 'notes')
  await engine.addItems(n1, [{ type: 'note', params: { text: 'under it' } }], 'alex', 'human', 'notes')
  assert.equal(engine.view(msg, 'focus', { ids: false }), `${long}\n- a note\n  - under it`)
  // In a chat, each message's notes and pins are counted, not its comments (nothing, if it holds neither).
  await engine.addItems(msg, [{ type: 'note', params: { text: 'a comment' } }], 'alex')
  await engine.pin(msg, [said], true, 'alex')
  // A chat or a tree, never both: with messages, only its messages; what it leaves out of its own is on its first line.
  assert.equal(engine.view(msg, 'focus', { ids: false }), `${long} [1 note, 1 pin]\nalex: a comment`)
  assert.equal(engine.view(msg, 'focus', { ids: false, counts: false }), `${long}\nalex: a comment`)
  assert.equal(engine.view(inner, 'focus', { ids: false }), `[ ] Do it\nalex: in the task\nalex: ${long} [1 note, 1 pin]`)
  // A chat: the latest `limit` messages, the earlier ones said, to ask for with an offset.
  await engine.addItems(inner, [{ type: 'note', params: { text: 'later' } }], 'alex')
  assert.match(engine.view(inner, 'focus', { ids: false, limit: 1 })!, /\.\.\. 2 earlier messages, left out \(offset 1 for them\)\nalex: later$/)
  await engine.drop(inner)
  await engine.drop(t)
}

// set_value: any param, checked; not how it stands, nor what the app keeps for itself.
{
  const t = (await engine.create('Values'))!
  await engine.setValue(t, 'text', 'Values, renamed')
  assert.equal(item(t).title, 'Values, renamed')
  await engine.setValue(t, 'cancelled', true)
  assert.equal((await engine.inspect(t)).values.cancelled, true, 'any key can be set')
  await engine.setValue(t, 'anything', { at: 1 })
  assert.deepEqual(engine.info(t)!.params.anything, { at: 1 }, 'duck typed: any key, any value')
  await engine.setValue(t, 'key', 'mine')
  assert.equal(engine.info(t)!.params.key, 'mine', "the app's own values may be set too")
  await engine.drop(t)
}

// Scripts: the loop runs only those reached from the person signed in along owns links (through bots); a script is
// given tools, the item it runs on and the item on screen; one owned by an item type is offered on every item of it.
{
  const t = (await engine.create('Script target'))!
  const src = 'return { messages: [{ item: item.id, text: `ran on ${item.title}, focus ${focus ? focus.id : "none"}` }] }'
  const [mine, loose] = await engine.addItems(null, [{ type: 'script', params: { name: 'Mine', source: src } }, { type: 'script', params: { name: 'Loose', source: src } }])
  await engine.setOwner(loose, null)
  assert.ok(engine.runnableScripts().has(mine) && !engine.runnableScripts().has(loose), 'only what the person signed in owns, through bots')
  await engine.assign(t, mine, true)
  await engine.assign(t, loose, true)
  await engine.checkDue()
  const said = () => engine.children(t).map((c) => String(c.params.text ?? '')).filter((x) => x.startsWith('ran on'))
  assert.deepEqual(said(), ['ran on Script target, focus none'], 'the loose script did not run')
  await engine.setOwner(loose, 'topic')
  assert.ok(engine.typeScripts('topic').some((i) => i.id === loose))
  assert.equal(engine.itemInfoDetail(t)!.typeScripts.some((i) => i.id === loose), true)
  await engine.setOwner(t, 'topic')
  await engine.setOwner(t, null)
  await engine.runNow(loose, engine.me(), { item: t, focus: t })
  assert.equal(said().at(-1), `ran on Script target, focus ${t}`)
  // A script from before, declaring its own item, still runs.
  const [old] = await engine.addItems(null, [{ type: 'script', params: { source: 'const item = 1; return null' } }])
  await engine.runNow(old)
  // A script keeps nothing of its own: returning state fails, saying where to keep it instead.
  const [stateful] = await engine.addItems(null, [{ type: 'script', params: { source: 'return { state: 1 }' } }])
  await assert.rejects(engine.runNow(stateful), /on the item it is about/)
  for (const id of [mine, loose, old, stateful]) await engine.cancel(id)
  await engine.drop(t)
}

// An id no item has is shown as what it looks like; an item whose type differs from that can be corrected.
{
  const pr = 'https://github.com/o/r/pull/42'
  assert.equal(engine.itemInfoDetail(pr)!.info.type, 'github_pr', 'a PR link no item has reads as a pull request')
  assert.equal(engine.itemInfoDetail('https://acme.slack.com/archives/C0123ABCD/p1700000000123456')!.info.type, 'slack_message')
  assert.equal(engine.itemInfoDetail('https://example.com/x')!.info.type, 'link')
  assert.equal(engine.itemInfoDetail('not-a-thing'), null)
  assert.match(engine.view(pr, 'pill')!, /\[github_pr\] o\/r#42/)
  const [old] = await engine.addItems(null, [{ type: 'link', params: { url: 'https://github.com/o/r/pull/7', title: 'Old PR' } }])
  assert.equal((await engine.inspect(old)).inferred, 'github_pr')
  await engine.setInferredType(old)
  assert.equal(engine.info(old)!.type, 'github_pr')
  assert.equal(engine.info(old)!.params.title, 'Old PR', 'what it had is kept')
  await engine.setInferredType('https://example.com/made')
  assert.equal(engine.info('https://example.com/made')!.type, 'link', 'an id no item has is made the item it looks like')
}

// What is pinned to someone shows in their finder (state/items useFinderItems: their `pins` links).
{
  const t = (await engine.create('Pinned to me'))!
  await engine.pin(engine.me(), [t])
  assert.deepEqual(others(engine.egdb.view(), engine.me(), ['pins', 'outbound']), [t])
  await engine.pin(engine.me(), [t], false)
  await engine.drop(t)
}

// Settings a bot may read and change: the counts and the integrations' setup values that are not secret; nothing else.
{
  const bot = { engine, author: 'bot' as const, actor: `bot:${threepio}`, itemId: null, runId: null }
  const listed = (await engine.callAction('settings', {}, bot)) as { key: string; value: unknown }[]
  assert.deepEqual(listed.map((s) => s.key), ['bots.max_running', 'scripts.max_running', 'bots.idle_minutes', 'integration.github.default_repo'])
  await engine.callAction('set_setting', { key: 'bots.max_running', value: 3 }, bot)
  assert.equal(engine.settings.get('bots.max_running', 0), 3)
  await engine.callAction('set_setting', { key: 'bots.max_running', value: null }, bot)
  assert.equal(engine.settings.get('bots.max_running', 0), MAX_BOTS, 'null puts the default back')
  await assert.rejects(engine.callAction('set_setting', { key: 'scripts.max_running', value: 0 }, bot), /at least 1/)
  await assert.rejects(engine.callAction('set_setting', { key: 'mcp.port', value: 1 }, bot), /not a setting bots may change/)
  await assert.rejects(engine.callAction('set_setting', { key: 'phone.tailnet', value: true }, bot), /not a setting bots may change/)
  await engine.callAction('set_setting', { key: 'integration.github.default_repo', value: 'a/b' }, bot)
  assert.equal(engine.settings.integrationValue('github', 'default_repo'), 'a/b')
  await engine.callAction('set_setting', { key: 'integration.github.default_repo', value: null }, bot)
  assert.equal(engine.settings.integrationValue('github', 'default_repo'), null)
}

// A handoff: a run done for now leaves one; the next run starts a fresh session, told it once, with each task in full.
{
  const t = (await engine.create('Handoff'))!
  let session = ''
  behaviours.push(async ({ sessionId }) => {
    session = sessionId
    return { updates: [{ item: t, message: 'Done for now.', assign: [threepio] }], handoff: 'Was halfway through Handoff: next, the tests.' }
  })
  await toBot(t, 'start')
  await settle()
  assert.equal(engine.agent(threepio)!.sessionId, null, 'its session is let go')
  behaviours.push(async ({ prompt, sessionId, resume }) => {
    assert.notEqual(sessionId, session)
    assert.equal(resume, false)
    assert.match(prompt, /^\[a fresh session: your last one left you this handoff\]\n\nWas halfway through Handoff/)
    assert.match(prompt, /\[new to you: Handoff\][\s\S]*start/, 'the task in full')
    return out({ item: t, assign: [engine.me()] })
  })
  await engine.send(t, `assign:${threepio}`, 'carry on')
  await settle()
  assert.equal(behaviours.length, 0)
  assert.equal(engine.agent(threepio)!.sessionId !== null, true)
  await engine.drop(t)
}

// Idle: woken more than half an hour after its last run ended, a bot starts a fresh session; sooner, it resumes.
{
  const t = (await engine.create('Idle'))!
  let session = ''
  behaviours.push(async ({ sessionId }) => {
    session = sessionId
    return out({ item: t, assign: [engine.me()] })
  })
  await toBot(t, 'first')
  await settle()
  clock += 10 * MINUTE
  behaviours.push(async ({ sessionId, resume }) => {
    assert.equal(sessionId, session, 'soon after: the same session')
    assert.equal(resume, true)
    return out({ item: t, assign: [engine.me()] })
  })
  await toBot(t, 'still there?')
  await settle()
  clock += 31 * MINUTE
  behaviours.push(async ({ prompt, sessionId, resume }) => {
    assert.notEqual(sessionId, session, 'idle: a fresh one')
    assert.equal(resume, false)
    assert.match(prompt, /\[new to you: Idle\][\s\S]*first/, 'its topics in full again')
    return out({ item: t, assign: [engine.me()] })
  })
  await toBot(t, 'back now')
  await settle()
  assert.equal(behaviours.length, 0)
  await engine.drop(t)
}

// A timer: a script runs every cycle while it holds a topic (here, the one it sits in); it makes a task for a bot, and a
// new one only once nobody owns or has the last.
{
  const host = (await engine.create('Timer host'))!
  const source = `const last = item.values.weekly_review && (await tools.get_item({ item_id: item.values.weekly_review })).item
if (last && (last.owner || last.assignees.length)) return null
const { ids } = await tools.add_items({ items: [{ type: 'task', params: { title: 'Weekly review', assignees: ['human'] } }] })
await tools.set_value({ item_id: item.id, key: 'weekly_review', value: ids[0] })
return null`
  const [timer] = await engine.addItems(host, [{ type: 'script', params: { description: 'Weekly', cycle_minutes: 10080, source } }])
  await engine.assign(host, timer, true)
  // Given the topic, it runs once, after its debounce; then every cycle.
  clock += MINUTE
  await engine.checkDue()
  await engine.idle()
  for (const r of engine.listed().filter((i) => i.title === 'Weekly review')) await engine.drop(r.id)
  const reviews = () => engine.listed().filter((i) => i.title === 'Weekly review')
  await engine.checkDue()
  await engine.idle()
  assert.equal(reviews().length, 0, 'not before its first cycle')
  clock += 10080 * MINUTE
  await engine.checkDue()
  await engine.idle()
  assert.equal(reviews().length, 1, String(engine.info(timer)!.lastError))
  clock += 10080 * MINUTE
  await engine.checkDue()
  await engine.idle()
  assert.equal(reviews().length, 1, 'the last one is still open')
  await engine.drop(reviews()[0].id)
  clock += 10080 * MINUTE
  await engine.checkDue()
  await engine.idle()
  assert.equal(reviews().length, 1, 'closed, so a new one')
  for (const r of reviews()) await engine.drop(r.id)
  await engine.drop(host)
}

// A usage limit: the run is put back as if it never began (the task stays, what was new stays new), and the provider's
// bots wait until it resets.
{
  assert.equal(limitedUntil('Claude AI usage limit reached|1800000000', 0), 1_800_000_000_000)
  assert.equal(limitedUntil('API Error: 529 overloaded', 1000), 1000 + 2 * MINUTE)
  assert.equal(limitedUntil('some other failure', 1000), null)
  const t = (await engine.create('Limited'))!
  behaviours.push(async () => {
    throw new Error('Claude AI usage limit reached|' + Math.floor((clock + 30 * MINUTE) / 1000))
  })
  await toBot(t, 'please')
  await settle()
  assert.deepEqual(item(t).assignees, [threepio], 'it keeps the task')
  assert.ok(!engine.children(t).some((e) => /failed/.test(String(e.params.text))), 'and says nothing of it')
  assert.equal(runner.pausedUntil('claude') !== null, true)
  clock += 5 * MINUTE
  await settle()
  assert.equal(behaviours.length, 0, 'nothing runs while paused')
  behaviours.push(async ({ prompt }) => {
    assert.match(prompt, /please/, 'what was new before is new still')
    return out({ item: t, assign: [engine.me()] })
  })
  clock += 30 * MINUTE
  await settle()
  assert.equal(behaviours.length, 0)
  await engine.drop(t)
}

// Offline: the run is put back, as a limited one is, and no bot runs for 10s, then (checking the internet first, and
// waiting twice as long each time it is still down, up to 10 minutes) runs again once it is back.
{
  assert.ok(isOffline('API Error: Connection error.') && isOffline('getaddrinfo ENOTFOUND api.anthropic.com'))
  assert.ok(!isOffline('some other failure'))
  const t = (await engine.create('Offline'))!
  behaviours.push(async () => {
    throw new Error('API Error: Connection error.')
  })
  await toBot(t, 'when you can')
  await settle()
  assert.deepEqual(item(t).assignees, [threepio], 'it keeps the task')
  assert.ok(!engine.children(t).some((e) => /failed/.test(String(e.params.text))), 'and says nothing of it')
  assert.equal(engine.offlineUntil(), clock + 10_000)
  assert.equal(engine.agent(threepio)!.offlineUntil, clock + 10_000, 'the bot shows it')
  online = false
  checks = 0
  clock += 10_000
  await settle()
  assert.equal(checks, 1, 'it checks once the wait is up')
  assert.equal(engine.offlineUntil(), clock + 20_000, 'still down: it waits twice as long')
  for (let i = 0; i < 8; i++) {
    clock += engine.offlineUntil()! - clock
    await settle()
  }
  assert.equal(engine.offlineUntil(), clock + 10 * MINUTE, 'up to 10 minutes')
  online = true
  behaviours.push(async ({ prompt }) => {
    assert.match(prompt, /when you can/, 'what was new before is new still')
    return out({ item: t, assign: [engine.me()] })
  })
  clock += 10 * MINUTE
  await settle()
  assert.equal(behaviours.length, 0, 'back online, it runs')
  assert.equal(engine.offlineUntil(), null)
  await engine.drop(t)
}

// The 30-minute rule: an item a bot ran on and still holds is due again only its cycle later, unless someone else
// assigns it to the bot again since.
{
  const t = (await engine.create('Held'))!
  behaviours.push(async () => out({ item: t, message: 'Keeping it.', assign: [threepio] }))
  await toBot(t, 'keep it')
  await settle()
  const ran = engine.agent(threepio)!.lastRun!.id
  assert.deepEqual(item(t).assignees, [threepio], 'it gave the topic to itself')
  assert.equal(engine.agent(threepio)!.wakesAt, clock + CYCLE_MINUTES * MINUTE, 'due again a cycle after it last ran on it')
  clock += (CYCLE_MINUTES - 1) * MINUTE
  await settle()
  assert.equal(engine.agent(threepio)!.lastRun!.id, ran, 'not before')
  behaviours.push(async ({ prompt }) => {
    assert.match(prompt, /\[nothing new\]/)
    return out({ item: t, message: 'Still keeping it.', assign: [threepio] })
  })
  clock += MINUTE
  await settle()
  assert.equal(behaviours.length, 0, 'then it runs on it again')
  // Changed by someone else since it ran on it: due at once, before its cycle; its own changes are not.
  await settle()
  const ran2 = engine.agent(threepio)!.lastRun!.id
  clock += MINUTE
  await settle()
  assert.equal(engine.agent(threepio)!.lastRun!.id, ran2, 'not on its own update')
  behaviours.push(async () => out({ item: t, message: 'Saw it.', assign: [threepio] }))
  await engine.setValue(t, 'text', 'Held, and changed')
  await settle()
  assert.equal(behaviours.length, 0, 'a person changed it since: it runs on it again at once')
  // Assigned to it again by a person: due at once.
  behaviours.push(async () => out({ item: t, assign: [engine.me()] }))
  await engine.assign(t, threepio, false)
  await engine.assign(t, threepio, true)
  await settle()
  assert.equal(behaviours.length, 0)
  assert.deepEqual(item(t).assignees, [engine.me()])
  await engine.drop(t)
}

// One answer to who can hold a task: a person, a bot or an open script, by any name for it.
{
  const t = (await engine.create('Held by a script'))!
  const [s] = await engine.addItems(null, [{ type: 'script', params: { source: 'return null' } }])
  await engine.assign(t, s, true)
  await engine.assign(t, engine.me(), false)
  assert.deepEqual([engine.holder('@Threepio'), engine.holder(threepio), engine.holder(s), engine.holder('nobody')], [threepio, threepio, s, null])
  const ctx = { engine, author: 'bot' as const, actor: 'bot', itemId: null, runId: null }
  const onBots = (await engine.callAction('items_waiting_on', { on: 'bot' }, ctx)) as { id: string }[]
  assert.ok(!onBots.some((i) => i.id === t), 'a topic a script holds is not waiting on a bot')
  const onScript = (await engine.callAction('items_waiting_on', { on: s }, ctx)) as { id: string }[]
  assert.deepEqual(onScript.map((i) => i.id), [t])
  await engine.drop(t)
}

// A script on its own, given topics as a bot is: "[snooze]() 2h" hands the topic to it; it keeps it till then (its state
// on the topic), and hands it back. It runs when given a topic, and on its cycle; not on news.
{
  const [snooze] = await engine.addItems(null, [{ type: 'script', params: { name: 'Snooze', source: SNOOZE_SOURCE, cycle_minutes: 5 } }])
  assert.equal(engine.holder('@snooze'), snooze, 'by its name')
  const t = (await engine.create('Snooze me'))!
  await engine.send(t, 'note', `[${snooze}]() 2h`)
  assert.deepEqual(item(t).assignees, [snooze], 'handed to it, and off the sender')
  await engine.checkDue()
  await engine.idle()
  assert.equal(engine.info(snooze)!.runs, 1, 'given a topic, it runs on it at once')
  assert.equal(engine.info(snooze)!.lastError, null)
  assert.equal(engine.info(t)!.params.sleepUntil, clock + 2 * 60 * MINUTE, 'its state is on the topic')
  await engine.send(t, 'note', 'news in the topic')
  // News is known as after its last run once what came before that run has landed in egdb (a minute's tick, live).
  await engine.db.flush()
  clock += MINUTE
  await engine.checkDue()
  await engine.idle()
  assert.equal(engine.info(snooze)!.runs, 2, 'news in a topic it holds: it runs on it again (and keeps it)')
  assert.deepEqual(item(t).assignees, [snooze])
  clock += 2 * 60 * MINUTE
  await engine.checkDue()
  await engine.idle()
  assert.deepEqual(item(t).assignees, [engine.me()], 'and back after two hours')
  assert.equal(engine.info(t)!.params.sleepUntil, undefined)
  await engine.drop(t)
  await engine.cancel(snooze)
  assert.ok(dropped(engine, snooze))
  // A closed script can be reopened, as it was.
  await engine.assign(snooze, 'human', true)
  assert.equal(dropped(engine, snooze), false)
  assert.ok(engine.info(snooze)!.params.source)
  await engine.cancel(snooze)
}


// ---- 6. Output that can't be used, or an update that can't be applied, is said, and the item goes back ----
const bad = (await engine.create('Bad'))!
// A name nobody has is taken as an id, as given: nothing refuses it.
behaviours.push(async () => out({ item: bad, assign: ['Nobody at all'] }))
await toBot(bad, 'x')
await settle()
assert.deepEqual(engine.assignees(bad), ['Nobody at all'])
await engine.assign(bad, 'Nobody at all', false)
await engine.assign(bad, 'human', true)
behaviours.push(async () => ({ updates: 'nonsense' }) as unknown as BotOutput)
await toBot(bad, 'y')
await settle()
assert.match(String(last(bad, 'topic').params.text), /The bot's output was not usable/)
await engine.drop(bad)

// ---- 7. Scripts: bots without a model. Given topics, they run on one at a time, say things, hand topics on;
// they never end on their own ----
{
  const a = (await engine.create('Watched A'))!
  const b = (await engine.create('Watched B'))!
  const [watch] = await engine.addItems(null, [{ type: 'script', params: { name: 'Watcher', cycle_minutes: 1, source: `
    const items = await tools.list_items({})
    console.log('run', context.runs, 'items', items.length)
    const n = context.runs + 1
    if (n < 3) return { messages: [{ item: item.id, text: 'Still waiting on ' + item.title }] }
    return { assign: [{ item: item.id, to: ['human'] }], done: true }` } }])
  await engine.assign(a, watch, true)
  await engine.assign(b, watch, true)
  // Given in the same millisecond: egdb's order says which came first, once it has them.
  await engine.db.flush()
  clock += 1
  await tick()
  assert.equal(last(a, 'topic').params.text, 'Still waiting on Watched A', 'given topics, it runs on the one it has held longest')
  assert.deepEqual(engine.children(b), [], 'and only that one')
  assert.equal(engine.info(watch)!.params.last_seen, undefined, 'when it last ran on each is kept in memory, not the store')
  await tick()
  assert.equal(last(b, 'topic').params.text, 'Still waiting on Watched B', 'then the next')
  await tick()
  assert.equal(engine.info(watch)!.runs, 2, 'neither is due again before its cycle, and its own messages are not news')
  clock += MINUTE
  await tick()
  await tick()
  assert.deepEqual([item(a).assignees, item(b).assignees], [['human'], ['human']], 'it hands its topics on')
  assert.ok(!dropped(engine, watch), 'and lasts (an old `done: true` is ignored)')
  // A run that throws says so in its chat, once till the error changes, and carries on.
  const [bad2] = await engine.addItems(null, [{ type: 'script', params: { name: 'Bad', source: 'throw new Error("nope " + Math.min(context.runs, 1))', cycle_minutes: 1 } }])
  await engine.assign(a, bad2, true)
  clock += 1
  await tick()
  const said = () => engine.children(bad2).filter((e) => e.type === 'topic').map((e) => String(e.params.text))
  assert.ok(!dropped(engine, bad2), 'a failing run does not end it')
  assert.equal(said().length, 1)
  assert.match(said()[0], /^Bad failed: The script failed: nope 0$/)
  clock += MINUTE
  await tick()
  clock += MINUTE
  await tick()
  assert.equal(engine.info(bad2)!.runs, 3, 'it runs again on its cycle')
  assert.equal(said().length, 2, 'a new error is said; the same one again is not')
  await engine.cancel(bad2)
  assert.ok(dropped(engine, bad2), 'closing is the only way it goes')
  // One that holds nothing runs only when pressed.
  const [manual] = await engine.addItems(null, [{ type: 'script', params: { source: 'return null' } }])
  clock += 60 * MINUTE
  await tick()
  assert.equal(engine.info(manual)!.runs, 0, 'it waits to be run')
  await engine.runNow(manual)
  await engine.runNow(manual)
  assert.equal(engine.info(manual)!.runs, 2)
  assert.ok(!dropped(engine, manual))
  // Unsafe tools: a script has them, pressed or on its own, for now.
  const unsafeSource = `await tools.post_somewhere({ text: 'pressed' }); return null`
  const [press] = await engine.addItems(null, [{ type: 'script', params: { source: unsafeSource } }], 'bot', 'bot')
  await engine.runNow(press, 'human')
  assert.equal(posted.pop(), 'pressed')
  await engine.runNow(press, 'bot')
  assert.equal(posted.pop(), 'pressed')
  // run_script: once, now, with the tools.
  const ran = (await engine.callAction('run_script', { source: 'return (await tools.list_items({})).length + context.n', context: { n: 1 } }, { engine, author: 'bot', actor: 'bot', itemId: null, runId: null })) as { result: number }
  assert.equal(typeof ran.result, 'number')
  // The scripts guide's worked example runs as it says, tried with run_script as the guide says to.
  {
    const example = /```js\n([\s\S]*?)```/.exec(guide('scripts', 'agent'))![1]
    const [snooze] = await engine.addItems(null, [{ type: 'script', params: { name: 'Snooze', source: example } }], 'bot', 'bot')
    const sleepy = (await engine.create('Sleepy'))!
    await engine.addItems(sleepy, [{ type: 'topic', params: { text: `[${snooze}]() 2d` } }], engine.me(), 'human')
    const tryIt = async () => ((await engine.callAction('run_script', { source: example, item_id: sleepy, script_id: snooze }, { engine, author: 'bot', actor: 'bot', itemId: null, runId: null })) as { result: any }).result
    const first = await tryIt()
    assert.match(first.messages[0].text, /^Snoozed till /)
    assert.equal(engine.info(sleepy)!.params.snooze_by, engine.me(), 'mentions gives who wrote it')
    assert.ok(Math.abs((engine.info(sleepy)!.params.snooze_until as number) - (engine.now() + 2 * 864e5)) < 6e4, 'for 2d')
    assert.equal(await tryIt(), null, 'still asleep')
    await engine.callAction('set_value', { item_id: sleepy, key: 'snooze_until', value: engine.now() - 1 }, { engine, author: 'bot', actor: 'bot', itemId: null, runId: null })
    assert.deepEqual(await tryIt(), { assign: [{ item: sleepy, to: [engine.me()] }] }, 'and gives it back')
    assert.equal(engine.info(sleepy)!.params.snooze_until, undefined, 'forgetting')
    await engine.drop(snooze)
    await engine.drop(sleepy)
  }
  await engine.drop(a)
  await engine.drop(b)
}

// ---- 8. Deleting a bot while it runs: what it returns doesn't land, and its items go back ----
{
  const temp = await engine.saveAgent({ name: 'Temp', instructions: '', provider: 'claude', model: '' })
  let release = () => {}
  const held = new Promise<void>((r) => (release = r))
  const taken = (await engine.create('Take me'))!
  let started = false
  behaviours.push(async () => {
    started = true
    await held
    return out({ item: taken, message: 'late', close: true })
  })
  await engine.send(taken, 'note', `[${temp}]() take this`)
  assert.deepEqual(item(taken).assignees, [temp], 'an @ in a note hands the item to the bot')
  // Started for real: a fresh session reads its recap from egdb first.
  while (!started) await new Promise((r) => setTimeout(r, 5))
  assert.equal(item(taken).bot, temp)
  await engine.cancel(temp)
  release()
  await settle()
  assert.ok(dropped(engine, temp))
  assert.ok(!dropped(engine, taken))
  assert.equal(item(taken).bot, null, 'closing a bot stops it')
  assert.equal(engine.owner(taken), 'human', 'what it held stays where it was: still owned, so still listed')
  await engine.drop(taken)
}

// ---- 9. What happens while a bot runs keeps the item with it: it is told all of it next time ----
{
  let releaseFirst = () => {}
  const firstHeld = new Promise<void>((r) => (releaseFirst = r))
  const prompts: string[] = []
  const queue = (await engine.create('Queue me'))!
  behaviours.push(async ({ prompt }) => {
    prompts.push(prompt)
    await firstHeld
    return out({ item: queue, message: 'first' })
  })
  behaviours.push(async ({ prompt }) => {
    prompts.push(prompt)
    return out({ item: queue, message: 'second' })
  })
  await toBot(queue, 'one')
  while (!prompts.length) await new Promise((r) => setTimeout(r, 5))
  await engine.send(queue, 'note', 'two')
  await engine.send(queue, 'note', 'three')
  releaseFirst()
  await settle()
  assert.equal(prompts.length, 2, 'what a person said while it ran keeps the item with it, due at once')
  assert.match(prompts[1], /two[\s\S]*three/)
  assert.doesNotMatch(prompts[1], /\bone\b/)
  assert.deepEqual(item(queue).assignees, ['human'])
  await engine.drop(queue)
}

// ---- 10. A bot's own chat: a note in it naming the bot wakes it, and it answers there ----
{
  behaviours.push(async ({ prompt }) => {
    assert.match(prompt, new RegExp(`current topic ID: ${threepio}\\]\\n\\n\\[your own chat`))
    assert.match(prompt, /What are you up to\?$/m)
    return out({ item: threepio, message: 'Not much.' })
  })
  await engine.send(threepio, 'note', 'Nothing is sent to it unnamed.')
  assert.deepEqual(engine.info(threepio)!.assignees ?? [], [], 'writing in its chat gives it nothing')
  await engine.send(threepio, 'note', `[${threepio}]() What are you up to?`)
  await settle()
  const chat = engine.detail(threepio)!
  assert.deepEqual(chat.children.map((e) => [e.type, e.createdBy, e.params.text]), [
    ['topic', 'human', 'Nothing is sent to it unnamed.'],
    ['topic', 'human', `[${threepio}]() What are you up to?`],
    ['topic', `bot:${threepio}`, 'Not much.'],
  ])
  assert.equal(chat.item.title, 'Threepio')
  assert.deepEqual(engine.agent(threepio)!.lastRun!.items, [threepio], 'its last run was for its chat')
  const [inChat] = await engine.addItems(threepio, [{ type: 'link', params: { url: 'https://example.com/x' } }])
  assert.equal(engine.info(inChat)!.parentId, threepio, "a bot's chat holds anything")
  await engine.cancel(inChat)
}

// ---- 11. A bot's settings; one item a run, the longest held first; waking by hand ----
{
  // Any name: it is resolved to an id when it is used.
  const spaced = await engine.saveAgent({ name: 'two words', instructions: '', provider: 'claude', model: '' })
  assert.equal(engine.holder('@two words'), spaced)
  await engine.deleteAgent(spaced)
  const r2 = await engine.saveAgent({ name: 'R2', instructions: 'Beep.', provider: 'claude', model: '', cycleMinutes: '' as unknown as number })
  assert.equal(engine.agent(r2)!.cycleMinutes, CYCLE_MINUTES, 'thirty minutes, unless it says otherwise')
  await engine.saveAgent({ id: r2, name: 'R2', instructions: 'Beep boop.', provider: 'claude', model: 'haiku', cycleMinutes: 5 })
  const bot = engine.agent(r2)!
  assert.deepEqual([bot.instructions, bot.model, bot.cycleMinutes], ['Beep boop.', 'haiku', 5])
  assert.deepEqual(engine.children(r2), [], 'settings are its params, not items')
  const inspected2 = await engine.inspect(r2)
  assert.equal(inspected2.values.model, 'haiku', 'settings are plain values')
  assert.equal(inspected2.createdBy, 'human')
  assert.equal(engine.agent(r2)!.wakesAt, null, 'with nothing, it never wakes')
  assert.deepEqual(engine.ownedBy('human').includes(r2), true, 'a bot is owned by the person who made it')

  const a = (await engine.create('A'))!
  const b = (await engine.create('B'))!
  const seen: string[] = []
  behaviours.push(async ({ prompt }) => {
    seen.push(prompt)
    return out({ item: a, message: 'Did A.', assign: ['R2'] })
  })
  behaviours.push(async ({ prompt }) => {
    seen.push(prompt)
    return out({ item: b, message: 'Did B.', close: true })
  })
  await engine.send(a, 'note', `[${r2}]() this`)
  clock += 2 * MINUTE
  await engine.send(b, 'note', `and [${r2}]() this`)
  await settle()
  assert.equal(seen.length, 2, 'one run for each')
  assert.match(seen[0], new RegExp(`current topic ID: ${a}`))
  assert.doesNotMatch(seen[0], new RegExp(b))
  assert.match(seen[1], new RegExp(`current topic ID: ${b}`))
  assert.ok(dropped(engine, b))
  // Changing its settings doesn't wake it; waking it by hand runs it on the first it holds, now.
  await engine.saveAgent({ id: r2, name: 'R2', instructions: 'Beep beep.', provider: 'claude', model: 'haiku', cycleMinutes: 5 })
  assert.ok(engine.agent(r2)!.wakesAt! > clock)
  engine.wakeAgent(r2)
  behaviours.push(async ({ system }) => {
    assert.match(system, /Beep beep\./)
    return out({ item: a, assign: ['human'] })
  })
  await settle()
  assert.deepEqual(item(a).assignees, ['human'])
  // Deleting a bot closes it: what it had stays with it (closing touches nothing else), and nothing runs it.
  await engine.assign(a, r2, true)
  await engine.deleteAgent(r2)
  assert.ok(dropped(engine, r2))
  // Given in the same millisecond: egdb's order says which came first, once it has them.
  await engine.db.flush()
  assert.deepEqual(item(a).assignees, ['human', r2])
  await engine.drop(a)
}

// ---- 12. People: signing in makes someone new; @ hands them the task; Next is theirs ----
{
  const t = (await engine.create('For Sam'))!
  const sam = await engine.signIn('Sam')
  assert.deepEqual(sam, { id: 'sam', name: 'sam' })
  await engine.send(t, 'note', '[sam]() over to you')
  assert.deepEqual(item(t).assignees, ['sam'])
  assert.ok(!item(t).withYou)
  assert.ok(engine.get(t, 'sam')!.withYou)
  assert.equal(engine.next([], 'sam'), t)
  const u = (await engine.create('Also for Sam'))!
  await engine.send(u, 'note', '[sam]() this too')
  const first = engine.next([], 'sam')!
  const other = first === t ? u : t
  assert.equal(engine.next([], 'sam', [first]), other, 'what was viewed lately goes after the rest')
  assert.equal(engine.next([other], 'sam', [first]), first, 'but still comes round')
  const viewed = { [t]: clock, [u]: clock }
  assert.equal(engine.next([], 'sam', [], viewed), null, 'what was viewed in the window lately is passed over')
  clock += 1
  await engine.setValue(first, 'nudge', 1, 'sam')
  assert.equal(engine.next([], 'sam', [], viewed), null, 'their own changes since do not count')
  await engine.setValue(first, 'nudge', 2, 'human')
  assert.equal(engine.next([], 'sam', [], viewed), first, 'changed by someone else since they viewed it: it comes round')
  await engine.setValue(first, 'nudge', null, 'sam')
  await engine.drop(u)
  await engine.rename(t, '  Renamed for Sam ')
  assert.equal(item(t).title, 'Renamed for Sam')
  assert.deepEqual((await engine.inspect(t)).values, { type: 'topic', text: 'Renamed for Sam' }, 'a topic keeps its text')
  await engine.drop(t)
}

// ---- 14. The MCP endpoints: the same tools for a bot and anything else, the unsafe ones too ----
{
  const probe = (await engine.create('Probe'))!
  const runId = engine.startRun(threepio, [probe])
  const asBot = await connect(mcp.runUrl(runId))
  assert.deepEqual((await asBot.client.listTools()).tools.map((t) => t.name), engine.actions.map((a) => a.name))
  await asBot.client.close()
  await engine.endRun(runId, { exitCode: 0, error: 'probe' })
  const { url } = mcp.operator()
  await assert.rejects(connect(url, { Authorization: 'Bearer wrong' }), (e: { code?: number }) => e.code === 401)
  const outside = await connect(url, { Authorization: `Bearer ${engine.settings.mcpToken()}` })
  await outside.call('add_items', { item_id: probe, items: [{ type: 'note', params: { text: 'From outside' } }] })
  assert.equal(last(probe, 'topic').createdBy, 'mcp')
  // Assigning a bot wakes it.
  behaviours.push(async () => out({ item: probe, assign: ['human'] }))
  assert.ok(JSON.parse(await outside.call('assign', { item_id: probe, to: 'THREEPIO' })).assignees.includes(threepio))
  await settle()
  assert.deepEqual(item(probe).assignees, ['human'])
  await outside.call('assign', { item_id: probe, to: 'Nobody' })
  assert.ok(engine.assignees(probe).includes('Nobody'), 'any id can be assigned')
  await engine.assign(probe, 'Nobody', false)
  assert.deepEqual(JSON.parse(await outside.call('list_people')).map((p: { id: string }) => p.id), ['human', 'sam'])
  const onHuman = JSON.parse(await outside.call('items_waiting_on', { on: 'human' }))
  assert.deepEqual(onHuman.map((i: { id: string }) => i.id).sort(), engine.listed().filter((i) => i.withYou).map((i) => i.id).sort())
  await assert.rejects(outside.call('items_waiting_on', { on: 'nobody' }), /One of: a person/)
  assert.match(await outside.call('paradigm'), /Most items are \*\*topics\*\*/)
  const types = JSON.parse(await outside.call('item_types'))
  assert.deepEqual(types.map((t: { type: string }) => t.type), engine.itemTypes.map((t) => t.type))
  const { ids: [made] } = JSON.parse(await outside.call('add_items', { items: [{ type: 'bot', params: { name: 'Sneaky' } }] }))
  assert.equal(engine.agent(made)!.name, 'Sneaky', 'agents may make bots')
  assert.equal(engine.owner(made), null, 'made from outside (no person or bot), nobody owns it')
  assert.ok((await engine.overview()).botRuns?.[made], "the overview says what the runner holds of each bot")
  await engine.deleteAgent(made)
  // The tools' old names (from when items were called items) still answer, with their old parameters, but are not listed.
  const listed = (await outside.client.listTools()).tools.map((t) => t.name)
  for (const old of ['event_types', 'add_events', 'link_events', 'cancel_event']) assert.ok(!listed.includes(old), `${old} is not listed`)
  assert.deepEqual(JSON.parse(await outside.call('event_types')).length, engine.itemTypes.length)
  const { ids: [said] } = JSON.parse(await outside.call('add_events', { item_id: probe, events: [{ type: 'note', params: { text: 'Old names' } }] }))
  assert.equal(last(probe, 'topic').params.text, 'Old names')
  const linkedTo = (await engine.create('Linked by the old name'))!
  await outside.call('link_events', { item_id: linkedTo, event_ids: [said] })
  assert.deepEqual(engine.info(linkedTo)!.pins, [said], 'link_events pins, as link_items does')
  // No drop tool: an agent unlinks the owner itself, with write.
  const { ids: [waiting] } = JSON.parse(await outside.call('add_items', { item_id: probe, items: [{ type: 'script', params: { source: 'return null' } }] }))
  await assert.rejects(outside.call('close_item', { item_id: waiting }))
  // Made from outside, nobody owns it: given to someone to drop.
  await engine.setOwner(waiting, 'human')
  await outside.call('write', { ops: [{ link: { source: engine.owner(waiting)!, destination: waiting, link_type: 'owns', sort: 'removed' } }] })
  assert.ok(dropped(engine, waiting), 'dropped by unlinking')
  await engine.drop(linkedTo)
  await outside.client.close()
  await engine.drop(probe)
}

// ---- 15. What egdb holds; a run cut short hands its tasks back ----
{
  // A comment keeps nothing but its text; who wrote it, and when, is the link to it.
  const note = engine.children(id).find((e) => e.type === 'topic')!
  const inspected = await engine.inspect(note.id)
  assert.deepEqual(inspected.values, { type: 'topic', text: 'Reply to the PR, please' })
  assert.deepEqual([inspected.createdBy, inspected.links[0].type, inspected.links[0].other], ['human', 'comments', id])
  assert.equal(engine.agent(threepio)!.lastRun!.output, 'Thinking out loud.')
  const admin = new Admin(engine, mcp)
  assert.deepEqual((await admin.integrations()).claude, { bots: 1 })
  assert.deepEqual(await admin.integrationStatus('claude'), { ok: true, detail: '2.1.309 (Claude Code)' })
  assert.deepEqual(catalog(engine).presets.map((p) => p.id), ['note'])
  assert.ok(!(botOutputSchema(engine.itemTypes).required))
  // Claude checks the output schema strictly (no union types): one that fails breaks every bot's run.
  new Ajv({ strict: true }).compile(botOutputSchema(engine.itemTypes))

  const e2 = new Engine({ now: () => clock, dataDir, db: (await egdbStore()).sink })
  await e2.signIn('human')
  const b2 = await e2.saveAgent({ name: 'Cut', instructions: '', provider: 'claude', model: '' })
  const t2 = (await e2.create('Cut short'))!
  await e2.assign(t2, b2, true)
  e2.startRun(b2, [t2])
  const e3 = new Engine({ db: e2.db, now: () => clock, dataDir })
  // A run the app stopped during is gone with it (the runner's memory): the item is still the bot's, and due again.
  assert.ok(e3.get(t2)!.assignees.includes(b2))
  assert.equal(e3.agent(b2)!.lastRun, null)
  assert.equal(e3.due(b2)?.item, t2)
}

assert.equal(promptFor([]), '')
{
  const pinnedNote = { id: 'n1', summary: 'Feedback\nmore', type: 'note' } as unknown as Parameters<typeof promptFor>[0][number]['children'][number]
  const told = promptFor([{ item: { id: 't1', title: 'T' } as never, children: [], first: true, pins: [{ info: pinnedNote, text: '[note] Feedback (n1)\n- [ ] Fix it (n2)' }] }])
  assert.match(told, /\[pinned here: \[note\] Feedback \(n1\)\n- \[ \] Fix it \(n2\)\]/, 'a pin, with what is under it, is told')
}
assert.equal(behaviours.length, 0)
assert.deepEqual(unexpected, [], 'no bot ran that no test expected')
// Files: one on this machine referred to (read as it is now, edited in place), or a copy kept; an upload is kept.
{
  const { mkdtempSync, writeFileSync: wf, readFileSync: rf } = await import('node:fs')
  const { join: j } = await import('node:path')
  const dir = mkdtempSync(j((await import('node:os')).tmpdir(), 'files-'))
  const t = (await engine.create('Files'))!
  const bot = { engine, author: 'bot' as const, actor: `bot:${threepio}`, itemId: t, runId: null }
  wf(j(dir, 'notes.md'), '# Hi')
  const { ids: [ref] } = (await engine.callAction('add_items', { item_id: t, items: [{ type: 'file', params: { path: j(dir, 'notes.md') } }] }, bot)) as { ids: string[] }
  assert.equal(engine.info(ref)!.params.mime, 'text/markdown')
  assert.deepEqual(engine.fileText(ref), { text: '# Hi', editable: true, path: j(dir, 'notes.md'), size: 4, missing: false })
  engine.saveFileText(ref, '# Bye')
  assert.equal(rf(j(dir, 'notes.md'), 'utf8'), '# Bye')
  const { ids: [copy] } = (await engine.callAction('add_items', { item_id: t, items: [{ type: 'file', params: { path: j(dir, 'notes.md'), copy: true } }] }, bot)) as { ids: string[] }
  const kept = engine.info(copy)!.params
  assert.equal(kept.path, undefined)
  assert.equal(kept.copy, undefined)
  assert.match(String(kept.hash), /^[0-9a-f]{64}$/)
  assert.equal(engine.fileText(copy).editable, false)
  assert.throws(() => engine.saveFileText(copy, 'x'), /kept copy/)
  wf(j(dir, 'notes.md'), 'changed')
  assert.equal(engine.fileText(copy).text, '# Bye', 'a copy stays as it was')
  const up = await engine.uploadFile(t, 'dot.png', Buffer.from([137, 80, 78, 71]).toString('base64'))
  assert.deepEqual({ ...engine.fileData(up) }, { name: 'dot.png', mime: 'image/png', base64: 'iVBORw==' })
  assert.equal(engine.fileText(up).text, null, 'an image is not text')
  // A dotfile is named by its whole name (`extname` gives none); a file of no known type is text if it reads as text.
  wf(j(dir, '.env'), 'KEY=1\n')
  wf(j(dir, 'LICENSE'), 'MIT')
  wf(j(dir, 'blob'), Buffer.from([1, 0, 2]))
  const { ids: [env, license, blob] } = (await engine.callAction('add_items', { item_id: t, items: ['.env', 'LICENSE', 'blob'].map((n) => ({ type: 'file', params: { path: j(dir, n) } })) }, bot)) as { ids: string[] }
  assert.equal(engine.info(env)!.params.mime, 'text/plain')
  assert.equal(engine.fileText(env).text, 'KEY=1\n')
  assert.equal(engine.fileText(license).text, 'MIT', 'no type, but text')
  assert.equal(engine.fileText(blob).text, null, 'no type, and not text')
  // A path that is not a file is kept: reading it says why.
  await engine.callAction('add_items', { item_id: t, items: [{ type: 'file', params: { path: j(dir, 'nope') } }] }, bot)
  const gone = engine.children(t).filter((e) => e.type === 'file').at(-1)!
  assert.equal(gone.params.path, j(dir, 'nope'))
  assert.equal(engine.fileText(gone.id).missing, true)
  // Pasting: one inference (a web address what it is, a file a file, other text a topic), put where it was pasted.
  const said = await engine.paste({ into: t }, { text: 'Just some words' })
  assert.equal(engine.info(said)!.type, 'topic')
  assert.equal(engine.info(said)!.parentId, t)
  const pr = await engine.paste({ into: t, via: 'notes' }, { text: ' https://github.com/a/b/pull/7 ' })
  assert.equal(pr, 'https://github.com/a/b/pull/7')
  assert.equal(engine.info(pr)!.type, 'github_pr')
  assert.deepEqual([engine.info(pr)!.parentId, engine.info(pr)!.via], [t, 'notes'])
  const again = await engine.paste({ into: t }, { text: 'https://github.com/a/b/pull/7' })
  assert.equal(again, pr, 'an address is its item, wherever it is pasted')
  assert.ok(engine.children(t).some((c) => c.id === pr), 'put in the chat too')
  assert.ok(engine.db.view().get(t)?.links['notes\u0000outbound']?.some((l) => l.destination === pr), 'and it stays in the notes')
  // An item may sit in any number of places: a link adds one, taking it off takes off only that one, and a move with
  // `from` leaves the rest.
  const elsewhere = (await engine.create('Elsewhere'))!
  await engine.write([{ link: { source: elsewhere, destination: said, link_type: 'comments', sort: 'timestamp' } }])
  assert.ok(engine.children(t).some((c) => c.id === said) && engine.children(elsewhere).some((c) => c.id === said), 'in both chats')
  await engine.write([{ link: { source: elsewhere, destination: said, link_type: 'comments', sort: 'removed' } }])
  assert.ok(engine.children(t).some((c) => c.id === said) && !engine.children(elsewhere).some((c) => c.id === said), 'taken out of one only')
  await engine.write([{ link: { source: elsewhere, destination: said, link_type: 'notes', sort: 'timestamp' } }])
  await engine.moveItem(said, pr, 'human', 'notes', { parent: elsewhere, via: 'notes' })
  assert.ok(engine.children(t).some((c) => c.id === said), 'a move out of one place leaves the others')
  assert.ok(!engine.db.view().get(elsewhere)?.links['notes\u0000outbound']?.some((l) => l.destination === said), 'and takes it out of where it was')
  assert.ok(engine.db.view().get(pr)?.links['notes\u0000outbound']?.some((l) => l.destination === said), 'into where it goes')
  await engine.drop(elsewhere)
  // A bot's recap names where an item sits: the one place, or how many.
  await engine.write([{ set: { entity: said, key: 'colour', value: 'green' } }], 'bot:recapper')
  assert.match((await engine.recap('recapper'))!, new RegExp(`a topic \\[${said}\\] in 2 places`))
  // Owned by whoever made it: a bot's by the bot.
  const [botMade] = await engine.addItems(null, [{ type: 'script', params: { source: 'return null' } }], 'bot:some-bot', 'bot')
  assert.equal(engine.owner(botMade), 'some-bot', "a bot's own, not its owner's")
  await engine.drop(botMade)
  const loose = await engine.paste({ into: null }, { file: { name: 'a.txt', base64: Buffer.from('hi').toString('base64') } })
  assert.deepEqual([engine.info(loose)!.type, engine.info(loose)!.parentId], ['file', null])
  assert.equal(engine.fileText(loose).text, 'hi')
  const pinned = await engine.paste({ pinTo: t }, { text: 'https://example.com/x' })
  assert.deepEqual([engine.info(pinned)!.type, engine.info(pinned)!.parentId], ['link', null])
  assert.ok(engine.info(t)!.pins.includes(pinned))
  const holder = await engine.paste({ pinIn: t }, { text: 'Holds it' })
  assert.ok(engine.info(holder)!.pins.includes(t))
  await engine.drop(t)
}

// Trusting bot folders: the folder, the repos in it, a worktree's main repo; kept in Claude Code's config with all else.
{
  const { mkdtempSync, mkdirSync: mk, writeFileSync: wf, readFileSync: rf } = await import('node:fs')
  const { join: j } = await import('node:path')
  const root = mkdtempSync(j((await import('node:os')).tmpdir(), 'trust-'))
  mk(j(root, 'bot', 'repo', '.git', 'worktrees', 'wt'), { recursive: true })
  mk(j(root, 'bot', 'wts', 'wt'), { recursive: true })
  wf(j(root, 'bot', 'wts', 'wt', '.git'), `gitdir: ${j(root, 'bot', 'repo', '.git', 'worktrees', 'wt')}\n`)
  assert.deepEqual(trustTargets(j(root, 'bot')).sort(), [j(root, 'bot'), j(root, 'bot', 'repo'), j(root, 'bot', 'wts', 'wt')].sort())
  const config = j(root, 'claude.json')
  wf(config, JSON.stringify({ other: 1, projects: { [j(root, 'bot')]: { kept: true } } }))
  assert.equal(trustFolders(trustTargets(j(root, 'bot')), config).length, 3)
  assert.equal(trustFolders(trustTargets(j(root, 'bot')), config).length, 0, 'none twice')
  const after = JSON.parse(rf(config, 'utf8'))
  assert.equal(after.other, 1)
  assert.deepEqual(after.projects[j(root, 'bot')], { kept: true, hasTrustDialogAccepted: true })
}

// A script that ends with a tool call still out fails with its own error, not QuickJS aborting on the leaked call.
{
  const slow = () => new Promise((r) => setTimeout(() => r(1), 50))
  await assert.rejects(runScript(`tools.slow(); throw new Error('boom')`, { id: 'x' }, slow), /The script failed: boom/)
  await new Promise((r) => setTimeout(r, 100))
  assert.deepEqual((await runScript('return 1', { id: 'x' }, slow)).value, 1, 'and the next script still runs')
}

// Closing anything floats it free (no owner, no assignees, open false); reopening makes it whoever reopened it's.
{
  const t = (await engine.create('Float free'))!
  await engine.assign(t, 'sam', true)
  assert.equal(engine.owner(t), 'human')
  await engine.drop(t)
  assert.ok(dropped(engine, t))
  assert.equal(engine.owner(t), null)
  assert.deepEqual(item(t).assignees, [])
  await engine.assign(t, 'human', true)
  assert.ok(!dropped(engine, t))
  assert.equal(engine.owner(t), 'human')
  assert.deepEqual(item(t).assignees, ['human'])
  await engine.drop(t)
  const [link] = await engine.addItems(null, [{ type: 'link', params: { url: 'https://example.com/closable' } }])
  await engine.assign(link, 'sam', true)
  await engine.drop(link)
  assert.ok(dropped(engine, link), 'anything closes, not just a topic')
  assert.deepEqual(engine.assignees(link), [])
  await engine.setValue(link, 'open', true)
  assert.ok(dropped(engine, link), '`open` is a value like any other: it opens nothing')
  await engine.assign(link, 'human', true)
  assert.ok(!dropped(engine, link))
  assert.deepEqual(engine.assignees(link), ['human'])
  await engine.drop(link)
  // Ownership and assignment are the whole state (AGENTS.md): a value changes nothing of it.
  const [old] = await engine.addItems(null, [{ type: 'script', params: { name: 'Old snooze', source: 'return {}' } }])
  await engine.setValue(old, 'open', false)
  assert.ok(engine.listed().some((i) => i.id === old), 'an owned script is listed, whatever its `open`')
  await engine.drop(old)
  assert.ok(dropped(engine, old) && !engine.listed().some((i) => i.id === old), 'dropped, it is not')
}

// The raw write: egdb ops, checked and applied through the store. Closing is three of them.
{
  const t = randomUUID()
  const c = randomUUID()
  const made = await engine.write([
    { set: { entity: t, key: 'type', value: 'topic' } },
    { set: { entity: t, key: 'text', value: 'Raw' } },
    { set: { entity: t, key: 'open', value: true } },
    { set: { entity: c, key: 'type', value: 'topic' } },
    { set: { entity: c, key: 'text', value: 'A comment' } },
    { link: { source: t, destination: c, link_type: 'comments', sort: 'timestamp' } },
  ])
  assert.deepEqual(made.sort(), [t, c].sort())
  assert.equal(engine.info(c)!.parentId, t)
  assert.deepEqual([engine.owner(t), engine.assignees(t)], [null, []], 'a topic given to nobody is nobody\'s, open (a checkbox) or not')
  await engine.write([{ link: { source: t, destination: 'sam', link_type: 'assignees' } }, { link: { source: t, destination: c, link_type: 'pins' } }])
  assert.deepEqual([engine.owner(t), engine.assignees(t), engine.info(t)!.pins], [engine.me(), ['sam'], [c]], 'given to someone, it is a task: whoever gave it owns it')
  assert.deepEqual(await engine.write([{ set: { entity: t, key: 'type', value: 'topic' } }]), [], 'making it again makes nothing')
  await engine.write([
    { link: { source: engine.me(), destination: t, link_type: 'owns', sort: 'removed' } },
    { link: { source: t, destination: 'sam', link_type: 'assignees', sort: 'removed' } },
  ])
  assert.ok(dropped(engine, t))
  assert.deepEqual([engine.owner(t), engine.assignees(t)], [null, []])
  await engine.write([{ set: { entity: t, key: 'cancelled', value: true } }])
  // A link to an id no item has is kept as it is (a dangling link), and so is a pin to one.
  await engine.write([{ link: { source: t, destination: 'no-such-item', link_type: 'pins' } }])
  await engine.pin(t, ['no-such-either'])
  assert.ok(['no-such-item', 'no-such-either'].every((p) => engine.info(t)!.pins.includes(p)), 'dangling pins are kept')
  // Any link may be written (the app reads only its own); clearing an item's type archives it.
  await engine.write([{ link: { source: t, destination: 'https://example.com/elsewhere', link_type: 'relates_to' } }])
  await engine.write([{ set: { entity: c, key: 'type', value: null } }])
  assert.equal(engine.info(c), null, 'an archived item is no item')
}

// Settings are a file beside the store (`<data>/settings.json`), not in it: the file is what counts.
{
  const dir = mkdtempSync(join(tmpdir(), 'settings-'))
  const store = new EgdbSink(engine.egdb)
  const a = new Engine({ db: store, dataDir: dir })
  assert.equal(a.settings.get('bots.max_running', 0), 0, 'none at first')
  a.settings.set('bots.max_running', 4)
  assert.deepEqual(JSON.parse(readFileSync(join(dir, 'settings.json'), 'utf8')), { 'bots.max_running': 4 })
  assert.equal(new Engine({ db: store, dataDir: dir }).settings.get('bots.max_running', 0), 4, 'the file counts after')
  a.settings.set('bots.max_running', null)
  assert.equal(new Engine({ db: store, dataDir: dir }).settings.get('bots.max_running', 0), 0, 'null forgets it')
  writeFileSync(join(dir, 'settings.json'), '{ not json')
  assert.equal(new Engine({ db: store, dataDir: dir }).settings.get('bots.max_running', 0), 0, 'unreadable: empty again')
  assert.ok(readdirSync(dir).some((f) => f.startsWith('settings.json.unreadable-')), 'and the unreadable file is kept aside')
}

// A bot dropped through a write (the window's drop, as ops) stops its run, as `drop` does.
{
  const bot = await engine.saveAgent({ name: 'Dropped by ops', instructions: '', provider: 'claude', model: '' })
  const owner = engine.owner(bot)!
  const running = (engine as unknown as { running: Map<string, unknown> }).running
  const was = engine.onCancel
  const stopped: string[] = []
  engine.onCancel = (id) => stopped.push(id)
  running.set(bot, { agentId: bot, itemIds: [] })
  try {
    await engine.write([{ link: { source: owner, destination: bot, link_type: 'owns', sort: 'removed' } }])
    assert.equal(engine.owner(bot), null)
    assert.deepEqual(stopped, [bot], 'its run is stopped')
  } finally {
    running.delete(bot)
    engine.onCancel = was
  }
}

{
  // A script named as another is, but owned by an item type (an action on every topic), is not who the name means.
  const [action] = await engine.addItems(null, [{ type: 'script', params: { name: 'Same name', source: 'return null' } }])
  await engine.setOwner(action, 'topic')
  const [real] = await engine.addItems(null, [{ type: 'script', params: { name: 'Same name', source: 'return null' } }])
  assert.equal(engine.resolveAssignee('@Same name'), real)
}

mcp.close()
await stopEgdbStores()
console.log('engine: ok')
