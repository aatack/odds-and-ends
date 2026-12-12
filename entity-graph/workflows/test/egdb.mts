// The store against a real egdb-server: what the engine writes is read back the
// same, by a new engine and after the server restarts, and kept as plain values
// and links; and the backend runs on its own, answering calls and sending
// changes. Needs the egdb-server binary (npm run egdb:build): skipped without it.

import assert from 'node:assert/strict'
import { spawn } from 'node:child_process'
import { randomUUID } from 'node:crypto'
import { existsSync, mkdtempSync, readFileSync } from 'node:fs'
import { homedir, tmpdir } from 'node:os'
import { join, relative } from 'node:path'
import { EgdbClient, groupKey, type Op } from 'egdb-client'
import { newEgdb } from '../src/renderer/src/egdb.ts'
import { Cache, withOptimism } from '../src/renderer/src/state/cache.ts'
import { inspectItem, readLog } from '../src/shared/history.ts'
import { botOps, newNotesOps, newTypeScriptOps, opsFor, pasteThrough, setInferredType, loadsFor } from '../src/renderer/src/state/ops.ts'
import { loadDetail, loadItems, unassignedFrom, unassignedLog } from '../src/shared/reads.ts'
import { httpApi, TOKEN_KEY } from '../src/renderer/src/transport.ts'
import { PHONE_REFUSED } from '../src/backend/http.ts'
import { API_METHODS, type WorkflowsAPI } from '../src/shared/types.ts'
import { egdbServerPath, loadStore, LOADED_GROUPS, startEgdb, STORE_BRANCH, storeBranch } from '../src/engine/egdb.ts'
import { Engine } from '../src/engine/engine.ts'
import { walk } from '../src/shared/walk.ts'
import { GROUPS, others } from '../src/shared/model.ts'

/** Nobody owns it and nobody has it: what dropping leaves. */
const dropped = (e: { owner: (id: string) => string | null; assignees: (id: string) => string[] }, id: string) => !e.owner(id) && !e.assignees(id).length

/** An item and what is in its notes, each once, depth first: by egdb's walk, as the window reads a tree. */
const notesTree = (e: Engine, id: string) =>
  [...new Set(walk({ values: (i) => e.egdb.view().get(i)?.values, out: (i) => e.notes(i).map((n) => n.id) }, id, { follow: ['notes'] }).map((r) => r.id))].map((i) => e.info(i)!)

const bin = egdbServerPath()
if (bin === 'egdb-server' || !existsSync(bin)) {
  console.log('egdb: skipped (no egdb-server binary: npm run egdb:build)')
  process.exit(0)
}

const dir = mkdtempSync(join(tmpdir(), 'workflows-egdb-'))
const token = 'test-token'
const open = async (file: string) => {
  const egdb = await startEgdb(file, token)
  const client = new EgdbClient({ url: egdb.url, token })
  const { sink } = await loadStore(client)
  return { egdb, client, sink }
}

// ---- 1. What the engine writes is read back the same ----
// egdb keeps time moving forward, so the clock starts now.
let clock = Date.now()
const now = () => clock
const file = join(dir, 'round-trip.egdb')
{
  const { egdb, sink, client } = await open(file)
  const engine = new Engine({ db: sink, now, dataDir: dir })
  await engine.signIn('alex')
  const bot = await engine.saveAgent({ name: 'Threepio', instructions: 'Be polite.', provider: 'claude', model: 'opus', cycleMinutes: 2 })
  await engine.saveAgent({ id: bot, name: 'Threepio', instructions: 'Be very polite.', provider: 'claude', model: 'opus', cycleMinutes: 2 })
  const id = (await engine.create('Round trip'))!
  clock += 1000
  await engine.send(id, 'note', `[${bot}]() hello`)
  await engine.send(bot, 'note', 'hello, bot')
  await engine.send(id, 'note', 'see https://example.com/a?b=1#c')
  await engine.addItems(id, [{ type: 'script', params: { source: 'return null' } }])
  const run = engine.startRun(bot, [id])
  await engine.endRun(run, { exitCode: 0, structured: { updates: [{ item: id, message: 'Hi.', assign: ['alex'] }] }, costUsd: 0.5 })
  // A fresh session's recap: what was given to it, and what it did, each named beside its id.
  const recap = (await engine.recap(bot))!
  assert.match(recap, new RegExp(`alex gave you "Round trip" \\[${id}\\]`))
  assert.match(recap, new RegExp(`set text on a topic \\[[^\\]]+\\] in "Round trip" \\[${id}\\]: Hi\\.`))
  assert.match(recap, /assigned "Round trip" .* to @alex/)
  assert.doesNotMatch(recap, /last_run|session_id/)
  // An item's values keep their history: who set each, and when.
  const hi = engine.detail(id)!.children.find((e) => e.params.text === 'Hi.')!.id
  await engine.setValue(hi, 'colour', 'red', 'alex')
  await engine.setValue(hi, 'colour', 'blue', `bot:${bot}`)
  // Recently unassigned: what was taken off someone, the latest first, from egdb's history, even if theirs again since.
  const was = (await engine.create('Was yours', { actor: 'alex' }))!
  await engine.assign(was, 'alex', false, 'alex')
  const back = (await engine.create('Yours again', { actor: 'alex' }))!
  await engine.assign(back, 'alex', false, 'alex')
  await engine.assign(back, 'alex', true, 'alex')
  const still = (await engine.create('Still yours', { actor: 'alex' }))!
  await sink.flush()
  const unassigned = unassignedFrom((await sink.egdb.client.log(sink.egdb.branch, unassignedLog(['alex']))).events, ['alex'], 16)
  assert.deepEqual(unassigned.slice(0, 2), [back, was], 'the latest taken off first, even if given back since')
  assert.ok(!unassigned.includes(still), 'not what was never taken off')
  engine.settings.set('mcp.port', 1234)
  const done = (await engine.create('Done'))!
  await engine.drop(done)
  await sink.flush()
  // Every write went through egdb's cache (`Egdb`), which holds what the store holds.
  const cached = sink.egdb.view()
  assert.equal(cached.get(id)?.values?.text, 'Round trip')
  assert.equal(cached.get(hi)?.values?.colour, 'blue')
  assert.ok(cached.get(id)?.links[groupKey('comments', 'outbound')]?.some((l) => l.destination === hi), 'its links too')
  // Following the change feed, what is written elsewhere reaches the cache, a new entity whole.
  const unfollow = sink.egdb.follow({ loadNew: LOADED_GROUPS, wait: 200 })
  for (let i = 0; i < 50 && sink.egdb.store.get(sink.egdb.headAtom) === null; i++) await new Promise((r) => setTimeout(r, 20))
  await client.write({ branch: sink.egdb.branch, author: 'elsewhere', ops: [{ set: { entity: 'from-elsewhere', key: 'type', value: 'topic' } }, { set: { entity: 'from-elsewhere', key: 'text', value: 'hello' } }] })
  for (let i = 0; i < 50 && sink.egdb.view().get('from-elsewhere')?.values?.type !== 'topic'; i++) await new Promise((r) => setTimeout(r, 50))
  assert.equal(sink.egdb.view().get('from-elsewhere')?.values?.type, 'topic')
  assert.equal(sink.egdb.view().get('from-elsewhere')?.values?.text, 'hello')
  unfollow()
  await client.write({ branch: sink.egdb.branch, author: 'elsewhere', ops: [{ set: { entity: 'from-elsewhere', key: 'type', value: null } }] })
  const before = { items: engine.listed(), bots: engine.agents(), detail: engine.detail(id)!, bot: engine.agent(bot)! }
  egdb.stop()
  await new Promise((r) => setTimeout(r, 300))

  // A new server on the same file, and a new engine.
  const again = await open(file)
  const engine2 = new Engine({ db: again.sink, now, dataDir: dir })
  const after = { items: engine2.listed(), bots: engine2.agents(), detail: engine2.detail(id)!, bot: engine2.agent(bot)! }
  const listed = (items: typeof before.items) => items.map((i) => [i.id, i.title, i.owner, i.assignees]).sort((a, b) => String(a[0]).localeCompare(String(b[0])))
  assert.deepEqual(listed(after.items), listed(before.items))
  assert.deepEqual(after.bots.map((b) => [b.id, b.name, b.instructions, b.model, b.cycleMinutes, b.sessionId]),
    before.bots.map((b) => [b.id, b.name, b.instructions, b.model, b.cycleMinutes, b.sessionId]))
  assert.equal(after.bots[0].instructions, 'Be very polite.')
  // Items keep their params, data, memo and order; waits are checked again at once.
  assert.deepEqual(after.detail.children.map((e) => [e.id, e.type, e.params, e.data, e.owner, e.createdBy]),
    before.detail.children.map((e) => [e.id, e.type, e.params, e.data, e.owner, e.createdBy]))
  assert.ok(after.detail.children.filter((e) => (e.owner || e.assignees?.length) && e.type !== 'topic' && e.type !== 'script').every((e) => e.nextCheckAt === clock))
  assert.equal(after.detail.children.find((e) => e.id === hi)!.params.colour, 'blue')
  assert.deepEqual([engine2.info('https://example.com/a?b=1#c')!.type, engine2.info('https://example.com/a?b=1#c')!.parentId], ['link', null], 'an item whose id is a URL reads back, in no task')
  // The edit log: what was done, by whom and when, the newest first.
  const log = await again.sink.log({ entities: [hi] })
  assert.deepEqual(log.filter((e) => e.key === 'colour').map((e) => [e.by, e.value]), [[`bot:${bot}`, 'blue'], ['alex', 'red']])
  assert.ok(log.some((e) => e.kind === 'link' && e.key === 'comments' && e.other === hi))
  const renamed = await again.sink.log({ entities: [id], keys: ['text'] })
  assert.deepEqual(renamed.map((e) => e.value), ['Round trip'])
  assert.deepEqual(await again.sink.log({ authors: ['nobody'] }), [])
  // The two log tools: what happened to an item, and what someone did.
  const ctx = { engine: engine2, author: 'bot' as const, actor: 'bot', itemId: null, runId: null }
  const toItem = (await engine2.callAction('edit_log', { item_id: hi }, ctx)) as { entity: string; other: string | null }[]
  assert.ok(toItem.length > 0 && toItem.length <= 10 && toItem.every((e) => e.entity === hi || e.other === hi))
  const byBot = (await engine2.callAction('activity_log', { who: 'Threepio', limit: 3 }, ctx)) as { by: string }[]
  assert.ok(byBot.length > 0 && byBot.length <= 3 && byBot.every((e) => e.by === `bot:${bot}`))
  // Who made each item, and when, is the link to it.
  assert.deepEqual(after.detail.children.map((e) => [e.createdAt, e.createdBy]), before.detail.children.map((e) => [e.createdAt, e.createdBy]))
  assert.deepEqual([before.bot.lastRun!.id, before.bot.lastRun!.costUsd], [run, 0.5])
  assert.equal(after.bot.lastRun, null, "a bot's last run is the runner's, in memory: not kept in the store")
  // A comment is its text, and nothing else; where it sits is a `comments` link, and who wrote it and when, its `type`.
  const note = after.detail.children.find((e) => e.type === 'topic')!
  const seen = await engine2.inspect(note.id)
  assert.deepEqual(seen.values, { type: 'topic', text: note.params.text })
  assert.deepEqual([seen.createdAt, seen.createdBy], [note.createdAt, note.createdBy])
  assert.ok(seen.links.some((l) => l.type === 'comments' && l.direction === 'inbound' && l.other === id))
  // Who has a topic is an `assignees` link; who owns it, an `owns` link to it.
  assert.ok((await engine2.inspect(id)).links.some((l) => l.type === 'assignees' && l.other === 'alex'))
  assert.equal(engine2.owner(id), 'alex')
  assert.equal(engine2.owner(bot), 'alex', 'a bot is owned by whoever made it')
  // A closed topic is one nobody owns or has: its `owns` and `assignees` links taken off; its `open` (a checkbox) untouched.
  const closed = await engine2.inspect(done)
  assert.ok(!('open' in closed.values))
  assert.deepEqual([engine2.owner(done), engine2.assignees(done), dropped(engine2, done)], [null, [], true])
  assert.equal(engine2.settings.mcpPort(), 1234)
  const branch = (await again.client.branches())[0].id
  await again.sink.flush()
  // Reopened, a task is open when read back too.
  await engine2.assign(done, 'alex', true, 'alex')
  await again.sink.flush()
  // A pin is a `pins` link, not a move: read back, the comment still sits where it was made, and is pinned; unpinned,
  // it stays unpinned.
  const linkedTo = (await engine2.create('Linked'))!
  await engine2.pin(linkedTo, [note.id], true, 'alex')
  await again.sink.flush()
  const third = new Engine({ db: (await loadStore(again.client)).sink, now, dataDir: dir })
  assert.equal(third.info(note.id)!.parentId, id)
  assert.deepEqual(third.info(linkedTo)!.pins, [note.id])
  assert.deepEqual(third.info(note.id)!.pinnedIn, [linkedTo])
  await third.pin(linkedTo, [note.id], false, 'alex')
  await third.db.flush()
  const fourth = new Engine({ db: (await loadStore(again.client)).sink, now, dataDir: dir })
  assert.deepEqual(fourth.info(note.id)!.pinnedIn, [], 'unpinned, it stays unpinned')
  assert.equal(fourth.info(note.id)!.parentId, id)
  assert.equal(third.owner(done), 'alex', 'a reopened task reads back owned')
  // A move is a link removed and another added: read back, the item sits where it went (made when and by whom it was).
  const [moved, into] = await fourth.addItems(id, [{ type: 'topic', params: { text: 'n-moved' } }, { type: 'topic', params: { text: 'n-into' } }], 'alex', 'human', 'notes')
  clock += 5000
  await fourth.moveItem(moved, into, 'bea')
  await fourth.moveItem(into, null, 'bea')
  await fourth.db.flush()
  const fifth = new Engine({ db: (await loadStore(again.client)).sink, now, dataDir: dir })
  assert.deepEqual([fifth.info(moved)!.parentId, fifth.info(moved)!.via, fifth.info(moved)!.createdBy], [into, 'notes', 'alex'])
  assert.equal(fifth.info(into)!.parentId, null)
  assert.deepEqual(fifth.info(moved)!.pinnedIn, [], 'a move is not read back as a pin')
  again.egdb.stop()
}

// ---- 3. The store's branch, and an older build's values read as they are now: its tasks and notes are topics, by the
// same ids; a type the app doesn't know is an item all the same; nothing is rewritten ----
{
  const egdb = await startEgdb(join(dir, 'older.egdb'), token)
  const client = new EgdbClient({ url: egdb.url, token })
  const branch = await storeBranch(client)
  assert.equal(branch, STORE_BRANCH, 'a new source is on the fixed branch id')
  assert.equal(await storeBranch(client), STORE_BRANCH, 'and finds it again, by its id')
  const set = (entity: string, values: Record<string, unknown>): Op[] => Object.entries(values).map(([key, value]) => ({ set: { entity, key, value } }) as Op)
  await client.write({ branch, author: 'alex', timestamp: Date.now(), ops: [
    ...set('alex', { type: 'user', username: 'alex' }),
    ...set('old-task', { type: 'task', title: 'Old task' }),
    ...set('old-plan', { type: 'note', text: 'Plan' }),
    ...set('@root', { type: 'wf.root' }),
  ] })
  const before = JSON.stringify(await client.values(branch, ['old-task', 'old-plan']))
  const loaded = await loadStore(client)
  await loaded.sink.flush()
  const engine = new Engine({ db: loaded.sink, now: () => Date.now(), dataDir: dir })
  await engine.signIn('alex')
  assert.deepEqual(['old-task', 'old-plan'].map((i) => engine.info(i)!.type), ['topic', 'topic'], 'tasks and notes are topics, by the same ids')
  assert.equal(engine.get('old-task')!.title, 'Old task')
  assert.equal(engine.info('old-plan')!.params.display, 'notes', 'and a note shows its notes')
  assert.deepEqual([engine.info('@root')!.type, engine.info('@root')!.summary], ['wf.root', 'wf.root'], 'any type is an item, drawn plainly')
  assert.equal(JSON.stringify(await client.values(branch, ['old-task', 'old-plan'])), before, 'nothing is rewritten')
  egdb.stop()
}

// ---- 2. The backend on its own, on a source it makes: it answers calls, sends changes, and keeps what it was given ----
{
  // `~/` is the home folder; a source that is not there is made, its folder too.
  const typed = `~/${relative(homedir(), join(dir, 'fresh', 'tasks.sqlite'))}`
  const source = join(dir, 'fresh', 'tasks.sqlite')
  const data = `${source}.data`
  const child = spawn(process.execPath, ['--import', 'tsx', 'src/backend/index.ts', '--file', typed], { stdio: ['ignore', 'pipe', 'pipe'] })
  let output = ''
  child.stdout.on('data', (c) => (output += c))
  child.stderr.on('data', (c) => (output += c))
  for (let i = 0; i < 200 && !existsSync(join(data, 'backend.json')); i++) await new Promise((r) => setTimeout(r, 100))
  assert.ok(existsSync(join(data, 'backend.json')), output)
  const info = JSON.parse(readFileSync(join(data, 'backend.json'), 'utf8')) as { url: string; token: string }
  const call = async (method: string, ...args: unknown[]) => {
    const res = await fetch(`${info.url}/rpc/${method}`, {
      method: 'POST',
      headers: { authorization: `Bearer ${info.token}`, 'x-workflows-user': 'tester' },
      body: JSON.stringify(args),
    })
    const out = (await res.json()) as { result?: unknown; error?: string }
    if (out.error) throw new Error(out.error)
    return out.result
  }
  // What egdb holds, read afresh (a new cache through the same call, as the lists read items: shared/reads loadItems).
  const stored = (ids: string[]) => loadItems(newEgdb(() => ({ egdb: (route: string, body: unknown) => call('egdb', route, body) }) as unknown as WorkflowsAPI, 'tester'), ids, 'tester')
  assert.equal((await fetch(`${info.url}/rpc/overview`, { method: 'POST' })).status, 401)
  const changes: string[] = []
  const events = await fetch(`${info.url}/events`, { headers: { authorization: `Bearer ${info.token}` } })
  const reader = events.body!.getReader()
  void (async () => {
    for (let c = await reader.read(); !c.done; c = await reader.read()) changes.push(new TextDecoder().decode(c.value))
  })()
  // Signed in as nobody, or as nobody there is, only signing in works; signing in as someone new makes them.
  const as = async (user: string | null, method: string, ...args: unknown[]) =>
    (await (
      await fetch(`${info.url}/rpc/${method}`, {
        method: 'POST',
        headers: { authorization: `Bearer ${info.token}`, ...(user ? { 'x-workflows-user': user } : {}) },
        body: JSON.stringify(args),
      })
    ).json()) as { result?: unknown; error?: string }
  assert.match(String((await as(null, 'overview')).error), /Sign in first/)
  assert.match(String((await as('nobody', 'overview')).error), /Nobody is called nobody/)
  assert.deepEqual((await as(null, 'signIn', 'Tester')).result, { id: 'tester', name: 'tester' })
  const overview = (await call('overview')) as { botRuns: Record<string, unknown>; me: { id: string } }
  assert.deepEqual([overview.me.id, Object.keys(overview.botRuns).length], ['tester', 0], 'a fresh source has nothing in it but who signed in')
  assert.ok(existsSync(source), 'the source was made')
  const id = (await call('create', 'From the API', null)) as string
  await call('send', id, 'note', 'A note')
  for (let i = 0; i < 50 && !changes.some((c) => c.includes('event: change')); i++) await new Promise((r) => setTimeout(r, 50))
  assert.ok(changes.some((c) => c.includes('event: change')), 'changes are sent')
  await assert.rejects(call('send', id, 'nope', 'x'), /No preset nope/)
  await assert.rejects(call('nothing'), /No method/)
  // /egdb/*: reads go to egdb-server on the store's branch, without settings; the write is the engine's; nothing else.
  const egdb = async (route: string, body: unknown, user: string | null = 'tester') =>
    (await (
      await fetch(`${info.url}/egdb/${route}`, {
        method: 'POST',
        headers: { authorization: `Bearer ${info.token}`, ...(user ? { 'x-workflows-user': user } : {}) },
        body: JSON.stringify(body),
      })
    ).json()) as { result?: Record<string, unknown>; error?: string }
  assert.match(String((await egdb('values', { entities: [id] }, null)).error), /Sign in first/)
  const raw = '7f1c8a52-1111-4b6e-9a0a-000000000001'
  const wrote = await egdb('write', { ops: [{ set: { entity: raw, key: 'type', value: 'topic' } }, { set: { entity: raw, key: 'text', value: 'Raw' } }, { link: { source: id, destination: raw, link_type: 'comments', sort: 'timestamp' } }] })
  assert.deepEqual(wrote.result?.made, [raw])
  // As egdb's own write answers (egdb-client reads it), with the seqs of the one batch it landed as: what an undo names.
  assert.ok(Number(wrote.result?.first_seq) <= Number(wrote.result?.last_seq))
  // In egdb by the time the write answers, so egdb-client's read-back has it.
  assert.equal(((await egdb('values', { entities: [raw] })).result as Record<string, Record<string, unknown>>)[raw].text, 'Raw', 'a write is read back through egdb')
  const read = newEgdb(() => ({ egdb: (route: string, body: unknown) => call('egdb', route, body) }) as unknown as WorkflowsAPI, 'tester')
  assert.deepEqual((await loadDetail(read, id, 'tester'))?.item?.children.map((c) => c.id).slice(-1), [raw], 'and egdb has it in the chat')
  assert.match(String((await egdb('undo', {})).error), /An undo is \{ seq \}/)
  assert.match(String((await egdb('fork', { name: 'other' })).error), /not open to the app/)
  // The window's way (renderer/src/egdb.ts): egdb-client over the `egdb` call, reading, writing and following the feed.
  {
    const win = newEgdb(() => ({ egdb: (route: string, body: unknown) => call('egdb', route, body) }) as unknown as WorkflowsAPI, 'tester')
    await win.load([id, raw], [['comments', 'outbound']])
    assert.ok(win.view().get(id)?.links['comments\u0000outbound']?.some((l) => l.destination === raw), 'it reads through the call')
    const stop = win.follow({ wait: 2000 })
    for (let i = 0; i < 50 && win.store.get(win.headAtom) === null; i++) await new Promise((r) => setTimeout(r, 50))
    await call('setValue', raw, 'text', 'Changed elsewhere')
    for (let i = 0; i < 60 && win.view().get(raw)?.values?.text !== 'Changed elsewhere'; i++) await new Promise((r) => setTimeout(r, 50))
    assert.equal(win.view().get(raw)?.values?.text, 'Changed elsewhere', 'the feed brings a change made elsewhere')
    const note = '7f1c8a52-1111-4b6e-9a0a-000000000002'
    await win.write([{ set: { entity: note, key: 'type', value: 'topic' } }, { set: { entity: note, key: 'text', value: 'A note' } }, { link: { source: raw, destination: note, link_type: 'notes', sort: 'timestamp' } }])
    assert.equal(win.view().get(note)?.values?.text, 'A note', 'a write is read back once answered')
    const made = await stored([note])
    assert.deepEqual([made[0]?.owner, made[0]?.assignees], [null, []], 'a note made by a write is bare: nobody owns it or has it')

    // Undo and redo (Ctrl+Z, Ctrl+Shift+Z): shown at once, then egdb takes the change off and the engine reads it back.
    type Info = { id: string; parentId: string | null; title: string }
    const item = async (x: string) => ((await stored([x])) as Info[])[0]
    const text = (x: string) => win.view().get(x)?.values?.text
    let undone = win.undo()
    assert.equal(win.view().get(note)?.values?.type, undefined, 'an undone note goes at once')
    assert.ok(await undone, 'and egdb takes it off')
    assert.equal(await item(note), undefined, 'so the engine has it no more')
    assert.ok(!win.view().get(raw)?.links['notes\u0000outbound']?.some((l) => l.destination === note))
    let redone = win.redo()!
    assert.equal(text(note), 'A note', 'a redo shows at once')
    await redone
    assert.equal((await item(note))?.parentId, raw, 'and the engine has it back, where it was')
    // An edit, and a move, each put back as it was.
    await win.write([{ set: { entity: note, key: 'text', value: 'Edited' } }])
    assert.equal((await item(note))?.title, 'Edited')
    undone = win.undo()
    assert.equal(text(note), 'A note', 'an undone edit shows the text before it at once')
    await undone
    assert.equal((await item(note))?.title, 'A note', 'and the engine has it')
    await win.write([{ link: { source: raw, destination: note, link_type: 'notes', sort: 'removed' } }, { link: { source: id, destination: note, link_type: 'notes', sort: 'timestamp' } }])
    assert.equal((await item(note))?.parentId, id)
    await win.undo()
    assert.equal((await item(note))?.parentId, raw, 'an undone move puts it back in the note it was in')
    // Only the person's newest change: one made since, another way, refuses it, and it shows again.
    await win.write([{ set: { entity: note, key: 'text', value: 'Mine' } }])
    await call('setValue', raw, 'text', 'Something else since')
    undone = win.undo()
    assert.equal(text(note), 'A note')
    await assert.rejects(undone, /newest batch/)
    assert.equal(text(note), 'Mine', 'a refused undo shows the change again')
    assert.equal((await item(note))?.title, 'Mine')
    stop()
    // The phone's way: the same egdb over its HTTP transport (its header's Undo and Redo buttons call these).
    assert.ok(!PHONE_REFUSED.has('egdb'), "the phone's listener lets egdb's calls through")
    const kept = new Map([[TOKEN_KEY, info.token]])
    const http = httpApi({ base: info.url, storage: { getItem: (k) => kept.get(k) ?? null, setItem: (k, v) => void kept.set(k, v), removeItem: (k) => void kept.delete(k) }, onRefused: () => {}, retryMs: 50 })
    http.setUser!('tester')
    const phone = newEgdb(() => http, 'tester')
    await phone.load([note], [['notes', 'inbound']])
    await phone.write([{ set: { entity: note, key: 'text', value: 'From the phone' } }])
    assert.equal((await item(note))?.title, 'From the phone')
    undone = phone.undo()
    assert.equal(phone.view().get(note)?.values?.text, 'Mine', 'undone on the phone at once')
    await undone
    assert.equal((await item(note))?.title, 'Mine', 'and in the engine')
    await phone.redo()
    assert.equal((await item(note))?.title, 'From the phone', 'and redone')
  }
  // The outbox's changes (api()'s send, create, close, pin…) go as ops through the window's egdb, as App sets it
  // (`cache.writeVia`), and pastes too (`pasteThrough`): so Ctrl+Z undoes them, and the engine reads the undo back.
  {
    const direct = { ...Object.fromEntries(API_METHODS.map((m) => [m, (...args: unknown[]) => call(m, ...args)])), setUser: () => {} } as unknown as WorkflowsAPI
    const win = newEgdb(() => direct, 'tester')
    const cache = new Cache(() => direct, null)
    const opt = withOptimism(direct, cache)
    cache.writeVia = async (w, before) => {
      const loads = loadsFor(w)
      if (loads.length) await win.load(loads, GROUPS)
      const ops = opsFor(w, before, cache.me(), win.view())
      if (!ops) return false
      if (ops.length) await win.write(ops)
      return true
    }
    cache.setUser('tester')
    await cache.refresh()
    // The debug view and the edit log read egdb from the window too (shared/history.ts), as the engine's own do.
    const seen = await inspectItem(win, id)
    assert.ok(seen.values.type && seen.createdBy && seen.links.length, 'the debug view reads an item, who made it and its links')
    const lines = await readLog(win, { entities: [id], limit: 20 })
    assert.ok(lines.length && lines.every((l) => l.entity === id || l.other === id), 'and the edit log its history')
    // What the window has on screen (the topic the task is made in) is loaded, as its view loads it.
    await win.load([id], LOADED_GROUPS)
    const sent = async () => {
      for (let i = 0; i < 100 && cache.get().unsent; i++) await new Promise((r) => setTimeout(r, 20))
      assert.equal(cache.get().unsent, 0, 'the outbox has sent it')
    }
    type Detail = { info: { owner: string | null; assignees?: string[] }; pins: { id: string }[]; item: { children: { id: string; params: { text?: string } }[] } }
    // Read as the window reads it: egdb's loads into a cache of its own, worked out by the shared model.
    const detail = async (x: string) => (await loadDetail(newEgdb(() => direct, 'tester'), x, 'tester')) as unknown as Detail
    // A task, made in a topic's chat: theirs, and pinned there, as `create` makes it.
    const task = (await opt.create('A task', id)) as string
    await sent()
    let d = await detail(task)
    assert.deepEqual([d.info.owner, d.info.assignees], ['tester', ['tester']], 'made through egdb, it is theirs')
    assert.ok((await detail(id)).pins.some((p) => p.id === task), 'and pinned where it was made')
    assert.equal(win.store.get(win.undoAtom).undo, 1, 'on the undo stack')
    // Pinning, undone.
    await cache.refresh()
    await opt.pin(task, [raw], true)
    await sent()
    assert.ok((await detail(task)).pins.some((p) => p.id === raw), 'pinned')
    assert.ok(await win.undo())
    assert.ok(!(await detail(task)).pins.some((p) => p.id === raw), 'an undone pin is gone from the engine')
    // A comment, undone.
    await cache.refresh()
    await opt.send(task, 'note', 'A comment')
    await sent()
    assert.deepEqual((await detail(task)).item.children.map((c) => c.params.text), ['A comment'])
    assert.ok(await win.undo())
    assert.deepEqual((await detail(task)).item.children.map((c) => c.params.text), [], 'an undone comment is gone')
    // A URL in a comment is pulled in as its item before it is written (the window's preprocessing), in one change.
    const pulled = 'https://example.com/said'
    await opt.send(task, 'note', `See ${pulled}`)
    await sent()
    assert.equal((await stored([pulled]))[0]?.type, 'link', 'pulled in as a link')
    assert.ok(await win.undo())
    assert.equal((await stored([pulled])).length, 0, 'undone with the comment')
    // Closing, undone: its owner and who had it come back.
    await cache.refresh()
    await cache.refresh()
    await opt.drop(task)
    await sent()
    d = await detail(task)
    assert.deepEqual([d.info.owner, d.info.assignees], [null, []], 'closed: nobody owns it or has it')
    assert.ok(await win.undo())
    d = await detail(task)
    assert.deepEqual([d.info.owner, d.info.assignees], ['tester', ['tester']], 'an undone close gives them back')
    // What the engine refuses is said, not written.
    await cache.refresh()
    const errors: string[] = []
    cache.onError((m) => errors.push(m))
    await opt.send(task, 'note', '   ')
    await sent()
    assert.deepEqual(errors, ['Not sent (“   ”): Nothing to send.'])
    // A pasted address: its item, put in the chat; undone, it is gone.
    const keep = (name: string, base64: string) => call('keepFile', name, base64) as Promise<{ name: string; hash: string; size: number }>
    const url = 'https://example.com/pasted'
    assert.equal(await pasteThrough(win, { into: task }, { text: url }, keep), url)
    assert.deepEqual((await detail(task)).item.children.map((c) => c.id), [url], 'a paste is in the chat')
    assert.ok(await win.undo())
    assert.equal((await stored([url])).length, 0, 'an undone paste is gone')
    // Pasted again where it sits already elsewhere: the same item, there too (an item may sit in any number of places).
    await pasteThrough(win, { into: id }, { text: url }, keep)
    assert.equal(await pasteThrough(win, { into: task }, { text: url }, keep), url)
    assert.ok((await detail(task)).item.children.some((c) => c.id === url), 'the address is its item, wherever it is pasted')
    assert.ok((await detail(id)).item.children.some((c) => c.id === url), 'and it stays where it was')
    // A file: kept by the backend, then a file item in no topic, pinned where it was pasted.
    const file = await pasteThrough(win, { pinTo: task }, { file: { name: 'a.txt', base64: Buffer.from('hello').toString('base64') } }, keep)
    assert.ok((await detail(task)).pins.some((p) => p.id === file), 'a pasted file is pinned')
    assert.equal(Buffer.from(((await call('fileData', file)) as { base64: string }).base64, 'base64').toString(), 'hello')
    // Its values as egdb has them, read afresh.
    const item = async (x: string) => {
      const fresh = newEgdb(() => direct, 'tester')
      await fresh.load([x])
      const { type, ...params } = (fresh.view().get(x)?.values ?? {}) as Record<string, unknown>
      return { type, params }
    }
    // An item the window has not loaded goes as ops too (read first), so it is on the undo stack.
    const unseen = (await call('create', 'Not on screen', null, randomUUID())) as string
    await cache.refresh()
    const depth = win.store.get(win.undoAtom).undo
    await opt.assign(unseen, 'tester', false)
    await sent()
    assert.deepEqual((await detail(unseen)).info.assignees, [], 'assigned off')
    assert.equal(win.store.get(win.undoAtom).undo, depth + 1, 'through egdb, though it was not loaded')
    // An item type owning something (a script its items offer) goes as ops too.
    await opt.setOwner(unseen, 'topic')
    await sent()
    // Read from the type's side, as the Types page and an item's right pane read it (a type's name has no values).
    await win.load(['topic'], [['owns', 'outbound']])
    assert.ok(others(win.view(), 'topic', ['owns', 'outbound']).includes(unseen), 'owned by its type')
    assert.equal(win.store.get(win.undoAtom).undo, depth + 2, 'through egdb')
    await opt.setOwner(unseen, null)
    await sent()
    // Given to a person the window has not read yet: read from egdb first (`loadsFor`), so it goes as ops too.
    const deeper = win.store.get(win.undoAtom).undo
    await opt.assign(unseen, 'tester', true)
    await sent()
    assert.deepEqual((await detail(unseen)).info.assignees, ['tester'], 'assigned')
    assert.equal(win.store.get(win.undoAtom).undo, deeper + 1, 'through egdb')
    // A set of notes, pinned where it was made, and one pinning the item it was made from.
    const notes = randomUUID()
    await win.write(newNotesOps(notes, 'Some notes', { pinTo: task }))
    assert.ok((await detail(task)).pins.some((p) => p.id === notes), 'new notes are pinned')
    assert.equal((await item(notes))?.params.display, 'notes')
    const pinning = randomUUID()
    await win.write(newNotesOps(pinning, 'Pinning', { pinIn: task }))
    assert.ok((await detail(pinning)).pins.some((p) => p.id === task), 'new notes pin what they were made from')
    // A script owned by an item type.
    const script = randomUUID()
    await win.write(newTypeScriptOps(script, 'topic'))
    await win.load(['topic'], [['owns', 'outbound']])
    assert.ok(others(win.view(), 'topic', ['owns', 'outbound']).includes(script), 'owned by its type, so its items (and the Types page) offer it')
    // A bot, made and then changed: only what changed is written.
    const bot = randomUUID()
    const draft = { name: '@Tester bot', instructions: 'Do things', provider: '', model: '' }
    await win.write(botOps(bot, draft, null))
    assert.deepEqual([(await item(bot))?.type, (await item(bot))?.params.name, (await item(bot))?.params.model], ['bot', 'Tester bot', 'opus'])
    assert.deepEqual(botOps(bot, { ...draft, model: 'sonnet' }, draft), [{ set: { entity: bot, key: 'model', value: 'sonnet' } }])
    // An address made the item it looks like; and again, nothing to write.
    const pr = 'https://github.com/o/r/pull/1'
    await setInferredType(win, pr)
    assert.equal((await item(pr))?.type, 'github_pr')
    const before = win.store.get(win.undoAtom).undo
    await setInferredType(win, pr)
    assert.equal(win.store.get(win.undoAtom).undo, before, 'already that type: nothing written')
    cache.setUser(null)
  }
  assert.equal((await egdb('write', { ops: [{ set: { entity: 'wf.x', key: 'value', value: 1 } }] })).error, undefined, 'a value on an id no item has is written as given')
  // A second backend on the same data refuses to start.
  const second = spawn(process.execPath, ['--import', 'tsx', 'src/backend/index.ts', '--file', typed], { stdio: ['ignore', 'pipe', 'pipe'] })
  let secondOut = ''
  second.stderr.on('data', (c) => (secondOut += c))
  assert.equal(await new Promise((r) => second.on('exit', r)), 1)
  assert.match(secondOut, /running on .* already/)
  await reader.cancel()
  child.kill('SIGTERM')
  await new Promise((r) => child.on('exit', r))
  assert.ok(!existsSync(join(data, 'backend.json')), 'it says it has gone')
  // What it wrote lasts: it starts again with the same items.
  const again = spawn(process.execPath, ['--import', 'tsx', 'src/backend/index.ts', '--file', typed], { stdio: ['ignore', 'pipe', 'pipe'] })
  for (let i = 0; i < 200 && !existsSync(join(data, 'backend.json')); i++) await new Promise((r) => setTimeout(r, 100))
  const info2 = JSON.parse(readFileSync(join(data, 'backend.json'), 'utf8')) as { url: string; token: string }
  const call2 = async (route: string, body: unknown) => {
    const res = await fetch(`${info2.url}/rpc/egdb`, { method: 'POST', headers: { authorization: `Bearer ${info2.token}`, 'x-workflows-user': 'tester' }, body: JSON.stringify([route, body]) })
    const got = (await res.json()) as { result?: unknown; error?: string }
    if (got.error) throw new Error(got.error)
    return got.result
  }
  const detail = await loadDetail(newEgdb(() => ({ egdb: call2 }) as unknown as WorkflowsAPI, 'tester'), id, 'tester')
  assert.equal(detail?.item?.children[0].params.text, 'A note')
  again.kill('SIGTERM')
  await new Promise((r) => again.on('exit', r))
}

console.log('egdb: ok')
