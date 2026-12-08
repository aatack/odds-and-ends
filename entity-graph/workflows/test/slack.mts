// Slack, against a stand-in for its Web API: messages and channels pulled into a task, read through the cache;
// the actions; mrkdwn as markdown; links in notes and pasted.

import assert from 'node:assert/strict'
import { slackCall, slackConversations } from '../src/engine/slack.ts'
import { Admin } from '../src/engine/admin.ts'
import { Engine } from '../src/engine/engine.ts'
import { egdbStore, haveEgdb, stopEgdbStores } from './egdbStore.mts'
import { parseSlackLink } from '../src/shared/slack.ts'

const slackCalls: { method: string; body: Record<string, unknown> }[] = []
/** How many of the next calls fail as a dropped network does. */
let offline = 0
let thread: { ts: string; user: string; text: string }[] = []
const PEOPLE: Record<string, string> = { UME: 'Alex', USAM: 'Sam' }
// #eng: a thread at 1700000100, with two replies, among other messages.
const eng: { ts: string; user: string; text: string; thread_ts?: string; reply_count?: number }[] = [
  { ts: '1700000000.000100', user: 'USAM', text: 'Morning' },
  { ts: '1700000100.000200', user: 'USAM', text: '*Deploy* is out, <@UME>: see <https://ci.example/1|the run> &amp; <#C1>', thread_ts: '1700000100.000200', reply_count: 2 },
  { ts: '1700000150.000300', user: 'UME', text: 'Thanks!', thread_ts: '1700000100.000200' },
  { ts: '1700000160.000400', user: 'USAM', text: '_np_', thread_ts: '1700000100.000200' },
  { ts: '1700000200.000500', user: 'UME', text: 'Lunch?' },
]
const fakeFetch = (async (url: string, init: { headers: Record<string, string>; body?: string }) => {
  if (offline > 0 && offline--) throw Object.assign(new TypeError('fetch failed'), { cause: { code: 'EAI_AGAIN' } })
  const u = new URL(url)
  if (u.host === 'files.slack.com') {
    const good = init.headers.Authorization === 'Bearer xoxp-good-1234' && !u.pathname.includes('noscope')
    return { ok: true, status: 200, headers: new Headers({ 'content-type': good ? 'image/png' : 'text/html' }), arrayBuffer: async () => new TextEncoder().encode(good ? 'PNG!' : '<html>').buffer }
  }
  const method = u.pathname.replace('/api/', '')
  const body = init.body ? JSON.parse(init.body) : Object.fromEntries(u.searchParams)
  slackCalls.push({ method, body })
  const ok = (r: Record<string, unknown>) => ({ status: 200, json: async () => ({ ok: true, ...r }) })
  if (method === 'auth.test')
    return init.headers.Authorization === 'Bearer xoxp-good-1234'
      ? ok({ team: 'Acme', user: 'alex', user_id: 'UME', url: 'https://acme.slack.com/' })
      : { status: 200, json: async () => ({ ok: false, error: 'invalid_auth' }) }
  if (method === 'chat.postMessage') {
    thread = [{ ts: '100.1', user: 'UME', text: String(body.text) }]
    return ok({ channel: body.channel, ts: '100.1' })
  }
  if (method === 'conversations.replies' && body.channel === 'C9')
    return ok({ messages: eng.filter((m) => m.ts === body.ts || m.thread_ts === body.ts) })
  if (method === 'conversations.replies') return ok({ messages: thread })
  if (method === 'conversations.history') {
    const top = eng.filter((m) => !m.thread_ts || m.thread_ts === m.ts)
    const within = top.filter((m) => (!body.oldest || Number(m.ts) > Number(body.oldest) || (body.inclusive && m.ts === body.oldest)) &&
      (!body.latest || Number(m.ts) < Number(body.latest) || (body.inclusive && m.ts === body.latest)))
    return ok({ messages: within.reverse().slice(0, Number(body.limit ?? 100)) })
  }
  if (method === 'users.info') return ok({ user: { name: String(body.user).toLowerCase(), profile: { display_name: PEOPLE[String(body.user)] } } })
  if (method === 'conversations.info')
    return ok({
      channel:
        body.channel === 'C7'
          ? { id: 'C7', name: 'ext-partner', is_ext_shared: true }
          : body.channel === 'C8'
            ? { id: 'C8', name: 'invited', is_ext_shared: false, is_pending_ext_shared: true }
            : body.channel === 'D1'
              ? { id: 'D1', is_im: true, user: 'USAM' }
              : { id: body.channel, name: body.channel === 'C9' ? 'eng' : 'general', is_ext_shared: false },
    })
  if (method === 'users.conversations') return ok({ channels: [{ id: 'C1', name: 'general' }, { id: 'C9', name: 'eng' }] })
  if (method === 'search.messages')
    return ok({ messages: { matches: eng.map((m) => ({ ...m, channel: { id: 'C9', name: 'eng' } })), paging: { pages: 1 } } })
  throw new Error(`unexpected Slack ${method}`)
}) as unknown as typeof fetch

let clock = 1_800_000_000_000
if (!haveEgdb()) {
  console.log('slack: skipped (no egdb-server binary: npm run egdb:build)')
  process.exit(0)
}
const engine = new Engine({ now: () => clock, fetch: fakeFetch, dataDir: '/tmp', db: (await egdbStore()).sink })
await engine.signIn('alex')
const admin = new Admin(engine, { operator: () => ({ url: '', error: null }) } as never, fakeFetch)
const ctx = { engine, author: 'bot' as const, actor: 'bot', itemId: null, runId: null }

// A workspace, as added on the Integrations page: Slack says which, and its address.
await admin.addSlack('xoxp-good-1234')
assert.equal(engine.settings.slackWorkspaces()[0].url, 'https://acme.slack.com/')

// Links.
const link = 'https://acme.slack.com/archives/C9/p1700000100000200'
assert.deepEqual(parseSlackLink(link), { host: 'acme.slack.com', channel: 'C9', ts: '1700000100.000200' })
assert.equal(parseSlackLink(`https://acme.slack.com/archives/C9/p1700000150000300?thread_ts=1700000100.000200&cid=C9`)?.thread_ts, '1700000100.000200')

// A URL in a note is pulled in as an item whose id is the URL: once, in no topic (it shows in no chat; it is pinned by hand).
const task = (await engine.create('Slack'))!
await engine.send(task, 'note', `What happened here? ${link}`)
await engine.send(task, 'note', `[see this](${link}) and [the docs](https://example.com/docs)`)
assert.deepEqual(engine.children(task).map((e) => e.type), ['topic', 'topic'])
assert.equal(engine.info(link)!.type, 'slack_message', 'its id is the URL')
assert.equal(engine.info('https://example.com/docs')!.params.url, 'https://example.com/docs')
const other = (await engine.create('Elsewhere'))!
await engine.send(other, 'note', `again: ${link}`)
assert.equal(engine.info(link)!.parentId, null, 'made once, in no topic')
assert.deepEqual(engine.children(other).map((e) => e.type), ['topic'])
await engine.send(other, 'note', 'https://acme.slack.com/archives/C9')
assert.equal(engine.info('https://acme.slack.com/archives/C9')!.type, 'slack_channel')
const msg = engine.info(link)!

// Its view: the thread, as markdown, with names for ids; read through the cache.
const replies = () => slackCalls.filter((c) => c.method === 'conversations.replies' && c.body.channel === 'C9').length
const view = await admin.slackView(msg.id)
assert.equal(view.channelName, '#eng')
assert.equal(view.focus, '1700000100.000200')
assert.deepEqual(view.messages.map((m) => m.author), ['Sam', 'Alex', 'Sam'])
assert.equal(view.messages[0].text, '**Deploy** is out, @Alex: see [the run](https://ci.example/1) & #general')
const before = replies()
await admin.slackView(msg.id)
assert.equal(replies(), before, 'the second look is the cache')
clock += 6 * 60_000
await admin.slackView(msg.id)
assert.equal(replies(), before + 1, 'messages are kept five minutes')
assert.ok((await admin.integrations()).slackCache.entries > 0)
await admin.clearSlackCache()
assert.equal((await admin.integrations()).slackCache.entries, 0)

// A channel over a range: by #name; its threads open in place.
const [chan] = await engine.addItems(task, [{ type: 'slack_channel', params: { channel: '#eng', oldest: '1700000000.000000', latest: '1700000300.000000' } }])
const chView = await admin.slackView(chan)
assert.deepEqual(chView.messages.map((m) => m.ts), ['1700000000.000100', '1700000100.000200', '1700000200.000500'], 'replies are left out')
assert.deepEqual((await admin.slackView(chan, '1700000100.000200')).messages.map((m) => m.text), ['Thanks!', '*np*'])
const [nowhere] = await engine.addItems(task, [{ type: 'slack_channel', params: { channel: '#nowhere', oldest: '1700000000' } }])
await assert.rejects(admin.slackView(nowhere), /No channel #nowhere/)

// The actions.
const around = (await engine.callAction('slack_messages_around', { link, before: 1, after: 1 }, ctx)) as { text: string }[]
assert.deepEqual(around.map((m) => m.text.slice(0, 6)), ['Mornin', '**Depl', 'Lunch?'])
const inThread = (await engine.callAction('slack_messages_around', { channel: 'C9', ts: '1700000150.000300', thread_ts: '1700000100.000200', before: 0, after: 5 }, ctx)) as { text: string }[]
assert.deepEqual(inThread.map((m) => m.text), ['Thanks!', '*np*'])
const ranged = (await engine.callAction('slack_messages', { after: '1700000140', before: '1700000170' }, ctx)) as { author: string }[]
assert.deepEqual(ranged.map((m) => m.author), ['Alex', 'Sam'])
assert.deepEqual(((await engine.callAction('slack_channels', { query: '#eng' }, ctx)) as { id: string }[]).map((c) => c.id), ['C9'])
// Every conversation, for the Assignments page: named, linked, opened as a Slack channel item by its link.
const convos = await slackConversations(engine)
assert.deepEqual(convos.map((c) => [c.label, c.kind]), [['eng', 'channel'], ['general', 'channel']])
assert.equal(convos[0].link, 'https://acme.slack.com/archives/C9')
await engine.setInferredType(convos[0].link)
assert.equal(engine.info(convos[0].link)!.type, 'slack_channel')

// Slack's one write is slack_post (unsafe): to internal channels only, every message marked [Bot].
assert.deepEqual(engine.actions.filter((x) => x.name.startsWith('slack_') && x.unsafe).map((x) => x.name), ['slack_post'])
await assert.rejects(slackCall(engine, undefined, 'chat.postMessage', { channel: 'C9', text: 'x' }), /read only/)
await assert.rejects(slackCall(engine, undefined, 'chat.delete', { channel: 'C9', ts: '1' }, true), /read only/)
const posts = () => slackCalls.filter((c) => c.method === 'chat.postMessage')
const posted = (await engine.callAction('slack_post', { channel: '#eng', text: 'Deployed *v2*' }, ctx)) as { channel: string; ts: string; link: string }
assert.deepEqual(posts().map((c) => [c.body.channel, c.body.text]), [['C9', '[Bot] Deployed *v2*']])
assert.equal(posted.link, 'https://acme.slack.com/archives/C9/p1001')
await engine.callAction('slack_post', { channel: 'C9', text: 'and in the thread', thread_ts: '1700000100.000200' }, ctx)
assert.equal(posts()[1].body.thread_ts, '1700000100.000200')
await assert.rejects(engine.callAction('slack_post', { channel: 'C7', text: 'hi' }, ctx), /another organisation/)
await assert.rejects(engine.callAction('slack_post', { channel: 'C8', text: 'hi' }, ctx), /another organisation/)
await assert.rejects(engine.callAction('slack_post', { channel: 'D1', text: 'hi' }, ctx), /DM/)
assert.equal(posts().length, 2, 'nothing posted to a shared channel or a DM')

// A dropped network is tried again; if it stays down, the error says why.
offline = 1
assert.equal((await slackCall(engine, undefined, 'auth.test', {})).ok, true)
offline = 3
await assert.rejects(slackCall(engine, undefined, 'auth.test', {}), /couldn't reach Slack \(EAI_AGAIN\)/)

// What is new after a message: its thread's replies, and what came after it in the channel, marked mine or not.
type New = { replies: { text: string; from_me: boolean }[]; after: { text: string }[]; others: number; newest: string }
const got = (await engine.callAction('slack_replies', { link }, ctx)) as New
assert.deepEqual(got.replies.map((m) => [m.text, m.from_me]), [['Thanks!', true], ['*np*', false]])
assert.deepEqual(got.after.map((m) => m.text), ['Lunch?'])
assert.equal(got.others, 1)
const later = (await engine.callAction('slack_replies', { link, since: got.newest }, ctx)) as New
assert.deepEqual([later.replies.length, later.after.length], [0, 0], 'nothing newer than newest')
const fromReply = (await engine.callAction('slack_replies', { channel: 'C9', ts: '1700000150.000300', thread_ts: '1700000100.000200' }, ctx)) as New
assert.deepEqual([fromReply.replies.map((m) => m.text), fromReply.after], [['*np*'], []], 'a reply looks in its thread only')

// A "Slack wait" script, as one would be made in the app: given a topic with a message ("[id]() <link>"), it keeps the
// topic until something new appears after that message, then says what and hands it back. Its state is on the topic.
const SLACK_WAIT = `const out = { messages: [], assign: [] }
for (const t of context.topics) {
  const v = (await tools.get_item({ item_id: t.id })).values
  let w = v.slackWait
  if (!w) {
    const m = (await mentions(t.id))[0]
    w = { link: m.text.trim(), by: m.by }
  }
  const msg = await tools.slack_message({ link: w.link })
  const top = !msg.message.thread_ts || msg.message.thread_ts === msg.message.ts
  const thread = await tools.slack_thread({ channel: msg.channel, ts: msg.message.thread_ts ?? msg.message.ts })
  const channel = top ? await tools.slack_channel_history({ channel: msg.channel, oldest: msg.message.ts, limit: 50 }) : []
  const newest = (xs) => xs.reduce((a, x) => (Number(x.ts) > Number(a) ? x.ts : a), msg.message.ts)
  if (!w.since) {
    await tools.set_value({ item_id: t.id, key: 'slackWait', value: { ...w, since: { thread: newest(thread), channel: newest(channel) } } })
    continue
  }
  const newer = [...thread.filter((x) => Number(x.ts) > Number(w.since.thread)), ...channel.filter((x) => Number(x.ts) > Number(w.since.channel))]
  if (!newer.length) continue
  await tools.set_value({ item_id: t.id, key: 'slackWait', value: null })
  out.messages.push({ item: t.id, text: 'New on Slack, in ' + msg.channel_name + ':\\n\\n' + newer.map((x) => '**' + x.author + '**: ' + x.text).join('\\n\\n') })
  out.assign.push({ item: t.id, to: [w.by] })
}
return out`
{
  await admin.clearSlackCache()
  const [w] = await engine.addItems(null, [{ type: 'script', params: { name: 'Slack wait', source: SLACK_WAIT, cycle_minutes: 5 } }])
  const waiting = (await engine.create('Waiting on Sam'))!
  await engine.send(waiting, 'note', `[${w}]() ${link}`)
  assert.deepEqual(engine.get(waiting)!.assignees, [w], 'handed to it')
  clock += 60_000
  await engine.checkDue()
  await engine.idle()
  assert.ok(!!engine.info(w)!.owner, String(engine.info(w)!.data?.error ?? ''))
  assert.ok((engine.info(waiting)!.params.slackWait as { since?: unknown }).since, 'its state is on the topic')
  // Something new in the thread.
  eng.push({ ts: '1700000170.000600', user: 'USAM', text: 'Any news?', thread_ts: '1700000100.000200' })
  await admin.clearSlackCache()
  clock += 5 * 60_000
  await engine.checkDue()
  await engine.idle()
  assert.deepEqual(engine.get(waiting)!.assignees, ['alex'], String(engine.info(w)!.data?.error ?? ''))
  assert.match(String(engine.children(waiting).filter((e) => e.type === 'topic').at(-1)!.params.text), /New on Slack, in #eng:\n\n\*\*Sam\*\*: Any news\?/)
}

// A message's files, downloaded for a bot to read; without files:read, Slack answers a web page and that is said.
{
  const { readFileSync } = await import('node:fs')
  const lunch = eng.find((m) => m.ts === '1700000200.000500')! as Record<string, unknown>
  lunch.files = [
    { id: 'F1', name: 'bug shot.png', mimetype: 'image/png', size: 4, url_private: 'https://files.slack.com/files-pri/T1-F1/bug.png' },
    { id: 'F2', name: 'x.gif', mimetype: 'image/gif', size: 4, url_private: 'https://files.slack.com/files-pri/T1-F2/noscope.gif' },
  ]
  await admin.clearSlackCache()
  const run = engine.actions.find((a) => a.name === 'slack_files')!
  const got = (await run.run({ channel: 'C9', ts: '1700000200.000500' }, ctx)) as { name: string; path?: string; error?: string }[]
  assert.equal(got[0].path, '/tmp/slack-files/1700000200.000500-F1-bug_shot.png')
  assert.equal(readFileSync(got[0].path!, 'utf8'), 'PNG!')
  assert.match(got[1].error!, /files:read/)
  delete lunch.files
}

// A forwarded message (and a linked one, its text only in blocks) is read with the message it is in, and its files too.
{
  const lunch = eng.find((m) => m.ts === '1700000200.000500')! as Record<string, unknown>
  lunch.attachments = [
    {
      is_share: true, author_id: 'USAM', text: 'Can <@UME> look at this?', from_url: 'https://acme.slack.com/archives/C1/p1690000000000100',
      files: [{ id: 'F3', name: 'fwd.png', mimetype: 'image/png', size: 4, url_private: 'https://files.slack.com/files-pri/T1-F3/fwd.png' }],
    },
    { is_msg_unfurl: true, author_name: 'Dana', from_url: 'https://acme.slack.com/archives/C1/p1690000000000200', message_blocks: [{ message: { blocks: [{ type: 'rich_text', elements: [{ type: 'rich_text_section', elements: [{ type: 'text', text: 'Only in ' }, { type: 'text', text: 'blocks' }] }] }] } }] },
  ]
  await admin.clearSlackCache()
  const read = engine.actions.find((a) => a.name === 'slack_message')!
  const got = (await read.run({ channel: 'C9', ts: '1700000200.000500' }, ctx)) as { message: { shared?: { author?: string; text: string; files?: string[]; link?: string }[] } }
  assert.deepEqual(got.message.shared, [
    { author: 'Sam', text: 'Can @Alex look at this?', files: ['fwd.png'], link: 'https://acme.slack.com/archives/C1/p1690000000000100' },
    { author: 'Dana', text: 'Only in blocks', link: 'https://acme.slack.com/archives/C1/p1690000000000200' },
  ])
  const files = (await engine.actions.find((a) => a.name === 'slack_files')!.run({ channel: 'C9', ts: '1700000200.000500' }, ctx)) as { name: string; path?: string }[]
  assert.equal(files[0].name, 'fwd.png', "a forwarded message's file is downloaded")
  delete lunch.attachments
  await admin.clearSlackCache()
}

// A video is cut into stills for a bot to Read (when ffmpeg is here).
{
  const { execFileSync } = await import('node:child_process')
  const { mkdtempSync, existsSync } = await import('node:fs')
  const { tmpdir } = await import('node:os')
  const { join: j } = await import('node:path')
  const { videoFrames } = await import('../src/engine/slack')
  let ffmpeg = true
  try {
    execFileSync('ffmpeg', ['-version'], { stdio: 'ignore' })
  } catch {
    ffmpeg = false
  }
  if (ffmpeg) {
    const video = j(mkdtempSync(j(tmpdir(), 'frames-')), 'clip.mp4')
    execFileSync('ffmpeg', ['-v', 'error', '-f', 'lavfi', '-i', 'testsrc=duration=6:size=320x240:rate=10', '-pix_fmt', 'yuv420p', video])
    const { frames, duration } = await videoFrames(video)
    assert.equal(Math.round(duration), 6)
    assert.equal(frames.length, 3, 'one every two seconds')
    assert.ok(frames.every((f) => existsSync(f.path)))
    assert.deepEqual(frames.map((f) => f.at), [1, 3, 5])
  }
}

await stopEgdbStores()
console.log('slack: ok')
