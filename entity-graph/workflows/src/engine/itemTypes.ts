// The item types. What each takes and resolves with is the contract
// docs/items.md sets out; keep the two in step.

import { z } from 'zod'
import type { ItemType } from './integrations'
import { KINDS } from '../shared/kinds'
import { slackChannelParams, slackMessageParams } from './slack'


/** What a topic's first items (and an older build's task's `items`) look like. */
const firstItems = z.array(z.object({ type: z.string(), params: z.record(z.unknown()), ref: z.string().optional() }))

export const TOPIC_DOC =
  'A topic: what is said, a thing to be done, or a note in a tree; one type for all of them. `text` is what it says (its first line is ' +
  'its name). It is a task while someone owns it (who is to see it through); its `assignees` are who has it (who is ' +
  'to action it now); dropping it takes both off. `open` only makes it a checkbox in a tree of notes (true unticked, false ticked): open ' +
  'notes mark what still needs working on. ' +
  'It holds two lists: its comments (its chat: what is said in it, in order) and its notes (a tree of topics); `display` says which its ' +
  'view shows. What you add in a topic goes in its comments. Pinned items show beside it. Its owner is who it goes back to: given to ' +
  "someone (as it is made, or later), a topic nobody owned is owned by whoever gave it (a bot's: its owner). To split work off, add a " +
  'topic with its first comments in `comments` and who has it in `assignees`. The old types `task` (title, items) and `note` (text) are taken as topics.'

export const topic: ItemType = {
  type: 'topic',
  description: TOPIC_DOC,
  params: {
    text: z.string().optional().describe('What it says; its first line is its name.'),
    open: z.boolean().optional().describe('A checkbox in a tree of notes: true unticked, false ticked; left out, none. Nothing else.'),
    section: z.boolean().optional().describe('A heading, in a tree of notes.'),
    display: z.string().optional().describe('Which view it opens on: comments (a chat; the default), notes (a tree), split, focus, assignments or pins.'),
    comments: firstItems.optional().describe('Comments to put in it as it is made. Not kept in its values.'),
    notes: firstItems.optional().describe('Notes to put in it as it is made. Not kept in its values.'),
    key: z.string().optional().describe('Identifies it, so that it is added only once.'),
    detached: z.boolean().optional().describe('Put it in no topic, rather than the one it is added in: for work unrelated to it.'),
    assignees: z
      .array(z.string())
      .optional()
      .describe('Who has it from the start: people by username, bots by name or id. Not kept in its values: they are links.'),
  },
  data: '—',
  ...KINDS.topic,
}

/**
 * An older build's types, as what is added today: a task is a topic with `open: true` (its title its text, its items its
 * comments; a task today only if given `assignees`),
 * a note a topic. Answers the spec as it is, for any other type.
 */
export function asTopic(s: { type: string; params: Record<string, unknown> }): { type: string; params: Record<string, unknown> } {
  if (s.type === 'task') {
    const { title, items, events, ...rest } = s.params ?? {}
    return { type: 'topic', params: { text: rest.text ?? title, open: rest.open ?? true, ...rest, ...((items ?? events) ? { comments: items ?? events } : {}) } }
  }
  if (s.type === 'note') return { type: 'topic', params: s.params ?? {} }
  return s
}

/** What a script's run may return; null (or nothing) is `{}`. */
export const scriptResult = z
  .object({
    messages: z.array(z.object({ item: z.string().optional(), text: z.string() })).optional(),
    assign: z.array(z.object({ item: z.string(), to: z.array(z.string()) })).optional(),
  })
  .nullable()

export const SCRIPT_DOC =
  'A script: a bot without a model, running JavaScript. Use one for repetitive work that needs no LLM: a snooze, watching a PR ' +
  'or a thread, a weekly chore; or an action a person runs on an item from its right pane. It costs nothing to run.\n' +
  '- `source` is the body of an async function of three arguments: `tools`, `item` and `focus`; it may await and return. ' +
  'tools.<name>(args) calls any MCP tool. item is the item it is run on, and focus the ' +
  'item on screen when a person ran it (else null); each is { id, type, title, values, owner, assignees, parentId }, or null. ' +
  'Also in scope: mentions(topicId, who = itself), the comments in a topic that mention it, newest first, each { id, by, at, text } ' +
  '(text: what follows the mention); refs(itemId, type?), the items in an item; and context (the script\'s id, name and values, ' +
  'now, trigger: "wake" or "press", and runs; its older `topics` is [item] as { id, title }: use item).\n' +
  '- It returns (all optional): { messages: [{ item, text }] (item: where it sits, if left out), assign: [{ item, to: [who] }] }. ' +
  'A run that throws says so where it sits; it runs again regardless.\n' +
  '- It keeps nothing of its own between runs: what it must remember about an item (when to wake it, who gave it, what it last ' +
  'saw) it sets on that item, with tools.set_value({ item_id: item.id, key, value }) under a key named for the script (a snooze\'s ' +
  '`sleepUntil`), reads back from item.values next run, and clears (value: null) when done. It does not return state.\n' +
  '- Who runs it, and on what: every minute, the app walks from the person signed in along owns links, through bots they own (and ' +
  'bots those own, and so on), to the scripts there; each is run on the first item assigned to it (the longest held first) that it ' +
  'has not run on in its last cycle_minutes (30), or that was assigned to it again or changed by someone else since. The app keeps what each has run on: a ' +
  'script need not. A script nobody reaches so only runs when pressed. Give it topics as you would a bot (assign it, or @ it).\n' +
  '- Pressed: a script\'s card has a play button wherever it shows (in a chat, pinned to a topic), which runs it on the item it is in ' +
  'with the item on screen as focus. A script owned by an item type (set_owner with the type\'s name: "topic", "bot"…) shows as a ' +
  'card in the right pane of every item of that type, under its actions; pressing it runs it on that item.\n' +
  '- Make it on its own (add_items with no item_id), in a topic (it shows in the chat), or pinned to one. Try it first with ' +
  'run_script (item_id, focus_id, script_id), which runs it as it will run.\n' +
  '- More, with what the tools answer and a whole worked example: paradigm with page: scripts.'

export const script: ItemType = {
  type: 'script',
  description: SCRIPT_DOC,
  params: {
    name: z.string().optional().describe('What it is called: assign to it or @ it by this.'),
    source: z.string().optional().describe('The body of an async function of tools, item and focus: see the description.'),
    description: z.string().optional().describe('What it does, in a line.'),
    cycle_minutes: z.number().min(0).optional().describe('How long before it runs on a topic again that it still holds: 30 if left out.'),
  },
  data: 'none: it runs till a person cancels it (older scripts may have { result, runs, logs } or { error }, from when they could end)',
  ...KINDS.script,
}

export const bot: ItemType = {
  type: 'bot',
  description:
    'A bot: a name, instructions, and how it runs. It sits in no item, and runs while someone owns it (dropping it takes its owner off). ' +
    'Items are assigned to it (the assign action). Every minute, it is run on the first item assigned to it (the longest held first) ' +
    'that it has not run on in the last cycle_minutes (30), or that was assigned to it again or changed by someone else since: one item a run.',
  params: {
    name: z.string().optional().describe('What it is called: people @ it by this name.'),
    instructions: z.string().optional().describe('What it is for and how it works: given with every run.'),
    provider: z.string().optional().describe("Who runs it: 'claude' (the default)."),
    model: z.string().optional().describe('The model, as the provider names it (opus, sonnet, haiku or a full id): opus if left out.'),
    cycle_minutes: z.number().min(0).optional().describe('How long before it runs on an item again that it still holds: 30 if left out.'),
    folder: z.string().optional().describe('Its working folder; its own, under the app\'s, if left out.'),
    session_id: z.string().optional().describe("Its Claude session, set by the app once it first runs. Don't set it."),
  },
  data: 'none',
  ...KINDS.bot,
}

export const user: ItemType = {
  type: 'user',
  description:
    'A person who uses the app: its id is their username, which they sign in with. It sits in no item, and is never owned. ' +
    'Items are assigned to people as to bots.',
  params: {
    username: z.string().optional().describe('Their username: the id of this item.'),
    name: z.string().optional().describe('What they are called, if not their username.'),
  },
  data: 'none',
  ...KINDS.user,
}


export const githubPr: ItemType = {
  type: 'github_pr',
  description:
    'A GitHub pull request, pulled in: a PR link in a note becomes one (its id is the URL), so [url]() refers to it. Its focus is the ' +
    'page itself; github_pr_view reads its state, checks and comments.',
  params: {
    url: z.string().optional().describe("A pull request's address: https://github.com/owner/repo/pull/n"),
    repo: z.string().optional().describe('owner/repo, from the URL if left out.'),
    number: z.number().optional().describe('Its number, from the URL if left out.'),
    title: z.string().optional().describe('Its title, if known.'),
  },
  data: '—',
  ...KINDS.github_pr,
}

export const link: ItemType = {
  type: 'link',
  description:
    "A web page, pulled into the task: a URL in a note becomes one (its id is the URL), so [url]() refers to it. Made by hand, " +
    'give it the url and, if you like, a title.',
  params: { url: z.string().optional().describe('Its address: a web page (http(s)://…) shows in the app; any other opens outside it.'), title: z.string().optional().describe('What it is, in a line; the URL if left out.') },
  data: '—',
  ...KINDS.link,
}




export const slackMessage: ItemType = {
  type: 'slack_message',
  description:
    'A Slack message, pulled into the task: from its link (or its channel and ts). The chat shows who said it and what, read from Slack as it ' +
    "is shown; its view shows the thread it is in. A Slack link in a person's note is pulled in this way by itself.",
  params: slackMessageParams,
  data: '—',
  ...KINDS.slack_message,
}

export const slackChannel: ItemType = {
  type: 'slack_channel',
  description: 'A Slack channel over a range of time, pulled into the task: its view shows the messages, with their threads.',
  params: slackChannelParams,
  data: '—',
  ...KINDS.slack_channel,
}

export const file: ItemType = {
  type: 'file',
  description:
    'A file, shown in the chat: an image inline, anything else as its name; its view shows it whole (an image to zoom, text, a PDF, Word ' +
    'document or Typst file as it looks). Give the absolute path of a file on this machine: it refers to that file as it is when looked at (and a person ' +
    'may edit it, if it is text). With copy: true a copy is kept with the app instead, which lasts whatever happens to the file.',
  params: {
    path: z.string().optional().describe('The absolute path of a file on this machine.'),
    copy: z.boolean().optional().describe('Keep a copy now, rather than referring to the file. Not kept in its values.'),
    name: z.string().optional().describe("What it is called; the file's name if left out."),
    title: z.string().optional().describe('A line to show with it.'),
    hash: z.string().optional().describe('Set by the app: the kept copy, by its sha256.'),
    size: z.number().optional().describe('Set by the app: a kept copy\'s size, in bytes.'),
    mime: z.string().optional().describe("Set by the app, from its name: the file's type."),
  },
  data: '—',
  ...KINDS.file,
}

export const computer: ItemType = {
  type: 'computer',
  description:
    'A computer: a desktop in the cloud that a bot drives by screenshot, mouse and keyboard (the computer_ tools). Made by ' +
    'computer_start, whose answer is its id: the provider\'s id for it. Its view shows its screen live, and whether it is running, ' +
    'paused or stopped, read from the provider. It pauses itself 30 minutes after it starts or resumes, and is kept paused 7 days, then deleted.',
  params: {
    name: z.string().optional().describe('What it is for.'),
    provider: z.string().optional().describe('Set by the app: who runs it (e2b).'),
    template: z.string().optional().describe('Set by the app: the image it started from, if not the default.'),
    stream_url: z.string().optional().describe('Set by the app: the address of its live screen.'),
  },
  data: '—',
  ...KINDS.computer,
}

export const WIDGET_DOC =
  'A widget: content drawn live by its own code, each time it is shown. In a chat it shows as its card; opened, it fills the ' +
  'view; inline (as [id]()) it is only its name.\n' +
  '- `source` is the body of an async function, run in the same sandbox as a script\'s, as the person looking at it. In scope: ' +
  '`queries`, its own queries, called as `await queries.<key>(args)` (nothing else: no `tools`); `card`, true when it is drawn in ' +
  'a chat (keep it small) and false when it fills the view; `item`, the widget itself; and `focus`, the item whose chat it is drawn ' +
  'in (null on its own). Each is { id, type, title, values, owner, assignees, parentId }. It returns what to draw:\n' +
  '  - a string: markdown (GFM: tables, lists, code, [id]() as an item\'s pill);\n' +
  '  - { markdown }: the same;\n' +
  '  - { html }: an HTML document (or a fragment), in a sandboxed frame. It may have <style> and inline <script>, but it fetches ' +
  'nothing: no network, no other origin, images only as data: URLs. Its scripts reach the app only by `await yawn.query(key, args)` ' +
  'and `await yawn.tool(key, args)`, which run that query or tool and resolve to what it returned (or reject with its error). ' +
  '`yawn.card` says where it is drawn; `--yawn-fg`, `--yawn-muted`, `--yawn-bg`, `--yawn-border`, `--yawn-accent` and ' +
  '`--yawn-font` are the app\'s colours and font, and the body uses them unless it says otherwise. In a chat the frame is as tall as ' +
  'its content;\n' +
  '  - anything else: shown as JSON.\n' +
  '  A source that throws shows its error. A refresh button draws it again, and so does any change to its values.\n' +
  '- `queries` and `tools` map a key to a body of their own, written as a script\'s source: `tools.<name>(args)` calls any MCP ' +
  'tool, `args` is what it was called with and `item` the widget; what it returns (JSON) is the answer. Queries are for reading: ' +
  'they run every time it is drawn, so they should change nothing. Tools are for acting, and only its HTML may call them ' +
  '(from a button, say); never on drawing. These two maps are all a widget can reach.\n' +
  '- Example: { name: "My open PRs", queries: { prs: "return tools.github_pr_list({ repo: args.repo })" }, source: ' +
  '"const prs = await queries.prs({ repo: \'o/r\' })\\nreturn card ? `${prs.length} open` : prs.map(p => `- ${p.title}`).join(\'\\\\n\')" }.'

export const widget: ItemType = {
  type: 'widget',
  description: WIDGET_DOC,
  params: {
    name: z.string().describe('What it is called: all its pill shows.'),
    source: z.string().describe('The body of an async function of queries, card, item and focus, returning markdown (a string, or { markdown }) or { html }: see the description.'),
    queries: z.record(z.string()).optional().describe('Key to a script body that reads (tools, args, item in scope) and returns JSON. Callable from source and from its HTML (yawn.query).'),
    tools: z.record(z.string()).optional().describe('Key to a script body that acts (tools, args, item in scope). Callable only from its HTML (yawn.tool), never while drawing.'),
  },
  data: '—',
  ...KINDS.widget,
}

export const ITEM_TYPES: ItemType[] = [topic, script, link, githubPr, file, slackMessage, slackChannel, bot, user, computer, widget]
