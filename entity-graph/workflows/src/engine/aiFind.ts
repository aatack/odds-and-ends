// Find with AI: what is typed in a finder, handed to a one-off `claude -p` that reads the app through its MCP server
// and calls `add_results` with the ids of the items it finds. Nothing is kept: the finds going are in memory only,
// the session isn't saved, and the run has no folder, built-in tools or writing tools of its own.
//
// Kept apart on purpose, to take out in one go: this file, the `find-` scope in mcp.ts, `aiFind`/`aiFound` in
// api.ts and types.ts, and renderer/src/aiFind.ts with its use in ItemsList.tsx. `npx tsx test/smoke-aifind.mts` does
// one real find (AIFIND_DEBUG=1 prints the run's stream).

import { spawn, type ChildProcess } from 'node:child_process'
import { tmpdir } from 'node:os'
import { randomUUID } from 'node:crypto'
import { z } from 'zod'
import type { McpServer } from '@modelcontextprotocol/sdk/server/mcp.js'

/** The app's tools a find may call: those that only read. */
export const FIND_TOOLS = new Set([
  'paradigm', 'item_types', 'list_items', 'items_waiting_on', 'next_for_human', 'list_people', 'list_bots', 'get_item',
  'get_children', 'edit_log', 'activity_log',
  // Slack, GitHub and the calendar, reading only: what they find goes in by its link.
  'slack_search', 'slack_messages', 'slack_message', 'slack_thread', 'slack_replies', 'slack_channels', 'slack_channel_history',
  'github_pr_list', 'github_pr_view', 'github_issue_list', 'github_issue_view', 'calendar_events', 'calendar_event',
])

const LIMIT_MS = 5 * 60_000
const KEEP_MS = 60 * 60_000

interface Find {
  ids: string[]
  done: boolean
  error: string | null
  at: number
  child: ChildProcess | null
}

const finds = new Map<string, Find>()

/** Whether a find is going, for the MCP server's scope. */
export const isFind = (id: string): boolean => !!finds.get(id) && !finds.get(id)!.done

/** The tool a find adds what it found with. */
export function registerFindTool(server: McpServer, id: string): void {
  server.registerTool(
    'add_results',
    {
      description: 'Adds items to what the person sees as found, by id: call it as soon as you find any, and again for more.',
      inputSchema: { item_ids: z.array(z.string()) },
    },
    (async ({ item_ids }: { item_ids: string[] }) => {
      const find = finds.get(id)
      if (!find) return { content: [{ type: 'text' as const, text: 'This find has ended.' }], isError: true }
      for (const i of item_ids) if (!find.ids.includes(i)) find.ids.push(i)
      return { content: [{ type: 'text' as const, text: `Added; ${find.ids.length} found so far.` }] }
    }) as never,
  )
}

/** Starts a find for `text`, as `me`; answers its id, to ask `found` with. */
export function startFind(text: string, me: string, mcpUrl: (id: string) => string): string {
  const now = Date.now()
  for (const [k, f] of finds) if (now - f.at > KEEP_MS) finds.delete(k)
  const id = `find-${randomUUID()}`
  const find: Find = { ids: [], done: false, error: null, at: now, child: null }
  finds.set(id, find)
  const prompt =
    `You are finding items in a workflow app for its user @${me}. It is ${new Date(now).toString()}.\n\n` +
    `They typed into the app's search box:\n\n${text}\n\n` +
    'Find the items they mean with the "workflows" tools (list_items, get_item, get_children, edit_log and activity_log ' +
    'are the most useful; edit_log takes a time range in ms). Call add_results with the ids of each match as soon as you ' +
    'find it, best matches first. Stop once you are confident you have them; say nothing else.\n\n' +
    'A Slack message, a GitHub pull request or a web page is an item whose id is its URL, so add_results takes its link ' +
    '(a Slack message link, a PR URL, any URL) as an id, even if it is only mentioned in some text or found through the ' +
    'Slack or GitHub tools and was never added to the app: it shows as that message, pull request or page.'
  const mcp = JSON.stringify({ mcpServers: { workflows: { type: 'http', url: mcpUrl(id) } } })
  const child = spawn(
    'claude',
    ['-p', prompt, '--model', 'opus', '--tools', '', '--mcp-config', mcp, '--strict-mcp-config',
      '--allowedTools', 'mcp__workflows', '--permission-mode', 'dontAsk', '--no-session-persistence', ...(process.env.AIFIND_DEBUG ? ['--output-format', 'stream-json', '--verbose'] : [])],
    { cwd: tmpdir(), stdio: ['ignore', process.env.AIFIND_DEBUG ? 'inherit' : 'ignore', 'pipe'], env: Object.fromEntries(Object.entries(process.env).filter(([k]) => k !== 'DEEPGRAM_API_KEY')) },
  )
  find.child = child
  let stderr = ''
  child.stderr!.setEncoding('utf8').on('data', (c: string) => (stderr += c))
  const timer = setTimeout(() => child.kill(), LIMIT_MS)
  const end = (error: string | null) => {
    clearTimeout(timer)
    find.done = true
    find.child = null
    find.error ??= error
  }
  child.on('error', (e) => end(e.message))
  child.on('close', (code) => end(code ? stderr.trim().slice(-500) || `claude exited with ${code}` : null))
  return id
}

/** What a find has found so far, and whether it has ended. */
export function found(id: string): { ids: string[]; done: boolean; error: string | null } {
  const f = finds.get(id)
  if (!f) return { ids: [], done: true, error: 'No such find.' }
  return { ids: [...f.ids], done: f.done, error: f.error }
}

/** Stops a find. */
export function stopFind(id: string): void {
  finds.get(id)?.child?.kill()
}
