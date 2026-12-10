import { Bot } from 'lucide-react'
import { Avatar } from './avatars'
import { useState } from 'react'
import { useEgdb } from 'egdb-client/react'
import type { Agent } from '../../shared/types'
import { minutes } from './Chat'
import { useNow } from './time'
import { Form } from './forms'
import { uuid } from './state/cache'
import { botOps, type BotDraft } from './state/ops'

type Act = (fn: () => Promise<unknown>) => Promise<void>

/** A bot's settings, as the bots page edits them (written as ops: `botOps`). */
export type { BotDraft } from './state/ops'

/** All a bot's settings, on its own page. */
export const BOT_FORM = {
  type: 'object',
  properties: {
    name: { type: 'string', title: 'Name', description: 'People @ it by this: letters, digits, dots, dashes and underscores.' },
    instructions: {
      type: 'string',
      title: 'Instructions',
      'x-multiline': true,
      description: 'What it is for and how it works: its system prompt, after the app’s own.',
    },
    model: { type: 'string', title: 'Model', description: 'opus, sonnet, haiku, or a full model id.' },
    cycleMinutes: {
      type: 'number',
      title: 'Cycle (minutes)',
      description: 'How often it wakes while it has tasks, news or not (15 by default; 0, never).',
    },
    folder: { type: 'string', title: 'Folder', description: 'Where it works: a folder of its own beside the source, unless you give another.' },
    provider: { type: 'string', title: 'Provider', enum: ['claude'], description: 'Who runs it.' },
  },
  required: ['name'],
}

/** What a new bot needs: a name, and what it is for. The rest has defaults, shown (and changed) on its page. */
const NEW_BOT_FORM = {
  type: 'object',
  properties: { name: BOT_FORM.properties.name, instructions: BOT_FORM.properties.instructions },
  required: ['name'],
}

export const NEW_BOT: BotDraft = { name: '', instructions: '', provider: 'claude', model: 'opus' }

/** Where a bot is: running, due to wake (and when), or idle; and how much it has. */
export function botStatus(b: Agent, now = Date.now()): string {
  const has = b.assigned.length ? `${b.assigned.length} task${b.assigned.length === 1 ? '' : 's'}` : 'nothing'
  if (b.runId) return `working · has ${has}`
  if (b.offlineUntil && b.offlineUntil > now) return `offline, checking again at ${new Date(b.offlineUntil).toLocaleTimeString()} · has ${has}`
  if (b.pausedUntil) return `waiting out a usage limit, till ${new Date(b.pausedUntil).toLocaleTimeString([], { hour: '2-digit', minute: '2-digit' })} · has ${has}`
  if (b.wakesAt !== null) return b.wakesAt <= now ? `waking · has ${has}` : `wakes in ${minutes(b.wakesAt - now)} · has ${has}`
  return `idle · has ${has}`
}

/**
 * The bots: each a name to @, its own instructions, model and debounce, and the
 * tasks it has. Each opens as its own page; a new one is made below.
 */
/** `mobile`: one column, each bot's row on two lines. */
export function BotsPage({ bots, act, onOpen, mobile = false }: { bots: Agent[]; act: Act; onOpen: (id: string) => void; mobile?: boolean }) {
  const [draft, setDraft] = useState<BotDraft>(NEW_BOT)
  const egdb = useEgdb()
  // When each wakes counts down by the second.
  const now = useNow()
  const add = () =>
    act(async () => {
      const id = uuid()
      await egdb.write(botOps(id, draft, null))
      setDraft(NEW_BOT)
      onOpen(id)
    })
  return (
    <div className={`page bots-page ${mobile ? 'mobile' : ''}`}>
      <section className="card">
        <div className="list">
          {bots.map((b) => (
            <div key={b.id} className="row" onClick={() => onOpen(b.id)}>
              <Avatar id={b.id} bot name={b.name} />
              <span className="row-title">{b.name}</span>
              <span className="muted row-status">
                {b.model || 'default model'}
              </span>
              <span className="muted">{botStatus(b, now)}</span>
            </div>
          ))}
          {!bots.length && <p className="muted">No bots yet.</p>}
        </div>
      </section>
      <section className="card add">
        <h2>New bot</h2>
        <Form schema={NEW_BOT_FORM} value={draft} setValue={(v) => setDraft({ ...draft, ...(v as BotDraft) })} />
        <p className="muted">It runs on opus, waits a minute after anything happens to it, and works in a folder of its own: change those on its page.</p>
        <button data-ui className="primary" disabled={!draft.name.trim()} onClick={() => void add()}>
          Create
        </button>
      </section>
    </div>
  )
}
