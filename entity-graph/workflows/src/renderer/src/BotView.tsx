import { ChevronDown, ChevronRight } from 'lucide-react'
import { useState } from 'react'
import { useEgdb } from 'egdb-client/react'
import type { Agent, Item, Overview } from '../../shared/types'
import { Avatar } from './avatars'
import { ItemIcon } from './icons'
import { Markdown } from './components/ui/Markdown'
import { useFinderItems } from './state/items'
import { Elapsed } from './time'
import { minutes, time } from './Chat'
import { useNow } from './time'
import { BOT_FORM, botStatus, type BotDraft } from './BotsPage'
import { Form } from './forms'
import { api } from './useWorkflows'
import { botOps } from './state/ops'

type Act = (fn: () => Promise<unknown>) => Promise<void>

const draftOf = (b: Agent): BotDraft => ({
  name: b.name,
  instructions: b.instructions,
  provider: b.provider,
  model: b.model,
  cycleMinutes: b.cycleMinutes,
  folder: b.folder,
})

/** How its last run went, in a line. */
function lastRun(b: Agent): string {
  const r = b.lastRun
  if (!r) return 'Has not run yet'
  if (r.endedAt === null) return `Running since ${time(r.startedAt)}`
  return [
    `Last ran ${time(r.startedAt)} for ${minutes(r.endedAt - r.startedAt)}`,
    r.costUsd !== null ? `$${r.costUsd.toFixed(2)}` : null,
    r.error ? `failed: ${r.error}` : null,
  ]
    .filter(Boolean)
    .join(' · ')
}

/**
 * A bot's focus: its avatar, name and state (when it wakes, its last run, Wake now), its instructions (Settings below
 * them, folded away till wanted: saving wakes it; Delete is in there too), then two columns: what is assigned to it,
 * and what it recently was. Apart from its inbox (Inbox in the view menu), which is the finder's sections.
 */
export function BotView({ bot, act, overview, onOpen, mobile = false }: { bot: Agent | null; act: Act; overview: Overview; onOpen: (id: string) => void; mobile?: boolean }) {
  const [draft, setDraft] = useState<BotDraft | null>(bot && draftOf(bot))
  const [open, setOpen] = useState(false)
  const egdb = useEgdb()
  // The countdown to its next wake moves on by the second.
  const now = useNow()
  const { unassigned } = useFinderItems(bot ? [bot.id] : [], overview.me.id, overview, !!bot)
  if (!bot || !draft) return <p className="muted">This bot was deleted.</p>
  const changed = JSON.stringify(draft) !== JSON.stringify(draftOf(bot))
  const assigned = overview.items.filter((i) => i.assignees.includes(bot.id))
  return (
    <div className={`bot-focus ${mobile ? 'mobile' : ''}`}>
      <header className="bot-head">
        <span className="bot-avatar">
          <Avatar id={bot.id} bot name={bot.name} fill />
        </span>
        <div className="bot-head-text">
          <h2>{bot.name}</h2>
          <span className="muted">
            {bot.model} · every {bot.cycleMinutes}m per item · {botStatus(bot, now)}
          </span>
          <span className="muted bot-last-run" title={bot.lastRun?.output ?? undefined}>
            {lastRun(bot)}
          </span>
        </div>
        <button data-ui disabled={!!bot.runId} onClick={() => void act(() => api().wakeBot(bot.id))} title="Run now on its first item, whatever it last saw">
          Wake now
        </button>
      </header>
      <section className="bot-instructions">
        <div className="bot-section-head">
          <h3>Instructions</h3>
          <button data-ui className="link" onClick={() => setOpen(!open)} aria-expanded={open}>
            {open ? <ChevronDown className="icon" /> : <ChevronRight className="icon" />} Settings
          </button>
        </div>
        {bot.instructions.trim() ? <Markdown text={bot.instructions} /> : <p className="muted">No instructions yet: add them in Settings.</p>}
        {open && (
          <section className="card">
            <Form schema={BOT_FORM} value={draft} setValue={(v) => setDraft({ ...draft, ...(v as BotDraft) })} />
            <div className="buttons">
              <button data-ui className="primary" disabled={!changed || !draft.name.trim()} onClick={() => void act(() => egdb.write(botOps(bot.id, draft, draftOf(bot))))}>
                Save
              </button>
              <button data-ui disabled={!changed} onClick={() => setDraft(draftOf(bot))}>
                Revert
              </button>
              <button
                data-ui
                className="delete"
                onClick={() => window.confirm(`Delete @${bot.name}? Its tasks go back to their owners.`) && void act(() => api().drop(bot.id))}
              >
                Delete
              </button>
            </div>
          </section>
        )}
      </section>
      <div className="bot-columns">
        <BotList title="Assigned" items={assigned} working={bot.runId ? overview.items.filter((i) => i.bot === bot.id).map((i) => i.id) : []} onOpen={onOpen} />
        <BotList title="Recently unassigned" items={unassigned} working={[]} onOpen={onOpen} />
      </div>
    </div>
  )
}

/** One of a bot's columns: its items, each opening when pressed, with how long since it last changed. */
function BotList({ title, items, working, onOpen }: { title: string; items: Item[]; working: string[]; onOpen: (id: string) => void }) {
  return (
    <section className="bot-list">
      <h3>
        {title} <span className="muted">{items.length || ''}</span>
      </h3>
      {items.map((i) => (
        <button key={i.id} data-ui className="bot-row" onClick={() => onOpen(i.id)}>
          <ItemIcon item={i} />
          <span className="pill-label">{i.title}</span>
          {working.includes(i.id) ? <span className="side-nav-working" title="Working on it now" /> : <span className="muted bot-row-age"><Elapsed from={i.since} /></span>}
        </button>
      ))}
    </section>
  )
}
