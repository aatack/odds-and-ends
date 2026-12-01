// The bots, people and scripts, as egdb holds them: read from an egdb-client cache with the shared model, by the window
// (its `Egdb`) and the backend alike. What only the backend's memory holds (a bot's runs, when it wakes, a script's
// runs) is laid over them from the backend's overview (`BotRuntime`, `scriptRuns`, `checking`).

import type { EntityView } from 'egdb-client'
import { legacyValues } from './legacy'
import { infoOf, key } from './model'
import { assignedTo, seqOf } from './reads'
import type { Agent, BotRuntime, ScriptOwner, User } from './types'

/** The model a bot runs on when its settings name none. */
export const DEFAULT_MODEL = 'opus'
/** How long a bot or script waits before running on an item again that it still holds, when it says nothing. */
export const CYCLE_MINUTES = 30

/** A bot's or script's settings, as it holds them (an older build's read as this one's). */
export function agentParams(view: EntityView, id: string): Record<string, unknown> {
  const v = view.get(id)?.values
  return v && (v.type === 'bot' || v.type === 'script') ? (legacyValues(v as Record<string, unknown>) as Record<string, unknown>) : {}
}

/** How long a bot or script waits before running on an item again that it still holds. */
export function cycleMinutesOf(view: EntityView, id: string): number {
  const c = Number(agentParams(view, id).cycle_minutes ?? CYCLE_MINUTES)
  return Number.isFinite(c) ? Math.max(0, c) : CYCLE_MINUTES
}

/** A person: a `user` item, whose id is their username. */
export function userOf(view: EntityView, id: string): User | null {
  const r = infoOf(view, id)
  return r?.type === 'user' ? { id, name: String(r.params.name || id) } : null
}

/** A bot, as egdb holds it, with what the backend's memory says of it (`rt`; left out, as if it has never run). */
export function agentOf(view: EntityView, id: string, rt?: BotRuntime | null): Agent | null {
  const r = infoOf(view, id)
  if (r?.type !== 'bot') return null
  const p = agentParams(view, id)
  return {
    id,
    name: String(p.name),
    instructions: String(p.instructions ?? ''),
    provider: String(p.provider ?? 'claude'),
    model: String(p.model || DEFAULT_MODEL),
    cycleMinutes: cycleMinutesOf(view, id),
    folder: p.folder ? String(p.folder) : (rt?.folder ?? ''),
    sessionId: (p.session_id as string) ?? null,
    lastRun: rt?.lastRun ?? null,
    createdAt: r.createdAt,
    owner: r.owner,
    runId: rt?.runId ?? null,
    wakesAt: r.owner ? (rt?.wakesAt ?? null) : null,
    pausedUntil: rt?.pausedUntil ?? null,
    offlineUntil: rt?.offlineUntil ?? null,
    assigned: assignedTo(view, id).map((a) => a.item),
  }
}

/** A script that has tasks or a name of its own (one with neither is not offered); null for any other. */
export function scriptOwnerOf(view: EntityView, id: string, wakesAt: number | null, running: boolean): ScriptOwner | null {
  const r = infoOf(view, id)
  if (r?.type !== 'script' || !(r.params.name || assignedTo(view, id).length)) return null
  return { id, named: !!r.params.name, name: String(r.params.name ?? r.params.description ?? 'Script'), wakesAt, running }
}

/** Whoever `viewer` gave the tasks they have now (of `given`, items someone has), the most recently first. */
export function recentAssigneesIn(view: EntityView, given: readonly string[], viewer: string): string[] {
  const gave = given
    .flatMap((id) => view.get(id)?.links[key(['assignees', 'outbound'])] ?? [])
    .flatMap((l) => (l.event && l.event.author === viewer && l.destination !== viewer ? [{ to: l.destination, given: l.event }] : []))
    .sort((a, b) => b.given.timestamp - a.given.timestamp || seqOf(b.given) - seqOf(a.given))
  return [...new Set(gave.map((a) => a.to))]
}

/** Oldest made first. */
export const byMade = (a: { createdAt: number }, b: { createdAt: number }) => a.createdAt - b.createdAt
