// What egdb's history says of the store, read with egdb-client's own client (`log`, `values`, `links`): the edit log,
// and an item as egdb holds it (the debug view). The same for the window (its `Egdb`, through the backend's egdb
// proxy) and the backend (the MCP's `edit_log`).

import type { Change, EgdbClient } from 'egdb-client'
import type { Inspection, LogEntry, LogQuery } from './types'

/** Every link type the app writes, and those an older build did. */
export const LINK_TYPES = ['comments', 'notes', 'pins', 'assignees', 'owns', 'contains', 'assigned_to'] as const

type Reader = { client: Pick<EgdbClient, 'log' | 'values' | 'linksIncludingArchived'>; branch: string }

/** One event of egdb's log, as the edit log shows it. */
export const logEntryOf = (c: Change): LogEntry =>
  c.kind === 'value'
    ? { at: c.event.timestamp, by: c.event.author, kind: 'value', entity: c.entity, key: c.key, value: c.value, other: null, removed: false }
    : { at: c.event.timestamp, by: c.event.author, kind: 'link', entity: c.source, key: c.link_type, value: null, other: c.destination, removed: c.sort === null }

/** The edit log: values and links together, the newest first (200 by default). */
export async function readLog({ client, branch }: Reader, query: LogQuery): Promise<LogEntry[]> {
  const { events } = await client.log(branch, { ...query, limit: query.limit ?? 200 })
  return events.map(logEntryOf)
}

/**
 * Who set each value now held, and when: the newest event per entity and key in egdb's log (a cleared value left out),
 * for `keys` (or all) of `entities` (or all).
 */
export async function setBy({ client, branch }: Reader, keys: string[] | null, entities?: string[]): Promise<Map<string, Record<string, { at: number; by: string }>>> {
  const { events } = await client.log(branch, { kind: 'values', ...(keys && { keys }), ...(entities && { entities }) })
  const out = new Map<string, Record<string, { at: number; by: string }>>()
  const seen = new Set<string>()
  for (const c of events) {
    if (c.kind !== 'value' || seen.has(`${c.entity}\0${c.key}`)) continue
    seen.add(`${c.entity}\0${c.key}`)
    if (c.value === null) continue
    const keys = out.get(c.entity) ?? {}
    keys[c.key] = { at: c.event.timestamp, by: c.event.author }
    out.set(c.entity, keys)
  }
  return out
}

/** An item as egdb holds it: its values (with who set each, and when), its links (removed ones too), who made it and when. */
export async function inspectItem(reader: Reader, id: string): Promise<Inspection> {
  const { client, branch } = reader
  const values = (await client.values(branch, [id]))[id] ?? {}
  const set = (await setBy(reader, null, [id])).get(id) ?? {}
  const groups = LINK_TYPES.flatMap((t) => [[t, 'outbound'], [t, 'inbound']] as const)
  const got = (await client.linksIncludingArchived(branch, [id], groups))[id] ?? []
  const links = got.flatMap((g) =>
    g.links.map((l) => ({
      type: g.link_type,
      direction: g.direction,
      other: g.direction === 'outbound' ? l.destination : l.source,
      sort: l.sort ?? null,
      at: l.event?.timestamp ?? null,
      by: l.event?.author ?? null,
    })),
  )
  return { id, values, set, links, createdAt: set.type?.at ?? null, createdBy: set.type?.by ?? null }
}
