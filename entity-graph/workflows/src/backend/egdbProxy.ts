// The window's way to egdb: `/egdb/<route>` on both listeners, behind their tokens (the app's, or the phone's), as
// the person signed in. egdb-server's own token never leaves this machine; what may pass is decided here:
// - reads in `READS` go to egdb-server on the store's branch (the branch the request names is ignored), as they are;
// - `/egdb/write` is the engine's `write` (raw ops, checked, as the person), so the engine and egdb stay the same;
// - `/egdb/undo` is the engine's `undo`, as the person: only their own newest change, named by its first seq;
// - everything else (branch operations) is refused. Deleting needs no route: it is a write clearing `type`.

import type { Engine } from '../engine/engine'
import type { Op } from 'egdb-client'

/** The egdb routes that only read, which the window may ask. */
export const READS = new Set(['values', 'links', 'find', 'walk', 'log'])

export interface EgdbTarget {
  url: string
  token: string
  branch: string
}

/** Answers one `/egdb/<route>` call, as `user`: what egdb (or the engine) answers, or throws what went wrong. */
export async function egdbCall(target: EgdbTarget, engine: Engine, route: string, body: unknown, user: string): Promise<unknown> {
  const args = body && typeof body === 'object' && !Array.isArray(body) ? (body as Record<string, unknown>) : {}
  if (route === 'write') {
    if (!Array.isArray(args.ops)) throw new Error('A write is { ops: [...] }.')
    const { made, landed } = await engine.writeLanding(args.ops as Op[], user)
    await engine.db.flush()
    // In egdb before answering (where it landed says so), so a read made next (egdb-client reads back what it wrote)
    // has it. Its seqs are what an undo names; none (first after last) when it did not land as one batch of the person's.
    return { branch: target.branch, first_seq: landed?.first ?? 1, last_seq: landed?.last ?? 0, timestamp: landed?.timestamp ?? Date.now(), made }
  }
  if (route === 'undo') {
    if (typeof args.seq !== 'number') throw new Error('An undo is { seq }: the first seq of the change it takes off.')
    const removed = await engine.undo(args.seq, user)
    return removed && { removed, events: 0, restored: 0 }
  }
  if (!READS.has(route)) throw new Error(`/egdb/${route} is not open to the app.`)
  const res = await fetch(`${target.url}/${route}`, {
    method: 'POST',
    headers: { 'content-type': 'application/json', authorization: `Bearer ${target.token}` },
    body: JSON.stringify({ ...args, branch: target.branch }),
  })
  const out = (await res.json()) as unknown
  if (!res.ok) throw new Error(String((out as { message?: string })?.message ?? `egdb answered ${res.status}.`))
  return out
}
