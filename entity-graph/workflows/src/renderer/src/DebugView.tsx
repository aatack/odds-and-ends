import { useEffect, useState, type ReactNode } from 'react'
import { useEgdb, useLog } from 'egdb-client/react'
import { inspectItem } from '../../shared/history'
import { inferType } from '../../shared/infer'
import type { Inspection } from '../../shared/types'
import { time } from './Chat'
import { setInferredType } from './state/ops'

/**
 * An item as egdb holds it: who made it and when, its values (a note's is just
 * its `text`), each with when it was set and by whom, and its links, each with
 * who wrote it and when; then (`children`) the cards of what is pinned to it and where it is pinned.
 */
export function DebugView({ id, types = [], children }: { id: string; types?: string[]; children?: ReactNode }) {
  const [it, setIt] = useState<Inspection | null>(null)
  const [error, setError] = useState<string | null>(null)
  const egdb = useEgdb()
  // Read from the window's egdb (shared/history.ts), again as each change to it reaches it (its newest event in egdb's log).
  const last = useLog({ entities: [id], limit: 1 }).events[0]
  const head = last ? `${last.event.seq}:${last.event.timestamp}` : ''
  const typeKey = types.join(',')
  useEffect(() => {
    let live = true
    inspectItem(egdb, id).then(
      (got) => {
        if (!live) return
        // The type it looks like, offered when it is one of the app's types.
        const inferred = inferType(id, got.values)?.type ?? null
        setIt({ ...got, inferred: inferred && typeKey.split(',').includes(inferred) ? inferred : null })
      },
      (e: Error) => live && setError(e.message),
    )
    return () => void (live = false)
  }, [egdb, id, head, typeKey])
  if (error) return <div className="error">{error}</div>
  if (!it) return <p className="muted">Reading…</p>
  return (
    <div className="page debug-view">
      <section className="card">
        <table className="params">
          <tbody>
            <tr>
              <td className="muted">id</td>
              <td className="mono">{it.id}</td>
            </tr>
            {/* What it looks like (from its id and values), and the correction when its type says otherwise. */}
            {it.inferred && (
              <tr>
                <td className="muted">looks like</td>
                <td>
                  {it.inferred}
                  {it.inferred !== it.values.type && (
                    <button data-ui className="debug-fix" onClick={() => void setInferredType(egdb, it.id, it.values).catch((e: Error) => setError(e.message))}>
                      {it.values.type ? `Change its type from ${String(it.values.type)} to ${it.inferred}` : `Make it a ${it.inferred}`}
                    </button>
                  )}
                </td>
              </tr>
            )}
            <tr>
              <td className="muted">created</td>
              <td>
                {it.createdAt !== null ? time(it.createdAt) : '—'} by {it.createdBy ?? '—'}
              </td>
            </tr>
          </tbody>
        </table>
      </section>
      <section className="card">
        <h2>Values</h2>
        <table className="params">
          <tbody>
            {Object.entries(it.values).map(([k, v]) => (
              <tr key={k}>
                <td className="muted mono">{k}</td>
                <td className="mono">{typeof v === 'string' ? v : JSON.stringify(v, null, 2)}</td>
                <td className="muted">{it.set[k] ? `${time(it.set[k].at)} ${it.set[k].by}` : ''}</td>
              </tr>
            ))}
          </tbody>
        </table>
      </section>
      <section className="card">
        <h2>Links</h2>
        {!it.links.length && <p className="muted">None.</p>}
        <table className="params">
          <tbody>
            {it.links.map((l, i) => (
              <tr key={i}>
                <td className="muted mono">
                  {l.direction === 'outbound' ? `${l.type} →` : `← ${l.type}`}
                </td>
                <td className="mono">{l.other}</td>
                <td className="muted">
                  {l.at !== null ? time(l.at) : ''} {l.by ?? ''}
                </td>
              </tr>
            ))}
          </tbody>
        </table>
      </section>
      <section className="card">
        <h2>Pins</h2>
        {children}
      </section>
    </div>
  )
}
