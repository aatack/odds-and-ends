import { Pause, Play, Square } from 'lucide-react'
import { useEffect, useState } from 'react'
import type { ItemInfo } from '../../shared/types'
import { api } from './useWorkflows'

type Status = Awaited<ReturnType<ReturnType<typeof api>['computer']>>

/** How often its state is read again from the provider, while the view is open. */
const POLL_MS = 15_000

/**
 * A computer's focus: its screen, live, the whole width of the view, under a line saying whether it is running, paused
 * or stopped (read from its provider, never stored), with Pause, Resume and Stop. Stopped, it says only that.
 */
export function ComputerFocus({ info }: { info: ItemInfo }) {
  const [status, setStatus] = useState<Status | null>(null)
  const [error, setError] = useState<string | null>(null)
  const [busy, setBusy] = useState(false)
  const [now, setNow] = useState(Date.now())

  const read = (act?: 'pause' | 'resume' | 'stop') => {
    if (act) setBusy(true)
    return api()
      .computer(info.id, act)
      .then(
        (s) => {
          setStatus(s)
          setError(null)
        },
        (e: Error) => setError(e.message),
      )
      .finally(() => setBusy(false))
  }

  useEffect(() => {
    setStatus(null)
    void read()
    const poll = setInterval(() => void read(), POLL_MS)
    const tick = setInterval(() => setNow(Date.now()), 1000)
    return () => {
      clearInterval(poll)
      clearInterval(tick)
    }
  }, [info.id])

  // Stopping itself at its timeout: read again then, so the view says so.
  useEffect(() => {
    if (status?.endsAt && now > status.endsAt + 2000) void read()
  }, [now > (status?.endsAt ?? Infinity) + 2000])

  const url = typeof info.params.stream_url === 'string' ? info.params.stream_url : null
  const left = status?.endsAt ? Math.max(0, Math.round((status.endsAt - now) / 1000)) : null
  return (
    <div className="link-focus computer-focus">
      <div className="link-focus-bar computer-bar">
        <span className={`computer-state ${status?.state ?? ''}`}>{status ? status.state[0].toUpperCase() + status.state.slice(1) : error ? '' : 'Reading…'}</span>
        {status?.state === 'running' && left !== null && (
          <span>
            stops itself in {Math.floor(left / 60)}:{String(left % 60).padStart(2, '0')}
          </span>
        )}
        <span style={{ flex: 1 }} />
        {status?.state === 'running' && (
          <button data-ui disabled={busy} onClick={() => void read('pause')} title="Keep its memory and disk, and stop paying for it till it is resumed">
            <Pause className="icon" /> Pause
          </button>
        )}
        {status?.state === 'paused' && (
          <button data-ui disabled={busy} onClick={() => void read('resume')} title="Bring it back as it was, for 30 minutes">
            <Play className="icon" /> Resume
          </button>
        )}
        {status && status.state !== 'stopped' && (
          <button data-ui className="danger" disabled={busy} onClick={() => void read('stop')} title="Destroy it, disk and all">
            <Square className="icon" /> Stop
          </button>
        )}
      </div>
      {error && <p className="error-text" style={{ padding: '0 16px' }}>{error}</p>}
      {status?.state === 'running' && url ? (
        <iframe key={url} src={url} title={String(info.params.name ?? 'Computer')} allow="clipboard-read; clipboard-write" />
      ) : status ? (
        <p className="muted computer-note">{status.state === 'paused' ? 'This computer is paused.' : 'This computer has stopped.'}</p>
      ) : null}
    </div>
  )
}
