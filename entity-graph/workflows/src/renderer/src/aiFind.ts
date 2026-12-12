// Find with AI, in the window: starts a find (engine/aiFind.ts) for what is typed, and asks what it has found each
// second until it ends. What it found is gone when the text changes; the inbox keeps it in its view (`found`), so Back
// brings it back.

import { useEffect, useRef, useState } from 'react'
import { api } from './useWorkflows'

export interface AiFind {
  /** What it found, best first. */
  ids: string[]
  running: boolean
  error: string | null
  /** Whether a find has been started for what is typed now. */
  active: boolean
  start: () => void
}

export function useAiFind(text: string, found?: string[]): AiFind {
  const [state, setState] = useState<{ for: string; id: string; ids: string[]; running: boolean; error: string | null } | null>(() =>
    found ? { for: text, id: '', ids: found, running: false, error: null } : null,
  )
  const findId = useRef<string | null>(null)
  const stop = () => {
    if (findId.current) void api().aiFindStop(findId.current).catch(() => {})
    findId.current = null
  }
  // A new text leaves the last find behind.
  useEffect(() => {
    if (state && state.for !== text) {
      stop()
      setState(null)
    }
  }, [text])
  useEffect(() => stop, [])
  useEffect(() => {
    if (!state?.running) return
    const timer = setInterval(() => {
      void api()
        .aiFound(state.id)
        .then((f) => {
          if (findId.current !== state.id) return
          if (f.done) findId.current = null
          setState((s) => (s && s.id === state.id ? { ...s, ids: f.ids, running: !f.done, error: f.error } : s))
        })
    }, 1000)
    return () => clearInterval(timer)
  }, [state?.id, state?.running])
  const start = () => {
    const t = text.trim()
    if (!t) return
    stop()
    void api()
      .aiFind(t)
      .then((id) => {
        findId.current = id
        setState({ for: text, id, ids: [], running: true, error: null })
      })
      .catch((e) => setState({ for: text, id: '', ids: [], running: false, error: (e as Error).message }))
  }
  return { ids: state?.ids ?? [], running: !!state?.running, error: state?.error ?? null, active: !!state, start }
}
