// A widget (itemTypes.ts's WIDGET_DOC), drawn: its source is run by the backend as the person looking (`widget`), and
// what it returns is drawn here: markdown, HTML in a sandboxed frame, or JSON. The frame runs its own scripts but
// reaches nothing (no network, an opaque origin); `yawn.query` and `yawn.tool` in it come here by postMessage and go
// to the backend (`widgetCall`), which runs only the widget's own queries and tools.

import { RefreshCw } from 'lucide-react'
import { useCallback, useEffect, useRef, useState } from 'react'
import type { ItemInfo } from '../../shared/types'
import { CodeBlock } from './components/ui/CodeBlock'
import { Markdown } from './components/ui/Markdown'
import { api } from './useWorkflows'

type Drawn = { kind: 'markdown'; text: string } | { kind: 'html'; html: string } | { kind: 'json'; json: string }

/** What a source returned, as what to draw. */
function drawn(v: unknown): Drawn {
  if (typeof v === 'string') return { kind: 'markdown', text: v }
  if (v && typeof v === 'object' && typeof (v as { html?: unknown }).html === 'string') return { kind: 'html', html: (v as { html: string }).html }
  if (v && typeof v === 'object' && typeof (v as { markdown?: unknown }).markdown === 'string') return { kind: 'markdown', text: (v as { markdown: string }).markdown }
  return { kind: 'json', json: JSON.stringify(v, null, 2) ?? 'null' }
}

/** A widget, drawn in a chat (`card`, with `focus` the item whose chat it is) or filling the view. */
export function WidgetView({ info, card, focus = null }: { info: ItemInfo; card: boolean; focus?: string | null }) {
  const [out, setOut] = useState<Drawn | null>(null)
  const [error, setError] = useState<string | null>(null)
  const [busy, setBusy] = useState(false)
  const [n, setN] = useState(0)
  // Drawn again when its values change (its source, its queries), or on Refresh.
  const values = JSON.stringify(info.params)
  useEffect(() => {
    let gone = false
    setBusy(true)
    api()
      .widget(info.id, { card, focus })
      .then((r) => {
        if (gone) return
        setOut(drawn(r.value))
        setError(null)
      })
      .catch((e: Error) => !gone && setError(e.message))
      .finally(() => !gone && setBusy(false))
    return () => {
      gone = true
    }
  }, [info.id, card, focus, values, n])
  return (
    <div className={`widget ${card ? 'widget-card' : 'widget-focus'}`}>
      <button data-ui className={`link widget-refresh ${busy ? 'busy' : ''}`} title="Draw it again" onClick={(e) => { e.stopPropagation(); setN((x) => x + 1) }}>
        <RefreshCw className="icon" />
      </button>
      {error && <pre className="error-text widget-error">{error}</pre>}
      {!out ? (
        !error && <p className="muted">Drawing…</p>
      ) : out.kind === 'markdown' ? (
        <div className="widget-markdown">
          <Markdown text={out.text} />
        </div>
      ) : out.kind === 'html' ? (
        <WidgetFrame id={info.id} html={out.html} card={card} />
      ) : (
        <CodeBlock code={out.json} language="json" />
      )}
    </div>
  )
}

/** The app's colours and font, for the frame (which inherits nothing). */
function themeVars(el: HTMLElement): string {
  const s = getComputedStyle(el)
  const v = (name: string, fallback: string) => s.getPropertyValue(name).trim() || fallback
  return [
    `--yawn-fg: ${v('--ink', s.color)}`,
    `--yawn-muted: ${v('--muted', s.color)}`,
    `--yawn-bg: ${v('--bg', 'transparent')}`,
    `--yawn-border: ${v('--line', 'rgba(128,128,128,0.3)')}`,
    `--yawn-accent: ${v('--accent', s.color)}`,
    `--yawn-font: ${s.fontFamily}`,
    // The same scheme as the app's, or the frame is drawn on an opaque canvas.
    `color-scheme: ${getComputedStyle(document.documentElement).colorScheme || 'normal'}`,
  ].join('; ')
}

/** HTML in a frame that runs its scripts but can fetch nothing: the CSP comes first, so the widget's can only narrow it.
 *  Forms are allowed (without allow-forms the frame drops a form's submit event), but they can send nowhere (form-action). */
function frameDoc(html: string, card: boolean, vars: string): string {
  const prelude = `<!doctype html><meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'unsafe-inline'; style-src 'unsafe-inline'; img-src data: blob:; font-src data:; form-action 'none'">
<style>:root { ${vars} } html, body { margin: 0; background: transparent; color: var(--yawn-fg); font-family: var(--yawn-font); font-size: 14px }</style>
<script>
(() => {
  let n = 0
  const waiting = new Map()
  const ask = (kind, key, args) => new Promise((ok, fail) => {
    const id = ++n
    waiting.set(id, { ok, fail })
    parent.postMessage({ yawn: 'call', id, kind, key, args: args ?? {} }, '*')
  })
  addEventListener('message', (e) => {
    const m = e.data
    if (!m || m.yawn !== 'answer' || !waiting.has(m.id)) return
    const w = waiting.get(m.id)
    waiting.delete(m.id)
    m.error ? w.fail(new Error(m.error)) : w.ok(m.value)
  })
  window.yawn = { card: ${card}, query: (key, args) => ask('query', key, args), tool: (key, args) => ask('tool', key, args) }
  // How tall it is, so a card's frame fits it.
  const say = () => parent.postMessage({ yawn: 'height', height: document.documentElement.scrollHeight }, '*')
  addEventListener('load', () => { say(); new ResizeObserver(say).observe(document.documentElement) })
})()
</script>
`
  return prelude + html
}

/** The widget's HTML, framed; its calls answered. In a card it is as tall as it says (up to 600px); else it fills the view. */
function WidgetFrame({ id, html, card }: { id: string; html: string; card: boolean }) {
  const frame = useRef<HTMLIFrameElement>(null)
  const box = useRef<HTMLDivElement>(null)
  const [height, setHeight] = useState(80)
  const [vars, setVars] = useState<string | null>(null)
  useEffect(() => {
    if (box.current) setVars(themeVars(box.current))
  }, [])
  const onMessage = useCallback(
    (e: MessageEvent) => {
      if (!frame.current || e.source !== frame.current.contentWindow) return
      const m = e.data as { yawn?: string; id?: number; kind?: string; key?: string; args?: Record<string, unknown>; height?: number }
      if (m?.yawn === 'height' && typeof m.height === 'number') setHeight(Math.min(600, Math.max(20, Math.ceil(m.height))))
      if (m?.yawn !== 'call') return
      const reply = (r: { value?: unknown; error?: string }) => frame.current?.contentWindow?.postMessage({ yawn: 'answer', id: m.id, ...r }, '*')
      api()
        .widgetCall(id, m.kind === 'tool' ? 'tool' : 'query', String(m.key), m.args ?? {})
        .then((value) => reply({ value }))
        .catch((err: Error) => reply({ error: err.message }))
    },
    [id],
  )
  useEffect(() => {
    window.addEventListener('message', onMessage)
    return () => window.removeEventListener('message', onMessage)
  }, [onMessage])
  return (
    <div ref={box} className="widget-frame-box">
      {vars !== null && (
        <iframe ref={frame} className="widget-frame" sandbox="allow-scripts allow-forms" srcDoc={frameDoc(html, card, vars)} title="Widget" style={card ? { height } : undefined} />
      )}
    </div>
  )
}
