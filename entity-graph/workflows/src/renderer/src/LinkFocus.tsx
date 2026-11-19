import { ExternalLink } from 'lucide-react'
import { useEffect, useRef, useState } from 'react'
import type { WebviewTag } from 'electron'
import type { ItemInfo } from '../../shared/types'

/**
 * A link's focus: the page itself, the whole width of the view, under a line with its address (which opens it in the
 * browser). In the app, a webview: the page top-level in a session of the links' own, kept on disk, so signing in
 * (Google, GitHub) works and lasts (main/index.ts). On the phone, a frame: a page that forbids being framed is blank.
 */
export function LinkFocus({ info }: { info: ItemInfo }) {
  const url = String(info.params.url ?? info.id)
  return (
    <div className="link-focus">
      <div className="link-focus-bar">
        <a href={url} target="_blank" rel="noreferrer" title="Open in the browser">
          {url}
        </a>
        <ExternalLink className="icon" style={{ width: 13, height: 13, flex: 'none' }} />
      </div>
      {window.workflows ? (
        <LinkPage key={url} url={url} title={String(info.params.title ?? url)} />
      ) : (
        <iframe key={url} src={url} title={String(info.params.title ?? url)} sandbox="allow-scripts allow-same-origin allow-forms allow-popups" />
      )}
    </div>
  )
}

interface Problem {
  title: string
  detail: string
}

/**
 * The page in a webview, and where it fails, a page saying so (as Chrome would) in place of a blank one: it didn't
 * load (no connection, no such host…), it answered an HTTP error with nothing to show, or its page crashed. An HTTP
 * error that shows a page of its own (GitHub's 404) is left showing it.
 */
function LinkPage({ url, title }: { url: string; title: string }) {
  const ref = useRef<WebviewTag>(null)
  const [problem, setProblem] = useState<Problem | null>(null)

  useEffect(() => {
    const view = ref.current
    if (!view) return
    // The main frame's HTTP status, from the main process (the webview's events don't carry it).
    let http: { code: number; status: string } | null = null
    const guestId = () => {
      try {
        return view.getWebContentsId()
      } catch {
        return null
      }
    }
    const checkHttp = () => {
      const answer = http
      if (!answer || answer.code < 400) return
      view
        .executeJavaScript(`!(document.body && (document.body.innerText.trim() || document.body.querySelector('img,svg,canvas,video,iframe,input')))`)
        .then((blank: boolean) => {
          if (blank && http === answer)
            setProblem({ title: "This page isn't working", detail: `It answered HTTP ${answer.code}${answer.status ? ` ${answer.status}` : ''}.` })
        })
        .catch(() => {})
    }
    const onStart = () => {
      http = null
      setProblem(null)
    }
    const onFail = (e: Electron.DidFailLoadEvent) => {
      // -3 is a load given up for another (a redirect, a download, the next click): not a failure.
      if (!e.isMainFrame || e.errorCode === -3) return
      setProblem({ title: "This page didn't load", detail: `${e.errorDescription || `Error ${e.errorCode}`}${e.validatedURL ? ` (${e.validatedURL})` : ''}` })
    }
    const onGone = (e: Electron.RenderProcessGoneEvent) => {
      if (e.details.reason !== 'clean-exit') setProblem({ title: 'This page crashed', detail: `Its process ${e.details.reason.replace(/-/g, ' ')}.` })
    }
    const offStatus = window.workflows?.onLinkStatus?.((id, code, status) => {
      if (id !== guestId()) return
      http = { code, status }
      if (!view.isLoading()) checkHttp()
    })
    view.addEventListener('did-start-loading', onStart)
    view.addEventListener('did-fail-load', onFail)
    view.addEventListener('did-stop-loading', checkHttp)
    view.addEventListener('render-process-gone', onGone)
    return () => {
      offStatus?.()
      view.removeEventListener('did-start-loading', onStart)
      view.removeEventListener('did-fail-load', onFail)
      view.removeEventListener('did-stop-loading', checkHttp)
      view.removeEventListener('render-process-gone', onGone)
    }
  }, [])

  return (
    <div className="link-page">
      <webview ref={ref} src={url} partition="persist:links" allowpopups={'true' as unknown as boolean} title={title} />
      {problem && (
        <div className="link-problem">
          <h2>{problem.title}</h2>
          <p>{problem.detail}</p>
          <div className="link-problem-actions">
            <button data-ui className="primary" onClick={() => (problem.title === 'This page crashed' ? ref.current?.loadURL(url) : ref.current?.reload())}>
              Try again
            </button>
            <a href={url} target="_blank" rel="noreferrer">
              Open in the browser
            </a>
          </div>
        </div>
      )}
    </div>
  )
}
