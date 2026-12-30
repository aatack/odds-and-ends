// A file item, at its two sizes: its card in the chat (an image inline, anything else as its name), and on its own
// (an image to zoom and pan; text, edited in place when it is a file on this machine; a PDF or Word document as it
// looks; Typst compiled to its pages; with a switch between the text and how it looks for what is both, such as markdown). Its bytes come
// through the backend (fileData, fileText), as a blob here, so the phone shows them as the window does.

import { Check, ChevronDown, Copy, Download, FileText, Pencil, RefreshCw, ZoomIn, ZoomOut, Maximize } from 'lucide-react'
import { lazy, Suspense, useCallback, useEffect, useRef, useState } from 'react'
import { TransformComponent, TransformWrapper } from 'react-zoom-pan-pinch'
import type { ItemInfo } from '../../shared/types'
import { Dropdown, DropdownItem } from './components/ui/Dropdown'
import { CodeBlock } from './components/ui/CodeBlock'
import { Markdown } from './components/ui/Markdown'
import { Editor } from './Editor'
import type { Egdb } from 'egdb-client'
import { asFile, pasteInto } from './paste'
import type { WebviewTag } from 'electron'
import { api } from './useWorkflows'

const PdfPreview = lazy(() => import('./FilePreviews').then((m) => ({ default: m.PdfPreview })))
const DocxPreview = lazy(() => import('./FilePreviews').then((m) => ({ default: m.DocxPreview })))
const TypstPreview = lazy(() => import('./FilePreviews').then((m) => ({ default: m.TypstPreview })))

type Kind = 'image' | 'pdf' | 'docx' | 'video' | 'audio' | 'other'

const ext = (name: string) => /\.([^./]+)$/.exec(name)?.[1]?.toLowerCase() ?? ''

/** What it is shown as, from its type and name. */
function kindOf(info: ItemInfo): Kind {
  const mime = String(info.params.mime ?? '')
  if (mime.startsWith('image/') && mime !== 'image/svg+xml') return 'image'
  if (mime === 'application/pdf') return 'pdf'
  if (ext(String(info.params.name ?? '')) === 'docx') return 'docx'
  if (mime.startsWith('video/')) return 'video'
  if (mime.startsWith('audio/')) return 'audio'
  return 'other'
}

/** Text that also has a look of its own: the switch between them is offered. */
type Preview = 'markdown' | 'html' | 'svg' | 'csv' | 'typst'
const PREVIEWS: Record<string, Preview> = { md: 'markdown', markdown: 'markdown', html: 'html', htm: 'html', svg: 'svg', csv: 'csv', typ: 'typst' }

/** Prism's name for a file's language, from its name; plain text when it knows none. */
const LANG: Record<string, string> = {
  ts: 'tsx', tsx: 'tsx', mts: 'tsx', cts: 'tsx', js: 'jsx', jsx: 'jsx', mjs: 'jsx', cjs: 'jsx', json: 'json', py: 'python', rs: 'rust', go: 'go',
  css: 'css', scss: 'css', html: 'markup', htm: 'markup', xml: 'markup', svg: 'markup', md: 'markdown', markdown: 'markdown', yml: 'yaml', yaml: 'yaml',
  sh: 'bash', bash: 'bash', sql: 'sql', c: 'c', h: 'c', cpp: 'cpp', java: 'java', kt: 'kotlin', swift: 'swift', rb: 'ruby',
}

export const fileSize = (n: unknown): string => {
  const b = Number(n)
  if (!Number.isFinite(b) || n === undefined || n === null) return ''
  return b < 1024 ? `${b} B` : b < 1024 ** 2 ? `${(b / 1024).toFixed(1)} KB` : `${(b / 1024 ** 2).toFixed(1)} MB`
}

/** The file's bytes as a blob URL, while shown; `again` fetches them afresh. */
function useBlob(info: ItemInfo, on = true): { url: string | null; error: string | null; again: () => void } {
  const [url, setUrl] = useState<string | null>(null)
  const [error, setError] = useState<string | null>(null)
  const [n, setN] = useState(0)
  useEffect(() => {
    if (!on) return
    let gone = false
    let made: string | null = null
    setError(null)
    api()
      .fileData(info.id)
      .then(({ mime, base64 }) => {
        if (gone) return
        const bytes = Uint8Array.from(atob(base64), (c) => c.charCodeAt(0))
        made = URL.createObjectURL(new Blob([bytes], { type: mime }))
        setUrl(made)
      })
      .catch((e: Error) => !gone && setError(e.message))
    return () => {
      gone = true
      if (made) URL.revokeObjectURL(made)
    }
  }, [info.id, on, n])
  return { url, error, again: useCallback(() => setN((x) => x + 1), []) }
}

/** In the chat: an image as itself; anything else as its name and size, which opens it. */
export function FileCard({ info, onOpen }: { info: ItemInfo; onOpen: (id: string) => void }) {
  const image = kindOf(info) === 'image' || String(info.params.mime) === 'image/svg+xml'
  const { url, error } = useBlob(info, image)
  const name = String(info.params.name ?? 'file')
  return (
    <div className="file-card">
      {image && url ? (
        <button data-ui className="file-thumb" onClick={() => onOpen(info.id)} title={name}>
          <img src={url} alt={name} />
        </button>
      ) : (
        <button data-ui className="link file-chip" onClick={() => onOpen(info.id)}>
          <FileText className="icon" />
          <span className="file-name">{name}</span>
          <span className="muted">{fileSize(info.params.size)}</span>
        </button>
      )}
      {info.params.title ? <Markdown text={String(info.params.title)} /> : null}
      {error && <span className="error-text">{error}</span>}
    </div>
  )
}

/** On its own, filling the view. */
export function FileFocus({ info, mobile = false }: { info: ItemInfo; mobile?: boolean }) {
  const kind = kindOf(info)
  const name = String(info.params.name ?? 'file')
  const [text, setText] = useState<Awaited<ReturnType<ReturnType<typeof api>['fileText']>> | null>(null)
  const [error, setError] = useState<string | null>(null)
  const [n, setN] = useState(0)
  useEffect(() => {
    let gone = false
    api()
      .fileText(info.id)
      .then((t) => !gone && setText(t))
      .catch((e: Error) => !gone && setError(e.message))
    return () => {
      gone = true
    }
  }, [info.id, n])
  const isText = text?.text !== null && text?.text !== undefined
  const preview = PREVIEWS[ext(name)]
  const [plain, setPlain] = useState(false)
  // Its bytes: for what is drawn from them, and for Download.
  const blob = useBlob(info, !!text && !text.missing)
  const again = () => {
    setN((x) => x + 1)
    blob.again()
  }

  const where = text?.path ?? (info.params.hash ? 'kept with the app' : '')
  // Copy: the file itself first (in the app on this machine only, for pasting into Slack or a file manager), and its
  // text, or an image as an image, as the others.
  const copyAs: ('file' | 'text' | 'image')[] =
    !text || text.missing
      ? []
      : [...(api().copyFile ? ['file' as const] : []), ...(isText ? ['text' as const] : kind === 'image' && blob.url ? ['image' as const] : [])]
  const [copied, setCopied] = useState(false)
  const copy = async (as: 'file' | 'text' | 'image') => {
    setError(null)
    try {
      if (as === 'text') await navigator.clipboard.writeText(text!.text!)
      else if (as === 'image') await navigator.clipboard.write([new ClipboardItem({ 'image/png': asPng(blob.url!) })])
      else await api().copyFile!(info.id)
      setCopied(true)
      setTimeout(() => setCopied(false), 1500)
    } catch (e) {
      setError((e as Error).message)
    }
  }
  return (
    <div className={`file-focus ${mobile ? 'mobile' : ''}`}>
      <div className="file-bar">
        <span className="muted file-where" title={where}>
          {where}
          {text?.size !== null && text?.size !== undefined ? ` · ${fileSize(text.size)}` : ''}
        </span>
        {isText && preview && (
          <div className="segmented">
            <button data-ui className={!plain ? 'on' : ''} onClick={() => setPlain(false)}>
              Preview
            </button>
            <button data-ui className={plain ? 'on' : ''} onClick={() => setPlain(true)}>
              Text
            </button>
          </div>
        )}
        <button data-ui className="link" title="Read it again" onClick={again}>
          <RefreshCw className="icon" />
        </button>
        {copyAs.length > 0 && (
          <button data-ui className="link" title={`Copy the ${copyAs[0]}`} onClick={() => void copy(copyAs[0])}>
            {copied ? <Check className="icon" /> : <Copy className="icon" />}
          </button>
        )}
        {copyAs.length > 1 && (
          <Dropdown
            align="right"
            menuClassName="popover"
            trigger={({ toggle }) => (
              <button data-ui className="link copy-more" title="Other ways to copy it" onClick={toggle}>
                <ChevronDown className="icon" />
              </button>
            )}
          >
            {(close) =>
              copyAs.map((as) => (
                <DropdownItem
                  key={as}
                  onClick={() => {
                    close()
                    void copy(as)
                  }}
                >
                  Copy the {as}
                </DropdownItem>
              ))
            }
          </Dropdown>
        )}
        {blob.url && (
          <a className="link" href={blob.url} download={name} title="Download">
            <Download className="icon" />
          </a>
        )}
      </div>
      {(error || blob.error) && <div className="error">{error ?? blob.error}</div>}
      {text?.missing && <div className="error">The file is not there any more.</div>}
      <div className="file-body">
        {!text ? (
          <p className="muted">Reading…</p>
        ) : isText && (plain || !preview) ? (
          <TextFile itemId={info.id} name={name} text={text.text!} editable={text.editable} onSaved={again} />
        ) : isText && preview ? (
          <TextPreview id={info.id} kind={preview} text={text.text!} url={blob.url} />
        ) : kind === 'image' ? (
          blob.url && <ZoomImage url={blob.url} name={name} />
        ) : kind === 'pdf' ? (
          blob.url && (
            <Suspense fallback={<p className="muted">Opening…</p>}>
              <PdfPreview url={blob.url} />
            </Suspense>
          )
        ) : kind === 'docx' ? (
          blob.url && (
            <Suspense fallback={<p className="muted">Opening…</p>}>
              <DocxPreview url={blob.url} />
            </Suspense>
          )
        ) : kind === 'video' ? (
          blob.url && <video className="file-media" src={blob.url} controls />
        ) : kind === 'audio' ? (
          blob.url && <audio src={blob.url} controls />
        ) : (
          <p className="muted">There is no preview of {name}: download it to open it.</p>
        )}
      </div>
    </div>
  )
}

/** An image as PNG, the one image type the clipboard takes: drawn on a canvas when it is another. */
async function asPng(url: string): Promise<Blob> {
  const blob = await (await fetch(url)).blob()
  if (blob.type === 'image/png') return blob
  const img = new Image()
  img.src = url
  await img.decode()
  const canvas = document.createElement('canvas')
  canvas.width = img.naturalWidth
  canvas.height = img.naturalHeight
  canvas.getContext('2d')!.drawImage(img, 0, 0)
  return new Promise((ok, fail) => canvas.toBlob((b) => (b ? ok(b) : fail(new Error('The image could not be copied.'))), 'image/png'))
}

/** An image to zoom (the wheel, a pinch, the buttons) and pan (dragging); double-click zooms in. */
function ZoomImage({ url, name }: { url: string; name: string }) {
  return (
    <TransformWrapper minScale={0.1} maxScale={40} centerOnInit limitToBounds={false} doubleClick={{ step: 0.7 }} wheel={{ step: 0.15 }}>
      {({ zoomIn, zoomOut, resetTransform }) => (
        <div className="zoom">
          <div className="zoom-buttons">
            <button data-ui title="Zoom in" onClick={() => zoomIn()}>
              <ZoomIn className="icon" />
            </button>
            <button data-ui title="Zoom out" onClick={() => zoomOut()}>
              <ZoomOut className="icon" />
            </button>
            <button data-ui title="Fit" onClick={() => resetTransform()}>
              <Maximize className="icon" />
            </button>
          </div>
          <TransformComponent wrapperClass="zoom-area" contentClass="zoom-content">
            <img src={url} alt={name} className="zoom-img" />
          </TransformComponent>
        </div>
      )}
    </TransformWrapper>
  )
}

/** Text as text, highlighted; a file on this machine can be edited and saved over. */
function TextFile({ itemId, name, text, editable, onSaved }: { itemId: string; name: string; text: string; editable: boolean; onSaved: () => void }) {
  const [draft, setDraft] = useState<string | null>(null)
  const [error, setError] = useState<string | null>(null)
  const save = async () => {
    setError(null)
    try {
      await api().saveFileText(itemId, draft!)
      setDraft(null)
      onSaved()
    } catch (e) {
      setError((e as Error).message)
    }
  }
  if (draft !== null)
    return (
      <div className="file-text">
        <div className="file-edit-bar">
          <button data-ui className="primary" onClick={() => void save()}>
            Save
          </button>
          <button data-ui onClick={() => setDraft(null)}>
            Cancel
          </button>
          {error && <span className="error-text">{error}</span>}
        </div>
        <Editor
          className="file-editor"
          format={/\.(md|markdown)$/i.test(name) ? 'markdown' : 'code'}
          value={draft}
          autoFocus
          onText={setDraft}
          onKeyDown={(e) => {
            if ((e.ctrlKey || e.metaKey) && e.key === 's') {
              e.preventDefault()
              void save()
            }
            if (e.key === 'Escape') setDraft(null)
          }}
        />
      </div>
    )
  return (
    <div className="file-text">
      {editable && (
        <div className="file-edit-bar">
          <button data-ui onClick={() => setDraft(text)} title="Edit the file on this machine">
            <Pencil className="icon" /> Edit
          </button>
        </div>
      )}
      <CodeBlock code={text} language={LANG[ext(name)] ?? 'text'} />
    </div>
  )
}

/** How text looks: markdown drawn, HTML as a page (HtmlPage), an SVG as an image, a CSV as a table, Typst
 *  compiled to its pages. */
function TextPreview({ id, kind, text, url }: { id: string; kind: Preview; text: string; url: string | null }) {
  if (kind === 'typst')
    return (
      <Suspense fallback={<p className="muted">Opening…</p>}>
        <TypstPreview text={text} />
      </Suspense>
    )
  if (kind === 'markdown') return <div className="file-markdown"><Markdown text={text} /></div>
  if (kind === 'html') return <HtmlPage id={id} text={text} url={url} />
  if (kind === 'svg') return url ? <ZoomImage url={url} name="SVG" /> : null
  const rows = parseCsv(text)
  return (
    <div className="file-csv">
      <table className="params">
        <tbody>
          {rows.slice(0, 2000).map((r, i) => (
            <tr key={i}>
              {r.map((c, j) => (i === 0 ? <th key={j}>{c}</th> : <td key={j}>{c}</td>))}
            </tr>
          ))}
        </tbody>
      </table>
      {rows.length > 2000 && <p className="muted">The first 2000 rows of {rows.length}.</p>}
    </div>
  )
}

/**
 * HTML, as a browser shows it. In the app, a webview on an address of its own (main/filePages.ts), apart from the app:
 * its scripts and storage work, and so does what it loads by relative path. On the phone, a frame with no origin (it
 * must not have the app's, which holds the token): its scripts run, but it has no storage and nothing beside it.
 */
function HtmlPage({ id, text, url }: { id: string; text: string; url: string | null }) {
  const ref = useRef<WebviewTag>(null)
  const [src, setSrc] = useState<string | null>(null)
  const [error, setError] = useState<string | null>(null)
  const inApp = !!window.workflows?.filePage
  useEffect(() => {
    if (!inApp) return
    let gone = false
    window.workflows!.filePage!(id)
      .then((at) => !gone && setSrc(at))
      .catch((e: Error) => !gone && setError(e.message))
    return () => {
      gone = true
    }
  }, [id, inApp])
  // Read again (its bytes are a new blob): the page is loaded again, what it loads from beside it too.
  const shown = useRef(url)
  useEffect(() => {
    if (!url || shown.current === url) return
    const first = shown.current === null
    shown.current = url
    if (!first) ref.current?.reloadIgnoringCache()
  }, [url])
  if (!inApp) return <iframe className="file-html" sandbox="allow-scripts allow-forms allow-modals allow-popups allow-popups-to-escape-sandbox" srcDoc={text} title="Preview" />
  if (error) return <div className="error">{error}</div>
  return src ? <webview ref={ref} className="file-html" src={src} partition="files" allowpopups={'true' as unknown as boolean} /> : <p className="muted">Opening…</p>
}

/** CSV's rows: quoted fields may hold commas, newlines and doubled quotes. */
export function parseCsv(text: string): string[][] {
  const rows: string[][] = []
  let row: string[] = []
  let field = ''
  let quoted = false
  for (let i = 0; i < text.length; i++) {
    const c = text[i]
    if (quoted) {
      if (c === '"' && text[i + 1] === '"') (field += '"'), i++
      else if (c === '"') quoted = false
      else field += c
    } else if (c === '"') quoted = true
    else if (c === ',') row.push(field), (field = '')
    else if (c === '\n' || c === '\r') {
      if (c === '\r' && text[i + 1] === '\n') i++
      row.push(field), rows.push(row), (row = []), (field = '')
    } else field += c
  }
  if (field || row.length) row.push(field), rows.push(row)
  return rows
}

/** Reads files given to the window (dropped) and keeps each as a file item in the task, as a paste would. */
export async function uploadFiles(egdb: Egdb, itemId: string, files: File[]): Promise<void> {
  for (const f of files) await pasteInto(egdb, { into: itemId }, await asFile(f))
}
