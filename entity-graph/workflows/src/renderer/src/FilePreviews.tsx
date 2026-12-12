// The heavier previews, loaded only when one is opened: a PDF (pdf.js, through react-pdf) and a Word document
// (docx-preview). Both read the file's blob URL.

import { renderAsync } from 'docx-preview'
import { useEffect, useRef, useState } from 'react'
import { Document, Page, pdfjs } from 'react-pdf'
import 'react-pdf/dist/Page/TextLayer.css'
import 'react-pdf/dist/Page/AnnotationLayer.css'

pdfjs.GlobalWorkerOptions.workerSrc = new URL('pdfjs-dist/build/pdf.worker.min.mjs', import.meta.url).toString()

/** Every page, the width of the view (up to 900px), the text selectable. */
export function PdfPreview({ url }: { url: string }) {
  const [pages, setPages] = useState(0)
  const box = useRef<HTMLDivElement>(null)
  const [width, setWidth] = useState(800)
  useEffect(() => {
    const el = box.current
    if (!el) return
    const seen = new ResizeObserver(() => setWidth(Math.min(900, el.clientWidth - 16)))
    seen.observe(el)
    return () => seen.disconnect()
  }, [])
  return (
    <div className="file-pdf" ref={box}>
      <Document file={url} onLoadSuccess={(d) => setPages(d.numPages)} loading={<p className="muted">Opening…</p>} error={<p className="error-text">It could not be read as a PDF.</p>}>
        {Array.from({ length: pages }, (_, i) => (
          <Page key={i} pageNumber={i + 1} width={width} className="file-pdf-page" />
        ))}
      </Document>
    </div>
  )
}

/** A Word document (.docx), laid out as its pages. */
export function DocxPreview({ url }: { url: string }) {
  const box = useRef<HTMLDivElement>(null)
  const [error, setError] = useState<string | null>(null)
  useEffect(() => {
    let gone = false
    void (async () => {
      try {
        const data = await (await fetch(url)).blob()
        if (!gone && box.current) await renderAsync(data, box.current, undefined, { inWrapper: true, ignoreLastRenderedPageBreak: true })
      } catch (e) {
        if (!gone) setError(`It could not be read as a Word document: ${(e as Error).message}`)
      }
    })()
    return () => {
      gone = true
      if (box.current) box.current.innerHTML = ''
    }
  }, [url])
  return (
    <div className="file-docx">
      {error && <p className="error-text">{error}</p>}
      <div ref={box} />
    </div>
  )
}

/** A Typst document (.typ), compiled here (typst.ts's WebAssembly, fetched only when one is opened) and drawn as SVG.
 *  It is compiled from its own text alone: files it imports or includes beside it are not read. Its fonts are
 *  typst's own, fetched once from typst-assets on jsDelivr (cached by the browser). */
export function TypstPreview({ text }: { text: string }) {
  const [svg, setSvg] = useState<string | null>(null)
  const [error, setError] = useState<string | null>(null)
  useEffect(() => {
    let gone = false
    setError(null)
    void (async () => {
      try {
        const out = await (await typst()).svg({ mainContent: text })
        if (!gone) setSvg(out)
      } catch (e) {
        if (!gone) setError(typstError(e))
      }
    })()
    return () => {
      gone = true
    }
  }, [text])
  return (
    <div className="file-typst">
      {error && <pre className="error-text file-typst-error">{error}</pre>}
      {svg === null && !error ? <p className="muted">Compiling…</p> : svg && <div className="file-typst-pages" dangerouslySetInnerHTML={{ __html: svg }} />}
    </div>
  )
}

let typstReady: Promise<(typeof import('@myriaddreamin/typst.ts/contrib/snippet'))['$typst']> | null = null
/** typst.ts's one compiler and renderer, set up the first time a document is drawn. */
function typst() {
  return (typstReady ??= (async () => {
    const { $typst } = await import('@myriaddreamin/typst.ts/contrib/snippet')
    const compiler = new URL('@myriaddreamin/typst-ts-web-compiler/pkg/typst_ts_web_compiler_bg.wasm', import.meta.url).toString()
    const renderer = new URL('@myriaddreamin/typst-ts-renderer/pkg/typst_ts_renderer_bg.wasm', import.meta.url).toString()
    $typst.setCompilerInitOptions({ getModule: () => compiler })
    $typst.setRendererInitOptions({ getModule: () => renderer })
    return $typst
  })().catch((e) => {
    typstReady = null
    throw e
  }))
}

/** Typst's diagnostics, as a line each, rather than the Rust debug form typst.ts throws them in. */
function typstError(e: unknown): string {
  const raw = e instanceof Error ? e.message : String(e)
  const str = (q: string) => q.slice(1, -1).replace(/\\(.)/g, '$1')
  const found = raw.split('SourceDiagnostic {').slice(1).map((d) => {
    const severity = /severity: (\w+)/.exec(d)?.[1] ?? 'Error'
    const message = /message: ("(?:[^"\\]|\\.)*")/.exec(d)?.[1]
    const hints = [.../hints: \[([^\]]*)\]/.exec(d)?.[1].matchAll(/"(?:[^"\\]|\\.)*"/g) ?? []].map((h) => `\n  hint: ${str(h[0])}`)
    return `${severity}: ${message ? str(message) : d.trim()}${hints.join('')}`
  })
  return found.length ? found.join('\n') : raw
}
