import { readFileSync } from 'node:fs'
import { createServer } from 'node:http'
import { find, links, values, walk } from '../minimal.ts'
import { rowsSource } from '../rows.ts'
import type { RowsOptions } from '../rows.ts'

const page = readFileSync(new URL('./index.html', import.meta.url))
const port = Number(process.env.PORT ?? 4517)

type Call = { url: string; body: unknown; status: number; ms: number; serverMs: number | null; networkMs: number | null; overheadMs: number }

// Every request to the remote endpoint is recorded, so the page shows what each function actually asked for.
// The round trip includes reading the whole body, so download time counts as network rather than processing,
// and the recorder's own parsing is timed so it can be taken out of the function's processing time.
const recording = (calls: Call[]): typeof fetch =>
  (async (url: string, init: RequestInit) => {
    const start = performance.now()
    const response = await fetch(url, init)
    const text = await response.text()
    const ms = performance.now() - start
    let reported: unknown
    try {
      reported = JSON.parse(text)?.duration_ms
    } catch {}
    const serverMs = typeof reported === 'number' ? reported : null
    const body = JSON.parse(String(init.body))
    calls.push({ url, body, status: response.status, ms, serverMs, networkMs: serverMs === null ? null : ms - serverMs, overheadMs: performance.now() - start - ms })
    return new Response(text, { status: response.status, statusText: response.statusText, headers: response.headers })
  }) as typeof fetch

// Processing is the time inside the function that was not spent travelling: total minus each call's network time.
const timings = (start: number, calls: Call[]) => {
  const ms = performance.now() - start - calls.reduce((total, c) => total + c.overheadMs, 0)
  const known = calls.every((c) => c.networkMs !== null)
  return { ms, processingMs: known ? ms - calls.reduce((total, c) => total + (c.networkMs ?? 0), 0) : null }
}

const run = async (fn: string, settings: Omit<RowsOptions, 'fetch'>, args: any, calls: Call[]) => {
  const source = rowsSource({ ...settings, fetch: recording(calls) })
  switch (fn) {
    case 'valueHistory':
      return source.valueHistory(args)
    case 'linkHistory':
      return source.linkHistory(args)
    case 'values':
      return values(source, args)
    case 'links':
      return links(source, args)
    case 'find':
      return find(source, args)
    case 'walk':
      return walk(source, args)
  }
  throw new Error(`no function ${fn}`)
}

createServer(async (req, res) => {
  if (req.method === 'GET' && (req.url === '/' || req.url === '/index.html')) {
    res.writeHead(200, { 'content-type': 'text/html; charset=utf-8' }).end(page)
    return
  }
  if (req.method !== 'POST' || req.url !== '/run') {
    res.writeHead(404).end()
    return
  }
  let body = ''
  for await (const chunk of req) body += chunk
  const calls: Call[] = []
  const start = performance.now()
  try {
    const { fn, settings, args } = JSON.parse(body)
    const result = await run(fn, settings, args, calls)
    res.writeHead(200, { 'content-type': 'application/json' }).end(JSON.stringify({ result, ...timings(start, calls), calls }))
  } catch (e) {
    res.writeHead(200, { 'content-type': 'application/json' }).end(JSON.stringify({ error: String((e as Error).message ?? e), ...timings(start, calls), calls }))
  }
}).listen(port, '127.0.0.1', () => console.log(`http://127.0.0.1:${port}/`))
