import { readFileSync } from 'node:fs'
import { createServer } from 'node:http'
import { find, links, values, walk } from '../minimal.ts'
import { rowsSource } from '../rows.ts'
import type { RowsOptions } from '../rows.ts'

const page = readFileSync(new URL('./index.html', import.meta.url))
const port = Number(process.env.PORT ?? 4517)

type Call = { url: string; body: unknown; status: number; ms: number; serverMs: number | null; networkMs: number | null }

// Every request to the remote endpoint is recorded, so the page shows what each function actually asked for.
const recording = (calls: Call[]): typeof fetch =>
  (async (url: string, init: RequestInit) => {
    const start = performance.now()
    const response = await fetch(url, init)
    const ms = performance.now() - start
    const reported = await response.clone().json().then((page) => page?.duration_ms, () => undefined)
    const serverMs = typeof reported === 'number' ? reported : null
    calls.push({ url, body: JSON.parse(String(init.body)), status: response.status, ms, serverMs, networkMs: serverMs === null ? null : ms - serverMs })
    return response
  }) as typeof fetch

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
  const start = Date.now()
  try {
    const { fn, settings, args } = JSON.parse(body)
    const result = await run(fn, settings, args, calls)
    res.writeHead(200, { 'content-type': 'application/json' }).end(JSON.stringify({ result, ms: Date.now() - start, calls }))
  } catch (e) {
    res.writeHead(200, { 'content-type': 'application/json' }).end(JSON.stringify({ error: String((e as Error).message ?? e), ms: Date.now() - start, calls }))
  }
}).listen(port, '127.0.0.1', () => console.log(`http://127.0.0.1:${port}/`))
