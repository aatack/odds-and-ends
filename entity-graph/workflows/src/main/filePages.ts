// An HTML file item as a page of its own, for FileView's webview: served from `yawn-file://<host>/<name>`, a scheme only
// the files' own session knows, one host (so one origin, with its own storage) for each item. The page's bytes are read
// from the backend on every load, so a kept copy (stored under its hash, with no name) and a remote source's file work
// as a file here does. For a file on this machine, what sits beside it or below it is served too, so its relative
// stylesheets, scripts and images work.

import { createHash } from 'node:crypto'
import { readFile, realpath } from 'node:fs/promises'
import { basename, dirname, extname, join, sep } from 'node:path'
import { protocol, session, type WebContents } from 'electron'

export const FILES = 'files'
export const FILE_SCHEME = 'yawn-file'

/** What a page may load from beside it: what pages are made of. Not data (JSON, CSV, text), which its scripts could read and
 *  send elsewhere; a browser refuses a page opened from disk the same. */
const ASSETS: Record<string, string> = {
  '.html': 'text/html; charset=utf-8', '.htm': 'text/html; charset=utf-8', '.css': 'text/css; charset=utf-8',
  '.js': 'text/javascript; charset=utf-8', '.mjs': 'text/javascript; charset=utf-8', '.wasm': 'application/wasm',
  '.png': 'image/png', '.jpg': 'image/jpeg', '.jpeg': 'image/jpeg', '.gif': 'image/gif', '.webp': 'image/webp', '.avif': 'image/avif',
  '.svg': 'image/svg+xml', '.ico': 'image/x-icon', '.bmp': 'image/bmp',
  '.woff': 'font/woff', '.woff2': 'font/woff2', '.ttf': 'font/ttf', '.otf': 'font/otf',
  '.mp4': 'video/mp4', '.webm': 'video/webm', '.mp3': 'audio/mpeg', '.wav': 'audio/wav', '.ogg': 'audio/ogg',
}

export interface FilePage {
  name: string
  /** Where it is on this machine, if it is a file here: null for a kept copy, or a remote source's. */
  path: string | null
  read: () => Promise<Buffer>
}

/** Before the app is ready: the scheme's pages have an origin, storage and fetch, as a web page's do. */
export function registerFileScheme(): void {
  protocol.registerSchemesAsPrivileged([{ scheme: FILE_SCHEME, privileges: { standard: true, secure: true, supportFetchAPI: true, stream: true } }])
}

/** Serves the pages in their session (in memory). Answers what makes an item's page one, giving its address. */
export function serveFilePages(): (itemId: string, page: FilePage) => string {
  const pages = new Map<string, FilePage>()
  const files = session.fromPartition(FILES)
  // Nobody vouches for the page: no camera, microphone, location or notifications.
  files.setPermissionRequestHandler((_guest, permission, answer) => answer(permission === 'fullscreen' || permission === 'clipboard-sanitized-write'))
  files.setPermissionCheckHandler((_guest, permission) => permission === 'fullscreen' || permission === 'clipboard-sanitized-write')
  files.protocol.handle(FILE_SCHEME, async (request) => {
    const url = new URL(request.url)
    const page = pages.get(url.hostname)
    if (!page) return new Response('No such page.', { status: 404 })
    try {
      const asked = decodeURIComponent(url.pathname).slice(1)
      if (asked === page.name) return new Response(await page.read(), { headers: { 'content-type': ASSETS['.html'], 'cache-control': 'no-store' } })
      const type = ASSETS[extname(asked).toLowerCase()]
      if (!page.path || !type || asked.split(/[\\/]/).some((part) => part.startsWith('.'))) return new Response('Not found.', { status: 404 })
      // Its real place, links followed, must still be in the page's folder.
      const folder = await realpath(dirname(page.path))
      const at = await realpath(join(folder, asked))
      if (!at.startsWith(folder.endsWith(sep) ? folder : folder + sep)) return new Response('Not found.', { status: 404 })
      return new Response(await readFile(at), { headers: { 'content-type': type, 'cache-control': 'no-store' } })
    } catch (e) {
      return new Response((e as Error).message, { status: 404, headers: { 'content-type': 'text/plain; charset=utf-8' } })
    }
  })
  return (itemId, page) => {
    const host = createHash('sha256').update(itemId).digest('hex').slice(0, 32)
    const name = basename(page.name) || 'page.html'
    pages.set(host, { ...page, name })
    return `${FILE_SCHEME}://${host}/${encodeURIComponent(name)}`
  }
}

/** A link out of a file's page opens in the browser, as from the rest of the app; one to a page beside it opens in place. */
export function keepToFile(guest: WebContents, open: (url: string) => void): void {
  guest.setWindowOpenHandler(({ url }) => {
    if (/^https?:/.test(url)) open(url)
    return { action: 'deny' }
  })
  guest.on('will-navigate', (event) => {
    if (event.url.startsWith(`${FILE_SCHEME}:`)) return
    event.preventDefault()
    if (/^https?:/.test(event.url)) open(event.url)
  })
}
