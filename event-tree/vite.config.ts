import { spawn } from 'node:child_process'
import { createServer, type AddressInfo } from 'node:net'
import { homedir } from 'node:os'
import { join } from 'node:path'
import { fileURLToPath } from 'node:url'
import react from '@vitejs/plugin-react'
import { defineConfig, type Plugin } from 'vite'

const PORT = 5188
// egdb-client is a linked folder with its own copies of these
const dedupe = ['jotai', 'react', 'react-dom']
const db = process.env.EVENT_TREE_DB ?? join(homedir(), 'pensive-data', 'event-tree.db')
const bin = process.env.EGDB_SERVER ?? fileURLToPath(new URL('../egdb/target/release/egdb-server', import.meta.url))

const freePort = () =>
  new Promise<number>((resolve) => {
    const probe = createServer()
    probe.listen(0, '127.0.0.1', () => {
      const { port } = probe.address() as AddressInfo
      probe.close(() => resolve(port))
    })
  })

/** Runs egdb-server on the database for as long as the web server runs. */
function egdb(addr: string): Plugin {
  const start = () => {
    const child = spawn(bin, [db, '--addr', addr], { stdio: ['ignore', 'ignore', 'inherit'] })
    const stop = () => child.kill()
    child.on('error', (error) => console.error(`egdb-server did not start: ${error.message}`))
    // The page is no use without its database, so the web server ends too
    child.on('exit', (code) => {
      if (code !== null) console.error(`egdb-server stopped with code ${code}`)
      process.exit(1)
    })
    process.on('exit', stop)
    // Without a handler, these signals end the process before 'exit' runs
    for (const signal of ['SIGINT', 'SIGTERM', 'SIGHUP'] as const) process.once(signal, () => process.exit())
    console.log(`  Database: ${db}`)
  }
  return { name: 'egdb', configureServer: start, configurePreviewServer: start }
}

export default defineConfig(async ({ command, mode }) => {
  if (command === 'build' || mode === 'test') return { resolve: { dedupe }, plugins: [react()] }
  const addr = `127.0.0.1:${await freePort()}`
  // egdb-server has no CORS headers, so the page reaches it through its own origin.
  const server = {
    host: '127.0.0.1',
    port: PORT,
    strictPort: true,
    proxy: { '/api': { target: `http://${addr}`, rewrite: (path: string) => path.replace(/^\/api/, '') } },
  }
  return { resolve: { dedupe }, plugins: [react(), egdb(addr)], server, preview: server }
})
