import '@fontsource-variable/inter/index.css'
import './style.css'
import { EgdbClient, EgdbError } from 'egdb-client'
import { EgdbProvider } from 'egdb-client/react'
import { createRoot } from 'react-dom/client'
import { arrive, listen, say } from './actions'
import { App } from './App'
import { connect } from './db'
import { db, draw, ui } from './state'

const LOST = 'The database does not answer. Trying again.'
const root = createRoot(document.getElementById('app')!)
const client = new EgdbClient({ url: '/api' })
let waiting = false
/** Says that the database is away until it is back. */
async function waitForDatabase() {
  if (waiting) return
  waiting = true
  say(LOST)
  while (!(await client.health().catch(() => null))) await new Promise((done) => setTimeout(done, 1000))
  waiting = false
  if (ui.toast?.text === LOST) ui.toast = null
  draw()
}
async function start() {
  const failed = (error: unknown) => {
    if (ui.focus && error instanceof EgdbError && (error.kind === 'network' || (error.status ?? 0) >= 500)) void waitForDatabase()
  }
  try {
    // The graph measures its cards, so the font comes first
    const font = document.fonts.load('340 14px "Inter Variable"')
    db.current = await connect(client, () => ui.focus && draw(), failed)
    await font
  } catch (error) {
    console.error(error)
    root.render(<div className="toast">{LOST}</div>)
    setTimeout(start, 1000)
    return
  }
  arrive(true)
  listen()
  root.render(
    <EgdbProvider egdb={db.current}>
      <App />
    </EgdbProvider>,
  )
}
void start()
