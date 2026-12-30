import { Egdb, EgdbClient } from 'egdb-client'
import { EgdbProvider } from 'egdb-client/react'
import { createRoot } from 'react-dom/client'
import { App } from './App'
import { delayedFetch } from './delay'
import { logCalls } from './log'
import { countRequests } from './stats'

const client = logCalls(new EgdbClient({ url: '/api', fetch: countRequests(delayedFetch, '/api') }))
const root = createRoot(document.getElementById('root')!)

// The branch that seed.mjs makes.
const BRANCH = '00000000-0000-4000-8000-000000000001'
const branches = await client.branches().catch(() => null)
const main = branches?.find((b) => b.id === BRANCH)
if (!main) {
  root.render(<p style={{ font: '14px system-ui', padding: 24 }}>No server or no demo branch: start egdb-server and run <code>npm run seed</code>.</p>)
} else {
  const egdb = new Egdb({ client, branch: main.id, author: 'demo', onError: (e) => console.error(e) })
  root.render(
    <EgdbProvider egdb={egdb}>
      <App />
    </EgdbProvider>,
  )
}
