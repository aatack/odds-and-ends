// A real Find with AI (engine/aiFind.ts), on an in-memory store: one claude -p run. Not part of npm test: it costs a run.
import { mkdtempSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { egdbStore } from './egdbStore.mts'
import { Engine } from '../src/engine/engine.ts'
import { startMcp } from '../src/engine/mcp.ts'
import { Admin } from '../src/engine/admin.ts'
import { handlers } from '../src/backend/api.ts'

const engine = new Engine({ dataDir: mkdtempSync(join(tmpdir(), 'workflows-aifind-')), db: (await egdbStore()).sink })
engine.settings.set('mcp.port', 0)
const mcp = await startMcp(engine)
await engine.signIn('human')
const want = (await engine.create('Chase Jama about the requirements export'))!
for (const t of ['Buy milk', 'Review the Slack bot PR', 'Plan the offsite']) await engine.create(t)
await engine.idle()
// Through the backend's calls, as the window makes them (so aiFind.ts is the one module mcp.ts reads too).
const api = handlers(engine, new Admin(engine, mcp), 'human') as unknown as { aiFind: (t: string) => Promise<string>; aiFound: (id: string) => Promise<{ ids: string[]; done: boolean; error: string | null }> }
const id = await api.aiFind('the task about Jama')
let f = await api.aiFound(id)
for (let i = 0; i < 300 && !f.done; i++) {
  await new Promise((r) => setTimeout(r, 1000))
  f = await api.aiFound(id)
}
console.log(f, 'wanted', want)
mcp.close()
process.exit(f.ids.includes(want) ? 0 : 1)
