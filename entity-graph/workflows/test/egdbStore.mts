// A store on a fresh egdb-server, for tests that run the engine against egdb (as the backend does). Needs the
// egdb-server binary (npm run egdb:build): without it the test that asks says so and stops.

import { existsSync, mkdtempSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join } from 'node:path'
import { EgdbClient } from 'egdb-client'
import { egdbServerPath, LOADED_GROUPS, loadStore, startEgdb } from '../src/engine/egdb.ts'

const running: (() => void)[] = []
const sinks: { flush(): Promise<void> }[] = []

/** Whether an egdb-server binary is there to test against. */
export const haveEgdb = () => {
  const bin = egdbServerPath()
  return bin !== 'egdb-server' && existsSync(bin)
}

/** A new, empty store on its own egdb-server, following the change feed as the backend's does. */
export async function egdbStore(): Promise<Awaited<ReturnType<typeof loadStore>>> {
  const file = join(mkdtempSync(join(tmpdir(), 'workflows-egdb-')), 'test.egdb')
  const token = 'test-token'
  const server = await startEgdb(file, token)
  running.push(server.stop)
  const loaded = await loadStore(new EgdbClient({ url: server.url, token }))
  running.push(loaded.sink.egdb.follow({ loadNew: LOADED_GROUPS }))
  sinks.push(loaded.sink)
  return loaded
}

/** Waits for every write to land, then stops every server `egdbStore` started. */
export async function stopEgdbStores(): Promise<void> {
  await Promise.all(sinks.splice(0).map((s) => s.flush()))
  for (const stop of running.splice(0).reverse()) stop()
}
