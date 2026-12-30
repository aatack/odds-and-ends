import { Egdb, type EgdbClient, f, op, type LinkPair, type Op } from 'egdb-client'
import { modelOf, setModel } from './model'
import { newId } from './ids'

/** The store has one branch. Branches have no names, so its ID is fixed. */
export const BRANCH = '5b0e6f0c-7a51-4c1b-9d3e-2f6c8a4e1d70'
export const LINKS: LinkPair[] = [['event', 'outbound'], ['effect', 'outbound'], ['file', 'outbound']]
const TYPES = ['app', 'item', 'decision', 'file', 'person']

export interface Db {
  write(ops: Op[]): Promise<unknown>
  /** A picture's data, which is not loaded with the rest. */
  blob(id: string): Promise<string | undefined>
}

/** Loads the whole tree, then keeps it current. `changed` runs after each change, made here or elsewhere. */
export async function connect(client: EgdbClient, changed: () => void, failed: (error: unknown) => void): Promise<Db> {
  if (!(await client.branches()).some((b) => b.id === BRANCH)) {
    await client.createBranch(BRANCH)
    const root = newId()
    await client.write({
      branch: BRANCH,
      author: 'web',
      ops: [
        op.set('app', 'type', 'app'),
        op.set('app', 'root', root),
        op.set(root, 'type', 'item'),
        op.set(root, 'name', 'Everything'),
        op.set(root, 'at', Date.now()),
        op.set(root, 'says', [[Date.now(), 'Nothing has happened yet.']]),
      ],
    })
  }
  // The feed brings back each write, so reading it back as well is not needed (and the two can cross, and lose a new item)
  const egdb = new Egdb({ client, branch: BRANCH, author: 'web', ordered: true, readBack: false, onError: failed })
  let loaded = false
  let was = ''
  const read = () => {
    const view = egdb.view()
    const records = egdb.findLoaded(f.in('type', TYPES)).map((id) => view.get(id)!)
    // A write shows at once, and again when the server has confirmed it. Only a real difference counts
    const is = JSON.stringify(records.map((r) => [r.id, r.values, Object.entries(r.links).map(([key, links]) => [key, links.map((l) => l.destination)])]))
    if (is === was) return
    was = is
    setModel(modelOf(records))
    if (loaded) changed()
  }
  // Following first means that no write falls between the load and the feed
  const stop = egdb.follow({ loadNew: LINKS })
  await egdb.loadAll(f.in('type', TYPES), LINKS).catch((error) => {
    stop()
    throw error
  })
  read()
  loaded = true
  egdb.store.sub(egdb.viewAtom, read)
  return {
    write: (ops) => egdb.write(ops),
    blob: async (id) => {
      const data = (await client.values(BRANCH, [id]))[id]?.data
      return typeof data === 'string' && data.startsWith('data:image/') ? data : undefined
    },
  }
}
