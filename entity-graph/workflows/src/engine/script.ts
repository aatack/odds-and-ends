// After items' scripts run here: JavaScript in QuickJS, so a script a bot wrote
// can reach nothing but the actions it is handed, and those through the same
// gate as any other call.

import { getQuickJS, type QuickJSContext, type QuickJSDeferredPromise, type QuickJSHandle } from 'quickjs-emscripten'

const CPU_MS = 5_000
const WALL_MS = 120_000

/**
 * Runs `source` and answers what it returns (awaited), as JSON, with whatever it logged. A source is the body of an
 * async function: `tools`, `item` and `focus` (the item it is run on, and the one on screen, each null if none: `given`),
 * the older `context` (`input`), and the helpers `mentions` and `refs` are in scope, and it may `await` and `return`.
 * `tools.<name>(args)` calls `call` and resolves to its result.
 */
export async function runScript(
  source: string,
  input: unknown,
  call: (name: string, args: Record<string, unknown>) => Promise<unknown>,
  given: { item?: unknown; focus?: unknown } = {},
): Promise<{ value: unknown; logs: string[] }> {
  const QuickJS = await getQuickJS()
  const runtime = QuickJS.newRuntime()
  runtime.setMemoryLimit(32 * 1024 * 1024)
  const deadline = Date.now() + CPU_MS
  runtime.setInterruptHandler(() => Date.now() > deadline)
  const vm = runtime.newContext()
  const logs: string[] = []
  // Calls still out when the script ends (it threw, or timed out): freed before the runtime is, which aborts on a leak.
  const pending = new Set<QuickJSDeferredPromise>()
  try {
    const fn = (name: string, impl: (...args: QuickJSHandle[]) => QuickJSHandle | void) => {
      const h = vm.newFunction(name, impl)
      vm.setProp(vm.global, name, h)
      h.dispose()
    }
    fn('__log', (...args) => {
      logs.push(args.map((a) => vm.getString(a)).join(' '))
    })
    fn('__call', (nameH, argsH) => {
      const promise = vm.newPromise()
      pending.add(promise)
      call(vm.getString(nameH), JSON.parse(vm.getString(argsH)))
        .then(
          (r) => settle(vm, (h) => promise.resolve(h), () => vm.newString(JSON.stringify(r ?? null))),
          (e: Error) => settle(vm, (h) => promise.reject(h), () => vm.newError(e.message)),
        )
      promise.settled.then(() => {
        pending.delete(promise)
        if (runtime.alive) runtime.executePendingJobs()
      })
      return promise.handle
    })
    const code = `(async () => {
      const show = (a) => typeof a === 'string' ? a : JSON.stringify(a)
      globalThis.console = { log: (...a) => __log(...a.map(show)), error: (...a) => __log(...a.map(show)) }
      const tools = new Proxy({}, { get: (_, name) => async (args) => JSON.parse(await __call(String(name), JSON.stringify(args ?? {}))) })
      const __input = ${JSON.stringify(input)}
      // Its comments, whatever its view (get_item leaves them out of a topic shown as notes).
      const __children = async (id) => (await tools.get_children({ item_id: id })) ?? []
      // The notes in an item that mention someone (the script itself, by default) as [id]() or [label](id): each with
      // the text after the mention ("2d"), the newest first.
      const mentions = async (parentId, mentionedId) => {
        const who = mentionedId ?? __input.id
        const out = []
        for (const c of await __children(parentId)) {
          if (c.type !== 'topic' && c.type !== 'note') continue
          const text = String(c.params.text ?? '')
          const at = [text.indexOf('[' + who + ']()'), text.indexOf('](' + who + ')')].filter((i) => i >= 0)
          if (!at.length) continue
          const end = text.indexOf(')', Math.min(...at)) + 1
          out.push({ id: c.id, by: c.createdBy, at: c.createdAt, text: text.slice(end).trim() })
        }
        return out.sort((a, b) => b.at - a.at)
      }
      // The items in an item (where they sit, or linked in), of one type if given.
      const refs = async (id, type) => (await __children(id)).filter((c) => !type || c.type === type || ((type === 'note' || type === 'task') && c.type === 'topic'))
      // The source in a function of its own, inside the one taking the arguments, so a script that declares its own
      // item (from before scripts were given one) still runs.
      const fn = async (tools, item, focus, context) => (async () => {
${source}
})()
      return JSON.stringify((await fn(tools, ${JSON.stringify(given.item ?? null)}, ${JSON.stringify(given.focus ?? null)}, __input)) ?? null)
    })()`
    const handle = vm.unwrapResult(vm.evalCode(code, 'script.js'))
    const result = vm.resolvePromise(handle)
    handle.dispose()
    runtime.executePendingJobs()
    let timer: NodeJS.Timeout | undefined
    const settled = await Promise.race([
      result,
      new Promise<never>((_, reject) => (timer = setTimeout(() => reject(new Error(`The script took longer than ${WALL_MS / 1000}s.`)), WALL_MS))),
    ]).finally(() => clearTimeout(timer))
    if (settled.error) {
      const err = vm.dump(settled.error)
      settled.error.dispose()
      throw new Error(`The script failed: ${typeof err === 'object' && err ? (err.message ?? JSON.stringify(err)) : String(err)}`)
    }
    const value = JSON.parse(vm.getString(settled.value))
    settled.value.dispose()
    return { value, logs }
  } finally {
    for (const p of pending) if (p.alive) p.dispose()
    vm.dispose()
    runtime.dispose()
  }
}

/** Settles a call's promise in the script, unless the script has ended (timed out, or failed) since it made the call. */
function settle(vm: QuickJSContext, to: (h: QuickJSHandle) => void, make: () => QuickJSHandle) {
  if (!vm.alive) return
  const h = make()
  to(h)
  h.dispose()
}
