// Computers: a desktop in the cloud that a bot drives by screenshot, mouse and keyboard (E2B Desktop, by an API key).
// An Integration (integrations.ts) in the shape every integration takes. The app adds only the computer: the bot is the
// model, looking at screenshots and choosing what to click (topic 63673f8f "Computer use agents").
//
// A computer is an item whose id is the provider's id for it (E2B's sandbox id), made by computer_start with its stream
// URL. Whether it is running, paused or stopped is never stored: it is asked of the provider (`status`). Every computer
// pauses itself TIMEOUT_MS after it starts or resumes, whatever anyone asks, and is kept paused PAUSED_KEPT_MS.

import { PNG } from 'pngjs'
import { z } from 'zod'
import type { Engine } from './engine'
import type { Action, Integration } from './integrations'

export const COMPUTERS_ID = 'computers'
/** Where an E2B API key is made. */
export const E2B_KEYS = 'https://e2b.dev/dashboard?tab=keys'
/** How long a computer runs after it starts or resumes: fixed, for every computer. */
export const TIMEOUT_MS = 30 * 60_000
/** How long E2B keeps a paused computer, unused, before deleting it. */
export const PAUSED_KEPT_MS = 7 * 86_400_000
/** The screen every computer has, so a screenshot's pixels are the screen's and nothing is scaled. */
export const SCREEN: [number, number] = [1280, 800]

export type ComputerState = 'running' | 'paused' | 'stopped'
export interface ComputerStatus {
  state: ComputerState
  /** When it pauses itself (ms), while it runs. */
  endsAt: number | null
}

/** One step on a computer's screen. */
export type ComputerAction =
  | { click: [number, number]; button?: 'left' | 'right' | 'middle'; double?: boolean; hold?: string }
  | { move: [number, number] }
  | { drag: [number, number][]; hold?: string }
  | { scroll: [number, number]; dy: number }
  | { type: string }
  | { key: string }
  | { wait: number }

/** What the app needs of whatever provides computers: E2B now, another (Cua, for Windows) later. */
export interface ComputerProvider {
  /** Starts one: its id, and the address of its live screen. */
  start(opts: { template?: string }): Promise<{ id: string; streamUrl: string }>
  status(id: string): Promise<ComputerStatus>
  pause(id: string): Promise<void>
  /** Resumes it, for TIMEOUT_MS more; a new stream address if its stream had to start again. */
  resume(id: string): Promise<{ streamUrl: string | null }>
  stop(id: string): Promise<void>
  /**
   * What its addresses (its stream's) need sent as headers, asked of the provider each time, never stored: E2B's
   * traffic token, if it has one. Only while it runs.
   */
  streamHeaders(id: string): Promise<Record<string, string>>
  screenshot(id: string): Promise<Uint8Array>
  act(id: string, action: ComputerAction): Promise<void>
  run(id: string, command: string): Promise<{ stdout: string; stderr: string; exit_code: number }>
  readFile(id: string, path: string): Promise<string>
  writeFile(id: string, path: string, text: string): Promise<void>
}

const NOT_SET = `Computers are not set up: put an E2B API key on the Integrations page (Computers). Make one at ${E2B_KEYS}.`

/** E2B Desktop, with the key from the Integrations page. */
export function e2bProvider(engine: Engine): ComputerProvider {
  const apiKey = () => {
    const key = engine.settings.integrationValue(COMPUTERS_ID, 'e2b_api_key', true)
    if (!key) throw new Error(NOT_SET)
    return key
  }
  type Desktop = import('@e2b/desktop').Sandbox
  const sdk = () => import('@e2b/desktop')
  // Connections to computers running now. Never one to a paused computer: connecting would resume it.
  const open = new Map<string, Desktop>()
  const notFound = (e: unknown) => /not ?found|404/i.test(`${(e as Error)?.name} ${(e as Error)?.message}`)
  const status = async (id: string): Promise<ComputerStatus> => {
    const { Sandbox } = await sdk()
    try {
      const info = await Sandbox.getInfo(id, { apiKey: apiKey() })
      return { state: info.state, endsAt: info.state === 'running' ? new Date(info.endAt).getTime() : null }
    } catch (e) {
      if (notFound(e)) return { state: 'stopped', endsAt: null }
      throw e
    }
  }
  const desktop = async (id: string): Promise<Desktop> => {
    const known = open.get(id)
    if (known) return known
    const s = await status(id)
    if (s.state !== 'running') throw new Error(`Computer ${id} is ${s.state}${s.state === 'paused' ? ': resume it first (computer_resume)' : ''}.`)
    const { Sandbox } = await sdk()
    // No timeoutMs: connecting to a running computer must not move when it stops.
    const d = await Sandbox.connect(id, { apiKey: apiKey() })
    open.set(id, d)
    return d
  }
  /** Runs `fn` on the computer; if it has gone since it was connected to, says so. */
  const on = async <T>(id: string, fn: (d: Desktop) => Promise<T>): Promise<T> => {
    const d = await desktop(id)
    try {
      return await fn(d)
    } catch (e) {
      open.delete(id)
      const s = await status(id).catch(() => null)
      if (s && s.state !== 'running') throw new Error(`Computer ${id} is ${s.state}.`)
      throw e
    }
  }
  const startStream = async (d: Desktop): Promise<string> => {
    await d.stream.start({ requireAuth: true })
    return d.stream.getUrl({ authKey: d.stream.getAuthKey(), resize: 'scale' })
  }
  return {
    async start({ template }) {
      const { Sandbox } = await sdk()
      // At its timeout it pauses, not dies: kept, memory and disk, for PAUSED_KEPT_MS, to be resumed as it was.
      const opts = { apiKey: apiKey(), timeoutMs: TIMEOUT_MS, resolution: SCREEN, lifecycle: { onTimeout: 'pause' as const, autoResume: false, pausedRetentionMs: PAUSED_KEPT_MS } }
      const d = template ? await Sandbox.create(template, opts) : await Sandbox.create(opts)
      open.set(d.sandboxId, d)
      return { id: d.sandboxId, streamUrl: await startStream(d) }
    },
    status,
    async pause(id) {
      const { Sandbox } = await sdk()
      open.delete(id)
      await Sandbox.pause(id, { apiKey: apiKey() })
    },
    async resume(id) {
      const s = await status(id)
      if (s.state === 'stopped') throw new Error(`Computer ${id} is stopped: start a new one.`)
      const { Sandbox } = await sdk()
      // Connecting resumes a paused computer, for TIMEOUT_MS. A running one is left as it is.
      const d = await Sandbox.connect(id, { apiKey: apiKey(), ...(s.state === 'paused' ? { timeoutMs: TIMEOUT_MS } : {}) })
      open.set(id, d)
      // Its stream comes back with it; started again only if it didn't.
      const streamUrl = await startStream(d).catch(() => null)
      return { streamUrl }
    },
    async stop(id) {
      const { Sandbox } = await sdk()
      open.delete(id)
      await Sandbox.kill(id, { apiKey: apiKey() })
    },
    streamHeaders: (id) => on(id, async (d): Promise<Record<string, string>> => (d.trafficAccessToken ? { 'e2b-traffic-access-token': d.trafficAccessToken } : {})),
    screenshot: (id) => on(id, (d) => d.screenshot('bytes')),
    act: (id, a) =>
      on(id, async (d) => {
        if ('click' in a) {
          const [x, y] = a.click
          await holding(d, a.hold, async () => {
            if (a.double) await d.doubleClick(x, y)
            else if (a.button === 'right') await d.rightClick(x, y)
            else if (a.button === 'middle') await d.middleClick(x, y)
            else await d.leftClick(x, y)
          })
        } else if ('move' in a) await d.moveMouse(a.move[0], a.move[1])
        else if ('drag' in a) {
          const [first, ...rest] = a.drag
          if (!first || !rest.length) throw new Error('A drag needs at least two points.')
          await holding(d, a.hold, async () => {
            await d.moveMouse(first[0], first[1])
            await d.mousePress('left')
            for (const [x, y] of rest) await d.moveMouse(x, y)
            await d.mouseRelease('left')
          })
        } else if ('scroll' in a) {
          await d.moveMouse(a.scroll[0], a.scroll[1])
          if (a.dy) await d.scroll(a.dy > 0 ? 'down' : 'up', Math.abs(a.dy))
        } else if ('type' in a) {
          // xdotool type drops newlines: each line is typed, with Return between.
          const lines = a.type.split(/\r?\n/)
          for (const [i, line] of lines.entries()) {
            if (i) await xkey(d, 'Return')
            if (line) await d.write(line)
          }
        } else if ('key' in a) await xkey(d, a.key.split('+').map(keysym).join('+'))
        else if ('wait' in a) await d.wait(a.wait)
      }),
    run: (id, command) =>
      on(id, async (d) => {
        try {
          const r = await d.commands.run(command)
          return { stdout: r.stdout, stderr: r.stderr, exit_code: r.exitCode }
        } catch (e) {
          // A command that exits non-zero throws, with its result.
          const r = e as { stdout?: string; stderr?: string; exitCode?: number }
          if (typeof r.exitCode === 'number') return { stdout: r.stdout ?? '', stderr: r.stderr ?? '', exit_code: r.exitCode }
          throw e
        }
      }),
    readFile: (id, path) => on(id, (d) => d.files.read(path)),
    writeFile: (id, path, text) => on(id, async (d) => void (await d.files.write(path, text))),
  }
}

/** A key's X keysym: common names, any case (E2B's own mapping lowercases the rest, so "Return" became "return", which X has no key for). */
const KEYSYMS: Record<string, string> = {
  ctrl: 'Control_L', control: 'Control_L', alt: 'Alt_L', shift: 'Shift_L', super: 'Super_L', meta: 'Meta_L', cmd: 'Super_L', win: 'Super_L',
  enter: 'Return', return: 'Return', esc: 'Escape', escape: 'Escape', tab: 'Tab', space: 'space', backspace: 'BackSpace',
  delete: 'Delete', del: 'Delete', insert: 'Insert', home: 'Home', end: 'End', pageup: 'Page_Up', page_up: 'Page_Up',
  pagedown: 'Page_Down', page_down: 'Page_Down', up: 'Up', down: 'Down', left: 'Left', right: 'Right', menu: 'Menu',
}
export const keysym = (k: string): string => {
  const t = k.trim()
  const f = /^f(\d{1,2})$/i.exec(t)
  return KEYSYMS[t.toLowerCase()] ?? (f ? `F${f[1]}` : t)
}

/** Presses keys with xdotool; a key X has no name for fails, rather than being ignored as xdotool does. */
async function xkey(d: { commands: { run: (cmd: string) => Promise<{ stderr: string }> } }, keys: string): Promise<void> {
  if (!/^[\w+]+$/.test(keys)) throw new Error(`Not a key: ${keys}.`)
  const r = await d.commands.run(`xdotool key -- ${keys}`)
  const bad = /No such key name '([^']*)'/.exec(r.stderr)
  if (bad) throw new Error(`No such key: ${bad[1]}. Use a name like enter, tab, esc, ctrl+s, or an X keysym.`)
}

/** Runs `fn` with keys held down (`hold`: "ctrl", "ctrl+shift"), let go of afterwards whatever happens: a ctrl+click. */
async function holding(d: { commands: { run: (cmd: string) => Promise<{ stderr: string }> } }, hold: string | undefined, fn: () => Promise<void>): Promise<void> {
  if (!hold) return fn()
  const keys = hold.split('+').map(keysym).join(' ')
  if (!/^[\w ]+$/.test(keys)) throw new Error(`Not a key: ${hold}.`)
  const r = await d.commands.run(`xdotool keydown -- ${keys}`)
  const bad = /No such key name '([^']*)'/.exec(r.stderr)
  try {
    if (bad) throw new Error(`No such key: ${bad[1]}.`)
    await fn()
  } finally {
    await d.commands.run(`xdotool keyup -- ${keys}`)
  }
}

/** The PNG with a red dot (ringed in white, to show on red) at each point. */
export function drawDots(png: Uint8Array, dots: [number, number][]): Uint8Array {
  if (!dots.length) return png
  const img = PNG.sync.read(Buffer.from(png))
  const paint = (x: number, y: number, rgb: [number, number, number]) => {
    if (x < 0 || y < 0 || x >= img.width || y >= img.height) return
    const i = (img.width * y + x) << 2
    img.data[i] = rgb[0]
    img.data[i + 1] = rgb[1]
    img.data[i + 2] = rgb[2]
    img.data[i + 3] = 255
  }
  for (const [cx, cy] of dots) {
    const x0 = Math.round(cx)
    const y0 = Math.round(cy)
    for (let dy = -6; dy <= 6; dy++)
      for (let dx = -6; dx <= 6; dx++) {
        const r2 = dx * dx + dy * dy
        if (r2 <= 16) paint(x0 + dx, y0 + dy, [255, 0, 0])
        else if (r2 <= 36) paint(x0 + dx, y0 + dy, [255, 255, 255])
      }
  }
  return new Uint8Array(PNG.sync.write(img))
}

/** An action's answer that is a picture: the MCP server sends it as an image, with the rest as text. */
export interface ImageAnswer {
  image: { data: string; mimeType: string }
  [key: string]: unknown
}
export const isImageAnswer = (x: unknown): x is ImageAnswer => {
  const i = (x as { image?: { data?: unknown; mimeType?: unknown } } | null)?.image
  return !!i && typeof i.data === 'string' && typeof i.mimeType === 'string' && i.mimeType.startsWith('image/')
}

const point = z.tuple([z.number(), z.number()])
const hold = z.string().describe('Keys held down through it, joined with +: "ctrl" for a ctrl+click, "shift", "ctrl+shift".')
const action = z.union([
  z.object({ click: point, button: z.enum(['left', 'right', 'middle']).optional(), double: z.boolean().optional(), hold: hold.optional() }).strict(),
  z.object({ move: point }).strict(),
  z.object({ drag: z.array(point).min(2), hold: hold.optional() }).strict(),
  z.object({ scroll: point, dy: z.number().describe('Clicks of the wheel: positive scrolls down, negative up.') }).strict(),
  z.object({ type: z.string() }).strict(),
  z.object({ key: z.string().describe('A key, or keys held together joined with +: "enter", "ctrl+s".') }).strict(),
  z.object({ wait: z.number().max(10_000).describe('Milliseconds.') }).strict(),
])
/** What happens to a computer over time, as the tools tell it. */
const LIFE =
  `It pauses itself ${TIMEOUT_MS / 60_000} minutes after it starts or resumes (nothing is lost: computer_resume brings it back as it was), ` +
  `and a paused computer is kept ${PAUSED_KEPT_MS / 86_400_000} days unused, then deleted. Pause it (computer_pause) when you stop using it; ` +
  'stop it (computer_stop, which destroys it) only when nothing on it is needed.'
const computerId = z.string().describe("The computer's id (computer_start answers it).")

/** The computer item, if this is one; the provider's id is the item's. */
function computerItem(engine: Engine, id: string): string {
  const info = engine.info(id)
  if (!info || info.type !== 'computer') throw new Error(`${id} is not a computer.`)
  return id
}

async function shot(engine: Engine, id: string, dots: [number, number][] = []) {
  const png = drawDots(await engine.computers.screenshot(id), dots)
  return { image: { data: Buffer.from(png).toString('base64'), mimeType: 'image/png' }, width: SCREEN[0], height: SCREEN[1] } satisfies ImageAnswer
}

const tools: Action[] = [
  {
    name: 'computer_start',
    unsafe: true,
    description:
      `Start a computer: a Linux desktop in the cloud (E2B), ${SCREEN[0]}×${SCREEN[1]}, that you drive by screenshot, mouse and keyboard. ` +
      `It costs money while it runs. ${LIFE} Answers { id }: the id of ` +
      'its item, which shows its screen live. It sits in no topic: pin it where it is used.',
    input: { name: z.string().optional().describe('What it is for.'), template: z.string().optional().describe("An E2B template; E2B's desktop if left out.") },
    run: async (a, { engine, actor }) => {
      const { id, streamUrl } = await engine.computers.start({ template: a.template as string | undefined })
      if (!engine.info(id)) {
        const set = (key: string, value: string) => ({ set: { entity: id, key, value } })
        await engine.write(
          [set('type', 'computer'), set('provider', 'e2b'), set('stream_url', streamUrl), ...(a.name ? [set('name', String(a.name))] : []), ...(a.template ? [set('template', String(a.template))] : [])],
          actor,
        )
      }
      return { id }
    },
  },
  {
    name: 'computer_screenshot',
    unsafe: false,
    description:
      `The computer's screen now, as an image, ${SCREEN[0]}×${SCREEN[1]}: its pixels are the coordinates computer_act takes. ` +
      'With `dots`, a red dot is drawn at each point: to check where a click would land before making it.',
    input: { computer_id: computerId, dots: z.array(point).optional().describe('Points [x, y] to mark with a red dot.') },
    run: async (a, { engine }) => shot(engine, computerItem(engine, String(a.computer_id)), (a.dots as [number, number][] | undefined) ?? []),
  },
  {
    name: 'computer_act',
    unsafe: false,
    description:
      'Do steps on the computer, in order, then answer its screen as an image. Each step is one of: { click: [x, y], button?, double? }, ' +
      '{ move: [x, y] }, { drag: [[x, y], …] }, { scroll: [x, y], dy } (dy: wheel clicks, positive down), { type: "text" }, ' +
      '{ key: "ctrl+s" } or { wait: ms }. A click or drag takes `hold`, keys held down through it: { click: [x, y], hold: "ctrl" } is a ctrl+click. ' +
      'Coordinates are screen pixels, as the screenshot shows them. A paused computer must be resumed (computer_resume) first.',
    input: { computer_id: computerId, actions: z.array(action).min(1) },
    run: async (a, { engine }) => {
      const id = computerItem(engine, String(a.computer_id))
      for (const step of a.actions as ComputerAction[]) await engine.computers.act(id, step)
      return shot(engine, id)
    },
  },
  {
    name: 'computer_run',
    unsafe: false,
    description: 'Run a shell command on the computer: answers { stdout, stderr, exit_code }.',
    input: { computer_id: computerId, command: z.string() },
    run: async (a, { engine }) => engine.computers.run(computerItem(engine, String(a.computer_id)), String(a.command)),
  },
  {
    name: 'computer_file',
    unsafe: false,
    description: 'Read a text file on the computer; with `write`, write that text to it instead.',
    input: { computer_id: computerId, path: z.string(), write: z.string().optional() },
    run: async (a, { engine }) => {
      const id = computerItem(engine, String(a.computer_id))
      if (typeof a.write === 'string') {
        await engine.computers.writeFile(id, String(a.path), a.write)
        return 'Written.'
      }
      return engine.computers.readFile(id, String(a.path))
    },
  },
  {
    name: 'computer_pause',
    unsafe: false,
    description: `Pause the computer: its memory, disk and open windows are kept, it costs nothing to run, and it is resumed as it was (computer_resume). A paused computer is kept ${PAUSED_KEPT_MS / 86_400_000} days unused, then deleted.`,
    input: { computer_id: computerId },
    run: async (a, { engine }) => {
      await engine.computers.pause(computerItem(engine, String(a.computer_id)))
      return 'Paused.'
    },
  },
  {
    name: 'computer_resume',
    unsafe: true,
    description: `Resume a paused computer, as it was (windows, files, memory), for ${TIMEOUT_MS / 60_000} minutes before it pauses itself again.`,
    input: { computer_id: computerId },
    run: async (a, { engine, actor }) => resume(engine, computerItem(engine, String(a.computer_id)), actor),
  },
  {
    name: 'computer_stop',
    unsafe: false,
    description: 'Stop the computer and destroy it, disk and all, for good: only when its work is done and nothing on it is needed (to keep it, pause it). Its item stays, saying it has stopped.',
    input: { computer_id: computerId },
    run: async (a, { engine }) => {
      await engine.computers.stop(computerItem(engine, String(a.computer_id)))
      return 'Stopped.'
    },
  },
]

/** Resumes a computer, writing its stream's new address if it has one. */
export async function resume(engine: Engine, id: string, actor: string): Promise<string> {
  const { streamUrl } = await engine.computers.resume(id)
  if (streamUrl && streamUrl !== engine.info(id)?.params.stream_url) await engine.write([{ set: { entity: id, key: 'stream_url', value: streamUrl } }], actor)
  return 'Resumed.'
}

export const computers: Integration = {
  id: COMPUTERS_ID,
  name: 'Computers',
  description: `Linux desktops in the cloud (E2B Desktop) that bots drive by screenshot, mouse and keyboard. Each is a **computer** item that shows its screen live. Billed by E2B by the second while running; ${LIFE}`,
  auth: {
    kind: 'token',
    instructions: `Sign in to E2B and make an API key on [E2B's API keys page](${E2B_KEYS}), then put it below. A new account comes with free credit.`,
  },
  setup: [{ key: 'e2b_api_key', label: 'E2B API key', instructions: `It starts with \`e2b_\`. [Make one here](${E2B_KEYS}).`, secret: true }],
  tools,
  triggers: [],
  status: async (engine) => {
    const key = engine.settings.integrationValue(COMPUTERS_ID, 'e2b_api_key', true)
    if (!key) throw new Error(NOT_SET)
    const { Sandbox } = await import('@e2b/desktop')
    const running = await Sandbox.list({ apiKey: key }).nextItems()
    return `Signed in to E2B: ${running.length} computer${running.length === 1 ? '' : 's'} running or paused`
  },
}
