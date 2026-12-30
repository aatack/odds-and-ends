import { answerOps, isReady, needsMore, optionsOf, type Draft } from './answers'
import { decision, last, layerOf, openUnder, parent, tree, visible, waysTo } from './model'
import { chosen, db, draftOf, draw, setDays, ui, within, type Look } from './state'

// Everything that a person can do on the page

export function say(text: string, undo?: () => void) {
  ui.toast = { text, undo }
  if (ui.focus) draw()
}

// ---- Moving about. The address holds the path of the open item

const address = (path: string) => `#${path.split('/').slice(1).join('/')}`
const pathHere = () => [tree().root, location.hash.slice(1)].filter(Boolean).join('/')

/** Opens the item in the address. */
export function arrive(quick = false) {
  ui.page = history.state?.page ?? 0
  ui.pages = Number(sessionStorage.getItem('pages') ?? 0)
  history.replaceState({ page: ui.page }, '')
  ui.focus = ui.wish = pathHere()
  ui.roamed = false
  ui.toast = null
  draw({ quick })
}
export function go(path: string) {
  ui.toast = null
  if (ui.look === 'cols') ui.seek = path
  if (path !== ui.focus) {
    ui.roamed = false
    ui.page = ui.pages = ui.page + 1
    sessionStorage.setItem('pages', String(ui.pages))
    history.pushState({ page: ui.page }, '', address(path))
  }
  ui.focus = ui.wish = path
  draw()
}
function out() {
  if (ui.focus !== tree().root) return go(parent(ui.focus))
  if (ui.look !== 'graph' || !ui.open.size) return
  ui.open.clear()
  ui.roamed = false
  ui.toast = null
  draw()
}
export function setLook(look: Look) {
  ui.look = look
  localStorage.setItem('look', look)
  ui.roamed = false
  draw({ quick: true })
}
export function setDay(day: number) {
  ui.day = within(day)
  ui.toast = null
  ui.focus = ui.wish
  draw()
}
export function openDial(on: boolean) {
  ui.dialing = on
  draw()
}
/** The nearest item that holds everything the item waits for. */
export function goToWait(from: string) {
  const ways = openUnder(last(from)).map((d) => waysTo(d.id).find((w) => w.startsWith(`${from}/`))!.split('/'))
  const same = ways.reduce((a, w) => {
    const end = a.findIndex((x, i) => x !== w[i])
    return end < 0 ? a : a.slice(0, end)
  })
  go(same.join('/'))
}

// ---- Opening and closing in place, in the graph

export function unfold(path: string) {
  ui.open.add(path)
  ui.toast = null
  ui.roamed = true
  draw({ anchor: path })
}
export function fold(path: string) {
  for (const p of [...ui.open]) if (p === path || p.startsWith(`${path}/`)) ui.open.delete(p)
  ui.toast = null
  if (`${ui.focus}/`.startsWith(`${path}/`)) return go(parent(path))
  ui.roamed = true
  draw({ anchor: path })
}

// ---- Answers

export function edit(id: string, change: Partial<Draft>) {
  Object.assign(draftOf(id), change)
  draw({ move: false })
}
export function answer(id: string) {
  const d = decision(id)
  const draft = draftOf(id)
  const option = d && optionsOf(d)[draft.on ?? -1]
  if (!d || !option || !isReady(option, draft)) return
  const before = ui.focus
  const { ops, undo, says, added } = answerOps(d, option, draft)
  // The new event can be in a layer above this one
  const ids = before.split('/')
  const homes = tree().homes.get(id) ?? []
  const up = ids.findLastIndex((x) => homes.includes(x))
  const home = up < 0 || !added ? before : ids.slice(0, up + 1).join('/')
  const save = (what: typeof ops) => db.current.write(what).catch(() => say('That was not saved.'))
  void save(ops)
  ui.drafts.delete(id)
  if (added) ui.cursor.set(home, added)
  go(ui.look === 'cols' || (last(before) === id && added) ? home : before)
  say(says, () => {
    void save(undo)
    go(before)
  })
}
/** Takes an answer. One that needs more first opens its form. `path` is the card it is on, in the graph. */
export function choose(id: string, i: number, path?: string) {
  const draft = draftOf(id)
  if (!needsMore(optionsOf(decision(id)!)[i])) {
    draft.on = i
    return answer(id)
  }
  draft.on = draft.on === i ? null : i
  draft.picks = []
  ui.asking = id
  if (ui.look === 'cols' && visible(last(ui.focus)).includes(id)) ui.cursor.set(ui.focus, id)
  draw({ anchor: path, move: path ? undefined : false })
}

// ---- Keys

function pick(i: number) {
  const { order } = layerOf(last(ui.focus))
  const id = order[Math.min(Math.max(i, 0), order.length - 1)]
  if (!id || id === chosen(ui.focus)) return
  ui.cursor.set(ui.focus, id)
  ui.toast = null
  ui.seek = ui.focus
  draw()
}
/** The row that is one screen away. */
function pageFrom(at: number, way: number) {
  const box = document.querySelector(`[data-col="${ui.focus}"] .scroll`)!
  const items = [...box.querySelectorAll<HTMLElement>('.item')]
  const room = box.clientHeight - 140
  let i = at
  while (items[i + way] && Math.abs(items[i + way].offsetTop - items[at].offsetTop) < room) i += way
  return i === at ? at + way : i
}
const KEYS: Record<string, string> = { w: 'ArrowUp', k: 'ArrowUp', s: 'ArrowDown', j: 'ArrowDown', a: 'ArrowLeft', h: 'ArrowLeft', d: 'ArrowRight', l: 'ArrowRight', Enter: 'ArrowRight' }
/** The arrow keys, WASD and HJKL move between rows and columns. Answers whether the key did something. */
function step(e: KeyboardEvent): boolean {
  if (e.key === 'Enter' && (e.target as Element).closest('button,a')) return false
  const key = KEYS[e.key] ?? e.key
  // While the date strip is open, left and right change the day
  if (ui.dialing && (e.key === 'ArrowLeft' || e.key === 'ArrowRight')) return false
  const { order } = layerOf(last(ui.focus))
  const id = chosen(ui.focus)
  const at = order.indexOf(id)
  if (key === 'ArrowUp') pick(at - 1)
  else if (key === 'ArrowDown') pick(at + 1)
  else if (key === 'Home') pick(0)
  else if (key === 'End') pick(order.length - 1)
  else if (key === 'PageUp' || key === 'PageDown') pick(pageFrom(at, key === 'PageUp' ? -1 : 1))
  else if (key === 'ArrowLeft') {
    if (ui.focus !== tree().root) go(parent(ui.focus))
  } else if (key === 'ArrowRight') {
    if (id) go(`${ui.focus}/${id}`)
  } else return false
  return true
}
function onKey(e: KeyboardEvent) {
  if (e.key === 'Escape') return ui.dialing ? openDial(false) : out()
  if ((e.target as Element).matches('textarea,select,input:not([type=checkbox])') || e.metaKey || e.ctrlKey || e.altKey) return
  if (ui.look === 'cols' && step(e)) return e.preventDefault()
  if (e.key !== 'ArrowLeft' && e.key !== 'ArrowRight') return
  e.preventDefault()
  setDay(ui.day + (e.key === 'ArrowLeft' ? -1 : 1))
}

/** The keys, the browser's back and forward, the window's size and the clock. */
export function listen() {
  document.addEventListener('keydown', onKey)
  addEventListener('popstate', () => arrive())
  addEventListener('resize', () => draw({ quick: true }))
  document.addEventListener('visibilitychange', () => {
    const { today } = ui
    setDays()
    if (!document.hidden && today !== ui.today) draw({ quick: true })
  })
}
