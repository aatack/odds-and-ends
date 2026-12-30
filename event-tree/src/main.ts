import '@fontsource-variable/inter/index.css'
import './style.css'
import { EgdbClient, EgdbError } from 'egdb-client'
import { answerOps, isReady, needsMore, optionsOf } from './answers'
import { drawColumns, stepColumns } from './columns'
import { connect } from './db'
import { drawDial } from './dial'
import { drawGraph, fold, toggle, wasDragged } from './graph'
import { chromeHtml, fillPictures } from './html'
import { decision, last, openUnder, parent, reachable, tree, visible, waysTo } from './model'
import { $, act, db, draftOf, isLive, setDays, ui, within, type DrawOptions } from './ui'

// ---- Drawing

function draw(options: DrawOptions = {}) {
  setDays()
  while (ui.focus !== tree().root && !reachable(ui.focus)) ui.focus = parent(ui.focus) || tree().root
  $('#view').hidden = ui.look !== 'graph'
  $('#cols').hidden = ui.look !== 'cols'
  drawChrome()
  if (ui.look === 'graph') drawGraph(options)
  else drawColumns(options.quick ?? false)
  fillPictures()
}
function drawChrome() {
  const html = chromeHtml(page > 0, page < lastPage())
  for (const key of ['turns', 'crumbs', 'look'] as const) if ($(`#${key}`).innerHTML !== html[key]) $(`#${key}`).innerHTML = html[key]
  const when = $('#when')
  when.innerHTML = html.when
  when.classList.toggle('past', !isLive())
  when.setAttribute('aria-expanded', String(ui.dialing))
  const toast = $('#toast')
  toast.hidden = !ui.toast
  toast.innerHTML = html.toast
  drawDial()
}
function say(text: string, undo?: () => void) {
  ui.toast = { text, undo }
  if (ui.focus) drawChrome()
}

// ---- Moving about. The address holds the path of the open item

let page: number = history.state?.page ?? 0
const lastPage = () => Number(sessionStorage.getItem('pages') ?? 0)
const address = (path: string) => `#${path.split('/').slice(1).join('/')}`
const pathHere = () => [tree().root, location.hash.slice(1)].filter(Boolean).join('/')

function go(path: string) {
  ui.toast = null
  if (ui.look === 'cols') ui.seek = path
  if (path !== ui.focus) {
    ui.roamed = false
    page += 1
    sessionStorage.setItem('pages', String(page))
    history.pushState({ page }, '', address(path))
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
function setDay(day: number) {
  ui.day = within(day)
  ui.toast = null
  ui.focus = ui.wish
  draw()
}
function openDial(on: boolean) {
  ui.dialing = on
  if (ui.look === 'graph') draw()
  else drawChrome()
}
Object.assign(act, { draw, go, setDay, openDial })

addEventListener('popstate', (e) => {
  page = e.state?.page ?? 0
  ui.focus = ui.wish = pathHere()
  ui.roamed = false
  ui.toast = null
  draw()
})
addEventListener('resize', () => draw({ quick: true }))
document.addEventListener('visibilitychange', () => {
  const { today } = ui
  setDays()
  if (!document.hidden && today !== ui.today) draw({ quick: true })
})

// ---- Answers

function answer(id: string) {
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
function choose(id: string, i: number, path: string | undefined) {
  const d = decision(id)
  if (!d) return
  const draft = draftOf(id)
  if (!needsMore(optionsOf(d)[i])) {
    draft.on = i
    return answer(id)
  }
  draft.on = draft.on === i ? null : i
  draft.picks = []
  if (ui.look === 'cols' && visible(last(ui.focus)).includes(id)) ui.cursor.set(ui.focus, id)
  draw({ anchor: path })
  const here = [...document.querySelectorAll<HTMLElement>(`[data-opt="${id}:${i}"]`)].find((x) => x.offsetParent && !x.closest('[inert]'))
  if (!here) return
  if (ui.look === 'cols') here.closest('.item')?.scrollIntoView({ block: 'nearest' })
  here.closest('.opts')?.querySelector<HTMLElement>('textarea,[type=date]')?.focus({ preventScroll: true })
}
/** The nearest item that holds everything the item waits for. */
function goToWait(from: string) {
  const ways = openUnder(last(from)).map((d) => waysTo(d.id).find((w) => w.startsWith(`${from}/`))!.split('/'))
  const same = ways.reduce((a, w) => {
    const end = a.findIndex((x, i) => x !== w[i])
    return end < 0 ? a : a.slice(0, end)
  })
  go(same.join('/'))
}

// ---- Clicks and keys

document.addEventListener('click', (e) => {
  const at = e.target as HTMLElement
  const near = (key: string) => at.closest<HTMLElement>(`[data-${key}]`)?.dataset[key]
  if (ui.look === 'graph' && at.closest('#view') && wasDragged()) return
  let v: string | undefined
  if (near('undo') !== undefined) return ui.toast?.undo?.()
  if ((v = near('turn'))) return history.go(Number(v))
  if ((v = near('look'))) {
    ui.look = v === 'graph' ? 'graph' : 'cols'
    localStorage.setItem('look', ui.look)
    ui.roamed = false
    return draw({ quick: true })
  }
  if (near('live') !== undefined) return setDay(ui.today)
  if ((v = near('go') ?? near('alone'))) return go(v)
  if ((v = near('wait'))) return goToWait(v)
  if ((v = near('shut'))) return fold(v)
  if ((v = near('opt'))) return choose(v.split(':')[0], Number(v.split(':')[1]), near('path'))
  if ((v = near('person'))) {
    draftOf(v).person = near('name')
    return answer(v)
  }
  if ((v = near('answer'))) return answer(v)
  if (at.closest('a,.top,.day,.toast,button,textarea,select,input,label,.form') || !getSelection()?.isCollapsed) return
  if (ui.look === 'graph') return (v = near('path')) && toggle(v)
  const row = near('row')
  const col = near('col')
  // In a column to the left, the row that is open leads back there
  if (row && !(col !== ui.focus && `${ui.focus}/`.startsWith(`${row}/`))) return go(row)
  if (col && col !== ui.focus) go(col)
})
document.addEventListener('input', (e) => {
  const input = e.target as HTMLInputElement
  const { f, pick } = input.dataset
  const send = input.closest('.form')?.querySelector<HTMLButtonElement>('.go')
  const d = send && decision(send.dataset.answer!)
  if (!d) return
  const draft = draftOf(d.id)
  if (f === 'date' || f === 'text' || f === 'draft') draft[f] = input.value
  else if (pick) draft.picks = input.checked ? [...draft.picks, Number(pick)] : draft.picks.filter((n) => n !== Number(pick))
  send.disabled = !isReady(optionsOf(d)[draft.on!], draft)
})
document.addEventListener('keydown', (e) => {
  const at = e.target as HTMLElement
  if (e.key === 'Escape') return ui.dialing ? openDial(false) : out()
  if (e.key === 'Enter' && !e.shiftKey && at.matches('.write textarea,.form input[type=date]')) {
    e.preventDefault()
    return at.closest('.form')!.querySelector<HTMLButtonElement>('.go')!.click()
  }
  if (at.matches('textarea,select,input:not([type=checkbox])') || e.metaKey || e.ctrlKey || e.altKey) return
  if (ui.look === 'cols' && stepColumns(e)) return e.preventDefault()
  if (e.key === 'ArrowLeft' || e.key === 'ArrowRight') {
    e.preventDefault()
    setDay(ui.day + (e.key === 'ArrowLeft' ? -1 : 1))
  } else if ((e.key === 'Enter' || e.key === ' ') && at.matches('.n')) {
    e.preventDefault()
    toggle(at.dataset.path!)
  }
})

// ---- Start

const LOST = 'The database does not answer. Trying again.'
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
  if (ui.focus) drawChrome()
}
async function start() {
  const failed = (error: unknown) => {
    if (ui.focus && error instanceof EgdbError && (error.kind === 'network' || (error.status ?? 0) >= 500)) void waitForDatabase()
  }
  try {
    const font = document.fonts.load('340 14px "Inter Variable"')
    db.current = await connect(client, () => ui.focus && draw(), failed)
    await font
  } catch (error) {
    console.error(error)
    $('#toast').hidden = false
    $('#toast').textContent = LOST
    setTimeout(start, 1000)
    return
  }
  ui.focus = ui.wish = pathHere()
  history.replaceState({ page }, '')
  draw({ quick: true })
}
void start()
