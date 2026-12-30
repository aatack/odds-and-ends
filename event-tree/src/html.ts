import { both, isReady, needsMore, optionsOf } from './answers'
import { dateText, dayText } from './dates'
import { ICONS } from './icons'
import { decision, nodeOf, parent, textOf as plainTextOf, tree, last, waysTo, type Decision, type FileRef } from './model'
import { db, draftOf, isLive, ui } from './ui'

const CODES: Record<string, string> = { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }
/** Everything that comes from the database goes through this before it goes into HTML. */
export const esc = (s: unknown) => String(s).replace(/[&<>"']/g, (c) => CODES[c])
const link = (url: string | undefined) => (url && /^https?:\/\//.test(url) ? esc(url) : undefined)

export const icon = (name: string) => `<i class="icon"><svg viewBox="0 0 20 20">${ICONS[name] ?? ICONS.note}</svg></i>`
export const sq = (d: string) => `<svg viewBox="0 0 20 20"><path d="${d}"/></svg>`
export const textOf = (id: string) => esc(plainTextOf(id))
export const nameOf = (id: string) => esc(nodeOf(id).name)
export const waitingFor = (who: string[]) => esc(both(who))

/** The other places that an item is in, as links. */
export function alsoIn(path: string) {
  const other = waysTo(last(path)).filter((p) => p !== path && p !== tree().root)
  if (!other.length) return ''
  return `<span>Also in</span>${other.map((p) => `<button class="cut" data-go="${p}">${nameOf(last(parent(p)))}</button>`).join('')}`
}
const siteOf = (url: string) => (/^https?:\/\/([\w-]+\.)*github\.com\//.test(url) ? 'github' : /^https?:\/\/([\w-]+\.)*slack\.com\//.test(url) ? 'slack' : 'note')
const openIn = { github: 'Open in GitHub', slack: 'Open in Slack', note: 'Open the original' }

/** The link to the original message or change, or null. */
export function sourceOf(id: string) {
  const url = link(nodeOf(id).source)
  return url ? { url, icon: siteOf(url), label: openIn[siteOf(url)] } : null
}
export const filesOf = (id: string): FileRef[] => nodeOf(id).files.map((f) => tree().files.get(f)).filter((f): f is FileRef => !!f)
export const refHtml = (url: string, name: string, label: string) =>
  `<a class="ref" href="${url}" target="_blank" rel="noopener">${icon(name)}<span>${label}</span></a>`
export const fileHtml = (f: FileRef) => refHtml(link(f.url) ?? '#', f.number ? 'github' : 'picture', `${f.number ? `#${f.number} ` : ''}${esc(f.name)}`)
/** A picture keeps its place while its data loads. */
export const pictureHtml = (f: FileRef) =>
  `<a class="pic" href="${link(f.url) ?? '#'}" target="_blank" rel="noopener" style="aspect-ratio:${f.width ?? 16}/${f.height ?? 9}"><img data-blob="${esc(f.blob)}" alt="${esc(f.name)}"></a>`

const pictures = new Map<string, string>()
export function fillPictures() {
  for (const img of document.querySelectorAll<HTMLImageElement>('img[data-blob]:not([src])')) {
    const id = img.dataset.blob!
    const known = pictures.get(id)
    if (known) img.src = known
    else if (known === undefined) {
      pictures.set(id, '')
      void db.current
        .blob(id)
        .then((data) => (data ? pictures.set(id, data) : pictures.delete(id)) && fillPictures())
        .catch(() => pictures.delete(id))
    }
  }
}

const GO = sq('M4 10h11M11 6l4 4-4 4')
export const sinceText = (d: Decision) => (d.due ? `Expected by ${dateText(d.due)}` : `Since ${dateText(d.at)}`)

/** The answers to a decision, as lines of text. An answer that needs more has a line under it that asks. */
export function askHtml(d: Decision, plain = false) {
  if (!isLive()) return `<div class="opts"><button class="opt" data-live>${GO}<span>Go to Live to answer</span></button></div>`
  const draft = draftOf(d.id)
  const lines = optionsOf(d).map((o, i) => {
    const on = !plain && draft.on === i
    const line = `<button class="opt" data-opt="${d.id}:${i}" ${needsMore(o) ? `aria-expanded="${on}"` : ''}>${GO}<span>${esc(o.label)}</span></button>`
    return on && needsMore(o) ? `${line}<div class="form">${formHtml(d, i)}</div>` : line
  })
  return `<div class="opts">${lines.join('')}</div>`
}
function formHtml(d: Decision, i: number) {
  const o = optionsOf(d)[i]
  const f = draftOf(d.id)
  const send = `<button class="go" data-answer="${d.id}" ${isReady(o, f) ? '' : 'disabled'}>${esc(o.button ?? 'Save')}</button>`
  if (o.person) return `<span>${esc(o.person)}</span>${tree().people.map((p) => `<button class="who" data-person="${d.id}" data-name="${esc(p)}">${esc(p)}</button>`).join('')}`
  if (o.date) {
    const soon = new Date(Date.now() + 86_400_000).toISOString().slice(0, 10)
    return `<label>${esc(o.date)}<input type="date" data-f="date" min="${soon}" value="${esc(f.date ?? '')}"></label>${send}`
  }
  if (o.pick) {
    const ticks = o.pick.map((t, n) => `<label><input type="checkbox" data-pick="${n}" ${f.picks.includes(n) ? 'checked' : ''}>${esc(t)}</label>`)
    return `<div class="ticks">${ticks.join('')}</div>${send}`
  }
  const key = o.draft ? 'draft' : 'text'
  return `<div class="write"><textarea rows="1" data-f="${key}" aria-label="${esc(o.text ?? 'Message')}" placeholder="${esc(o.text ?? '')}">${esc(f[key] ?? o.draft ?? '')}</textarea>${send}</div>`
}

/** The top bar and the message at the bottom. */
export function chromeHtml(back: boolean, forward: boolean) {
  const { root } = tree()
  const ids = ui.focus.split('/')
  const turn = (n: number, name: string, d: string, on: boolean) => `<button class="sq" data-turn="${n}" title="${name}" aria-label="${name}" ${on ? '' : 'disabled'}>${sq(d)}</button>`
  const crumb = (id: string, i: number, all: string[]) =>
    i === all.length - 1 ? `<b title="${nameOf(id)}">${nameOf(id)}</b>` : `<button title="${nameOf(id)}" data-go="${ids.slice(0, i + 2).join('/')}">${nameOf(id)}</button><i>/</i>`
  return {
    turns: `${turn(-1, 'Back', 'M12.500 4.500 7 10l5.500 5.500', back)}${turn(1, 'Forward', 'M7.500 4.500 13 10l-5.500 5.500', forward)}<button class="sq" data-go="${root}" title="Home" aria-label="Home" ${ui.focus === root ? 'disabled' : ''}>${sq('M3.500 9.500 10 4l6.500 5.500M5.500 8v8h9V8')}</button>`,
    crumbs: ids.slice(1).map(crumb).join(''),
    look: (['graph', 'cols'] as const).map((k) => `<button data-look="${k}" aria-pressed="${ui.look === k}">${k === 'graph' ? 'Graph' : 'Columns'}</button>`).join(''),
    when: `<i></i>${isLive() ? 'Live' : dayText(ui.day)}`,
    toast: ui.toast ? `<span>${esc(ui.toast.text)}</span>${ui.toast.undo ? '<button data-undo>Undo</button>' : ''}` : '',
  }
}
export const decisionOf = (path: string) => decision(last(path))
