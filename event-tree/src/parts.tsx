import { useEntity } from 'egdb-client/react'
import { useEffect, useRef, type MouseEvent, type RefObject } from 'react'
import { go } from './actions'
import { dateText } from './dates'
import { ICONS } from './icons'
import { last, nodeOf, parent, tree, waysTo, type Decision, type FileRef } from './model'

// Small pieces that both views use

export const Icon = ({ name }: { name: string }) => (
  <i className="icon">
    <svg viewBox="0 0 20 20">{ICONS[name] ?? ICONS.note}</svg>
  </i>
)
export const Glyph = ({ d }: { d: string }) => (
  <svg viewBox="0 0 20 20">
    <path d={d} />
  </svg>
)
export function IconButton({ name, d, kind = '', disabled, onClick }: { name: string; d: string; kind?: string; disabled?: boolean; onClick(): void }) {
  return (
    <button className={`sq ${kind}`} title={name} aria-label={name} disabled={disabled} onClick={onClick}>
      <Glyph d={d} />
    </button>
  )
}

export const nameOf = (id: string) => nodeOf(id).name
export const sinceText = (d: Decision) => (d.due ? `Expected by ${dateText(d.due)}` : `Since ${dateText(d.at)}`)
export const filesOf = (id: string) => nodeOf(id).files.flatMap((f) => tree().files.get(f) ?? [])

/** Addresses come from the database, so only web pages become links. */
export const safe = (url: string | undefined) => (url && /^https?:\/\//.test(url) ? url : undefined)
const siteOf = (url: string) => (/^https?:\/\/([\w-]+\.)*github\.com\//.test(url) ? 'github' : /^https?:\/\/([\w-]+\.)*slack\.com\//.test(url) ? 'slack' : 'note')
const openIn = { github: 'Open in GitHub', slack: 'Open in Slack', note: 'Open the original' }
/** The link to the original message or change, or null. */
export function sourceOf(id: string) {
  const url = safe(nodeOf(id).source)
  return url ? { url, icon: siteOf(url), label: openIn[siteOf(url)] } : null
}

export const otherPlaces = (path: string) => waysTo(last(path)).filter((p) => p !== path && p !== tree().root)
/** The other places that an item is in. */
export function AlsoIn({ path }: { path: string }) {
  const other = otherPlaces(path)
  if (!other.length) return null
  return (
    <>
      <span>Also in</span>
      {other.map((p) => (
        <button key={p} className="cut" onClick={() => go(p)}>
          {nameOf(last(parent(p)))}
        </button>
      ))}
    </>
  )
}

/** A picture keeps its place while its data loads. */
export function Picture({ file }: { file: FileRef }) {
  const data = useEntity(file.blob!).values?.data
  const src = typeof data === 'string' && data.startsWith('data:image/') ? data : undefined
  return (
    <a className="pic" href={safe(file.url)} target="_blank" rel="noopener" style={{ aspectRatio: `${file.width ?? 16}/${file.height ?? 9}` }}>
      <img src={src} alt={file.name} />
    </a>
  )
}

/** Whether a click was on the thing itself, and not on a control in it or the end of a text selection. */
export const isPlain = (e: MouseEvent) => !(e.target as Element).closest('a,button,form') && getSelection()?.isCollapsed !== false

/** React's own wheel events can't stop the browser from scrolling. */
export function useWheel(ref: RefObject<HTMLElement | null>, onWheel: (e: WheelEvent) => void) {
  const now = useRef(onWheel)
  useEffect(() => {
    now.current = onWheel
  })
  useEffect(() => {
    const el = ref.current!
    const roll = (e: WheelEvent) => {
      e.preventDefault()
      now.current(e)
    }
    el.addEventListener('wheel', roll, { passive: false })
    return () => el.removeEventListener('wheel', roll)
  }, [ref])
}
