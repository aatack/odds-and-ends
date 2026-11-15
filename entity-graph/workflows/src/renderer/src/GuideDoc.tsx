import { useAtom } from 'jotai'
import { atomWithStorage } from 'jotai/utils'
import { Check, ChevronLeft, ChevronRight, Copy } from 'lucide-react'
import { useEffect, useMemo, useRef, useState } from 'react'
import { guide, homeSections, type Guide, type Reader } from '../../shared/paradigm'
import { GoContext, Markdown } from './components/ui/Markdown'

/** Which reader the guides are shown for: kept, and the same on every page that has one. */
const readerAtom = atomWithStorage<Reader>('workflows.home.reader', 'human')

/**
 * A page's guide (shared/paradigm.ts), at its top. *For people*: Home as cards, one a step, and the other guides as
 * markdown; each with buttons to the places it names and its keys drawn as keys. *For bots*: the markdown the
 * `paradigm` tool answers, rendered, with a button to copy it. Given `people`, only the people's, with no toggle (an
 * empty inbox shows Help so).
 */
export function GuideDoc({ page, onGo, mobile, people }: { page: Guide; onGo: (place: string) => void; mobile?: boolean; people?: boolean }) {
  const [chosen, setReader] = useAtom(readerAtom)
  const reader: Reader = people ? 'human' : chosen
  const [copied, setCopied] = useState(false)
  const text = useMemo(() => guide(page, reader), [page, reader])
  const copy = () =>
    void navigator.clipboard.writeText(guide(page, 'agent')).then(() => {
      setCopied(true)
      setTimeout(() => setCopied(false), 1500)
    })
  return (
    <div className={`home-doc ${reader}`}>
      {!people && <div className="home-readers" role="tablist">
        {(['human', 'agent'] as Reader[]).map((r) => (
          <button key={r} data-ui role="tab" aria-selected={r === reader} className={r === reader ? 'chosen' : ''} onClick={() => setReader(r)}>
            {r === 'human' ? 'For people' : 'For bots'}
          </button>
        ))}
      </div>}
      {reader === 'human' ? (
        <GoContext.Provider value={onGo}>{page === 'home' ? <HomeCards mobile={mobile} /> : <Markdown text={text} />}</GoContext.Provider>
      ) : (
        <div className="home-bots">
          <button data-ui className="home-copy" title="Copy what bots are told: the paradigm tool's answer" onClick={copy}>
            {copied ? <Check className="icon" /> : <Copy className="icon" />}
            {copied ? 'Copied' : 'Copy'}
          </button>
          <Markdown text={text} />
        </div>
      )}
    </div>
  )
}

/** Which of Home's cards is showing: kept, so coming back to Home finds the same one. */
const cardAtom = atomWithStorage<number>('workflows.home.card', 0)

/**
 * Home's sections for a person, a card at a time. The tabs above go straight to one; the arrows (and the arrow keys,
 * or a swipe on a phone) go one along.
 */
function HomeCards({ mobile }: { mobile?: boolean }) {
  const sections = useMemo(() => homeSections('human'), [])
  const [stored, setAt] = useAtom(cardAtom)
  const at = Math.min(Math.max(stored, 0), sections.length - 1)
  const go = (i: number) => setAt(Math.min(Math.max(i, 0), sections.length - 1))
  // The arrow keys, anywhere but in a text box.
  const step = useRef((by: number) => go(at + by))
  step.current = (by) => go(at + by)
  useEffect(() => {
    const onKey = (ev: KeyboardEvent) => {
      if (ev.ctrlKey || ev.metaKey || ev.altKey || ev.shiftKey) return
      const t = ev.target as HTMLElement | null
      if (t && (t.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(t.tagName))) return
      if (ev.key !== 'ArrowRight' && ev.key !== 'ArrowLeft') return
      ev.preventDefault()
      step.current(ev.key === 'ArrowRight' ? 1 : -1)
    }
    window.addEventListener('keydown', onKey)
    return () => window.removeEventListener('keydown', onKey)
  }, [])
  // A sideways swipe on a phone.
  const touch = useRef<{ x: number; y: number } | null>(null)
  const s = sections[at]
  return (
    <div className="home-cards">
      <div className="home-steps" role="tablist">
        {sections.map((x, i) => (
          <button
            key={x.title}
            data-ui
            role="tab"
            aria-selected={i === at}
            aria-label={x.title}
            title={x.title}
            className={`home-step ${i === at ? 'chosen' : ''}`}
            onClick={() => go(i)}
          >
            {mobile ? null : x.step ? `${x.step}. ${x.title}` : x.title}
          </button>
        ))}
      </div>
      <div
        className="home-card"
        onTouchStart={(ev) => (touch.current = { x: ev.touches[0].clientX, y: ev.touches[0].clientY })}
        onTouchEnd={(ev) => {
          const from = touch.current
          touch.current = null
          if (!from) return
          const dx = ev.changedTouches[0].clientX - from.x
          const dy = ev.changedTouches[0].clientY - from.y
          if (Math.abs(dx) > 50 && Math.abs(dx) > 2 * Math.abs(dy)) go(at + (dx < 0 ? 1 : -1))
        }}
      >
        <div className="home-card-kicker">{s.step ? `Step ${s.step} of 4` : at === 0 ? 'The loop' : at === sections.length - 1 ? 'Everything else' : 'Outside the loop'}</div>
        <h2>{s.title}</h2>
        <Markdown text={s.body} />
      </div>
      <div className="home-card-nav">
        <button data-ui className="home-arrow" disabled={at === 0} onClick={() => go(at - 1)} aria-label="Previous card">
          <ChevronLeft className="icon" />
          {!mobile && at > 0 && sections[at - 1].title}
        </button>
        <span className="muted">
          {at + 1} / {sections.length}
        </span>
        <button data-ui className="home-arrow" disabled={at === sections.length - 1} onClick={() => go(at + 1)} aria-label="Next card">
          {!mobile && at < sections.length - 1 && sections[at + 1].title}
          <ChevronRight className="icon" />
        </button>
      </div>
    </div>
  )
}
