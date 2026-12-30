import { useLayoutEffect, useRef } from 'react'
import { answer, choose, edit, setDay } from './actions'
import { isReady, needsMore, optionsOf, type Draft } from './answers'
import { tree, type Decision, type Option } from './model'
import { Glyph } from './parts'
import { draftOf, isLive, ui } from './state'

const GO = 'M4 10h11M11 6l4 4-4 4'

/** The answers to a decision, as lines of text. An answer that needs more has a form under it. */
export function Ask({ d, plain = false, path }: { d: Decision; plain?: boolean; path?: string }) {
  if (!isLive()) {
    return (
      <div className="opts">
        <button className="opt" onClick={() => setDay(ui.today)}>
          <Glyph d={GO} />
          <span>Go to Live to answer</span>
        </button>
      </div>
    )
  }
  const draft = draftOf(d.id)
  return (
    <div className="opts">
      {optionsOf(d).flatMap((o, i) => {
        const more = needsMore(o)
        const on = more && !plain && draft.on === i
        return [
          <button key={i} className="opt" aria-expanded={more ? on : undefined} onClick={() => choose(d.id, i, path)}>
            <Glyph d={GO} />
            <span>{o.label}</span>
          </button>,
          on && <Form key={`${i} form`} id={d.id} o={o} draft={draft} />,
        ]
      })}
    </div>
  )
}

function Form({ id, o, draft }: { id: string; o: Option; draft: Draft }) {
  const form = useRef<HTMLFormElement>(null)
  useLayoutEffect(() => {
    if (ui.asking !== id) return
    ui.asking = null
    if (ui.look === 'cols') form.current!.closest('.item')?.scrollIntoView({ block: 'nearest' })
    form.current!.querySelector<HTMLElement>('textarea,[type=date]')?.focus({ preventScroll: true })
  }, [id])
  const send = (
    <button className="go" disabled={!isReady(o, draft)}>
      {o.button ?? 'Save'}
    </button>
  )
  const field = () => {
    if (o.person) {
      const give = (person: string) => {
        draft.person = person
        answer(id)
      }
      return (
        <>
          <span>{o.person}</span>
          {tree().people.map((p) => (
            <button key={p} type="button" className="who" onClick={() => give(p)}>
              {p}
            </button>
          ))}
        </>
      )
    }
    if (o.date) {
      const soon = new Date(Date.now() + 86_400_000).toISOString().slice(0, 10)
      return (
        <>
          <label>
            {o.date}
            <input type="date" min={soon} value={draft.date ?? ''} onChange={(e) => edit(id, { date: e.target.value })} />
          </label>
          {send}
        </>
      )
    }
    if (o.pick) {
      return (
        <>
          <div className="ticks">
            {o.pick.map((t, n) => (
              <label key={n}>
                <input type="checkbox" checked={draft.picks.includes(n)} onChange={(e) => edit(id, { picks: e.target.checked ? [...draft.picks, n] : draft.picks.filter((x) => x !== n) })} />
                {t}
              </label>
            ))}
          </div>
          {send}
        </>
      )
    }
    const key = o.draft ? 'draft' : 'text'
    return (
      <div className="write">
        <textarea
          rows={1}
          aria-label={o.text ?? 'Message'}
          placeholder={o.text}
          value={draft[key] ?? o.draft ?? ''}
          onChange={(e) => edit(id, { [key]: e.target.value })}
          onKeyDown={(e) => {
            if (e.key !== 'Enter' || e.shiftKey || e.nativeEvent.isComposing) return
            e.preventDefault()
            form.current!.requestSubmit()
          }}
        />
        {send}
      </div>
    )
  }
  return (
    <form
      ref={form}
      className="form"
      noValidate
      onSubmit={(e) => {
        e.preventDefault()
        answer(id)
      }}
    >
      {field()}
    </form>
  )
}
