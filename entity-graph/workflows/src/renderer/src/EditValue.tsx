import { useRef, useState } from 'react'
import type { ItemInfo } from '../../shared/types'
import { api } from './useWorkflows'
import { modalOpen } from './state/ui'
import { TextInput } from './TextInput'
import type { Editing } from './sizes'

type Act = (fn: () => Promise<unknown>) => Promise<void>

/**
 * One of an item's values, edited where its card is (a topic's `text`, anything else's name): Enter (or leaving the box)
 * writes it, Shift+Enter is a new line, and Escape leaves it as it was. A topic's words are never cleared this way;
 * anything else's value, emptied, is cleared.
 */
export function EditValue({ info, valueKey, editing, act }: { info: ItemInfo; valueKey: string; editing: Editing; act: Act }) {
  const value = info.params[valueKey]
  const before = typeof value === 'string' ? value : value === undefined || value === null ? '' : JSON.stringify(value)
  const [draft, setDraft] = useState(before)
  const done = useRef(false)
  const finish = (save: boolean) => {
    if (done.current) return
    done.current = true
    editing.onDone()
    if (!save || draft === before) return
    if (info.type === 'topic' && valueKey === 'text' && !draft.trim()) return
    void act(() => api().setValue(info.id, valueKey, draft.trim() ? draft : null))
  }
  return (
    <TextInput
      autoFocus
      className="bubble-edit"
      value={draft}
      mentions={editing.mentions}
      onText={setDraft}
      onFocus={(t) => t.target.setSelectionRange(t.target.value.length, t.target.value.length)}
      // Not when the `@` finder took the focus: it gives it back.
      onBlur={() => !modalOpen() && finish(true)}
      onKeyDown={(k) => {
        if (k.key === 'Enter' && !k.shiftKey) {
          k.preventDefault()
          finish(true)
        } else if (k.key === 'Escape') {
          k.preventDefault()
          k.stopPropagation()
          finish(false)
        }
      }}
    />
  )
}
