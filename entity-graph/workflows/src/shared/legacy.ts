// Reading an older build's values, as the engine and the window (egdb-client's records) both do.

type Values = Record<string, unknown>

/**
 * An older build's `task` and `note` as the topic they are now, read and never rewritten (so the older build still reads
 * them): a task's `title` is its `text`; a note keeps its checkbox (`open`) and shows its notes.
 */
export function legacyValues(x: Values): Values {
  if (x.type === 'task') {
    const { title, cancelled: _c, data: _d, ...rest } = x
    return { ...rest, type: 'topic', text: rest.text ?? title }
  }
  if (x.type === 'note') return { ...x, type: 'topic', display: x.display ?? 'notes' }
  return x
}
