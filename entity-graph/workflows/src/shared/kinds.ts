// What each item type says of an item, for the window and the backend alike: its line (`describe`), what it says in
// a chat (`said`), and whether it is a blocker. Pure, with no schema: the engine's item types (engine/itemTypes.ts) take
// these, and add what only the backend needs (params, docs, expand).

/** What a type says of an item. */
export interface Kind {
  /** A blocker (a script, bot or person): open while it lasts. */
  blocking: boolean
  /** One line saying what it is, from its params: its summary, and how a prompt names it. */
  describe: (params: Record<string, unknown>) => string
  /**
   * What it says in the chat (for a blocker, once an older build ended it; not called when cancelled). Null to say
   * nothing. Left out, it says `describe`.
   */
  said?: (params: Record<string, unknown>, data: Record<string, unknown>) => string | null
}

/** When, to the minute, from a Slack ts or any time slack.ts reads. */
const at = (when: unknown) => {
  const s = String(when)
  const ms = /^\d{9,10}(\.\d+)?$/.test(s) ? Number(s) * 1000 : Date.parse(s)
  return Number.isNaN(ms) ? s : new Date(ms).toLocaleString([], { dateStyle: 'medium', timeStyle: 'short' })
}

export const KINDS: Record<string, Kind> = {
  topic: { blocking: false, describe: (p) => String(p.text ?? '') },
  script: {
    blocking: true,
    describe: (p) => String(p.name ?? p.description ?? 'Script'),
    said: (p, d) => (d.error ? `The script failed: ${d.error}` : `${p.name ?? p.description ?? 'Script'}: done`),
  },
  bot: { blocking: true, describe: (p) => String(p.name ?? 'Bot') },
  user: { blocking: true, describe: (p) => String(p.name || p.username || 'Person') },
  github_pr: { blocking: false, describe: (p) => String(p.title || (p.number ? `${p.repo ?? ''}#${p.number}` : (p.url ?? 'Pull request'))) },
  link: { blocking: false, describe: (p) => String(p.title || p.url || 'Link') },
  slack_message: {
    blocking: false,
    describe: (p) => (p.title ? String(p.title) : p.link ? `Slack message ${p.link}` : `Slack message ${p.ts} in ${p.channel}`),
  },
  slack_channel: { blocking: false, describe: (p) => (p.title ? String(p.title) : `Slack ${p.channel}, ${at(p.oldest)} to ${p.latest ? at(p.latest) : 'now'}`) },
  file: { blocking: false, describe: (p) => String(p.title || p.name || p.path || 'File') },
}

/** A type the app has nothing special for: its name from its likeliest value. */
export const genericKind = (name: string): Kind => ({ blocking: false, describe: (p) => String(p.title ?? p.name ?? p.text ?? p.url ?? name) })

/** What a type says of an item: its own, or the generic one. */
export const kindOf = (type: string): Kind => (Object.prototype.hasOwnProperty.call(KINDS, type) ? KINDS[type] : genericKind(type))
