export const DAY = 86_400_000

/** A day is a whole number: days since 1 January 1970, in UTC. */
export const dayOf = (ms: number) => Math.floor(ms / DAY)

const show = (ms: number, options: Intl.DateTimeFormatOptions) => new Date(ms).toLocaleDateString('en-GB', { ...options, timeZone: 'UTC' })

/** The year shows only when the day and month alone could mean another one. */
export const dateText = (ms: number) =>
  show(ms, { day: 'numeric', month: 'short', ...(Math.abs(Date.now() - ms) > 300 * DAY && { year: 'numeric' }) })
export const timeText = (ms: number) => `${dateText(ms)}, ${new Date(ms).toISOString().slice(11, 16)} UTC`
export const weekdayText = (day: number) => show(day * DAY, { weekday: 'short', day: 'numeric', month: 'short' }).replace(',', '')
export const dayText = (day: number) => dateText(day * DAY)
export const monthText = (day: number) => show(day * DAY, { month: 'short' })
export const dateOf = (day: number) => new Date(day * DAY).getUTCDate()
export const weekdayOf = (day: number) => new Date(day * DAY).getUTCDay()
