// Avatars for bots and people: drawn here, not uploaded. Each id hashes to one of eight drawings (simple faces for bots,
// abstract a plain head and shoulders for people) on one of eight colours from Flow's palette (branch-demo's primitives), so the same bot or
// person looks the same everywhere and always. Drawn as an `.icon`, so it takes the place of an icon at its size.

import { useId, type ReactNode } from 'react'

/** Flow's hues, muted (less saturated, a little lighter), each a deeper and a softer stop for the avatar. */
const HUES: [string, string][] = [
  ['#5b72c2', '#8a9cd6'], // blue
  ['#5a946a', '#88b895'], // green
  ['#c4834f', '#dcaa81'], // orange
  ['#bb6767', '#d49696'], // red
  ['#bf9d4c', '#d8bf84'], // yellow
  ['#9c6597', '#bf97ba'], // fuchsia
  ['#7f6eaa', '#a698c8'], // violet
  ['#4f97a6', '#85bcc7'], // cyan
]

/** FNV-1a: the same id always gives the same number. */
function hash(s: string): number {
  let h = 0x811c9dc5
  for (let i = 0; i < s.length; i++) {
    h ^= s.charCodeAt(i)
    h = Math.imul(h, 0x01000193)
  }
  return h >>> 0
}

const W = '#fff'
// Each drawn in a 32×32 box, white on the colour.
// Bots: a face and little else, in white, so they sit with the rest of the icons.
const eyes = (y: number, r = 1.9, gap = 4.5) => (
  <>
    <circle cx={16 - gap} cy={y} r={r} fill={W} />
    <circle cx={16 + gap} cy={y} r={r} fill={W} />
  </>
)
const BOTS: ReactNode[] = [
  // Round eyes.
  eyes(16),
  // Round eyes, an antenna.
  <>
    {eyes(17.5)}
    <circle cx="16" cy="9" r="1.6" fill={W} />
  </>,
  // A visor, an antenna (a bar alone read as a no-entry sign).
  <>
    <rect x="10.5" y="15" width="11" height="3.4" rx="1.7" fill={W} />
    <path d="M16 12V9" stroke={W} strokeWidth="1.6" strokeLinecap="round" />
    <circle cx="16" cy="8.4" r="1.4" fill={W} />
  </>,
  // One eye.
  <circle cx="16" cy="16" r="3.2" fill={W} />,
  // Square eyes.
  <>
    <rect x="9.5" y="13.5" width="4" height="4" rx="1" fill={W} />
    <rect x="18.5" y="13.5" width="4" height="4" rx="1" fill={W} />
  </>,
  // Eyes and a mouth.
  <>
    {eyes(14.5, 1.7)}
    <rect x="12.5" y="19.5" width="7" height="1.8" rx="0.9" fill={W} />
  </>,
  // Asleep.
  <path d="M9.5 15.5q2 1.8 4 0M18.5 15.5q2 1.8 4 0" stroke={W} strokeWidth="1.8" fill="none" strokeLinecap="round" />,
  // Wide eyes.
  eyes(16, 2.4, 5),
]
// People: a head and shoulders and nothing more, set a little differently in each.
const bust = (hx: number, hy: number, hr: number, sw: number, sy: number) => (
  <>
    <path d={`M${16 - sw} 33c0-${(33 - sy) * 0.75} ${sw * 0.45}-${33 - sy} ${sw}-${33 - sy}s${sw} ${(33 - sy) * 0.25} ${sw} ${33 - sy}Z`} fill={W} />
    <circle cx={hx} cy={hy} r={hr} fill={W} />
  </>
)
const PEOPLE: ReactNode[] = [
  bust(16, 13, 5.5, 11, 22.5),
  bust(16, 12.5, 5, 10, 22),
  bust(16, 13.5, 6, 12, 23.5),
  bust(15, 13, 5.2, 11, 22.5),
  bust(17, 13, 5.2, 11, 22.5),
  bust(16, 12, 4.6, 9.5, 21),
  bust(16, 14, 5.8, 12.5, 24),
  bust(16, 13, 5, 11.5, 22),
]

/** Which drawing and colour an id has: a bot's `bot:<id>` actor is the bot. */
export function avatarOf(id: string, bot: boolean): { drawing: ReactNode; hue: [string, string]; bot: boolean } {
  const h = hash(id.replace(/^bot:/, ''))
  const set = bot ? BOTS : PEOPLE
  return { drawing: set[h % set.length], hue: HUES[(h >>> 3) % HUES.length], bot }
}

/**
 * A bot's or person's avatar, at an icon's size (`.icon`), or filling its box (`fill`: the chat's 28px circle).
 * Both are circles: a bot a plain face on a flat colour, a person a mark on a gradient.
 */
export function Avatar({ id, bot, name, fill = false }: { id: string; bot: boolean; name?: string; fill?: boolean }) {
  const { drawing, hue } = avatarOf(id, bot)
  // Its own ids, per copy: the same avatar drawn twice must not point at the other's (hidden, it would draw nothing).
  const grad = `av${useId().replace(/[^\w-]/g, '')}`
  return (
    <svg className={`${fill ? 'avatar-fill' : 'icon'} avatar-svg`} viewBox="0 0 32 32" role="img" aria-label={name} style={{ color: hue[0] }}>
      {name && <title>{name}</title>}
      <defs>
        <linearGradient id={grad} x1="0" y1="0" x2="1" y2="1">
          <stop offset="0" stopColor={bot ? hue[0] : hue[1]} />
          <stop offset="1" stopColor={hue[0]} />
        </linearGradient>
        <clipPath id={`${grad}-c`}>
          <circle cx="16" cy="16" r="16" />
        </clipPath>
      </defs>
      <g clipPath={`url(#${grad}-c)`}>
        <rect width="32" height="32" fill={`url(#${grad})`} />
        {drawing}
      </g>
    </svg>
  )
}
