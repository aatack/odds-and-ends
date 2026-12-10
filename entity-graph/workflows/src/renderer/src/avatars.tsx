// Avatars for bots and people: drawn here, not uploaded. Each id hashes to one of eight drawings (robot heads for bots,
// abstract marks for people) on one of eight colours from Flow's palette (branch-demo's primitives), so the same bot or
// person looks the same everywhere and always. Drawn as an `.icon`, so it takes the place of an icon at its size.

import { useId, type ReactNode } from 'react'

/** Flow's hues, each a darker and a lighter stop for the avatar's gradient. */
const HUES: [string, string][] = [
  ['#1f3acb', '#6288ef'], // blue
  ['#129b12', '#69c265'], // green
  ['#e56c00', '#ff9c5c'], // orange
  ['#b9011c', '#e36358'], // red
  ['#d6a51f', '#f7c427'], // yellow
  ['#9000a5', '#bb5bca'], // fuchsia
  ['#6d469f', '#9b7ec6'], // violet
  ['#1da8c3', '#6acbe1'], // cyan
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
const BOTS: ReactNode[] = [
  // Antenna, round eyes.
  <>
    <path d="M16 5v4" stroke={W} strokeWidth="2" strokeLinecap="round" />
    <circle cx="16" cy="5" r="1.6" fill={W} />
    <rect x="8" y="10" width="16" height="13" rx="4" fill={W} />
    <circle cx="12.5" cy="16" r="1.8" fill="currentColor" />
    <circle cx="19.5" cy="16" r="1.8" fill="currentColor" />
    <path d="M13 20h6" stroke="currentColor" strokeWidth="1.4" strokeLinecap="round" />
  </>,
  // A visor.
  <>
    <rect x="7" y="9" width="18" height="15" rx="7.5" fill={W} />
    <rect x="9.5" y="13.5" width="13" height="4" rx="2" fill="currentColor" />
    <circle cx="18.5" cy="15.5" r="1" fill={W} />
  </>,
  // One eye.
  <>
    <rect x="8" y="8" width="16" height="16" rx="5" fill={W} />
    <circle cx="16" cy="15" r="4.2" fill="currentColor" />
    <circle cx="16" cy="15" r="1.6" fill={W} />
    <path d="M12 21.5h8" stroke="currentColor" strokeWidth="1.4" strokeLinecap="round" strokeDasharray="1.5 1.5" />
  </>,
  // A triangle head.
  <>
    <path d="M16 6 26 24H6Z" fill={W} strokeLinejoin="round" stroke={W} strokeWidth="2" />
    <circle cx="13.5" cy="18" r="1.5" fill="currentColor" />
    <circle cx="18.5" cy="18" r="1.5" fill="currentColor" />
  </>,
  // A set with ears and a grille.
  <>
    <rect x="5" y="13" width="3" height="6" rx="1.5" fill={W} />
    <rect x="24" y="13" width="3" height="6" rx="1.5" fill={W} />
    <rect x="8" y="8" width="16" height="16" rx="3" fill={W} />
    <rect x="11" y="12" width="3" height="3" rx="0.8" fill="currentColor" />
    <rect x="18" y="12" width="3" height="3" rx="0.8" fill="currentColor" />
    <path d="M12 19.5h8M12 21.5h8" stroke="currentColor" strokeWidth="1" />
  </>,
  // A dome, two antennae, a smile.
  <>
    <path d="M11 9 9 5.5M21 9l2-3.5" stroke={W} strokeWidth="1.8" strokeLinecap="round" />
    <path d="M7 22a9 9 0 0 1 18 0v1H7Z" fill={W} />
    <circle cx="12.5" cy="17" r="1.6" fill="currentColor" />
    <circle cx="19.5" cy="17" r="1.6" fill="currentColor" />
    <path d="M13.5 20.2q2.5 1.8 5 0" stroke="currentColor" strokeWidth="1.3" fill="none" strokeLinecap="round" />
  </>,
  // Square eyes, teeth.
  <>
    <rect x="7" y="7" width="18" height="18" rx="6" fill={W} />
    <rect x="10.5" y="11.5" width="4" height="4" rx="1" fill="currentColor" />
    <rect x="17.5" y="11.5" width="4" height="4" rx="1" fill="currentColor" />
    <path d="M11 19.5h10v2H11Z" fill="currentColor" />
    <path d="M14.3 19.5v2M17.7 19.5v2" stroke={W} strokeWidth="0.8" />
  </>,
  // Asleep.
  <>
    <circle cx="16" cy="16.5" r="9" fill={W} />
    <path d="M10.5 15.5q2 1.6 4 0M17.5 15.5q2 1.6 4 0" stroke="currentColor" strokeWidth="1.4" fill="none" strokeLinecap="round" />
    <circle cx="16" cy="20.5" r="1.2" fill="currentColor" />
    <path d="M16 7.5V5" stroke={W} strokeWidth="1.8" strokeLinecap="round" />
  </>,
]
const PEOPLE: ReactNode[] = [
  // Sun on the horizon.
  <>
    <circle cx="16" cy="19" r="7" fill={W} />
    <rect x="0" y="19" width="32" height="13" fill="currentColor" opacity="0.55" />
  </>,
  // A crescent.
  <>
    <circle cx="16" cy="16" r="8" fill={W} />
    <circle cx="20" cy="13" r="7" fill="currentColor" />
  </>,
  // Mountains.
  <>
    <path d="M3 26 13 12l10 14Z" fill={W} />
    <path d="M14 26l7-9 8 9Z" fill={W} opacity="0.7" />
    <circle cx="23" cy="9" r="2.5" fill={W} />
  </>,
  // Waves.
  <>
    <path d="M5 12q3.7-4 7.3 0t7.4 0 7.3 0" stroke={W} strokeWidth="2.4" fill="none" strokeLinecap="round" />
    <path d="M5 18q3.7-4 7.3 0t7.4 0 7.3 0" stroke={W} strokeWidth="2.4" fill="none" strokeLinecap="round" opacity="0.8" />
    <path d="M5 24q3.7-4 7.3 0t7.4 0 7.3 0" stroke={W} strokeWidth="2.4" fill="none" strokeLinecap="round" opacity="0.6" />
  </>,
  // Three stones.
  <>
    <circle cx="10" cy="22" r="4" fill={W} />
    <circle cx="16" cy="16" r="3.2" fill={W} opacity="0.85" />
    <circle cx="21.5" cy="10.5" r="2.4" fill={W} opacity="0.7" />
  </>,
  // Rings.
  <>
    <circle cx="16" cy="16" r="9" stroke={W} strokeWidth="2" fill="none" />
    <circle cx="16" cy="16" r="5" stroke={W} strokeWidth="2" fill="none" opacity="0.8" />
    <circle cx="16" cy="16" r="1.6" fill={W} />
  </>,
  // Half and half.
  <>
    <circle cx="16" cy="16" r="9" fill="none" stroke={W} strokeWidth="2" />
    <path d="M16 7a9 9 0 0 1 0 18Z" fill={W} />
  </>,
  // A flower.
  <>
    <circle cx="16" cy="10.5" r="4" fill={W} opacity="0.9" />
    <circle cx="16" cy="21.5" r="4" fill={W} opacity="0.9" />
    <circle cx="10.5" cy="16" r="4" fill={W} opacity="0.9" />
    <circle cx="21.5" cy="16" r="4" fill={W} opacity="0.9" />
    <circle cx="16" cy="16" r="2.6" fill="currentColor" />
  </>,
]

/** Which drawing and colour an id has: a bot's `bot:<id>` actor is the bot. */
export function avatarOf(id: string, bot: boolean): { drawing: ReactNode; hue: [string, string]; bot: boolean } {
  const h = hash(id.replace(/^bot:/, ''))
  const set = bot ? BOTS : PEOPLE
  return { drawing: set[h % set.length], hue: HUES[(h >>> 3) % HUES.length], bot }
}

/**
 * A bot's or person's avatar, at an icon's size (`.icon`), or filling its box (`fill`: the chat's 28px circle).
 * Bots are rounded squares, people circles.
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
          <stop offset="0" stopColor={hue[1]} />
          <stop offset="1" stopColor={hue[0]} />
        </linearGradient>
        <clipPath id={`${grad}-c`}>{bot ? <rect width="32" height="32" rx="9" /> : <circle cx="16" cy="16" r="16" />}</clipPath>
      </defs>
      <g clipPath={`url(#${grad}-c)`}>
        <rect width="32" height="32" fill={`url(#${grad})`} />
        {drawing}
      </g>
    </svg>
  )
}
