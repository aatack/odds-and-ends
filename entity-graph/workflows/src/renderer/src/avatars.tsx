// Avatars for bots and people: drawn here, not uploaded. Each id hashes to one of eight drawings (simple faces for bots,
// abstract busts for people) on one of eight colours from Flow's palette (branch-demo's primitives), so the same bot or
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
// People: a head and shoulders, each with its own hair or look; hair in the avatar's colour, over the white.
const body = <path d="M5 33c0-6.8 4.9-10.5 11-10.5S27 26.2 27 33Z" fill={W} />
const head = <circle cx="16" cy="13" r="5.5" fill={W} />
const C = 'currentColor'
const PEOPLE: ReactNode[] = [
  // Plain.
  <>
    {body}
    {head}
  </>,
  // A bun.
  <>
    {body}
    <circle cx="16" cy="6.2" r="2.7" fill={W} />
    {head}
    <path d="M10.6 12.2a5.5 5.5 0 0 1 10.8 0Z" fill={C} opacity="0.85" />
  </>,
  // A side parting.
  <>
    {body}
    {head}
    <path d="M10.5 12.6a5.5 5.5 0 0 1 11 0c-3.4-.3-6-1.6-7.4-3.4-1 1.7-2.2 2.8-3.6 3.4Z" fill={C} opacity="0.9" />
  </>,
  // Long hair.
  <>
    <path d="M9.3 13a6.7 6.7 0 0 1 13.4 0v8.5H9.3Z" fill={C} opacity="0.55" />
    {body}
    {head}
  </>,
  // A beanie.
  <>
    {body}
    {head}
    <path d="M10.2 12.2a5.8 5.8 0 0 1 11.6 0Z" fill={C} />
    <circle cx="16" cy="6" r="1.5" fill={W} />
  </>,
  // Glasses.
  <>
    {body}
    {head}
    <circle cx="13.6" cy="13.4" r="1.7" fill="none" stroke={C} strokeWidth="1.1" />
    <circle cx="18.4" cy="13.4" r="1.7" fill="none" stroke={C} strokeWidth="1.1" />
    <path d="M15.3 13.3h1.4" stroke={C} strokeWidth="1.1" />
  </>,
  // Curls.
  <>
    {body}
    <circle cx="11.3" cy="10" r="2.4" fill={W} />
    <circle cx="14.4" cy="7.9" r="2.5" fill={W} />
    <circle cx="17.8" cy="7.9" r="2.5" fill={W} />
    <circle cx="20.8" cy="10" r="2.3" fill={W} />
    {head}
    <path d="M11 11.5q2.5-2.2 5-1t5 1" stroke={C} strokeWidth="1" fill="none" opacity="0.5" />
  </>,
  // A ponytail.
  <>
    {body}
    <circle cx="22.4" cy="9.2" r="2.5" fill={C} opacity="0.7" />
    {head}
    <path d="M10.5 12.5a5.5 5.5 0 0 1 11 0Z" fill={C} opacity="0.85" />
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
