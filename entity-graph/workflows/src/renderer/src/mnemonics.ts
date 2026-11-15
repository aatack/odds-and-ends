// A menu's access keys, as Windows gives them: each option's is the first character of its label that no option
// before it has taken, and pressing it is pressing the option. The fixed options choose first, in order, and then the
// dynamic ones (suggestions, a type's actions), so a fixed option's key never moves. W, A, S and D move round the menu,
// so no option takes them; nor do spaces or punctuation. An option with nothing left to take has no key.

/** The keys that move round a menu (up, left, down, right), which no option takes. */
export const MENU_MOVES = 'wasd'

/** For each label, the index of its access key in it, or null. */
export function mnemonics(options: { label: string; dynamic?: boolean }[]): (number | null)[] {
  const taken = new Set(MENU_MOVES)
  const keys: (number | null)[] = options.map(() => null)
  const order = [...options.keys()].sort((a, b) => Number(!!options[a].dynamic) - Number(!!options[b].dynamic) || a - b)
  for (const i of order) {
    const label = options[i].label.toLowerCase()
    for (let at = 0; at < label.length; at++) {
      const c = label[at]
      if (!/[\p{L}\p{N}]/u.test(c) || taken.has(c)) continue
      taken.add(c)
      keys[i] = at
      break
    }
  }
  return keys
}
