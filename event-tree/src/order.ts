export interface Line {
  a: string
  b: string
}

/** The lines without those that would close a loop, so that "cause before effect" always has an answer. */
export function withoutLoops(lines: readonly Line[]): Line[] {
  const next = new Map<string, string[]>()
  const reaches = (from: string, to: string, seen = new Set<string>()): boolean => {
    if (from === to) return true
    if (seen.has(from)) return false
    seen.add(from)
    return (next.get(from) ?? []).some((id) => reaches(id, to, seen))
  }
  return lines.filter(({ a, b }) => {
    if (reaches(b, a)) return false
    next.set(a, [...(next.get(a) ?? []), b])
    return true
  })
}

/** The exact search doubles in cost with each item, so a longer layer gets a good order instead of the best one. */
const EXACT = 12

/**
 * The order of a layer's rows: causes first, then as few separators as
 * possible, then short arrows, then time. `lines` must have no loops.
 */
export function inOrder(ids: readonly string[], lines: readonly Line[], at: (id: string) => number): string[] {
  return ids.length > EXACT ? greedy(ids, lines, at) : exact(ids, lines, at)
}

function exact(ids: readonly string[], lines: readonly Line[], timeOf: (id: string) => number): string[] {
  interface Step {
    cost: number
    from?: Step
    id?: string
  }
  const n = ids.length
  const full = (1 << n) - 1
  const at = ids.map(timeOf)
  const pairs = lines.map((l) => [ids.indexOf(l.a), ids.indexOf(l.b)] as const)
  const before = ids.map((_, j) => pairs.reduce((m, [a, b]) => (b === j ? m | (1 << a) : m), 0))
  const best: (Step | undefined)[][] = Array.from({ length: full + 1 }, () => [])
  best[0][n] = { cost: 0 }
  for (let mask = 0; mask < full; mask++) {
    for (let j = 0; j < n; j++) {
      if (mask & (1 << j) || (before[j] & mask) !== before[j]) continue
      const next = mask | (1 << j)
      const passing = pairs.filter(([a, b]) => mask & (1 << a) && !(next & (1 << b))).length
      const late = at.filter((t, k) => !(next & (1 << k)) && t < at[j]).length
      best[mask].forEach((step, i) => {
        if (!step) return
        const cost = step.cost + (mask && !(before[j] & (1 << i)) ? 3 : 0) + passing + late * 0.02
        const known = best[next][j]
        if (!known || cost < known.cost) best[next][j] = { cost, from: step, id: ids[j] }
      })
    }
  }
  let step = best[full].reduce((a, b) => (a && (!b || a.cost <= b.cost) ? a : b), undefined)
  const out: string[] = []
  for (; step?.from; step = step.from) out.unshift(step.id!)
  return out
}

function greedy(ids: readonly string[], lines: readonly Line[], at: (id: string) => number): string[] {
  const left = new Set([...ids].sort((a, b) => at(a) - at(b)))
  const out: string[] = []
  while (left.size) {
    const ready = [...left].filter((id) => !lines.some((l) => l.b === id && left.has(l.a)))
    const last = out.at(-1)
    const id = ready.find((r) => lines.some((l) => l.a === last && l.b === r)) ?? ready[0]
    left.delete(id)
    out.push(id)
  }
  return out
}
