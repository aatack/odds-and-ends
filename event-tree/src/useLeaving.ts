import { useEffect, useLayoutEffect, useReducer, useRef, type ReactElement } from 'react'

interface Shown {
  path: string
  body: ReactElement
}
/**
 * What is on the page now, then what has just left it, for as long as that
 * takes to fade. React doesn't draw a `body` again when it is the same
 * element, so what leaves stays as it was even when its item no longer exists.
 */
export function useLeaving<T extends Shown>(now: T[], ms: number, quick: boolean): T[] {
  const shown = useRef<T[]>([])
  const [, again] = useReducer((n: number) => n + 1, 0)
  const here = new Set(now.map((x) => x.path))
  const all = quick ? now : [...now, ...shown.current.filter((x) => !here.has(x.path))]
  useLayoutEffect(() => {
    shown.current = all
  })
  const keys = [...here].join()
  useEffect(() => {
    const timer = setTimeout(() => {
      const paths = new Set(keys.split(','))
      if (shown.current.every((x) => paths.has(x.path))) return
      shown.current = shown.current.filter((x) => paths.has(x.path))
      again()
    }, ms)
    return () => clearTimeout(timer)
  }, [keys, ms])
  return all
}
