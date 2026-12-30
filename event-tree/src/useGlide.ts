import { useEffect, useRef, type RefObject } from 'react'

/** How long it takes to cover about two thirds of the way, in ms. */
const PACE = 55

/**
 * Scrolls a box smoothly. The browser's own smooth scroll starts again from a
 * standstill on each call, so it hardly moves while a key is held down. This
 * one keeps going, and only its target changes.
 */
export function useGlide(box: RefObject<HTMLElement | null>) {
  const frame = useRef(0)
  const target = useRef(0)
  useEffect(() => () => cancelAnimationFrame(frame.current), [])
  return (top: number, quick: boolean) => {
    const el = box.current!
    target.current = Math.min(Math.max(top, 0), el.scrollHeight - el.clientHeight)
    if (quick) {
      cancelAnimationFrame(frame.current)
      frame.current = 0
      el.scrollTop = target.current
      return
    }
    if (frame.current) return
    let at = el.scrollTop
    let was = performance.now()
    const move = (now: number) => {
      frame.current = 0
      // A person who scrolls takes over
      if (Math.abs(el.scrollTop - at) > 1.5) return
      at += (target.current - at) * (1 - Math.exp(-Math.max(now - was, 0) / PACE))
      was = now
      const done = Math.abs(target.current - at) < 0.5
      el.scrollTop = done ? target.current : at
      if (!done) frame.current = requestAnimationFrame(move)
    }
    frame.current = requestAnimationFrame(move)
  }
}
