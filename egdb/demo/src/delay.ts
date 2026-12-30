// A simulated network: every request the client sends takes this much longer, there and back.

const KEY = 'egdb-demo.round-trip-ms'

/** The added round trip in ms. Read from local storage for each request, so a change applies to the next one. */
export function roundTrip(): number {
  const ms = Number(localStorage.getItem(KEY))
  return Number.isFinite(ms) && ms > 0 ? ms : 0
}

export function setRoundTrip(ms: number) {
  localStorage.setItem(KEY, String(ms))
}

/** Where the request being sent adds up its simulated delay; set only while `measureDelay` starts one. */
let meter: { ms: number } | null = null

/**
 * Runs `send` and gives what it returned, with how much simulated delay its request has had so far. `send` must reach
 * `delayedFetch` before it first waits, as the client's methods do: so requests in flight together are told apart.
 */
export function measureDelay<T>(send: () => T): { result: T; delay: () => number } {
  const own = { ms: 0 }
  const outer = meter
  meter = own
  try {
    return { result: send(), delay: () => own.ms }
  } finally {
    meter = outer
  }
}

/** `fetch`, with half of the round trip before the request reaches the server and half before its answer is seen. */
export const delayedFetch: typeof fetch = async (...args) => {
  const own = meter
  const half = roundTrip() / 2
  const wait = async () => {
    if (half === 0) return
    const start = performance.now()
    await new Promise<void>((resolve) => setTimeout(resolve, half))
    // What it really took: a timer can fire late.
    if (own) own.ms += performance.now() - start
  }
  await wait()
  try {
    return await fetch(...args)
  } finally {
    await wait()
  }
}
