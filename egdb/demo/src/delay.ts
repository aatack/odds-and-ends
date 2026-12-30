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

const sleep = (ms: number) => new Promise<void>((resolve) => setTimeout(resolve, ms))

/** `fetch`, with half of the round trip before the request reaches the server and half before its answer is seen. */
export const delayedFetch: typeof fetch = async (...args) => {
  const half = roundTrip() / 2
  if (half > 0) await sleep(half)
  try {
    return await fetch(...args)
  } finally {
    if (half > 0) await sleep(half)
  }
}
