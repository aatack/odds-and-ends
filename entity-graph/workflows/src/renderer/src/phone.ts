// The app in a browser (the phone, as a PWA) rather than in its window: the transport, the token a link brings,
// the browser's own Back, the service worker, and whether to lay the views out for a phone.

import { useEffect, useState } from 'react'
import type { WorkflowsAPI } from '../../shared/types'
import { httpApi } from './transport'

/** In a browser, with no preload: the phone (or any browser on the phone listener). */
export const inBrowser = !window.workflows

/** Said when the backend refuses the token: Root goes back to signing in. */
export const REFUSED_EVENT = 'workflows:refused'

/** WorkflowsAPI for the browser: HTTP to the page's own origin, the token in local storage, Back from the browser. */
export function browserApi(): WorkflowsAPI {
  const http = httpApi({ storage: localStorage, onRefused: () => window.dispatchEvent(new Event(REFUSED_EVENT)) })
  return { ...http, onBack }
}

// The browser's Back (a phone's back gesture or button) takes the top view off the stack, as Ctrl+W does in the
// app, rather than leaving the app: a page of history is kept in hand, and put back each time it is used.
const backs = new Set<() => void>()
let holding = false
function onBack(cb: () => void): () => void {
  if (!holding) {
    holding = true
    history.pushState({ yawn: true }, '')
    window.addEventListener('popstate', () => {
      history.pushState({ yawn: true }, '')
      for (const fn of backs) fn()
    })
  }
  backs.add(cb)
  return () => backs.delete(cb)
}

/** A link from the Phone page carries the token after `#token=`: kept (and taken out of the address), it is answered. */
export function tokenFromLink(): string | null {
  const m = /[#&]token=([^&]+)/.exec(location.hash)
  if (!m) return null
  history.replaceState(null, '', location.pathname + location.search)
  return decodeURIComponent(m[1])
}

/** The service worker, which keeps the app's files so it opens offline; only in a browser, and only where it may. */
export function registerServiceWorker(): void {
  if (!inBrowser || !window.isSecureContext || !('serviceWorker' in navigator)) return
  window.addEventListener('load', () => void navigator.serviceWorker.register('./sw.js', { scope: './' }).catch(() => {}))
}

const NARROW = '(max-width: 640px)'
const INSTALLED = '(display-mode: standalone)'
const isMobile = () => matchMedia(NARROW).matches || matchMedia(INSTALLED).matches

// Phone view, on a laptop, for trying the phone's layout: the app drawn in a phone's screen. Kept in session storage
// only, so it lasts a reload and is gone when the app restarts.
const PHONE_VIEW_KEY = 'workflows:phoneView'
const phoneViewListeners = new Set<() => void>()
let phoneView = (() => {
  try {
    return sessionStorage.getItem(PHONE_VIEW_KEY) === '1'
  } catch {
    return false
  }
})()
export function setPhoneView(on: boolean): void {
  phoneView = on
  try {
    if (on) sessionStorage.setItem(PHONE_VIEW_KEY, '1')
    else sessionStorage.removeItem(PHONE_VIEW_KEY)
  } catch {
    /* no session storage: it lasts until the page reloads */
  }
  for (const fn of phoneViewListeners) fn()
}

/** Phone view: `on` when it is chosen, and `offered` where the screen is not a phone's already. */
export function usePhoneView(): { on: boolean; offered: boolean } {
  const [on, setOn] = useState(phoneView)
  const [natural, setNatural] = useState(isMobile)
  useEffect(() => {
    const update = () => setOn(phoneView)
    phoneViewListeners.add(update)
    const queries = [matchMedia(NARROW), matchMedia(INSTALLED)]
    const media = () => setNatural(isMobile())
    for (const q of queries) q.addEventListener('change', media)
    return () => {
      phoneViewListeners.delete(update)
      queries.forEach((q) => q.removeEventListener('change', media))
    }
  }, [])
  return { on: on && !natural, offered: !natural }
}

/**
 * Whether to lay the views out for a phone: a narrow screen, the app installed as a PWA, or Phone view chosen. Asked
 * once, at the top.
 */
export function useMobile(): boolean {
  const view = usePhoneView()
  const natural = useNaturalMobile()
  return natural || view.on
}

function useNaturalMobile(): boolean {
  const [mobile, setMobile] = useState(isMobile)
  // The app is as tall as what can be seen (`--seen`): above a phone's keyboard while it is up, so the input at the
  // bottom grows up from it, not down under it; and the page is never scrolled away from its top.
  useEffect(() => {
    const vv = window.visualViewport
    if (!mobile || !vv) return
    const fit = () => {
      document.documentElement.style.setProperty('--seen', `${vv.height}px`)
      if (window.scrollY) window.scrollTo(0, 0)
    }
    fit()
    vv.addEventListener('resize', fit)
    vv.addEventListener('scroll', fit)
    return () => {
      vv.removeEventListener('resize', fit)
      vv.removeEventListener('scroll', fit)
      document.documentElement.style.removeProperty('--seen')
    }
  }, [mobile])
  useEffect(() => {
    const queries = [matchMedia(NARROW), matchMedia(INSTALLED)]
    const update = () => setMobile(isMobile())
    for (const q of queries) q.addEventListener('change', update)
    return () => queries.forEach((q) => q.removeEventListener('change', update))
  }, [])
  return mobile
}
