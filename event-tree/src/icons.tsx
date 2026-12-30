import type { ReactNode } from 'react'

/** 20 × 20 line icons, by tool. */
export const ICONS: Record<string, ReactNode> = {
  slack: <><path d="M3.5 4.5h13v9h-7l-3.5 3v-3H3.5z"/></>,
  github: <><circle cx="6" cy="4.500" r="2"/><circle cx="6" cy="15.500" r="2"/><circle cx="14" cy="6.500" r="2"/><path d="M6 6.500v7M14 8.500c0 3-8 1.500-8 5"/></>,
  release: <><path d="M10 13V3M6 7l4-4 4 4M3.500 12.500v4h13v-4"/></>,
  meeting: <><path d="M3.500 5h13v11.500h-13zM3.500 8.500h13M7 3v3.500M13 3v3.500"/></>,
  notes: <><path d="M5 3h10v14H5zM8 7h4M8 10h4M8 13h2"/></>,
  answer: <><path d="M4 10.500l4 4 8-9"/></>,
  picture: <><path d="M3.500 4.500h13v11h-13zM4 14l4-4 3 3 2-2 3 3M12.500 8h.01"/></>,
  file: <><path d="M5 3h7l3 3v11H5zM12 3v3h3"/></>,
  note: <><path d="M4 16l1-4 8.500-8.500 3 3L8 15z"/></>,
  done: <><circle cx="10" cy="10" r="8"/><path d="M6.500 10.200l2.400 2.400 4.600-5"/></>,
}
