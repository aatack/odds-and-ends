import { contextBridge, ipcRenderer } from 'electron'
import { API_METHODS, type WorkflowsAPI } from '../shared/types'

// Every call goes to the backend, through the main process, as whoever is signed in here.
let user: string | null = null
const calls = Object.fromEntries(API_METHODS.map((name) => [name, (...args: unknown[]) => ipcRenderer.invoke('rpc', name, args, user)]))

const on = (channel: string) => (cb: () => void) => {
  const listener = () => cb()
  ipcRenderer.on(channel, listener)
  return () => ipcRenderer.removeListener(channel, listener)
}

const setUser = (u: string | null) => {
  user = u
}

const openSource = (path: string, token?: string) => ipcRenderer.invoke('openSource', path, token)
const closeSource = () => ipcRenderer.invoke('closeSource')
const copyFile = (itemId: string) => ipcRenderer.invoke('copyFile', itemId, user)
const filePage = (itemId: string) => ipcRenderer.invoke('filePage', itemId, user)
const computerStream = (itemId: string) => ipcRenderer.invoke('computerStream', itemId, user)

const onLinkStatus = (cb: (guestId: number, code: number, status: string) => void) => {
  const listener = (_e: unknown, guestId: number, code: number, status: string) => cb(guestId, code, status)
  ipcRenderer.on('linkStatus', listener)
  return () => ipcRenderer.removeListener('linkStatus', listener)
}

const api = { ...calls, setUser, openSource, closeSource, copyFile, filePage, computerStream, onLinkStatus, onBack: on('back'), onForward: on('forward'), onChange: on('changed') } as unknown as WorkflowsAPI

contextBridge.exposeInMainWorld('workflows', api)
