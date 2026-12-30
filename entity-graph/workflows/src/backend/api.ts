// What the backend answers over HTTP: every method of WorkflowsAPI that is not
// an item subscription, by name, with its arguments as a JSON array, made as
// the person the call says it is from (the `x-workflows-user` header; there is
// no password, as the app is local). The app's main process passes the
// renderer's calls through to it (src/main/backend.ts).

import type { WorkflowsAPI } from '../shared/types'
import { slackConversations, slackView } from '../engine/slack'
import { resume } from '../engine/computer'
import type { Admin } from '../engine/admin'
import type { Engine } from '../engine/engine'
import { catalog } from '../engine/mcp'
import { egdbCall, type EgdbTarget } from './egdbProxy'
import { found, startFind, stopFind } from '../engine/aiFind'

type Methods = Omit<WorkflowsAPI, 'onChange' | 'onBack' | 'onForward' | 'onLinkStatus' | 'setUser' | 'openSource' | 'closeSource' | 'setToken' | 'token' | 'copyFile' | 'filePage' | 'computerStream'>
type Handlers = { [K in keyof Methods]: (...args: Parameters<Methods[K]>) => unknown }

/** Calls that need nobody signed in: signing in, seeing who there is to sign in as, and which source it is (the phone asks first). */
export const OPEN_METHODS = new Set(['signIn', 'users', 'catalog', 'source'])

export function handlers(engine: Engine, admin: Admin, me: string, source = '', egdb: EgdbTarget | null = null): Handlers {
  return {
    overview: () => engine.overview(me),
    catalog: () => catalog(engine),
    create: (title, parentId, id) => engine.create(title, { parentId, actor: me, id }),
    send: (id, preset, text, commentId) => engine.send(id, preset, text, me, commentId),
    runNow: (itemId, given) => engine.runNow(itemId, me, given ?? {}),
    widget: (itemId, given) => engine.renderWidget(itemId, me, given ?? {}),
    widgetCall: (itemId, kind, key, args) => engine.widgetCall(itemId, kind === 'tool' ? 'tool' : 'query', key, args ?? {}, me),
    drop: (id) => engine.drop(id, { actor: me }),
    write: (ops) => engine.write(ops, me),
    egdb: (route, body) => {
      if (!egdb) throw new Error('This backend has no egdb.')
      return egdbCall(egdb, engine, route, body, me)
    },
    paste: (target, pasted) => engine.paste(target, pasted, me),
    keepFile: async (name, base64) => engine.keepFile(name, base64),
    fileData: async (itemId) => engine.fileData(itemId),
    fileText: async (itemId) => engine.fileText(itemId),
    saveFileText: async (itemId, text) => engine.saveFileText(itemId, text),
    pin: (itemId, itemIds, on) => engine.pin(itemId, itemIds, on, me),
    setValue: (itemId, key, value) => engine.setValue(itemId, key, value, me),
    setOwner: (itemId, owner) => engine.setOwner(itemId, owner, me),
    rename: (id, title) => engine.rename(id, title, me),
    assign: (itemId, to, on, own) => engine.assign(itemId, to, on, me, null, own !== false),
    wakeBot: (id) => engine.wakeAgent(id),
    aiFind: (text) => startFind(String(text), me, admin.findUrl),
    aiFound: (id) => found(String(id)),
    aiFindStop: (id) => stopFind(String(id)),
    users: () => engine.users(),
    signIn: (username) => engine.signIn(username),
    integrations: () => admin.integrations(),
    addSlack: (token) => admin.addSlack(token),
    removeSlack: (id) => admin.removeSlack(id),
    setIntegrationValue: (id, key, value) => admin.setIntegrationValue(id, key, value),
    integrationStatus: (id) => admin.integrationStatus(id),
    clearSlackCache: () => admin.clearSlackCache(),
    trustBotFolders: () => admin.trustBotFolders(),
    slackView: (item, thread) => slackView(engine, item, thread),
    slackConversations: () => slackConversations(engine),
    computer: async (itemId, act) => {
      if (engine.info(itemId)?.type !== 'computer') throw new Error(`${itemId} is not a computer.`)
      if (act === 'pause') await engine.computers.pause(itemId)
      else if (act === 'stop') await engine.computers.stop(itemId)
      else if (act === 'resume') await resume(engine, itemId, me)
      return engine.computers.status(itemId)
    },
    computerHeaders: async (itemId) => {
      if (engine.info(itemId)?.type !== 'computer') throw new Error(`${itemId} is not a computer.`)
      return { id: itemId, headers: await engine.computers.streamHeaders(itemId) }
    },
    setDeepgramKey: (key) => engine.settings.setDeepgramKey(key),
    hasDeepgram: () => engine.settings.deepgramKey() !== null,
    deepgramKey: () => engine.settings.deepgramKey()?.key ?? null,
    mcp: () => admin.mcpView(),
    regenerateMcpToken: () => admin.regenerateMcpToken(),
    setMcpPort: (port) => admin.setMcpPort(port),
    source: () => source,
    phone: () => admin.phoneView(),
    setPhoneTailnet: (on) => admin.setPhoneTailnet(on),
    setPhonePort: (port) => admin.setPhonePort(port),
    setPhoneTailnetPort: (port) => admin.setPhoneTailnetPort(port),
    regeneratePhoneToken: () => admin.regeneratePhoneToken(),
  }
}
