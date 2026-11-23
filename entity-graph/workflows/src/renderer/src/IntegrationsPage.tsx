import { useCallback, useEffect, useState, type ReactNode } from 'react'
import { integrationGuide } from '../../shared/paradigm'
import type { Check, IntegrationsView, IntegrationView } from '../../shared/types'
import { Form } from './forms'
import { GoContext, Markdown } from './components/ui/Markdown'
import { api } from './useWorkflows'

/** Each integration's part of the Integrations guide, by its id: shown in its card. */
const GUIDE = integrationGuide('human').sections

/**
 * One card for each integration, in the guide's order: what it is (its part of the guide), how it stands, then how to
 * set it up and what it gives bots. How each stands is a check of its own, shown as Checking… until it answers, so
 * the page shows at once. `mobile`: one column, full width.
 */
export function IntegrationsPage({ onGo, mobile = false }: { onGo: (place: string) => void; mobile?: boolean }) {
  const [view, setView] = useState<IntegrationsView | null>(null)
  const [error, setError] = useState<string | null>(null)
  const [trusted, setTrusted] = useState<string | null>(null)
  // Bumped by every refresh, so each card checks again.
  const [checked, setChecked] = useState(0)
  const refresh = useCallback(async () => {
    setView(await api().integrations())
    setChecked((n) => n + 1)
  }, [])
  useEffect(() => void refresh(), [refresh])

  const act = async (fn: () => Promise<unknown>) => {
    setError(null)
    try {
      await fn()
      await refresh()
    } catch (e) {
      setError((e as Error).message.replace(/^Error invoking remote method '\w+': (Error: )?/, ''))
    }
  }

  if (!view) return <div className="muted">Loading…</div>
  const card = (key: string): ReactNode => {
    const registered = view.registered.find((i) => i.id === key)
    if (registered) return <IntegrationCard key={key} integration={registered} act={act} checked={checked} />
    if (key === 'claude') return claude
    if (key === 'slack') return <Slack key={key} view={view} act={act} />
    if (key === 'deepgram') return <Deepgram key={key} view={view} act={act} />
    return null
  }
  const claude = (
    <section key="claude" className="card">
      <GuideHead id="claude" checks checked={checked} />
      <button
        data-ui
        onClick={() =>
          act(async () => {
            const { trusted, folders } = await api().trustBotFolders()
            setTrusted(folders.length ? `Trusted ${folders.length} more (${trusted} in all).` : `All ${trusted} were trusted already.`)
          })
        }
      >
        Trust bot folders
      </button>
      {trusted && <p className="muted">{trusted}</p>}
    </section>
  )
  return (
    <GoContext.Provider value={onGo}>
      <div className={`page ${mobile ? 'mobile' : ''}`}>
        {error && <div className="error">{error}</div>}
        {GUIDE.map((g) => card(g.key))}
        {view.registered.filter((i) => !GUIDE.some((g) => g.key === i.id)).map((i) => card(i.id))}
        <button data-ui onClick={() => void refresh()}>
          Refresh
        </button>
      </div>
    </GoContext.Provider>
  )
}

/**
 * A card's top: its name, how it stands (when it `checks`: Checking… until the check answers, again on each refresh),
 * and its part of the guide (else `fallback`).
 */
function GuideHead({ id, name, checks, checked, fallback }: { id: string; name?: string; checks?: boolean; checked: number; fallback?: string }) {
  const g = GUIDE.find((x) => x.key === id)
  return (
    <>
      <h2>{g?.title ?? name ?? id}</h2>
      {checks && <Status id={id} checked={checked} />}
      {(g?.body ?? fallback) && <Markdown className="muted" text={g?.body ?? fallback ?? ''} />}
    </>
  )
}

function Status({ id, checked }: { id: string; checked: number }) {
  const [check, setCheck] = useState<Check | null>(null)
  useEffect(() => {
    let live = true
    setCheck(null)
    api()
      .integrationStatus(id)
      .then(
        (c) => live && setCheck(c),
        (e) => live && setCheck({ ok: false, detail: (e as Error).message }),
      )
    return () => {
      live = false
    }
  }, [id, checked])
  if (!check) return <p className="muted">Checking…</p>
  return <p className={check.ok ? '' : 'error-text'}>{check.ok ? `✓ ${check.detail}` : `✗ ${check.detail}`}</p>
}

const SLACK_STEPS = `1. Create an app for the workspace on [Slack's apps page](https://api.slack.com/apps).
2. Under OAuth & Permissions, add the User Token Scopes the workflows need (all read only: the app never posts), then install it to the workspace. Reading and waiting need \`channels:history\`, \`groups:history\`, \`im:history\` and \`mpim:history\`; searching needs \`search:read\`.
3. Paste the User OAuth Token below.`

const SLACK_WORKSPACE = {
  type: 'object',
  properties: {
    token: {
      type: 'string',
      'x-editor': 'secret',
      description: 'The User OAuth Token: it starts with xoxp-.',
    },
  },
  required: ['token'],
}

function Slack({ view, act }: { view: IntegrationsView; act: (fn: () => Promise<unknown>) => Promise<void> }) {
  const [value, setValue] = useState<{ token?: string }>({})
  return (
    <section className="card">
      <GuideHead id="slack" checked={0} />
      {view.slack.length === 0 && <p className="muted">No workspaces yet.</p>}
      {view.slack.map((w) => (
        <div key={w.id} className="workspace">
          <div>
            <b>{w.name}</b>
            <span className="muted">
              {' '}
              {w.team} · as {w.user} · <code>{w.tokenHint}</code>
            </span>
          </div>
          <button data-ui onClick={() => act(() => api().removeSlack(w.id))}>
            Remove
          </button>
        </div>
      ))}
      {view.slack.length > 0 && (
        <p className="muted">
          Pulled in: a Slack message's link pasted into a chat (or in a note) brings the message in; bots can add a channel over a range too. The
          token needs channels:read, groups:read, users:read, search:read and history scopes. {view.slackCache.entries} answers cached (names a day,
          channels an hour, messages five minutes).{' '}
          <button data-ui className="link" onClick={() => act(() => api().clearSlackCache())}>
            Clear the cache
          </button>
        </p>
      )}
      <div className="add">
        <h3>Add workspace</h3>
        <Markdown className="muted" text={SLACK_STEPS} />
        <Form schema={SLACK_WORKSPACE} value={value} setValue={(v) => setValue(v as typeof value)} />
        <button
          data-ui
          className="primary"
          disabled={!value.token?.trim()}
          onClick={() =>
            act(async () => {
              await api().addSlack(value.token ?? '')
              setValue({})
            })
          }
        >
          Check and add
        </button>
      </div>
    </section>
  )
}

const DEEPGRAM_KEY = {
  type: 'object',
  properties: {
    key: {
      type: 'string',
      'x-editor': 'secret',
      description: 'An API key from the Deepgram console.',
    },
  },
  required: ['key'],
}

/** The key the chat input's record button streams to Deepgram with: kept here, or the backend's DEEPGRAM_API_KEY. */
function Deepgram({ view, act }: { view: IntegrationsView; act: (fn: () => Promise<unknown>) => Promise<void> }) {
  const [value, setValue] = useState<{ key?: string }>({})
  const d = view.deepgram
  return (
    <section className="card">
      <GuideHead id="deepgram" checked={0} />
      <p className="muted">
        {d ? (
          <>
            Using <code>{d.hint}</code>, {d.from === 'env' ? 'from DEEPGRAM_API_KEY' : 'kept here'}.
          </>
        ) : (
          'No key yet: add one, or start the app with DEEPGRAM_API_KEY set.'
        )}
      </p>
      {d?.from === 'settings' && (
        <button data-ui onClick={() => act(() => api().setDeepgramKey(null))}>
          Forget the key
        </button>
      )}
      <Form schema={DEEPGRAM_KEY} value={value} setValue={(v) => setValue(v as typeof value)} />
      <button
        data-ui
        className="primary"
        disabled={!value.key?.trim()}
        onClick={() =>
          act(async () => {
            await api().setDeepgramKey(value.key ?? '')
            setValue({})
          })
        }
      >
        Keep the key
      </button>
    </section>
  )
}

/**
 * An integration in the one shape every integration takes: how it is signed in, then four sections, each folding:
 * setup (each value its own field, how to get it beside it; shown unless secret, then only that it is set, with a
 * way to remove it), the read tools, the write tools (only a person runs these), and the triggers.
 */
function IntegrationCard({
  integration: i,
  act,
  checked,
}: {
  integration: IntegrationView
  act: (fn: () => Promise<unknown>) => Promise<void>
  checked: number
}) {
  const tools = (list: { name: string; description: string }[]) =>
    list.length ? (
      <ul className="integration-tools">
        {list.map((t) => (
          <li key={t.name}>
            <code>{t.name}</code> <Markdown className="muted" text={t.description} />
          </li>
        ))}
      </ul>
    ) : (
      <p className="muted">None yet.</p>
    )
  return (
    <section className="card integration">
      <GuideHead id={i.id} name={i.name} checks={i.checks} checked={checked} fallback={i.description} />
      <Markdown className="muted" text={i.auth.instructions} />
      <details open>
        <summary>Setup</summary>
        {i.setup.length === 0 && <p className="muted">Nothing to set up.</p>}
        {i.setup.map((f) => (
          <SetupValue key={f.key} integration={i.id} field={f} act={act} />
        ))}
      </details>
      <details>
        <summary>Read · {i.read.length}</summary>
        {tools(i.read)}
      </details>
      <details>
        <summary>Write · {i.write.length} (changes things outside the app)</summary>
        {tools(i.write)}
      </details>
      <details>
        <summary>Triggers · {i.triggers.length}</summary>
        {i.triggers.length ? tools(i.triggers) : <p className="muted">None yet: a script polling the read tools stands in.</p>}
      </details>
    </section>
  )
}

function SetupValue({
  integration,
  field: f,
  act,
}: {
  integration: string
  field: IntegrationView['setup'][number]
  act: (fn: () => Promise<unknown>) => Promise<void>
}) {
  const [draft, setDraft] = useState('')
  return (
    <div className="setup-value">
      <div className="setup-head">
        <b>{f.label}</b> {f.set ? f.secret ? <span className="muted">· set</span> : <code>{f.value}</code> : <span className="muted">· not set</span>}
        {f.set && (
          <button data-ui className="link" onClick={() => act(() => api().setIntegrationValue(integration, f.key, null))}>
            Remove
          </button>
        )}
      </div>
      <Markdown className="muted" text={f.instructions} />
      <div className="setup-input">
        <input
          type={f.secret ? 'password' : 'text'}
          value={draft}
          placeholder={f.set ? 'Change it' : 'Set it'}
          onChange={(e) => setDraft(e.target.value)}
        />
        <button
          data-ui
          disabled={!draft.trim()}
          onClick={() =>
            act(async () => {
              await api().setIntegrationValue(integration, f.key, draft)
              setDraft('')
            })
          }
        >
          Save
        </button>
      </div>
    </div>
  )
}
