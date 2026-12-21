import { useCallback, useEffect, useState } from 'react'
import { useAuth } from 'react-oidc-context'
import './App.css'

// Kong routes /api on this origin to the API (stripping the prefix), so
// the URL needs no build-time configuration.
const API_URL = `${window.location.origin}/api/`

const dateFormat = new Intl.DateTimeFormat(undefined, {
  dateStyle: 'medium',
  timeStyle: 'short',
})

function formatDate(value) {
  const parsed = new Date(value)
  return Number.isNaN(parsed.getTime()) ? value : dateFormat.format(parsed)
}

/** Turns a failed API response into the most useful message available. */
async function errorFrom(res) {
  if (res.status === 401) return 'Session expired. Please sign in again.'
  if (res.status === 403) return 'Only the author can delete this.'
  const body = await res.json().catch(() => ({}))
  return body.error ?? `request failed with status ${res.status}`
}

/**
 * The board's API client. Every call carries the Keycloak access token;
 * the API checks its signature and issuer against the realm's keys and
 * takes the author from it.
 */
function useApi(accessToken) {
  return useCallback(
    async (path, { method = 'GET', body } = {}) => {
      const res = await fetch(new URL(path, API_URL).toString(), {
        method,
        headers: {
          Authorization: `Bearer ${accessToken}`,
          ...(body === undefined ? {} : { 'Content-Type': 'application/json' }),
        },
        ...(body === undefined ? {} : { body: JSON.stringify(body) }),
      })
      if (!res.ok) throw new Error(await errorFrom(res))
      // 204 carries no body.
      return res.status === 204 ? null : res.json()
    },
    [accessToken],
  )
}

/** The thread in the address (#/threads/12), or null for the list. */
function threadFromHash() {
  const match = window.location.hash.match(/^#\/threads\/(\d+)$/)
  return match ? Number(match[1]) : null
}

function useThreadRoute() {
  const [threadId, setThreadId] = useState(threadFromHash)

  useEffect(() => {
    const onChange = () => setThreadId(threadFromHash())
    window.addEventListener('hashchange', onChange)
    return () => window.removeEventListener('hashchange', onChange)
  }, [])

  const open = useCallback((id) => {
    window.location.hash = id === null ? '' : `#/threads/${id}`
    setThreadId(id)
  }, [])

  return [threadId, open]
}

function Byline({ author, at, isMine }) {
  return (
    <p className="byline">
      <span className="author">{author.name}</span>
      {isMine && <span className="you">you</span>}
      <span className="muted"> · {formatDate(at)}</span>
    </p>
  )
}

function NewThreadForm({ api, onCreated }) {
  const [title, setTitle] = useState('')
  const [body, setBody] = useState('')
  const [submitting, setSubmitting] = useState(false)
  const [error, setError] = useState(null)

  const handleSubmit = async (event) => {
    event.preventDefault()
    setSubmitting(true)
    setError(null)
    try {
      const { thread } = await api('threads', { method: 'POST', body: { title, body } })
      setTitle('')
      setBody('')
      onCreated(thread)
    } catch (err) {
      setError(err.message)
    } finally {
      setSubmitting(false)
    }
  }

  return (
    <section className="card">
      <h2>Start a thread</h2>
      <form className="post-form" onSubmit={handleSubmit}>
        <label>
          Title
          <input value={title} maxLength={100} onChange={(e) => setTitle(e.target.value)} required />
        </label>
        <label>
          Message
          <textarea
            value={body}
            rows={4}
            maxLength={2000}
            onChange={(e) => setBody(e.target.value)}
            required
          />
        </label>
        {error && <p role="alert">Error: {error}</p>}
        <button type="submit" disabled={submitting}>
          {submitting ? 'Posting...' : 'Post thread'}
        </button>
      </form>
    </section>
  )
}

function ThreadList({ api, me, onOpen }) {
  const [threads, setThreads] = useState([])
  const [status, setStatus] = useState('loading')
  const [error, setError] = useState(null)

  useEffect(() => {
    let current = true
    api('threads')
      .then((data) => {
        if (!current) return
        setThreads(data.threads ?? [])
        setStatus('ready')
      })
      .catch((err) => {
        if (!current) return
        setError(err.message)
        setStatus('error')
      })
    return () => {
      current = false
    }
  }, [api])

  return (
    <>
      <NewThreadForm api={api} onCreated={(thread) => onOpen(thread.id)} />

      <section className="card">
        <h2>Threads</h2>
        {status === 'loading' && <p className="muted">Loading threads...</p>}
        {status === 'error' && <p role="alert">Error: {error}</p>}
        {status === 'ready' && threads.length === 0 && (
          <p className="muted">No threads yet. Start the first one above.</p>
        )}
        {status === 'ready' && threads.length > 0 && (
          <ul className="threads">
            {threads.map((thread) => (
              <li key={thread.id}>
                <a
                  href={`#/threads/${thread.id}`}
                  onClick={(event) => {
                    event.preventDefault()
                    onOpen(thread.id)
                  }}
                >
                  {thread.title}
                </a>
                <p className="byline">
                  <span className="author">{thread.author.name}</span>
                  {thread.author.id === me && <span className="you">you</span>}
                  <span className="muted">
                    {' '}
                    · {thread.reply_count} {thread.reply_count === 1 ? 'reply' : 'replies'} · last post{' '}
                    {formatDate(thread.last_post_at)}
                  </span>
                </p>
              </li>
            ))}
          </ul>
        )}
      </section>
    </>
  )
}

function ReplyForm({ api, threadId, onPosted }) {
  const [body, setBody] = useState('')
  const [submitting, setSubmitting] = useState(false)
  const [error, setError] = useState(null)

  const handleSubmit = async (event) => {
    event.preventDefault()
    setSubmitting(true)
    setError(null)
    try {
      await api(`threads/${threadId}/replies`, { method: 'POST', body: { body } })
      setBody('')
      await onPosted()
    } catch (err) {
      setError(err.message)
    } finally {
      setSubmitting(false)
    }
  }

  return (
    <form className="post-form" onSubmit={handleSubmit}>
      <label>
        Reply
        <textarea
          value={body}
          rows={3}
          maxLength={2000}
          onChange={(e) => setBody(e.target.value)}
          required
        />
      </label>
      {error && <p role="alert">Error: {error}</p>}
      <button type="submit" disabled={submitting}>
        {submitting ? 'Posting...' : 'Post reply'}
      </button>
    </form>
  )
}

function ThreadView({ api, me, threadId, onBack }) {
  const [data, setData] = useState(null)
  const [status, setStatus] = useState('loading')
  const [error, setError] = useState(null)
  const [deleting, setDeleting] = useState(null)

  const load = useCallback(async () => {
    try {
      setData(await api(`threads/${threadId}`))
      setStatus('ready')
    } catch (err) {
      setError(err.message)
      setStatus('error')
    }
  }, [api, threadId])

  useEffect(() => {
    load()
  }, [load])

  const remove = async (path, key, after) => {
    setDeleting(key)
    setError(null)
    try {
      await api(path, { method: 'DELETE' })
      await after()
    } catch (err) {
      setError(err.message)
    } finally {
      setDeleting(null)
    }
  }

  const back = (
    <a
      className="back"
      href="#/"
      onClick={(event) => {
        event.preventDefault()
        onBack()
      }}
    >
      ← All threads
    </a>
  )

  if (status === 'loading') return <p className="muted">Loading thread...</p>
  if (status === 'error' && data === null) {
    return (
      <>
        {back}
        <p role="alert">Error: {error}</p>
      </>
    )
  }

  const { thread, replies } = data
  return (
    <>
      {back}
      <article className="card post">
        <h2>{thread.title}</h2>
        <Byline author={thread.author} at={thread.created_at} isMine={thread.author.id === me} />
        <p className="post-body">{thread.body}</p>
        {thread.author.id === me && (
          <button
            type="button"
            className="link-danger"
            disabled={deleting === 'thread'}
            onClick={() => remove(`threads/${thread.id}`, 'thread', async () => onBack())}
          >
            {deleting === 'thread' ? 'Deleting...' : 'Delete thread'}
          </button>
        )}
      </article>

      {error && <p role="alert">Error: {error}</p>}

      <section className="card">
        <h2>
          {replies.length} {replies.length === 1 ? 'reply' : 'replies'}
        </h2>
        {replies.length > 0 && (
          <ol className="replies">
            {replies.map((reply) => (
              <li key={reply.id}>
                <Byline author={reply.author} at={reply.created_at} isMine={reply.author.id === me} />
                <p className="post-body">{reply.body}</p>
                {reply.author.id === me && (
                  <button
                    type="button"
                    className="link-danger"
                    aria-label={`Delete reply ${reply.id}`}
                    disabled={deleting === reply.id}
                    onClick={() => remove(`threads/${thread.id}/replies/${reply.id}`, reply.id, load)}
                  >
                    {deleting === reply.id ? 'Deleting...' : 'Delete'}
                  </button>
                )}
              </li>
            ))}
          </ol>
        )}
        <ReplyForm api={api} threadId={thread.id} onPosted={load} />
      </section>
    </>
  )
}

function useHealth() {
  const [state, setState] = useState({ status: 'loading' })

  useEffect(() => {
    // The health route is unauthenticated in the API (api/server.py) so
    // probes and the smoke test can reach it, but the GUI only asks for it
    // once signed in, like everything else.
    fetch(API_URL)
      .then((res) => {
        if (!res.ok) {
          throw new Error(`request failed with status ${res.status}`)
        }
        return res.json()
      })
      .then((data) => setState({ status: 'ready', data }))
      .catch((error) => setState({ status: 'error', error: error.message }))
  }, [])

  return state
}

// What a signed-out visitor sees: nothing of the app, only the way in.
// "Create account" opens Keycloak's registration form (OIDC prompt=create);
// the realm allows self-registration (lab/platform/templates/keycloak.yaml).
function SignInScreen({ auth }) {
  return (
    <main className="signin-page">
      <section className="card signin">
        <h1>Lask Board</h1>
        <p className="muted">Sign in to read and post on the board.</p>
        {auth.error && <p role="alert">Authentication error: {auth.error.message}</p>}
        <div className="signin-actions">
          <button type="button" onClick={() => auth.signinRedirect()}>
            Sign in
          </button>
          <button
            type="button"
            className="secondary"
            onClick={() => auth.signinRedirect({ prompt: 'create' })}
          >
            Create account
          </button>
        </div>
      </section>
    </main>
  )
}

/** The API's health, as a line at the foot of the page. */
function HealthStatus() {
  const health = useHealth()

  return (
    <footer className="health">
      {health.status === 'loading' && <span className="muted">Checking the API...</span>}
      {health.status === 'error' && <span role="alert">API error: {health.error}</span>}
      {health.status === 'ready' && (
        <span className="muted">
          API: {health.data.message} · database{' '}
          <span className="badge" data-state={health.data.database}>
            {health.data.database}
          </span>
        </span>
      )}
    </footer>
  )
}

function Board({ auth }) {
  const api = useApi(auth.user.access_token)
  const [threadId, openThread] = useThreadRoute()
  const me = auth.user.profile?.sub

  return threadId === null ? (
    <ThreadList api={api} me={me} onOpen={openThread} />
  ) : (
    <ThreadView key={threadId} api={api} me={me} threadId={threadId} onBack={() => openThread(null)} />
  )
}

export default function App() {
  const auth = useAuth()

  if (auth.isLoading) {
    return (
      <main className="signin-page">
        <p className="muted">Signing in...</p>
      </main>
    )
  }

  if (!auth.isAuthenticated) {
    return <SignInScreen auth={auth} />
  }

  // Standard OIDC RP-initiated logout: Keycloak ends its session and
  // redirects back to post_logout_redirect_uri.
  const signOut = () => auth.signoutRedirect()
  const profile = auth.user?.profile ?? {}

  return (
    <main>
      <header className="topbar">
        <div>
          <h1>Lask Board</h1>
          <p className="lede">A message board on Kubernetes, behind Kong, signed in with Keycloak.</p>
        </div>
        <div className="user">
          <span className="muted">{profile.preferred_username ?? profile.email}</span>
          <button type="button" className="secondary" onClick={signOut}>
            Sign out
          </button>
        </div>
      </header>

      <Board auth={auth} />
      <HealthStatus />
    </main>
  )
}
