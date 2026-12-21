import { fireEvent, render, screen } from '@testing-library/react'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import App from './App.jsx'

// The app derives its API URL from the page origin; jsdom's origin is set
// in vite.config.js.
const API = 'https://app.example.test/api/'
const ACCESS_TOKEN = 'test-access-token'
const ALICE = { id: 'alice-id', name: 'alice' }
const BOB = { id: 'bob-id', name: 'bob' }

// Stands in for the real OIDC session so the tests exercise the app, not
// Keycloak. `authState` is what useAuth() returns; each test sets it.
let authState

vi.mock('react-oidc-context', () => ({
  useAuth: () => authState,
}))

function signedIn(overrides = {}) {
  return {
    isLoading: false,
    isAuthenticated: true,
    error: null,
    user: {
      access_token: ACCESS_TOKEN,
      profile: { sub: ALICE.id, preferred_username: ALICE.name, email: 'alice@example.test' },
    },
    signinRedirect: vi.fn(),
    signoutRedirect: vi.fn().mockResolvedValue(undefined),
    ...overrides,
  }
}

function jsonResponse(body, { ok = true, status = 200 } = {}) {
  return Promise.resolve({ ok, status, json: async () => body })
}

const HEALTH_OK = {
  message: 'Hello from Lask API',
  method: 'GET',
  path: '/',
  database: 'connected',
}

const AT = '2024-01-01T00:00:00+00:00'

function summary(id, title, author, replyCount = 0) {
  return { id, title, author, created_at: AT, reply_count: replyCount, last_post_at: AT }
}

function thread(id, title, author, body = 'Thread body') {
  return { id, title, body, author, created_at: AT }
}

function reply(id, threadId, author, body) {
  return { id, thread_id: threadId, body, author, created_at: AT }
}

/**
 * A fake board API: `routes` maps "METHOD path" (path after /api/) to a
 * function returning a response, or to a body for a 200.
 */
function serve(routes) {
  fetch.mockImplementation((url, options = {}) => {
    if (url === API) return jsonResponse(HEALTH_OK)
    const key = `${options.method ?? 'GET'} ${url.slice(API.length)}`
    const route = routes[key]
    if (route === undefined) throw new Error(`unexpected fetch: ${key}`)
    return typeof route === 'function' ? route(options) : jsonResponse(route)
  })
}

function callsTo(method, path) {
  return fetch.mock.calls.filter(
    ([url, options = {}]) => url === API + path && (options.method ?? 'GET') === method,
  )
}

describe('App', () => {
  beforeEach(() => {
    authState = signedIn()
    window.location.hash = ''
    vi.stubGlobal('fetch', vi.fn())
  })

  afterEach(() => {
    vi.unstubAllGlobals()
  })

  describe('thread list', () => {
    it('lists threads with their author and reply count', async () => {
      serve({ 'GET threads': { threads: [summary(1, 'Welcome', BOB, 2)] } })

      render(<App />)

      expect(await screen.findByRole('link', { name: 'Welcome' })).toBeInTheDocument()
      expect(screen.getByText('bob')).toBeInTheDocument()
      expect(screen.getByText(/2 replies/)).toBeInTheDocument()
      expect(await screen.findByText('connected')).toBeInTheDocument()
    })

    it('shows an empty state when there are no threads', async () => {
      serve({ 'GET threads': { threads: [] } })

      render(<App />)

      expect(await screen.findByText(/no threads yet/i)).toBeInTheDocument()
    })

    it('starts a thread and opens it', async () => {
      let posted
      serve({
        'GET threads': { threads: [] },
        'POST threads': (options) => {
          posted = JSON.parse(options.body)
          return jsonResponse({ thread: thread(7, posted.title, ALICE, posted.body) }, { status: 201 })
        },
        'GET threads/7': { thread: thread(7, 'Hello', ALICE, 'First post'), replies: [] },
      })

      render(<App />)
      await screen.findByText(/no threads yet/i)

      fireEvent.change(screen.getByLabelText('Title'), { target: { value: 'Hello' } })
      fireEvent.change(screen.getByLabelText('Message'), { target: { value: 'First post' } })
      fireEvent.click(screen.getByRole('button', { name: /post thread/i }))

      expect(await screen.findByText('First post', { selector: 'p' })).toBeInTheDocument()
      expect(posted).toEqual({ title: 'Hello', body: 'First post' })
      expect(window.location.hash).toBe('#/threads/7')
    })

    it('shows the API error when loading threads fails', async () => {
      serve({ 'GET threads': () => jsonResponse({}, { ok: false, status: 500 }) })

      render(<App />)

      expect(await screen.findByRole('alert')).toHaveTextContent('500')
    })
  })

  describe('thread page', () => {
    beforeEach(() => {
      window.location.hash = '#/threads/1'
    })

    it('shows the thread and its replies, opened from the address', async () => {
      serve({
        'GET threads/1': {
          thread: thread(1, 'Welcome', BOB, 'Say hello'),
          replies: [reply(5, 1, ALICE, 'Hello!')],
        },
      })

      render(<App />)

      expect(await screen.findByRole('heading', { name: 'Welcome' })).toBeInTheDocument()
      expect(screen.getByText('Say hello')).toBeInTheDocument()
      expect(screen.getByText('Hello!')).toBeInTheDocument()
      expect(screen.getByText('1 reply')).toBeInTheDocument()
    })

    it('offers delete only on your own posts', async () => {
      serve({
        'GET threads/1': {
          thread: thread(1, 'Welcome', BOB),
          replies: [reply(5, 1, ALICE, 'Mine'), reply(6, 1, BOB, 'Not mine')],
        },
      })

      render(<App />)
      await screen.findByText('Mine')

      expect(screen.queryByRole('button', { name: /delete thread/i })).not.toBeInTheDocument()
      expect(screen.getByRole('button', { name: 'Delete reply 5' })).toBeInTheDocument()
      expect(screen.queryByRole('button', { name: 'Delete reply 6' })).not.toBeInTheDocument()
    })

    it('posts a reply and shows it', async () => {
      let replies = []
      serve({
        'GET threads/1': () => jsonResponse({ thread: thread(1, 'Welcome', BOB), replies }),
        'POST threads/1/replies': (options) => {
          const created = reply(9, 1, ALICE, JSON.parse(options.body).body)
          replies = [created]
          return jsonResponse({ reply: created }, { status: 201 })
        },
      })

      render(<App />)
      await screen.findByText('0 replies')

      fireEvent.change(screen.getByLabelText('Reply'), { target: { value: 'Count me in' } })
      fireEvent.click(screen.getByRole('button', { name: /post reply/i }))

      expect(await screen.findByText('Count me in', { selector: 'p' })).toBeInTheDocument()
      expect(screen.getByText('1 reply')).toBeInTheDocument()
    })

    it('deletes your own reply', async () => {
      let replies = [reply(5, 1, ALICE, 'Oops')]
      serve({
        'GET threads/1': () => jsonResponse({ thread: thread(1, 'Welcome', BOB), replies }),
        'DELETE threads/1/replies/5': () => {
          replies = []
          // 204 No Content: the client must not parse a body here.
          return Promise.resolve({ ok: true, status: 204 })
        },
      })

      render(<App />)
      fireEvent.click(await screen.findByRole('button', { name: 'Delete reply 5' }))

      expect(await screen.findByText('0 replies')).toBeInTheDocument()
      expect(screen.queryByText('Oops')).not.toBeInTheDocument()
    })

    it('deletes your own thread and goes back to the list', async () => {
      serve({
        'GET threads/1': { thread: thread(1, 'Mine', ALICE), replies: [] },
        'DELETE threads/1': () => Promise.resolve({ ok: true, status: 204 }),
        'GET threads': { threads: [] },
      })

      render(<App />)
      fireEvent.click(await screen.findByRole('button', { name: /delete thread/i }))

      expect(await screen.findByText(/no threads yet/i)).toBeInTheDocument()
      expect(callsTo('DELETE', 'threads/1')).toHaveLength(1)
    })

    it("explains a 403 as someone else's post", async () => {
      serve({
        'GET threads/1': { thread: thread(1, 'Mine', ALICE), replies: [] },
        'DELETE threads/1': () => jsonResponse({}, { ok: false, status: 403 }),
      })

      render(<App />)
      fireEvent.click(await screen.findByRole('button', { name: /delete thread/i }))

      expect(await screen.findByRole('alert')).toHaveTextContent(/only the author/i)
    })

    it('shows a missing thread with a way back', async () => {
      serve({
        'GET threads/1': () => jsonResponse({ error: 'thread 1 not found' }, { ok: false, status: 404 }),
        'GET threads': { threads: [] },
      })

      render(<App />)

      expect(await screen.findByRole('alert')).toHaveTextContent('thread 1 not found')
      fireEvent.click(screen.getByRole('link', { name: /all threads/i }))
      expect(await screen.findByText(/no threads yet/i)).toBeInTheDocument()
    })
  })

  describe('authentication', () => {
    it('sends the access token as a Bearer header on board requests', async () => {
      serve({ 'GET threads': { threads: [] } })

      render(<App />)
      await screen.findByText(/no threads yet/i)

      expect(callsTo('GET', 'threads')[0][1].headers.Authorization).toBe(`Bearer ${ACCESS_TOKEN}`)
    })

    it('does not send a token on the public health request', async () => {
      serve({ 'GET threads': { threads: [] } })

      render(<App />)
      await screen.findByText('connected')

      const healthCall = fetch.mock.calls.find(([url]) => url === API)
      expect(healthCall[1]).toBeUndefined()
    })

    it('shows only the sign-in screen and calls no API when signed out', async () => {
      authState = signedIn({ isAuthenticated: false, user: null })

      render(<App />)

      fireEvent.click(await screen.findByRole('button', { name: /^sign in$/i }))
      expect(authState.signinRedirect).toHaveBeenCalledWith()
      expect(fetch).not.toHaveBeenCalled()
      expect(screen.queryByText('Threads')).not.toBeInTheDocument()
    })

    it('opens the Keycloak registration form from "Create account"', async () => {
      authState = signedIn({ isAuthenticated: false, user: null })

      render(<App />)

      fireEvent.click(await screen.findByRole('button', { name: /create account/i }))
      expect(authState.signinRedirect).toHaveBeenCalledWith({ prompt: 'create' })
    })

    it('shows neither the app nor the sign-in buttons while the session loads', () => {
      authState = signedIn({ isLoading: true, isAuthenticated: false, user: null })

      render(<App />)

      expect(screen.getByText(/signing in/i)).toBeInTheDocument()
      expect(screen.queryByRole('button')).not.toBeInTheDocument()
      expect(fetch).not.toHaveBeenCalled()
    })

    it('surfaces a sign-in error on the sign-in screen', () => {
      authState = signedIn({ isAuthenticated: false, user: null, error: new Error('invalid_grant') })

      render(<App />)

      expect(screen.getByRole('alert')).toHaveTextContent('invalid_grant')
      expect(screen.getByRole('button', { name: /^sign in$/i })).toBeInTheDocument()
    })

    it('reports an expired session rather than the raw 401', async () => {
      serve({ 'GET threads': () => jsonResponse({}, { ok: false, status: 401 }) })

      render(<App />)

      expect(await screen.findByRole('alert')).toHaveTextContent(/session expired/i)
    })

    it('shows the username and signs out through the OIDC logout redirect', async () => {
      serve({ 'GET threads': { threads: [] } })

      render(<App />)

      expect(screen.getByText('alice')).toBeInTheDocument()
      fireEvent.click(await screen.findByRole('button', { name: /sign out/i }))
      expect(authState.signoutRedirect).toHaveBeenCalled()
    })
  })
})
