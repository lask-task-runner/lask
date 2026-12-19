// OIDC settings for the Keycloak realm. Kong serves Keycloak under /auth on
// the same origin as this app, so everything derives from
// window.location.origin and one image works on both clusters (stg on
// :8443, prd on :9443). None of these are secrets: a public OIDC client
// has no client secret.
const ORIGIN = window.location.origin

export const authConfig = {
  authority: `${ORIGIN}/auth/realms/webapp`,
  client_id: 'webapp',
  redirect_uri: `${ORIGIN}/`,
  post_logout_redirect_uri: `${ORIGIN}/`,

  // Authorization code flow with PKCE: the flow for browser apps that
  // cannot keep a secret.
  response_type: 'code',

  // `openid` is what makes this an OIDC request rather than plain OAuth.
  scope: 'openid email',

  // Drop `?code=...&state=...` from the address bar after the exchange.
  onSigninCallback: () => {
    window.history.replaceState({}, document.title, window.location.pathname)
  },
}
