# Configure JWKS refresh for JWT authentication

For JWT modes that use `key.jwkFromUrl`, the engine caches the issuer's JSON Web
Key Set (JWKS). Configure the refresh interval in the globals subgraph's
`AuthConfig`, in the JWT mode:

```yaml
kind: AuthConfig
version: v4
definition:
  mode:
    jwt:
      key:
        jwkFromUrl: https://issuer.example.com/.well-known/jwks.json
      issuer: https://issuer.example.com/
      audience: [my-api]
      tokenLocation:
        type: BearerAuthorization
      claimsConfig:
        namespace:
          claimsFormat: Json
          location: /claims.jwt.hasura.io
      jwksRefreshIntervalSeconds: 600
```

`jwksRefreshIntervalSeconds` is optional: the default is `600` (10 minutes), and
it accepts whole seconds of `30` or more. It has no effect on fixed keys. In an
alternative JWT mode, use the same property inside that mode's `config.jwt`.

- The first authentication for a remote key set needs a successful fetch.
  Subsequent requests share a snapshot within the engine, scoped to the
  configured URL and interval. Active entries refresh in the background; idle
  entries stop polling. A successful refresh replaces the whole key set,
  including removals.
- Each fetch has up to three attempts for request or response-read errors and
  selected transient HTTP responses (408, 500, 502, 503, 504). Each attempt has
  a 15-second timeout. Other non-success responses and invalid JSON aren't
  retried within the same fetch. A failed background fetch schedules another
  fetch after 30 seconds.
- A cached snapshot stops being usable 20 minutes after the last successful
  fetch, regardless of the configured refresh interval. If a request arrives
  after the cutoff but before the next scheduled refresh, it waits for a fresh
  key set instead of using the expired one. If the fetch fails, authentication
  fails closed, and later requests honor the failure retry delay.
- JWT expiry and all other verification rules stay in force. Unknown key IDs and
  invalid signatures do not trigger extra fetches. Publish a new key before
  signing with it so engine instances have time to refresh; remove the old key
  when it should no longer be accepted.
