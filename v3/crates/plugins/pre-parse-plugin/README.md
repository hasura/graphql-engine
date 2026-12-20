# Pre-parse lifecycle hooks

Pre-parse hooks can return HTTP `200` with a GraphQL response body to
short-circuit execution (for example, on a cache hit). To forward selected HTTP
headers from that plugin response to the client, configure an explicit allowlist
on the hook:

```yaml
kind: LifecyclePluginHook
version: v1
definition:
  pre: parse
  name: cache_get
  url:
    value: http://caching-plugin:8787
  config:
    request:
      rawRequest:
        query: {}
        variables: {}
    response:
      headers:
        forward:
          - X-Cache
          - Cache-Control
          - Age
          - ETag
```

The plugin must emit the selected headers as **HTTP response headers**, for
example `X-Cache: HIT`. This configuration does not generate cache headers,
change TTLs, or modify the response body. A caching plugin must implement header
emission separately.

## Header forwarding rules

- Forwarding is opt-in: omitting `response`, or using an empty `forward` list,
  preserves the existing behavior of forwarding no plugin headers.
- Names are matched case-insensitively. Missing headers are ignored; repeated
  values are preserved. Duplicate allowlist entries do not duplicate values.
- Only the plugin that returns `200` or `429` supplies response headers. Headers
  from earlier plugins that continue execution are not retained.
- HTTP hop-by-hop headers (`Connection`, `Keep-Alive`, `Proxy-Authenticate`,
  `Proxy-Authorization`, `Proxy-Connection`, `TE`, `Trailer`,
  `Transfer-Encoding`, `Upgrade`) and any headers named by `Connection` are
  never forwarded, even if allowlisted.
- `Content-Length`, `Content-Encoding`, and `Content-Type` are also never
  forwarded. The engine owns the response framing and retains
  `Content-Type: application/json`.
- Invalid allowlisted header names cause a plugin configuration error when
  processing a `200` or `429` response.

Only allowlist headers the plugin is trusted to control. In particular,
`Set-Cookie`, CORS headers, or public cache directives can affect security. For
user-specific cached data, avoid marking responses public unless the shared
cache's key and authorization behavior make that safe.

## Rate-limit rejections (HTTP 429)

A rate-limit plugin can return HTTP `429` with a JSON body to reject the
request. The engine stops the remaining pre-parse hooks and does not execute the
GraphQL request. It returns HTTP `429` with a GraphQL error containing the
plugin's JSON in `errors[0].extensions.details`:

```json
{
  "data": null,
  "errors": [
    {
      "message": "Rate limit exceeded in pre-parse plugin: rate_limit",
      "extensions": {
        "details": { "message": "Too many requests", "limit": 10 }
      }
    }
  ]
}
```

To expose retry or quota information, configure the rate-limit hook's
`config.response.headers.forward`:

```yaml
response:
  headers:
    forward:
      - Retry-After
      - X-RateLimit-Limit
      - X-RateLimit-Remaining
      - X-RateLimit-Reset
```

The plugin must emit these HTTP response headers itself. The same safety rules
apply as for `200`; headers remain opt-in and are not retained from earlier
hooks. An invalid JSON rejection body remains a plugin error.

`429 Too Many Requests` is preserved as the client-facing HTTP status. Other
unsupported 4xx codes remain plugin errors; this does not add general
passthrough of arbitrary client-error responses.

For an established WebSocket, the rejection is sent as a GraphQL protocol error
with the same details; no operation is started. HTTP status and headers cannot
be sent over the established connection.

## Scope

`204` (continue), `299` (rewrite the request), and `400`/`500` plugin error
responses keep their existing behavior and do not forward headers. This does not
support adding `X-Cache: MISS` to a later engine-generated response.

Established WebSocket connections cannot acquire HTTP response headers; the
plugin response body is sent as before and HTTP headers are ignored.

The existing `config.request.headers.additional` and
`config.request.headers.forward` settings control the **engine-to-plugin
request**, not the client-facing response.

Custom headers may also need to be exposed by the engine's CORS configuration
before browser JavaScript can read them.

For headers on an engine-generated response, including cache misses, use a
[synchronous pre-response hook](../pre-response-plugin/README.md). Its `204`
response can add allowlisted headers without replacing the response body.
