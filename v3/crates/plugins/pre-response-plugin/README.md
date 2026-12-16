# Pre-response lifecycle hooks

Synchronous pre-response hooks can forward selected HTTP response headers to the
client using an explicit allowlist. For example, a cache-write hook can return
`204` with `X-Cache: MISS` without changing the engine's GraphQL response body:

```yaml
kind: LifecyclePluginHook
version: v1
definition:
  pre: response
  name: cache_set
  url:
    value: http://caching-plugin:8787
  config:
    mode:
      type: synchronous
    request:
      rawRequest:
        query: {}
        variables: {}
      rawResponse: {}
    response:
      headers:
        forward:
          - X-Cache
          - Cache-Control
          - Age
```

The plugin must emit these as **HTTP response headers**. The engine does not
generate cache headers or change caching policy automatically.

## Successful responses

- `200`: replace the GraphQL response body, as before, and collect allowlisted
  headers. Subsequent synchronous hooks see the replaced body.
- `204`: leave the body unchanged and collect allowlisted headers.
- Hooks run in configuration order. Their headers accumulate; a later hook
  replaces all values for any header it supplies. Headers it does not supply
  leave earlier values untouched. Repeated values (for example, `Set-Cookie`)
  within one plugin response are preserved.
- If no hook replaces the body, the engine retains its original response status,
  body, extensions, and unrelated headers. Forwarded headers replace matching
  original header fields.
- If a hook replaces the body, the engine retains its existing behavior of
  returning HTTP `200` and `Content-Type: application/json`.
- Errors do not contribute headers. See [Failure handling](#failure-handling).

## Failure handling

A synchronous hook fails when it replies `400` or `500`. The `onPluginFailure`
setting of that hook controls what the engine does next:

```yaml
config:
  mode:
    type: synchronous
    onPluginFailure: fail # or: continue
```

- `fail` (the default): the engine fails the request. The client gets the error
  of the hook and not the GraphQL response. A `400` reply gives HTTP `400` with
  the hook's JSON body in `extensions.details`. A `500` reply gives HTTP `500`;
  the hook's body is not sent to the client. Subsequent hooks do not run. The
  response body and headers from earlier hooks are discarded.
- `continue`: the engine ignores the failed hook. The response body and headers
  collected so far are kept, and subsequent hooks run. The headers of the failed
  hook are not forwarded.

Use `fail` for a hook that must approve a response before the client gets it.

`onPluginFailure` applies to the replies `400` and `500` only. If the hook
cannot be reached, or replies with a status other than `200`, `204`, `400` or
`500`, or replies `400` or `500` without a JSON body, the engine fails the
request with HTTP `500` for both settings.

On a WebSocket connection, a failed hook with `fail` gives an `error` message
for that operation.

## Compatibility and safety

Omitting `config.response`, or using an empty `forward` list, preserves existing
behavior. Header names are case-insensitive; missing fields are ignored and
duplicate allowlist entries do not duplicate values. Invalid names cause a
configuration error when processing a successful plugin response.

Both pre-parse and pre-response use the same header filtering rules: hop-by-hop
headers, headers named by `Connection`, and `Content-Type`, `Content-Length`,
and `Content-Encoding` are never forwarded. See the
[pre-parse documentation](../pre-parse-plugin/README.md#header-forwarding-rules)
for the complete exclusions.

Only allowlist headers the plugin is trusted to control. Cookies, CORS settings,
and public cache directives can affect security. Browser JavaScript may also
require custom headers to be exposed in the engine's CORS configuration.

## Asynchronous hooks and WebSockets

Asynchronous hooks (including the default mode) run in a background task and
cannot modify the client response. Metadata with a nonempty response-header
allowlist is rejected unless the hook explicitly uses synchronous mode. Existing
asynchronous cache-write hooks must opt into synchronous mode to send headers,
which adds the hook's execution time to request latency.

Established WebSocket connections cannot acquire HTTP response headers.
Header-only results leave the GraphQL message unchanged; body-replacement
behavior is preserved.
