# pre-response-plugin-example

An example pre-response plugin for documentation and for testing.

Each route gives one of the replies that the engine handles for a pre-response
hook. Point the `url` of a `LifecyclePluginHook` with `pre: response` at the
route that you want.

| Route                | Reply | Effect in a synchronous hook                        |
| -------------------- | ----- | --------------------------------------------------- |
| `/`                  | `204` | The engine keeps its response.                      |
| `/replace`           | `200` | The engine sends the body that the hook returns.    |
| `/tag`               | `200` | The hook returns the response it got, plus a tag.   |
| `/echo`              | `200` | The hook returns the request that it got.           |
| `/user-error`        | `400` | A hook failure. `onPluginFailure` sets the result.  |
| `/internal-error`    | `500` | A hook failure. `onPluginFailure` sets the result.  |
| `/unexpected-status` | `503` | Not a status the engine accepts. The request fails. |

All replies have the `x-pre-response-plugin-example` response header. Its value
is the name of the reply. Use it to test response header forwarding.

The binary listens on port `5005`. Set `PORT` to change the port.

The engine tests use it as the Docker Compose service
`pre_response_plugin_example`. Each directory in
`crates/engine/tests/execute/plugins/pre_response` is one test: `metadata.json`
has the hooks, and `expected.json` has what the client gets over HTTP and over
WebSocket.
