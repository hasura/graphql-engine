# Relational NDJSON error framing

`POST /query/relational/stream` emits a positional JSON array per row. Legacy
connectors also encode failures as `[status, "message"]`, which collides with
valid rows such as `[951, "text"]` and `[500, "text"]`.

The NDC capability `capabilities.relational_query.disjunct_streaming_error: {}`
selects one disjoint wire format. Rows remain arrays. Errors are top-level
objects:

```json
{ "type": "error", "status": 500, "message": "Internal error", "details": null }
```

The tag must be `error`, status an integer from 400 through 599, and message a
string. Details are JSON and default to null when absent. Nested objects inside
row arrays remain data. Malformed top-level objects are errors, not successful
rows. The HTTP status remains 200 once the stream is started, including failures
before the first row. This is distinct from the public `/v1/sql` trailer option.
There is no request/response format header.

## Capability source and writer

The SDK route selects its writer from the connector's advertised capability.
Unadvertised connectors retain legacy array errors. SQLConnector advertises the
new capability together with the new writer. The engine does not fetch live
capabilities per request: it reads them from the DataConnectorLink embedded in
build metadata. Existing resolved builds without the new field default to false.
Changing the connector image alone does not activate the new engine parser.

The engine models and vendored Kotlin schemas use the official ndc-spec v0.2.16
tag, released after ndc-spec#265 and #266. The canonical
`RelationalQueryStreamError` is consumed directly by the engine and generated
from the release schema for the Kotlin SDK; neither defines its own frame shape.
The monorepo composite build already includes the Kotlin SDK; no separate Maven
SDK release is needed for this super-connector build.

## Supported combinations and migration

- Old connector plus absent capability: unchanged legacy behavior, including the
  known row/error ambiguity. This is backward compatibility, not a fix.
- New connector plus present capability on a new engine: arrays are always rows;
  genuine object errors preserve status, message and details.
- New connector plus stale metadata without the capability: legacy parsing still
  misreads status-like rows, and object errors fail to decode.
- Rolled-back connector plus stale metadata with the capability: a real legacy
  error array can be interpreted as data. This combination is not safe.
- Old engine plus new connector: unsupported for the new format. Old readers do
  not learn the new parser from the metadata alone.

Deploy a capability-aware engine first. During the connector transition, pause
streaming traffic (or use a build with streaming disabled). Deploy the new
connector, refresh connector capabilities, create and activate a build
containing that metadata, then resume streaming. Verify both a two-column
951/500 data row and a genuine error before and after rows.

For connector rollback, pause streaming, restore the old connector, refresh and
activate metadata without the new capability, then resume. For an engine
rollback, also restore the legacy connector and matching metadata before
resuming. Do not roll either component back independently with traffic running
and stale metadata. No database migration is involved, but build metadata is
persisted protocol state. The old unrestricted-rollout statement applied only to
the superseded header proposal and does not apply to this capability contract.
