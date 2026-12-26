# Disabling runtime GraphQL introspection

Set `definition.introspection` on the existing singleton `GraphqlConfig`
(`version: v1`) in the global subgraph. Keep the project's existing query,
mutation, and other configuration. This example limits introspection to the
`developer` role:

```yaml
kind: GraphqlConfig
version: v1
definition:
  query:
    rootOperationTypeName: Query
  mutation:
    rootOperationTypeName: Mutation
  introspection:
    mode: listedRolesOnly
    roles:
      - developer
```

| Mode              | `roles`                 | Runtime schema introspection                                              |
| ----------------- | ----------------------- | ------------------------------------------------------------------------- |
| `allRoles`        | Not accepted            | Available to all roles, subject to normal authentication and permissions. |
| `listedRolesOnly` | Required, nonempty list | Available only to the listed roles, subject to normal schema permissions. |
| `disabled`        | Not accepted            | Blocked for all roles, including `admin`.                                 |

Omitting `introspection` is equivalent to `mode: allRoles`. If present,
`introspection` must be an object with a `mode`; `null` and a missing or unknown
mode are invalid. This is an opt-in policy for the entire GraphQL API, not a
compatibility-date change.

In `listedRolesOnly`, the engine matches role names exactly against the
authenticated session's effective role, including a role selected via an
authorized `x-hasura-role` header. Listing a role does not grant permission to
assume it or change data or schema permissions. `admin` has no implicit
exemption. Listed names do not need to be declared elsewhere in metadata.

## Runtime behavior

For a role blocked by the policy, the engine rejects any selected operation
containing `__schema` or `__type`, including aliases, inline fragments, named
fragments, and selections guarded by `@skip` or `@include`. Directive conditions
do not exempt a field. Only the selected operation and its reachable fragments
are inspected for introspection; unused introspection operations or fragments do
not prevent a normal operation from running. Existing document validation
(including duplicate definitions, unknown operations, and fragment cycles) still
applies.

`__typename` remains available in normal application queries and mutations.
Mixed application/introspection operations are rejected before executing any
root field or calling a connector.

The runtime policy covers:

- POST `/graphql` in standalone and multitenant engines;
- `/v1/explain`;
- GraphQL operations over the `graphql-transport-ws` WebSocket protocol;
- pre-parse plugin cache responses and request rewrites.

For a blocked role, the request is parsed and checked before the first pre-parse
hook and after every hook rewrite, including the last rewrite. A hook cannot
introduce an introspection request for that role and pass it to a later cache
hook. For roles that can introspect, early-hook behavior is unchanged.

HTTP GraphQL errors use the existing HTTP 200 contract:

```json
{
  "data": null,
  "errors": [
    {
      "message": "validation failed: GraphQL schema introspection is disabled"
    }
  ]
}
```

Explain errors retain their existing `explain: null` envelope. For roles that
can introspect, `/v1/explain` retains its existing behavior: introspection
queries themselves cannot be explained. WebSocket rejections are operation-level
`error` messages, not connection closures; later valid operations on the same
connection are permitted.

## Apollo Federation

Metadata resolution rejects `listedRolesOnly` and `disabled` when
`apolloFederation.enableRootFields` is `true`. Federation's `_service` field
exposes SDL. Only `allRoles` (including when `introspection` is omitted) is
compatible with Federation root fields.

## Scope and limitations

This disables runtime GraphQL introspection, not all ways of learning a schema:

- Internal schema construction and build-time role-specific/role-agnostic schema
  artifacts remain available. Do not remove introspection fields from the
  internal GraphQL schema.
- Connector/database introspection, metadata/debug endpoints, JSON:API schema
  routes and management artifacts are separate surfaces and are not disabled.
  Secure those independently.
- Validation errors and normal application operations may still reveal or allow
  inference of type and field names. This policy is not an authorization
  boundary or a guarantee of schema secrecy.

GraphiQL/API explorers, schema fetching, IDE discovery and code generators that
use runtime GraphQL introspection will stop working for blocked roles. If these
tools need schema access, use a session with an explicitly listed role, an
approved build-time schema artifact, or a separate development environment.

## Compatibility, rollout and rollback

Use metadata builders, generated metadata schemas, and engines that support
`definition.introspection` together. Cloud runnable builds contain raw OpenDD
JSON and are resolved by the runtime engine. A new builder alone does not
establish runtime protection or support for role exceptions. Verify the versions
in use before adding this setting to metadata.

1. Deploy a supporting engine and metadata build service through the normal
   reviewed release process.
2. Check CLI/Console schema validation and schema-fetching workflows against the
   updated generated schemas. Public DDN metadata-reference documentation should
   describe this setting before broad rollout.
3. Opt in on an approved staging build. Test direct/aliased/fragmented
   introspection on HTTP, explain and WebSocket for both listed and unlisted
   roles, and with any configured plugin chain. Confirm normal operations and
   `__typename` still work.
4. Verify the actual engine revision serving that immutable build before making
   any customer-specific support or compatibility claim.

To restore the default behavior, remove `introspection` or explicitly set
`mode: allRoles`, then create and deploy a new metadata build through the
standard process. To block every role, set `mode: disabled` and omit `roles`.
Before rolling back to an engine or builder that does not support this setting,
remove `introspection` from the raw metadata. That restores unrestricted runtime
introspection subject to normal authentication and schema permissions.
