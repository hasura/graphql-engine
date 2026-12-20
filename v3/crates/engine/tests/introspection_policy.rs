// These tests exercise the real router, authentication/session middleware and
// WebSocket transport. They use ephemeral local services, not Docker connectors.
use std::{net::SocketAddr, time::Duration};

use engine_types::ExposeInternalErrors;
use futures_util::{SinkExt, StreamExt};
use serde_json::{Value, json};
use tokio_tungstenite::tungstenite::{self, client::IntoClientRequest};

const ERROR: &str = "validation failed: GraphQL schema introspection is disabled";
const SCHEMA_QUERY: &str = "{ __schema { queryType { name } } }";
const TYPE_QUERY: &str = r#"{ a: __type(name:"Query") { name } }"#;
const JWT_KEY: &str = "local-introspection-test-key-not-a-production-credential";

struct Server {
    address: SocketAddr,
    state: engine::EngineState,
    task: tokio::task::JoinHandle<()>,
}

impl Drop for Server {
    fn drop(&mut self) {
        self.task.abort();
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Introspection<'a> {
    Omitted,
    AllRoles,
    ListedRolesOnly(&'a [&'a str]),
    Disabled,
}

fn metadata(introspection: Introspection<'_>) -> Value {
    let mut definition = json!({
        "query": {"rootOperationTypeName": "Query"},
        "mutation": {"rootOperationTypeName": "Mutation"}
    });
    let policy = match introspection {
        Introspection::Omitted => None,
        Introspection::AllRoles => Some(json!({"mode":"allRoles"})),
        Introspection::ListedRolesOnly(roles) => {
            Some(json!({"mode":"listedRolesOnly", "roles":roles}))
        }
        Introspection::Disabled => Some(json!({"mode":"disabled"})),
    };
    if let Some(policy) = policy {
        definition["introspection"] = policy;
    }
    json!({"version":"v3","subgraphs":[{"name":"globals","objects":[{
        "kind":"GraphqlConfig","version":"v1","definition":definition
    }]}]})
}

fn no_auth(role: &str) -> Value {
    json!({"version":"v3","definition":{"mode":{"noAuth":{"role":role,"sessionVariables":{}}}}})
}

fn jwt_auth() -> Value {
    json!({"version":"v3","definition":{"mode":{"jwt":{
        "key":{"fixed":{"algorithm":"HS256","key":{"value":JWT_KEY}}},
        "tokenLocation":{"type":"BearerAuthorization"},
        "claimsConfig":{"namespace":{"claimsFormat":"Json","location":"/https:~1~1hasura.io~1jwt~1claims"}}
    }}}})
}

fn token() -> String {
    token_for_roles("user", &["user", "admin"])
}

fn token_for_roles(default_role: &str, allowed_roles: &[&str]) -> String {
    jsonwebtoken::encode(
        &jsonwebtoken::Header::default(),
        &json!({
            "exp": 4_102_444_800_u64,
            "https://hasura.io/jwt/claims": {
                "x-hasura-default-role":default_role,
                "x-hasura-allowed-roles":allowed_roles
            }
        }),
        &jsonwebtoken::EncodingKey::from_secret(JWT_KEY.as_bytes()),
    )
    .unwrap()
}

async fn start(introspection: Introspection<'_>, auth: Value, plugin: Option<Value>) -> Server {
    start_with_plugins(introspection, auth, plugin.into_iter().collect()).await
}

async fn start_with_plugins(
    introspection: Introspection<'_>,
    auth: Value,
    plugins: Vec<Value>,
) -> Server {
    let (mut resolved, auth) = engine::resolve_metadata(
        &metadata(introspection).to_string(),
        &auth.to_string(),
        &metadata_resolve::configuration::Configuration::default(),
    )
    .unwrap();
    for plugin in plugins {
        resolved
            .plugin_configs
            .pre_parse_plugins
            .push(serde_json::from_value(plugin).unwrap());
    }
    let state = engine::build_state(
        ExposeInternalErrors::Censor,
        auth,
        resolved,
        "x-hasura-auth-mode".into(),
        1024 * 1024,
    )
    .unwrap();
    let app = engine::get_base_routes(state.clone(), 1024 * 1024);
    let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let address = listener.local_addr().unwrap();
    let task = tokio::spawn(async move {
        axum::serve(
            listener,
            app.into_make_service_with_connect_info::<SocketAddr>(),
        )
        .await
        .unwrap();
    });
    Server {
        address,
        state,
        task,
    }
}

async fn post(
    server: &Server,
    route: &str,
    body: Value,
    jwt: Option<&str>,
    role: Option<&str>,
) -> (u16, Value) {
    let mut request = reqwest::Client::new()
        .post(format!("http://{}{route}", server.address))
        .timeout(Duration::from_secs(10))
        .json(&body);
    if let Some(jwt) = jwt {
        request = request.bearer_auth(jwt);
    }
    if let Some(role) = role {
        request = request.header("x-hasura-role", role);
    }
    let response = request.send().await.unwrap();
    (response.status().as_u16(), response.json().await.unwrap())
}

#[tokio::test]
async fn introspection_policy_http_and_explain_block_all_roles_when_disabled() {
    let jwt = token();
    let server = start(Introspection::Disabled, jwt_auth(), None).await;
    for role in ["user", "admin"] {
        for route in ["/graphql", "/v1/explain"] {
            for query in [
                SCHEMA_QUERY,
                TYPE_QUERY,
                "{ ... A } fragment A on Query { __schema @skip(if:true) { queryType { name } } }",
                "{ __typename __schema { queryType { name } } }",
            ] {
                let (status, body) = post(
                    &server,
                    route,
                    json!({"query":query}),
                    Some(&jwt),
                    Some(role),
                )
                .await;
                assert_eq!(status, 200);
                let null_field = if route == "/graphql" {
                    "data"
                } else {
                    "explain"
                };
                assert_eq!(body, json!({null_field:null,"errors":[{"message":ERROR}]}));
            }
        }
    }
    // Valid application selections (including mutation __typename) still execute.
    for (query, root) in [
        ("{ __typename }", "Query"),
        ("mutation { __typename }", "Mutation"),
    ] {
        let (status, body) = post(
            &server,
            "/graphql",
            json!({"query":query}),
            Some(&jwt),
            Some("admin"),
        )
        .await;
        assert_eq!(status, 200);
        assert_eq!(body, json!({"data":{"__typename":root}}));
    }
    let (_, body) = post(&server, "/graphql", json!({
        "query":"query Normal { __typename } query Discovery { __schema { queryType { name } } }",
        "operationName":"Normal"
    }), Some(&jwt), Some("user")).await;
    assert_eq!(body, json!({"data":{"__typename":"Query"}}));
}

#[tokio::test]
async fn introspection_policy_http_and_explain_use_effective_role() {
    let jwt = token();
    let cases = [
        (Introspection::ListedRolesOnly(&["admin"]), [false, true]),
        (Introspection::Disabled, [false, false]),
        (
            Introspection::ListedRolesOnly(&["unconfigured"]),
            [false, false],
        ),
        (Introspection::AllRoles, [true, true]),
        (Introspection::Omitted, [true, true]),
    ];
    for (introspection, can_introspect) in cases {
        let server = start(introspection, jwt_auth(), None).await;
        // The token defaults to user and is authorized to select admin.
        for (role, allowed) in [None, Some("admin")].into_iter().zip(can_introspect) {
            for (query, expected_data) in [
                (
                    SCHEMA_QUERY,
                    json!({"__schema":{"queryType":{"name":"Query"}}}),
                ),
                (TYPE_QUERY, json!({"a":{"name":"Query"}})),
            ] {
                let req = json!({"query":query});
                let (status, body) = post(&server, "/graphql", req.clone(), Some(&jwt), role).await;
                assert_eq!(status, 200);
                assert_eq!(
                    body,
                    if allowed {
                        json!({"data":expected_data})
                    } else {
                        json!({"data":null,"errors":[{"message":ERROR}]})
                    }
                );
                let (status, body) = post(&server, "/v1/explain", req, Some(&jwt), role).await;
                assert_eq!(status, 200);
                // Allowed introspection passes the policy but isn't explainable.
                let message = if allowed {
                    "explain error: cannot explain introspection queries"
                } else {
                    ERROR
                };
                assert_eq!(body, json!({"explain":null,"errors":[{"message":message}]}));
            }
            let (status, body) = post(
                &server,
                "/graphql",
                json!({"query":"{ __typename }"}),
                Some(&jwt),
                role,
            )
            .await;
            assert_eq!(status, 200);
            assert_eq!(body, json!({"data":{"__typename":"Query"}}));
        }
    }
}

#[tokio::test]
async fn introspection_policy_only_allows_listed_and_authenticated_roles_end_to_end() {
    let server = start_with_plugins(
        Introspection::ListedRolesOnly(&["developer", "auditor", "operator"]),
        jwt_auth(),
        vec![],
    )
    .await;
    let jwt = token_for_roles("developer", &["developer", "auditor", "admin", "viewer"]);
    let request =
        json!({"query": "{ __schema { queryType { name } } __type(name:\"Query\") { name } }"});
    let allowed = json!({"data": {
        "__schema":{"queryType":{"name":"Query"}},
        "__type":{"name":"Query"}
    }});
    let blocked = json!({"data":null,"errors":[{"message":ERROR}]});

    for (role, expected) in [
        (None, &allowed),
        (Some("auditor"), &allowed),
        (Some("admin"), &blocked),
        (Some("viewer"), &blocked),
    ] {
        let (status, response) = post(&server, "/graphql", request.clone(), Some(&jwt), role).await;
        assert_eq!(status, 200, "selected role: {role:?}");
        assert_eq!(&response, expected, "selected role: {role:?}");
    }

    // Listing a role for introspection does not authorize the client to assume it.
    let (status, body) = post(&server, "/graphql", request, Some(&jwt), Some("operator")).await;
    assert_eq!(status, 401);
    assert_eq!(
        body["errors"][0]["message"],
        "cannot be authorized as role: operator"
    );
}

#[tokio::test]
async fn introspection_policy_preserves_default_and_internal_schema_generation() {
    for introspection in [
        Introspection::Omitted,
        Introspection::AllRoles,
        Introspection::Disabled,
        Introspection::ListedRolesOnly(&["developer"]),
    ] {
        let server = start(introspection, no_auth("admin"), None).await;
        let (_, body) = post(
            &server,
            "/graphql",
            json!({"query":"{ __schema { queryType { name } } }"}),
            None,
            None,
        )
        .await;
        if matches!(
            introspection,
            Introspection::Disabled | Introspection::ListedRolesOnly(_)
        ) {
            assert_eq!(body["errors"][0]["message"], ERROR);
        } else {
            assert_eq!(
                body,
                json!({"data":{"__schema":{"queryType":{"name":"Query"}}}})
            );
        }
        // Internal role-specific and role-agnostic schema generation normalizes
        // directly against lang-graphql, bypassing only the runtime policy.
        let request = lang_graphql::http::Request {
            operation_name: None,
            query: lang_graphql::parser::Parser::new(include_str!(
                "../../graphql/lang-graphql/src/introspection_query.graphql"
            ))
            .parse_executable_document()
            .unwrap(),
            variables: std::collections::BTreeMap::new(),
        };
        lang_graphql::validation::normalize_request(
            &graphql_schema::GDSRoleNamespaceGetter {
                scope: hasura_authn_core::Role::new("admin"),
            },
            &server.state.graphql_state,
            &request,
            lang_graphql::validation::NonNullGraphqlVariablesValidation::Validate,
        )
        .unwrap();
        lang_graphql::validation::normalize_request(
            &graphql_schema::GDSNamespaceGetterAgnostic,
            &server.state.graphql_state,
            &request,
            lang_graphql::validation::NonNullGraphqlVariablesValidation::Validate,
        )
        .unwrap();
    }
}

#[tokio::test]
async fn introspection_policy_does_not_change_jwt_authentication_failures() {
    for route in ["/graphql", "/v1/explain"] {
        for jwt in [None, Some("invalid-token")] {
            let enabled = start(Introspection::AllRoles, jwt_auth(), None).await;
            let disabled = start(Introspection::Disabled, jwt_auth(), None).await;
            let request = json!({"query":"{ __schema { queryType { name } } }"});
            let before = post(&enabled, route, request.clone(), jwt, None).await;
            let after = post(&disabled, route, request, jwt, None).await;
            assert_eq!(before, after);
            assert_ne!(after.0, 200);
            assert!(!after.1.to_string().contains(ERROR));
        }
    }
}

#[tokio::test]
async fn introspection_policy_http_blocks_cached_plugin_response() {
    let mut mock = mockito::Server::new_async().await;
    let hit = mock
        .mock("POST", "/cache")
        .expect(0)
        .with_status(200)
        .with_body(r#"{"data":{"__schema":{}}}"#)
        .create_async()
        .await;
    let server = start(
        Introspection::Disabled,
        no_auth("admin"),
        Some(json!({
            "name":"cache","url":{"value":format!("{}/cache", mock.url())},
            "config":{"request":{"rawRequest":{"query":{}}}}
        })),
    )
    .await;
    let (status, body) = post(
        &server,
        "/graphql",
        json!({"query":"{ __schema { queryType { name } } }"}),
        None,
        None,
    )
    .await;
    assert_eq!(status, 200);
    assert_eq!(body, json!({"data":null,"errors":[{"message":ERROR}]}));
    hit.assert_async().await;
}

type Socket =
    tokio_tungstenite::WebSocketStream<tokio_tungstenite::MaybeTlsStream<tokio::net::TcpStream>>;

async fn open_socket(server: &Server, jwt: Option<&str>, role: Option<&str>) -> Socket {
    let mut request = format!("ws://{}/graphql", server.address)
        .into_client_request()
        .unwrap();
    request.headers_mut().insert(
        "sec-websocket-protocol",
        "graphql-transport-ws".parse().unwrap(),
    );
    if let Some(jwt) = jwt {
        request
            .headers_mut()
            .insert("authorization", format!("Bearer {jwt}").parse().unwrap());
    }
    if let Some(role) = role {
        request
            .headers_mut()
            .insert("x-hasura-role", role.parse().unwrap());
    }
    let (mut socket, _) = tokio_tungstenite::connect_async(request).await.unwrap();
    socket
        .send(tungstenite::Message::Text(
            json!({"type":"connection_init"}).to_string().into(),
        ))
        .await
        .unwrap();
    assert_eq!(next_message(&mut socket).await["type"], "connection_ack");
    socket
}

async fn next_message(socket: &mut Socket) -> Value {
    let msg = tokio::time::timeout(Duration::from_secs(10), socket.next())
        .await
        .unwrap()
        .unwrap()
        .unwrap();
    serde_json::from_slice(&msg.into_data()).unwrap()
}

async fn subscribe(socket: &mut Socket, id: &str, query: &str) -> Value {
    socket
        .send(tungstenite::Message::Text(
            json!({
                "type":"subscribe","id":id,"payload":{"query":query}
            })
            .to_string()
            .into(),
        ))
        .await
        .unwrap();
    next_message(socket).await
}

#[tokio::test]
async fn introspection_policy_websocket_rejects_operation_and_keeps_connection_usable() {
    let server = start(Introspection::Disabled, no_auth("admin"), None).await;
    let mut socket = open_socket(&server, None, None).await;
    assert_eq!(
        subscribe(&mut socket, "rejected", SCHEMA_QUERY).await,
        json!({"type":"error","id":"rejected","payload":[{"message":ERROR}]})
    );
    assert_eq!(
        subscribe(&mut socket, "normal", "{ __typename }").await,
        json!({"type":"next","id":"normal","payload":{"data":{"__typename":"Query"}}})
    );
    socket.close(None).await.unwrap();
}

#[tokio::test]
async fn introspection_policy_websocket_uses_effective_role() {
    let server = start_with_plugins(
        Introspection::ListedRolesOnly(&["admin"]),
        jwt_auth(),
        vec![],
    )
    .await;
    let jwt = token();
    for (role, allowed) in [(Some("admin"), true), (None, false)] {
        let mut socket = open_socket(&server, Some(&jwt), role).await;
        for (id, query, data) in [
            (
                "schema",
                SCHEMA_QUERY,
                json!({"__schema":{"queryType":{"name":"Query"}}}),
            ),
            ("type", TYPE_QUERY, json!({"a":{"name":"Query"}})),
        ] {
            let reply = subscribe(&mut socket, id, query).await;
            if allowed {
                assert_eq!(
                    reply,
                    json!({"type":"next","id":id,"payload":{"data":data}})
                );
                assert_eq!(
                    next_message(&mut socket).await,
                    json!({"type":"complete","id":id})
                );
            } else {
                assert_eq!(
                    reply,
                    json!({"type":"error","id":id,"payload":[{"message":ERROR}]})
                );
            }
        }
        assert_eq!(
            subscribe(&mut socket, "typename", "{ __typename }").await,
            json!({"type":"next","id":"typename","payload":{"data":{"__typename":"Query"}}})
        );
        socket.close(None).await.unwrap();
    }
}

#[tokio::test]
async fn introspection_policy_webhook_auth_runs_before_policy() {
    let mut webhook = mockito::Server::new_async().await;
    let auth = json!({"version":"v3","definition":{"mode":{"webhook":{
        "url":{"value":format!("{}/auth", webhook.url())},"method":"POST"
    }}}});
    let success = webhook
        .mock("POST", "/auth")
        .with_status(200)
        .with_header("content-type", "application/json")
        .with_body(r#"{"x-hasura-role":"user"}"#)
        .expect(2)
        .create_async()
        .await;
    let server = start(Introspection::Disabled, auth.clone(), None).await;
    for route in ["/graphql", "/v1/explain"] {
        let (status, body) = post(
            &server,
            route,
            json!({"query":"{ __schema { queryType { name } } }"}),
            None,
            None,
        )
        .await;
        assert_eq!(status, 200);
        assert_eq!(body["errors"][0]["message"], ERROR);
    }
    success.assert_async().await;
    success.remove_async().await;

    let rejected = webhook
        .mock("POST", "/auth")
        .with_status(403)
        .expect(4)
        .create_async()
        .await;
    let previous = start(Introspection::AllRoles, auth, None).await;
    for route in ["/graphql", "/v1/explain"] {
        let request = json!({"query":"{ __schema { queryType { name } } }"});
        let before = post(&previous, route, request.clone(), None, None).await;
        let after = post(&server, route, request, None, None).await;
        assert_eq!(before, after);
        assert_ne!(after.0, 200);
        assert!(!after.1.to_string().contains(ERROR));
    }
    rejected.assert_async().await;
}

#[tokio::test]
async fn introspection_policy_websocket_checks_rewrite_before_cache_and_poller() {
    let mut mock = mockito::Server::new_async().await;
    let rewrite = mock
        .mock("POST", "/rewrite")
        .with_status(299)
        .with_body(json!({"query":"{ hidden: __schema { queryType { name } } }"}).to_string())
        .create_async()
        .await;
    let cache = mock
        .mock("POST", "/cache")
        .with_status(200)
        .expect(0)
        .with_body(r#"{"data":{"__schema":{}}}"#)
        .create_async()
        .await;
    let server = start_with_plugins(
        Introspection::Disabled,
        no_auth("admin"),
        vec![
            json!({
                "name":"rewrite", "url":{"value":format!("{}/rewrite", mock.url())},
                "config":{"request":{"rawRequest":{"query":{}}}}
            }),
            json!({
                "name":"cache", "url":{"value":format!("{}/cache", mock.url())},
                "config":{"request":{"rawRequest":{"query":{}}}}
            }),
        ],
    )
    .await;

    let mut socket = open_socket(&server, None, None).await;
    assert_eq!(
        subscribe(&mut socket, "rewrite", "{ __typename }").await,
        json!({"type":"error","id":"rewrite","payload":[{"message":ERROR}]})
    );
    rewrite.assert_async().await;
    cache.assert_async().await;
    let connections = server
        .state
        .graphql_websocket_server
        .connections
        .0
        .read()
        .await;
    for connection in connections.values() {
        assert!(connection.pollers.read().await.is_empty());
    }
    drop(connections);
    socket.close(None).await.unwrap();
}

#[tokio::test]
async fn introspection_policy_plugin_checks_are_isolated_by_effective_role() {
    let jwt = token();
    let cached = json!({"data":{"__schema":{"queryType":{"name":"Query"}}}});
    for rewrite_query in [false, true] {
        let mut mock = mockito::Server::new_async().await;
        let mut plugins = Vec::new();
        let plugin = |name: &str| {
            json!({
                "name":name,"url":{"value":format!("{}/{name}",mock.url())},
                "config":{"request":{"rawRequest":{"query":{}}}}
            })
        };
        let cache_plugin = plugin("cache");
        let rewrite_plugin = plugin("rewrite");
        let (query, rewrite_mock) = if rewrite_query {
            plugins.push(rewrite_plugin);
            let rewrite = mock
                .mock("POST", "/rewrite")
                .expect(2)
                .with_status(299)
                .with_body(json!({"query":SCHEMA_QUERY}).to_string())
                .create_async()
                .await;
            ("{ __typename }", Some(rewrite))
        } else {
            (SCHEMA_QUERY, None)
        };
        plugins.push(cache_plugin);
        let cache = mock
            .mock("POST", "/cache")
            .expect(1)
            .with_status(200)
            .with_body(cached.to_string())
            .create_async()
            .await;
        let server = start_with_plugins(
            Introspection::ListedRolesOnly(&["admin"]),
            jwt_auth(),
            plugins,
        )
        .await;
        // Both sessions send the exact same request. Only the listed session reaches the cache.
        let request = json!({"query":query});
        assert_eq!(
            post(
                &server,
                "/graphql",
                request.clone(),
                Some(&jwt),
                Some("admin")
            )
            .await,
            (200, cached.clone())
        );
        assert_eq!(
            post(&server, "/graphql", request, Some(&jwt), None).await,
            (200, json!({"data":null,"errors":[{"message":ERROR}]}))
        );
        cache.assert_async().await;
        if let Some(rewrite) = rewrite_mock {
            rewrite.assert_async().await;
        }
    }
}
