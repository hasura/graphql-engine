use axum::{body::Bytes, http::HeaderMap};
use nonempty::NonEmpty;
use open_dds::plugins::LifecyclePreParsePluginHook;
use pre_parse_plugin::execute::{ProcessedPreParsePluginResponse, pre_parse_plugins_handler};
use serde_json::json;

const BODY: &str = r#"{"data":{"cached":true}}"#;

fn config(url: &str, forward: Option<&[&str]>) -> LifecyclePreParsePluginHook {
    let mut config = json!({
        "name": "cache",
        "url": { "value": url },
        "config": {
            "request": { "rawRequest": { "query": {}, "variables": {} } }
        }
    });
    if let Some(forward) = forward {
        config["config"]["response"] = json!({ "headers": { "forward": forward } });
    }
    serde_json::from_value(config).unwrap()
}

async fn handle(configs: NonEmpty<LifecyclePreParsePluginHook>) -> ProcessedPreParsePluginResponse {
    pre_parse_plugins_handler(
        "127.0.0.1:1234".parse().unwrap(),
        &configs,
        &reqwest::Client::new(),
        serde_json::from_value(json!({"role": "admin", "variables": {}})).unwrap(),
        &Bytes::from_static(br#"{"query":"query { cached }"}"#),
        HeaderMap::new(),
        false,
    )
    .await
    .unwrap()
}

async fn returned_response(
    configs: NonEmpty<LifecyclePreParsePluginHook>,
) -> axum::response::Response {
    match handle(configs).await {
        ProcessedPreParsePluginResponse::Return(response) => response,
        ProcessedPreParsePluginResponse::Continue(_) => panic!("expected a short-circuit response"),
    }
}

#[tokio::test]
async fn forwards_only_allowlisted_headers_on_cache_hit() {
    let mut server = mockito::Server::new_async().await;
    let hit = server
        .mock("POST", "/")
        .with_status(200)
        .with_header("x-cache", "HIT")
        .with_header("cache-control", "private, max-age=60")
        .with_header("age", "12")
        .with_header("set-cookie", "secret=value")
        .with_header("x-internal", "secret")
        .with_body(BODY)
        .create_async()
        .await;

    let response = returned_response(NonEmpty::new(config(
        &server.url(),
        Some(&["X-Cache", "Cache-Control", "Age", "x-missing"]),
    )))
    .await;
    assert_eq!(response.status(), 200);
    assert_eq!(response.headers()["x-cache"], "HIT");
    assert_eq!(response.headers()["cache-control"], "private, max-age=60");
    assert_eq!(response.headers()["age"], "12");
    assert_eq!(response.headers()["content-type"], "application/json");
    assert!(!response.headers().contains_key("set-cookie"));
    assert!(!response.headers().contains_key("x-internal"));
    assert!(!response.headers().contains_key("x-missing"));
    assert_eq!(
        axum::body::to_bytes(response.into_body(), usize::MAX)
            .await
            .unwrap(),
        BODY
    );
    hit.assert_async().await;
}

#[tokio::test]
async fn legacy_and_empty_allowlist_configs_do_not_forward_headers() {
    let mut server = mockito::Server::new_async().await;
    let hit = server
        .mock("POST", "/")
        .with_status(200)
        .with_header("x-cache", "HIT")
        .with_header("cache-control", "public, max-age=60")
        .with_body(BODY)
        .expect(2)
        .create_async()
        .await;

    for forward in [None, Some([].as_slice())] {
        let response = returned_response(NonEmpty::new(config(&server.url(), forward))).await;
        assert!(!response.headers().contains_key("x-cache"));
        assert!(!response.headers().contains_key("cache-control"));
        assert_eq!(response.headers()["content-type"], "application/json");
    }
    hit.assert_async().await;
}

#[tokio::test]
async fn preserves_repeated_header_values_without_duplicating_allowlist_entries() {
    let mut server = mockito::Server::new_async().await;
    let hit = server
        .mock("POST", "/")
        .with_status(200)
        .with_header("set-cookie", "a=1")
        .with_header("set-cookie", "b=2")
        .with_body(BODY)
        .create_async()
        .await;

    let response = returned_response(NonEmpty::new(config(
        &server.url(),
        Some(&["Set-Cookie", "set-cookie"]),
    )))
    .await;
    let cookies: Vec<_> = response
        .headers()
        .get_all("set-cookie")
        .iter()
        .map(|value| value.to_str().unwrap())
        .collect();
    assert_eq!(cookies, vec!["a=1", "b=2"]);
    hit.assert_async().await;
}

#[tokio::test]
async fn does_not_forward_transport_or_representation_headers() {
    let mut server = mockito::Server::new_async().await;
    let hit = server
        .mock("POST", "/")
        .with_status(200)
        .with_header("content-type", "text/plain")
        .with_header("content-encoding", "identity")
        .with_header("connection", "keep-alive, X-Private")
        .with_header("connection", "X-Other")
        .with_header("keep-alive", "timeout=5")
        .with_header("proxy-authenticate", "Basic")
        .with_header("proxy-authorization", "Basic secret")
        .with_header("proxy-connection", "keep-alive")
        .with_header("te", "trailers")
        .with_header("trailer", "x-footer")
        .with_header("upgrade", "websocket")
        .with_header("x-private", "secret")
        .with_header("x-other", "secret")
        .with_header("x-cache", "HIT")
        .with_body(BODY)
        .create_async()
        .await;
    let blocked = [
        "content-type",
        "content-encoding",
        "content-length",
        "connection",
        "keep-alive",
        "proxy-authenticate",
        "proxy-authorization",
        "proxy-connection",
        "te",
        "trailer",
        "transfer-encoding",
        "upgrade",
        "x-private",
        "x-other",
    ];
    let mut forward = blocked.to_vec();
    forward.push("x-cache");
    let response = returned_response(NonEmpty::new(config(&server.url(), Some(&forward)))).await;
    for name in blocked {
        if name != "content-type" {
            assert!(
                !response.headers().contains_key(name),
                "unexpected header: {name}"
            );
        }
    }
    assert_eq!(response.headers()["content-type"], "application/json");
    assert_eq!(response.headers()["x-cache"], "HIT");
    hit.assert_async().await;
}

#[tokio::test]
async fn cache_miss_headers_do_not_leak_to_a_later_cache_hit() {
    let mut server = mockito::Server::new_async().await;
    let miss = server
        .mock("POST", "/miss")
        .with_status(204)
        .with_header("x-cache", "MISS")
        .with_header("x-miss-only", "secret")
        .expect(2)
        .create_async()
        .await;
    let hit = server
        .mock("POST", "/hit")
        .with_status(200)
        .with_header("x-cache", "HIT")
        .with_body(BODY)
        .create_async()
        .await;
    let miss_config = config(
        &format!("{}/miss", server.url()),
        Some(&["x-cache", "x-miss-only"]),
    );
    assert!(matches!(
        handle(NonEmpty::new(miss_config.clone())).await,
        ProcessedPreParsePluginResponse::Continue(None)
    ));
    let mut configs = NonEmpty::new(miss_config);
    configs.push(config(&format!("{}/hit", server.url()), Some(&["x-cache"])));
    let response = returned_response(configs).await;
    assert_eq!(response.headers()["x-cache"], "HIT");
    assert!(!response.headers().contains_key("x-miss-only"));
    miss.assert_async().await;
    hit.assert_async().await;
}

#[tokio::test]
async fn cache_hit_stops_later_plugins() {
    let mut server = mockito::Server::new_async().await;
    let hit = server
        .mock("POST", "/hit")
        .with_status(200)
        .with_header("x-cache", "HIT")
        .with_body(BODY)
        .create_async()
        .await;
    let later = server.mock("POST", "/later").expect(0).create_async().await;
    let mut configs = NonEmpty::new(config(&format!("{}/hit", server.url()), Some(&["x-cache"])));
    configs.push(config(
        &format!("{}/later", server.url()),
        Some(&["x-cache"]),
    ));
    let response = returned_response(configs).await;
    assert_eq!(response.headers()["x-cache"], "HIT");
    hit.assert_async().await;
    later.assert_async().await;
}

#[tokio::test]
async fn request_rewrite_behavior_is_unchanged() {
    let mut server = mockito::Server::new_async().await;
    let rewrite = server
        .mock("POST", "/")
        .with_status(299)
        .with_header("x-cache", "MISS")
        .with_body(r#"{"query":"query { rewritten }"}"#)
        .create_async()
        .await;
    match handle(NonEmpty::new(config(&server.url(), Some(&["x-cache"])))).await {
        ProcessedPreParsePluginResponse::Continue(Some(request)) => {
            assert_eq!(request.query, "query { rewritten }");
        }
        other => panic!("expected a rewritten request, got {other:?}"),
    }
    rewrite.assert_async().await;
}

#[tokio::test]
async fn error_responses_do_not_forward_plugin_headers() {
    let mut server = mockito::Server::new_async().await;
    for status in [400, 500] {
        let error = server
            .mock("POST", "/")
            .with_status(status)
            .with_header("x-cache", "ERROR")
            .with_body(r#"{"message":"plugin error"}"#)
            .create_async()
            .await;
        let response =
            returned_response(NonEmpty::new(config(&server.url(), Some(&["x-cache"])))).await;
        assert_eq!(response.status().as_u16(), u16::try_from(status).unwrap());
        assert!(!response.headers().contains_key("x-cache"));
        error.assert_async().await;
        error.remove_async().await;
    }
}

#[tokio::test]
async fn invalid_configured_header_name_returns_an_error() {
    let mut server = mockito::Server::new_async().await;
    let hit = server
        .mock("POST", "/")
        .with_status(200)
        .with_body(BODY)
        .create_async()
        .await;
    let result = pre_parse_plugins_handler(
        "127.0.0.1:1234".parse().unwrap(),
        &NonEmpty::new(config(&server.url(), Some(&["not a header"]))),
        &reqwest::Client::new(),
        serde_json::from_value(json!({"role": "admin", "variables": {}})).unwrap(),
        &Bytes::from_static(br#"{"query":"query { cached }"}"#),
        HeaderMap::new(),
        false,
    )
    .await;
    assert!(result.is_err());
    hit.assert_async().await;
}

#[tokio::test]
async fn rate_limit_rejection_preserves_429_and_graphql_error_details() {
    let mut server = mockito::Server::new_async().await;
    let details = json!({"message": "Too many requests", "limit": 10});
    let rejection = server
        .mock("POST", "/")
        .with_status(429)
        .with_header("retry-after", "60")
        .with_header("x-ratelimit-remaining", "0")
        .with_header("x-internal", "secret")
        .with_body(details.to_string())
        .create_async()
        .await;
    let response = returned_response(NonEmpty::new(config(
        &server.url(),
        Some(&["Retry-After", "X-RateLimit-Remaining"]),
    )))
    .await;
    assert_eq!(response.status().as_u16(), 429);
    assert_eq!(response.headers()["retry-after"], "60");
    assert_eq!(response.headers()["x-ratelimit-remaining"], "0");
    assert_eq!(response.headers()["content-type"], "application/json");
    assert!(!response.headers().contains_key("x-internal"));
    let body = axum::body::to_bytes(response.into_body(), usize::MAX)
        .await
        .unwrap();
    assert_eq!(
        serde_json::from_slice::<serde_json::Value>(&body).unwrap(),
        json!({
            "data": null,
            "errors": [{
                "message": "Rate limit exceeded in pre-parse plugin: cache",
                "extensions": {"details": details}
            }]
        })
    );
    rejection.assert_async().await;
}

#[tokio::test]
async fn rate_limit_rejection_requires_opt_in_header_forwarding() {
    let mut server = mockito::Server::new_async().await;
    let rejection = server
        .mock("POST", "/")
        .with_status(429)
        .with_header("retry-after", "60")
        .with_body(r#"{"message":"Too many requests"}"#)
        .expect(2)
        .create_async()
        .await;
    for forward in [None, Some([].as_slice())] {
        let response = returned_response(NonEmpty::new(config(&server.url(), forward))).await;
        assert_eq!(response.status().as_u16(), 429);
        assert!(!response.headers().contains_key("retry-after"));
    }
    rejection.assert_async().await;
}

#[tokio::test]
async fn rate_limit_headers_preserve_repeated_values_and_filter_unsafe_headers() {
    let mut server = mockito::Server::new_async().await;
    let rejection = server
        .mock("POST", "/")
        .with_status(429)
        .with_header("content-type", "text/plain")
        .with_header("content-encoding", "identity")
        .with_header("connection", "keep-alive, x-private")
        .with_header("keep-alive", "timeout=5")
        .with_header("x-private", "secret")
        .with_header("x-ratelimit-policy", "10;w=60")
        .with_header("x-ratelimit-policy", "100;w=3600")
        .with_body(r#"{"message":"Too many requests"}"#)
        .create_async()
        .await;
    let response = returned_response(NonEmpty::new(config(
        &server.url(),
        Some(&[
            "Content-Type",
            "Content-Length",
            "Content-Encoding",
            "Connection",
            "Keep-Alive",
            "X-Private",
            "X-RateLimit-Policy",
            "x-ratelimit-policy",
        ]),
    )))
    .await;
    assert_eq!(response.status().as_u16(), 429);
    assert_eq!(response.headers()["content-type"], "application/json");
    for name in [
        "content-length",
        "content-encoding",
        "connection",
        "keep-alive",
        "x-private",
    ] {
        assert!(
            !response.headers().contains_key(name),
            "unexpected header: {name}"
        );
    }
    let values: Vec<_> = response
        .headers()
        .get_all("x-ratelimit-policy")
        .iter()
        .map(|value| value.to_str().unwrap())
        .collect();
    assert_eq!(values, ["10;w=60", "100;w=3600"]);
    rejection.assert_async().await;
}

#[tokio::test]
async fn rate_limit_rejection_stops_later_plugins_and_drops_earlier_headers() {
    let mut server = mockito::Server::new_async().await;
    let earlier = server
        .mock("POST", "/earlier")
        .with_status(204)
        .with_header("x-earlier", "secret")
        .create_async()
        .await;
    let rejection = server
        .mock("POST", "/limit")
        .with_status(429)
        .with_header("retry-after", "60")
        .with_body(r#"{"message":"Too many requests"}"#)
        .create_async()
        .await;
    let later = server.mock("POST", "/later").expect(0).create_async().await;
    let mut configs = NonEmpty::new(config(
        &format!("{}/earlier", server.url()),
        Some(&["x-earlier"]),
    ));
    configs.push(config(
        &format!("{}/limit", server.url()),
        Some(&["retry-after"]),
    ));
    configs.push(config(&format!("{}/later", server.url()), None));
    let response = returned_response(configs).await;
    assert_eq!(response.status().as_u16(), 429);
    assert_eq!(response.headers()["retry-after"], "60");
    assert!(!response.headers().contains_key("x-earlier"));
    earlier.assert_async().await;
    rejection.assert_async().await;
    later.assert_async().await;
}

#[tokio::test]
async fn rate_limit_error_is_user_visible_for_tracing_and_websocket_consumers() {
    use pre_parse_plugin::execute::{
        ErrorResponse, PreParsePluginResponse, execute_pre_parse_plugins,
    };
    use tracing_util::{ErrorVisibility, Traceable, TraceableError};

    let mut server = mockito::Server::new_async().await;
    let details = json!({"message": "Too many requests"});
    let rejection = server
        .mock("POST", "/")
        .with_status(429)
        .with_body(details.to_string())
        .create_async()
        .await;
    let result = execute_pre_parse_plugins(
        "127.0.0.1:1234".parse().unwrap(),
        &NonEmpty::new(config(&server.url(), None)),
        &reqwest::Client::new(),
        &serde_json::from_value(json!({"role": "admin", "variables": {}})).unwrap(),
        &HeaderMap::new(),
        &serde_json::from_value(json!({"query": "query { cached }"})).unwrap(),
        false,
    )
    .await
    .unwrap();
    let traced_error = result
        .get_error()
        .expect("rate limit must be traced as an error");
    assert!(matches!(traced_error.visibility(), ErrorVisibility::User));
    assert_eq!(traced_error.to_string(), details.to_string());
    match result {
        PreParsePluginResponse::ReturnError {
            plugin_name, error, ..
        } => {
            assert!(matches!(error, ErrorResponse::RateLimitExceeded(_)));
            // The WebSocket consumer uses this same conversion to send a protocol error.
            let graphql_error = error.into_graphql_error(&plugin_name);
            assert!(!graphql_error.is_internal);
            assert_eq!(graphql_error.extensions.unwrap().details, details);
        }
        other => panic!("expected a user-facing rejection, got {other:?}"),
    }
    rejection.assert_async().await;
}

#[tokio::test]
async fn malformed_rate_limit_body_remains_a_plugin_error() {
    use pre_parse_plugin::execute::Error;
    let mut server = mockito::Server::new_async().await;
    let rejection = server
        .mock("POST", "/")
        .with_status(429)
        .with_body("not JSON")
        .create_async()
        .await;
    let result = pre_parse_plugins_handler(
        "127.0.0.1:1234".parse().unwrap(),
        &NonEmpty::new(config(&server.url(), None)),
        &reqwest::Client::new(),
        serde_json::from_value(json!({"role": "admin", "variables": {}})).unwrap(),
        &Bytes::from_static(br#"{"query":"query { cached }"}"#),
        HeaderMap::new(),
        false,
    )
    .await;
    assert!(matches!(result, Err(Error::ReqwestError(_))));
    rejection.assert_async().await;
}

#[tokio::test]
async fn invalid_rate_limit_allowlist_returns_a_configuration_error() {
    use pre_parse_plugin::execute::Error;
    let mut server = mockito::Server::new_async().await;
    let rejection = server
        .mock("POST", "/")
        .with_status(429)
        .with_body(r#"{"message":"Too many requests"}"#)
        .create_async()
        .await;
    let result = pre_parse_plugins_handler(
        "127.0.0.1:1234".parse().unwrap(),
        &NonEmpty::new(config(&server.url(), Some(&["not a header"]))),
        &reqwest::Client::new(),
        serde_json::from_value(json!({"role": "admin", "variables": {}})).unwrap(),
        &Bytes::from_static(br#"{"query":"query { cached }"}"#),
        HeaderMap::new(),
        false,
    )
    .await;
    assert!(matches!(result, Err(Error::InvalidResponseHeaderName(_))));
    rejection.assert_async().await;
}

#[tokio::test]
async fn unsupported_499_is_not_treated_as_a_rate_limit_rejection() {
    use pre_parse_plugin::execute::Error;
    let mut server = mockito::Server::new_async().await;
    let unsupported = server
        .mock("POST", "/")
        .with_status(499)
        .with_header("retry-after", "60")
        .with_body(r#"{"message":"Not a rate-limit status"}"#)
        .create_async()
        .await;
    let result = pre_parse_plugins_handler(
        "127.0.0.1:1234".parse().unwrap(),
        &NonEmpty::new(config(&server.url(), Some(&["Retry-After"]))),
        &reqwest::Client::new(),
        serde_json::from_value(json!({"role": "admin", "variables": {}})).unwrap(),
        &Bytes::from_static(br#"{"query":"query { cached }"}"#),
        HeaderMap::new(),
        false,
    )
    .await;
    assert!(matches!(result, Err(Error::UnexpectedStatusCode(499))));
    unsupported.assert_async().await;
}
