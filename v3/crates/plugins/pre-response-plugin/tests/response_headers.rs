use axum::{
    body::Bytes,
    http::{HeaderMap, StatusCode},
};
use metadata_resolve::{
    ResolvedLifecyclePreResponsePluginHooks, ResolvedLifecyclePreResponseSyncPluginHook,
};
use pre_response_plugin::execute::{
    ProcessedPreResponsePluginResponse, pre_response_plugins_handler,
};
use serde_json::json;

const ORIGINAL: &str = r#"{"data":{"original":true}}"#;
const MODIFIED: &str = r#"{"data":{"modified":true}}"#;

fn config(url: &str, forward: Option<&[&str]>) -> ResolvedLifecyclePreResponseSyncPluginHook {
    let mut value = json!({
        "name": "cache",
        "url": { "value": url },
        "config": {
            "request": { "rawRequest": {}, "rawResponse": {} },
            "onPluginFailure": "fail"
        }
    });
    if let Some(forward) = forward {
        value["config"]["response"] = json!({ "headers": { "forward": forward } });
    }
    serde_json::from_value(value).unwrap()
}

async fn handle(
    hooks: Vec<ResolvedLifecyclePreResponseSyncPluginHook>,
) -> Result<ProcessedPreResponsePluginResponse, pre_response_plugin::execute::Error> {
    pre_response_plugins_handler(
        "127.0.0.1:1234".parse().unwrap(),
        &ResolvedLifecyclePreResponsePluginHooks {
            sync_hooks: hooks,
            async_hooks: vec![],
        },
        &reqwest::Client::new(),
        serde_json::from_value(json!({"role": "admin", "variables": {}})).unwrap(),
        &Bytes::from_static(br#"{"query":"{ original }"}"#),
        &Bytes::from_static(ORIGINAL.as_bytes()),
        HeaderMap::new(),
    )
    .await
}

fn original_response() -> axum::response::Response {
    let mut response = axum::response::Response::builder()
        .status(StatusCode::ACCEPTED)
        .header("content-type", "application/json")
        .header("x-engine", "keep")
        .header("x-cache", "original")
        .header("content-length", ORIGINAL.len())
        .body(axum::body::Body::from(ORIGINAL))
        .unwrap();
    response.extensions_mut().insert(42_u32);
    response
}

async fn body(response: axum::response::Response) -> Bytes {
    axum::body::to_bytes(response.into_body(), usize::MAX)
        .await
        .unwrap()
}

#[tokio::test]
async fn forwards_allowlisted_headers_with_replaced_body() {
    let mut server = mockito::Server::new_async().await;
    let mock = server
        .mock("POST", "/")
        .with_status(200)
        .with_header("x-cache", "MISS")
        .with_header("cache-control", "private, max-age=60")
        .with_header("x-secret", "no")
        .with_header("content-type", "text/plain")
        .with_body(MODIFIED)
        .create_async()
        .await;
    let result = handle(vec![config(
        &server.url(),
        Some(&["X-Cache", "Cache-Control", "Content-Type"]),
    )])
    .await
    .unwrap();
    assert!(matches!(
        &result,
        ProcessedPreResponsePluginResponse::Response(_)
    ));
    let response = result.apply_to_response(original_response());
    assert_eq!(response.status(), 200);
    assert_eq!(response.headers()["x-cache"], "MISS");
    assert_eq!(response.headers()["cache-control"], "private, max-age=60");
    assert_eq!(response.headers()["content-type"], "application/json");
    assert!(!response.headers().contains_key("x-secret"));
    assert_eq!(body(response).await, MODIFIED);
    mock.assert_async().await;
}

#[tokio::test]
async fn header_only_response_preserves_original_status_body_headers_and_extensions() {
    let mut server = mockito::Server::new_async().await;
    let mock = server
        .mock("POST", "/")
        .with_status(204)
        .with_header("x-cache", "MISS")
        .with_header("cache-control", "private")
        .with_header("x-secret", "no")
        .create_async()
        .await;
    let result = handle(vec![config(
        &server.url(),
        Some(&["X-Cache", "Cache-Control"]),
    )])
    .await
    .unwrap();
    assert!(matches!(
        &result,
        ProcessedPreResponsePluginResponse::ResponseHeaders(_)
    ));
    let response = result.apply_to_response(original_response());
    assert_eq!(response.status(), StatusCode::ACCEPTED);
    assert_eq!(response.headers()["x-cache"], "MISS");
    assert_eq!(response.headers()["cache-control"], "private");
    assert_eq!(response.headers()["x-engine"], "keep");
    assert_eq!(
        response.headers()["content-length"],
        ORIGINAL.len().to_string()
    );
    assert_eq!(response.extensions().get::<u32>(), Some(&42));
    assert!(!response.headers().contains_key("x-secret"));
    assert_eq!(body(response).await, ORIGINAL);
    mock.assert_async().await;
}

#[tokio::test]
async fn no_config_empty_or_absent_headers_preserve_legacy_behavior() {
    let mut server = mockito::Server::new_async().await;
    for status in [200, 204] {
        for forward in [None, Some(&[][..]), Some(&["x-missing"][..])] {
            let mock = server
                .mock("POST", "/")
                .with_status(status)
                .with_header("x-cache", "MISS")
                .with_body(MODIFIED)
                .create_async()
                .await;
            let result = handle(vec![config(&server.url(), forward)]).await.unwrap();
            if status == 204 {
                assert!(matches!(
                    &result,
                    ProcessedPreResponsePluginResponse::Continue
                ));
            }
            let response = result.apply_to_response(original_response());
            if status == 204 {
                assert_eq!(response.headers()["x-cache"], "original");
                assert_eq!(body(response).await, ORIGINAL);
            } else {
                assert!(!response.headers().contains_key("x-cache"));
                assert_eq!(body(response).await, MODIFIED);
            }
            mock.assert_async().await;
            mock.remove_async().await;
        }
    }
}

#[tokio::test]
async fn hooks_merge_in_order_preserving_repeated_values_and_modified_body() {
    let mut server = mockito::Server::new_async().await;
    let first = server
        .mock("POST", "/first")
        .with_status(200)
        .with_header("x-cache", "first")
        .with_header("age", "12")
        .with_header("set-cookie", "old=1")
        .with_body(MODIFIED)
        .create_async()
        .await;
    let second = server
        .mock("POST", "/second")
        .match_body(mockito::Matcher::PartialJson(
            json!({"response": {"data": {"modified": true}}}),
        ))
        .with_status(204)
        .with_header("x-cache", "second")
        .with_header("set-cookie", "a=1")
        .with_header("set-cookie", "b=2")
        .create_async()
        .await;
    let response = handle(vec![
        config(
            &format!("{}/first", server.url()),
            Some(&["X-Cache", "Age", "Set-Cookie"]),
        ),
        config(
            &format!("{}/second", server.url()),
            Some(&["x-cache", "Set-Cookie", "SET-cookie"]),
        ),
    ])
    .await
    .unwrap()
    .apply_to_response(original_response());
    assert_eq!(response.headers()["x-cache"], "second");
    assert_eq!(response.headers().get_all("x-cache").iter().count(), 1);
    assert_eq!(response.headers()["age"], "12");
    let cookies: Vec<_> = response
        .headers()
        .get_all("set-cookie")
        .iter()
        .map(|v| v.to_str().unwrap())
        .collect();
    assert_eq!(cookies, ["a=1", "b=2"]);
    assert_eq!(body(response).await, MODIFIED);
    first.assert_async().await;
    second.assert_async().await;
}

#[tokio::test]
async fn later_unallowlisted_headers_do_not_override_prior_headers() {
    let mut server = mockito::Server::new_async().await;
    let first = server
        .mock("POST", "/first")
        .with_status(204)
        .with_header("x-cache", "first")
        .create_async()
        .await;
    let second = server
        .mock("POST", "/second")
        .with_status(200)
        .with_header("x-cache", "secret")
        .with_body(MODIFIED)
        .create_async()
        .await;
    let response = handle(vec![
        config(&format!("{}/first", server.url()), Some(&["X-Cache"])),
        config(&format!("{}/second", server.url()), None),
    ])
    .await
    .unwrap()
    .apply_to_response(original_response());
    assert_eq!(response.headers()["x-cache"], "first");
    assert_eq!(body(response).await, MODIFIED);
    first.assert_async().await;
    second.assert_async().await;
}

#[tokio::test]
async fn forbidden_headers_are_not_forwarded_on_200_or_204() {
    let mut server = mockito::Server::new_async().await;
    for status in [200, 204] {
        let mock = server
            .mock("POST", "/")
            .with_status(status)
            .with_header("connection", "x-private")
            .with_header("x-private", "secret")
            .with_header("keep-alive", "timeout=5")
            .with_header("content-type", "text/plain")
            .with_header("content-encoding", "identity")
            .with_header("x-cache", "MISS")
            .with_body(MODIFIED)
            .create_async()
            .await;
        let response = handle(vec![config(
            &server.url(),
            Some(&[
                "Connection",
                "X-Private",
                "Keep-Alive",
                "Content-Type",
                "Content-Encoding",
                "Content-Length",
                "X-Cache",
            ]),
        )])
        .await
        .unwrap()
        .apply_to_response(original_response());
        assert!(!response.headers().contains_key("connection"));
        assert!(!response.headers().contains_key("x-private"));
        assert!(!response.headers().contains_key("keep-alive"));
        assert!(!response.headers().contains_key("content-encoding"));
        assert_eq!(response.headers()["content-type"], "application/json");
        assert_eq!(response.headers()["x-cache"], "MISS");
        if status == 204 {
            assert_eq!(
                response.headers()["content-length"],
                ORIGINAL.len().to_string()
            );
        } else {
            assert!(!response.headers().contains_key("content-length"));
        }
        mock.assert_async().await;
        mock.remove_async().await;
    }
}

#[tokio::test]
async fn errors_do_not_forward_any_accumulated_or_error_response_headers() {
    let mut server = mockito::Server::new_async().await;
    for status in [400, 500] {
        let first = server
            .mock("POST", "/first")
            .with_status(204)
            .with_header("x-cache", "earlier")
            .create_async()
            .await;
        let error = server
            .mock("POST", "/error")
            .with_status(status)
            .with_header("x-cache", "error")
            .with_body(r#"{"message":"error"}"#)
            .create_async()
            .await;
        let mut error_config = config(&format!("{}/error", server.url()), Some(&["X-Cache"]));
        // Exercise the existing error-return branch without changing its failure-policy behavior.
        error_config.config.on_plugin_failure = open_dds::plugins::OnPluginFailure::Continue;
        let response = handle(vec![
            config(&format!("{}/first", server.url()), Some(&["X-Cache"])),
            error_config,
        ])
        .await
        .unwrap()
        .apply_to_response(original_response());
        assert_eq!(usize::from(response.status().as_u16()), status);
        assert!(!response.headers().contains_key("x-cache"));
        first.assert_async().await;
        error.assert_async().await;
        first.remove_async().await;
        error.remove_async().await;
    }
}

#[tokio::test]
async fn invalid_allowlist_names_error_on_successful_responses() {
    let mut server = mockito::Server::new_async().await;
    for status in [200, 204] {
        let mock = server
            .mock("POST", "/")
            .with_status(status)
            .with_body(MODIFIED)
            .create_async()
            .await;
        let result = handle(vec![config(&server.url(), Some(&["invalid header"]))]).await;
        assert!(matches!(
            result,
            Err(pre_response_plugin::execute::Error::InvalidResponseHeaderName(_))
        ));
        mock.assert_async().await;
        mock.remove_async().await;
    }
}

#[tokio::test]
async fn no_hooks_preserve_original_response() {
    let response = handle(vec![])
        .await
        .unwrap()
        .apply_to_response(original_response());
    assert_eq!(response.status(), StatusCode::ACCEPTED);
    assert_eq!(response.headers()["x-cache"], "original");
    assert_eq!(body(response).await, ORIGINAL);
}
