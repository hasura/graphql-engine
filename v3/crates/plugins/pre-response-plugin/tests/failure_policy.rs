// These tests cover `onPluginFailure` for synchronous pre-response hooks.
// `fail` (the default) fails the request when a hook replies 400 or 500.
// `continue` ignores that hook and keeps the response.
use axum::{
    body::Bytes,
    http::{HeaderMap, StatusCode},
    response::IntoResponse,
};
use metadata_resolve::{
    ResolvedLifecyclePreResponsePluginHooks, ResolvedLifecyclePreResponseSyncPluginHook,
};
use pre_response_plugin::execute::{
    ProcessedPreResponsePluginResponse, pre_response_plugins_handler,
};
use serde_json::{Value, json};

const ORIGINAL: &str = r#"{"data":{"original":true}}"#;
const MODIFIED: &str = r#"{"data":{"modified":true}}"#;
const HOOK_ERROR: &str = r#"{"message":"hook error"}"#;

fn config(
    name: &str,
    url: &str,
    on_plugin_failure: &str,
) -> ResolvedLifecyclePreResponseSyncPluginHook {
    serde_json::from_value(json!({
        "name": name,
        "url": { "value": url },
        "config": {
            "request": { "rawRequest": {}, "rawResponse": {} },
            "response": { "headers": { "forward": ["X-Cache"] } },
            "onPluginFailure": on_plugin_failure
        }
    }))
    .unwrap()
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
    axum::response::Response::builder()
        .status(StatusCode::OK)
        .header("content-type", "application/json")
        .body(axum::body::Body::from(ORIGINAL))
        .unwrap()
}

/// The status, the `x-cache` header and the body that the client gets.
async fn client_view(response: axum::response::Response) -> (u16, Option<String>, Value) {
    let status = response.status().as_u16();
    let cache = response
        .headers()
        .get("x-cache")
        .map(|value| value.to_str().unwrap().to_owned());
    let body = axum::body::to_bytes(response.into_body(), usize::MAX)
        .await
        .unwrap();
    (status, cache, serde_json::from_slice(&body).unwrap())
}

fn original() -> Value {
    serde_json::from_str(ORIGINAL).unwrap()
}

fn modified() -> Value {
    serde_json::from_str(MODIFIED).unwrap()
}

/// The GraphQL error for a hook named `name` that replied `status`.
fn hook_error(name: &str, status: usize) -> Value {
    if status == 400 {
        json!({"data": null, "errors": [{
            "message": format!("User error in pre-response plugin: {name}"),
            "extensions": {"details": {"message": "hook error"}}
        }]})
    } else {
        json!({"data": null, "errors": [{
            "message": format!("Internal error in pre-response plugin: {name}")
        }]})
    }
}

#[tokio::test]
async fn fail_returns_the_hook_error_for_400_and_500() {
    let mut server = mockito::Server::new_async().await;
    for status in [400, 500] {
        let mock = server
            .mock("POST", "/")
            .with_status(status)
            .with_header("x-cache", "error")
            .with_body(HOOK_ERROR)
            .expect(1)
            .create_async()
            .await;
        let response = handle(vec![config("check", &server.url(), "fail")])
            .await
            .unwrap()
            .apply_to_response(original_response());
        assert_eq!(
            client_view(response).await,
            (
                u16::try_from(status).unwrap(),
                None,
                hook_error("check", status)
            )
        );
        mock.assert_async().await;
        mock.remove_async().await;
    }
}

#[tokio::test]
async fn fail_stops_at_the_first_failed_hook() {
    let mut server = mockito::Server::new_async().await;
    for status in [400, 500] {
        let first = server
            .mock("POST", "/first")
            .with_status(200)
            .with_header("x-cache", "first")
            .with_body(MODIFIED)
            .expect(1)
            .create_async()
            .await;
        let failed = server
            .mock("POST", "/failed")
            .with_status(status)
            .with_body(HOOK_ERROR)
            .expect(1)
            .create_async()
            .await;
        let later = server
            .mock("POST", "/later")
            .with_status(204)
            .expect(0)
            .create_async()
            .await;
        let response = handle(vec![
            config("first", &format!("{}/first", server.url()), "fail"),
            config("failed", &format!("{}/failed", server.url()), "fail"),
            config("later", &format!("{}/later", server.url()), "fail"),
        ])
        .await
        .unwrap()
        .apply_to_response(original_response());
        // The results of the earlier hook are discarded.
        assert_eq!(
            client_view(response).await,
            (
                u16::try_from(status).unwrap(),
                None,
                hook_error("failed", status)
            )
        );
        for mock in [first, failed, later] {
            mock.assert_async().await;
            mock.remove_async().await;
        }
    }
}

#[tokio::test]
async fn continue_ignores_the_failed_hook_and_keeps_the_original_response() {
    let mut server = mockito::Server::new_async().await;
    for status in [400, 500] {
        let mock = server
            .mock("POST", "/")
            .with_status(status)
            .with_header("x-cache", "error")
            .with_body(HOOK_ERROR)
            .expect(1)
            .create_async()
            .await;
        let result = handle(vec![config("check", &server.url(), "continue")])
            .await
            .unwrap();
        // The engine does not rebuild the response.
        assert!(matches!(
            result,
            ProcessedPreResponsePluginResponse::Continue
        ));
        assert_eq!(
            client_view(result.apply_to_response(original_response())).await,
            (200, None, original())
        );
        mock.assert_async().await;
        mock.remove_async().await;
    }
}

#[tokio::test]
async fn continue_runs_later_hooks_and_keeps_the_results_of_other_hooks() {
    let mut server = mockito::Server::new_async().await;
    for status in [400, 500] {
        let first = server
            .mock("POST", "/first")
            .with_status(200)
            .with_header("x-cache", "first")
            .with_body(MODIFIED)
            .expect(1)
            .create_async()
            .await;
        let failed = server
            .mock("POST", "/failed")
            .with_status(status)
            .with_header("x-cache", "error")
            .with_body(HOOK_ERROR)
            .expect(1)
            .create_async()
            .await;
        // The later hook gets the body from the first hook.
        let later = server
            .mock("POST", "/later")
            .match_body(mockito::Matcher::PartialJsonString(format!(
                r#"{{"response":{MODIFIED}}}"#
            )))
            .with_status(204)
            .expect(1)
            .create_async()
            .await;
        let response = handle(vec![
            config("first", &format!("{}/first", server.url()), "fail"),
            config("failed", &format!("{}/failed", server.url()), "continue"),
            config("later", &format!("{}/later", server.url()), "fail"),
        ])
        .await
        .unwrap()
        .apply_to_response(original_response());
        // The header of the failed hook is not forwarded.
        assert_eq!(
            client_view(response).await,
            (200, Some("first".to_owned()), modified())
        );
        for mock in [first, failed, later] {
            mock.assert_async().await;
            mock.remove_async().await;
        }
    }
}

#[tokio::test]
async fn continue_does_not_cover_a_reply_with_an_unexpected_status() {
    let mut server = mockito::Server::new_async().await;
    for policy in ["fail", "continue"] {
        let mock = server
            .mock("POST", "/")
            .with_status(503)
            .expect(1)
            .create_async()
            .await;
        let Err(error) = handle(vec![config("check", &server.url(), policy)]).await else {
            panic!("{policy}: the request must fail");
        };
        assert_eq!(
            client_view(error.into_response()).await,
            (
                500,
                None,
                json!({"data": null, "errors": [{"message": "Unexpected status code: 503"}]})
            )
        );
        mock.assert_async().await;
        mock.remove_async().await;
    }
}

#[tokio::test]
async fn continue_does_not_cover_a_hook_that_cannot_be_reached() {
    // Reserve a port, then close it, so that no service listens there.
    let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
    let url = format!("http://{}/", listener.local_addr().unwrap());
    drop(listener);
    for policy in ["fail", "continue"] {
        let Err(error) = handle(vec![config("check", &url, policy)]).await else {
            panic!("{policy}: the request must fail");
        };
        let (status, _, body) = client_view(error.into_response()).await;
        assert_eq!(status, 500);
        assert!(body["data"].is_null());
    }
}
