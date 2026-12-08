use axum::{body::Bytes, http::HeaderMap, response::IntoResponse};
use nonempty::NonEmpty;
use open_dds::plugins::LifecyclePreParsePluginHook;
use pre_parse_plugin::execute::{self, ProcessedPreParsePluginResponse};
use serde_json::{Value, json};

fn config(url: &str) -> LifecyclePreParsePluginHook {
    serde_json::from_value(json!({
        "name":"cache", "url":{"value":url},
        "config":{"request":{"rawRequest":{"query":{},"variables":{}}}}
    }))
    .unwrap()
}

async fn request(
    configs: NonEmpty<LifecyclePreParsePluginHook>,
    query: &str,
    disabled: bool,
) -> Result<ProcessedPreParsePluginResponse, execute::Error> {
    execute::pre_parse_plugins_handler(
        "127.0.0.1:1234".parse().unwrap(),
        &configs,
        &reqwest::Client::new(),
        serde_json::from_value(json!({"role":"admin","variables":{}})).unwrap(),
        &Bytes::from(serde_json::to_vec(&json!({"query":query})).unwrap()),
        HeaderMap::new(),
        disabled,
    )
    .await
}

async fn assert_validation_error(error: execute::Error) {
    assert!(!error.is_internal());
    assert_eq!(
        error.into_graphql_error().message,
        "validation failed: GraphQL schema introspection is disabled"
    );
    // Exercise the actual HTTP middleware conversion as well.
    let response =
        execute::Error::GraphqlValidation(lang_graphql::validation::Error::IntrospectionDisabled)
            .into_middleware_error();
    assert_eq!(response.status.as_u16(), 200);
    let response = lang_graphql::http::Response::error_message_with_status(
        response.status,
        response.message,
        response.is_internal,
    )
    .into_response();
    let body: Value = serde_json::from_slice(
        &axum::body::to_bytes(response.into_body(), usize::MAX)
            .await
            .unwrap(),
    )
    .unwrap();
    assert_eq!(
        body,
        json!({"data":null,"errors":[{"message":"validation failed: GraphQL schema introspection is disabled"}]})
    );
}

#[tokio::test]
async fn introspection_policy_blocks_cache_before_first_plugin() {
    let mut server = mockito::Server::new_async().await;
    let cache = server
        .mock("POST", "/")
        .with_status(200)
        .with_body(r#"{"data":{"__schema":{}}}"#)
        .expect(0)
        .create_async()
        .await;
    let error = request(
        NonEmpty::new(config(&server.url())),
        "{ hidden: __schema { types { name } } }",
        true,
    )
    .await
    .unwrap_err();
    assert_validation_error(error).await;
    cache.assert_async().await;
}

#[tokio::test]
async fn introspection_policy_blocks_rewrite_before_later_cache() {
    let mut server = mockito::Server::new_async().await;
    let rewrite = server
        .mock("POST", "/rewrite")
        .with_status(299)
        .with_body(
            json!({"query":"{ ... A } fragment A on Query { __type(name:\"Query\") { name } }"})
                .to_string(),
        )
        .create_async()
        .await;
    let cache = server
        .mock("POST", "/cache")
        .with_status(200)
        .with_body(r#"{"data":{"cached":true}}"#)
        .expect(0)
        .create_async()
        .await;
    let mut configs = NonEmpty::new(config(&format!("{}/rewrite", server.url())));
    configs.push(config(&format!("{}/cache", server.url())));
    let error = request(configs, "{ __typename }", true).await.unwrap_err();
    assert_validation_error(error).await;
    rewrite.assert_async().await;
    cache.assert_async().await;
}

#[tokio::test]
async fn introspection_policy_checks_last_rewrite_and_preserves_disabled_false_hooks() {
    let mut server = mockito::Server::new_async().await;
    let rewrite = server
        .mock("POST", "/")
        .with_status(299)
        .with_body(json!({"query":"{ __schema { types { name } } }"}).to_string())
        .expect(2)
        .create_async()
        .await;
    let config = NonEmpty::new(config(&server.url()));
    assert_validation_error(
        request(config.clone(), "{ __typename }", true)
            .await
            .unwrap_err(),
    )
    .await;
    assert!(matches!(
        request(config, "non GraphQL handled by a pre-parse hook", false)
            .await
            .unwrap(),
        ProcessedPreParsePluginResponse::Continue(Some(_))
    ));
    rewrite.assert_async().await;
}

#[tokio::test]
async fn introspection_policy_allows_normal_cache_hits() {
    let mut server = mockito::Server::new_async().await;
    let cache = server
        .mock("POST", "/")
        .with_status(200)
        .with_body(r#"{"data":{"__typename":"Query"}}"#)
        .create_async()
        .await;
    assert!(matches!(
        request(NonEmpty::new(config(&server.url())), "{ __typename }", true)
            .await
            .unwrap(),
        ProcessedPreParsePluginResponse::Return(_)
    ));
    cache.assert_async().await;
}
