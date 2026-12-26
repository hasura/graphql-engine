use axum::{
    body::Body,
    extract::Request,
    http::StatusCode,
    middleware,
    response::{IntoResponse, Response},
    routing::{get, post},
    Json, Router,
};
use serde_json::{json, Value};
use tracing::info;

/// Response header that all replies have. Its value is the name of the reply.
pub const PLUGIN_HEADER: &str = "x-pre-response-plugin-example";

/// Replies `204`: the engine keeps its response.
pub const PASS_THROUGH: &str = "/";
/// Replies `200` with [`replaced_response`]: the engine sends this body.
pub const REPLACE: &str = "/replace";
/// Replies `200` with the response that the hook got, plus [`tag`].
pub const TAG: &str = "/tag";
/// Replies `200` with the full request that the hook got from the engine.
pub const ECHO: &str = "/echo";
/// Replies `400` with [`user_error_details`].
pub const USER_ERROR: &str = "/user-error";
/// Replies `500` with [`internal_error_details`].
pub const INTERNAL_ERROR: &str = "/internal-error";
/// Replies `503`, which is not a status that the engine accepts from a hook.
pub const UNEXPECTED_STATUS: &str = "/unexpected-status";

/// The body that [`REPLACE`] returns.
pub fn replaced_response() -> Value {
    json!({"data": {"replacedBy": "pre-response-plugin-example"}})
}

/// The `extensions` value that [`TAG`] adds to the response.
pub fn tag() -> Value {
    json!({"taggedBy": "pre-response-plugin-example"})
}

/// The body that [`USER_ERROR`] returns.
pub fn user_error_details() -> Value {
    json!({"message": "rejected by pre-response-plugin-example"})
}

/// The body that [`INTERNAL_ERROR`] returns.
pub fn internal_error_details() -> Value {
    json!({"message": "pre-response-plugin-example failed"})
}

async fn pass_through() -> Response {
    (StatusCode::NO_CONTENT, [(PLUGIN_HEADER, "pass-through")]).into_response()
}

async fn replace() -> Response {
    (
        StatusCode::OK,
        [(PLUGIN_HEADER, "replace")],
        Json(replaced_response()),
    )
        .into_response()
}

async fn tag_response(Json(body): Json<Value>) -> Response {
    let mut response = body.get("response").cloned().unwrap_or(Value::Null);
    if let Some(object) = response.as_object_mut() {
        object.insert("extensions".to_owned(), tag());
    }
    (StatusCode::OK, [(PLUGIN_HEADER, "tag")], Json(response)).into_response()
}

async fn echo(Json(body): Json<Value>) -> Response {
    (
        StatusCode::OK,
        [(PLUGIN_HEADER, "echo")],
        Json(json!({"data": {"hookRequest": body}})),
    )
        .into_response()
}

async fn user_error() -> Response {
    (
        StatusCode::BAD_REQUEST,
        [(PLUGIN_HEADER, "user-error")],
        Json(user_error_details()),
    )
        .into_response()
}

async fn internal_error() -> Response {
    (
        StatusCode::INTERNAL_SERVER_ERROR,
        [(PLUGIN_HEADER, "internal-error")],
        Json(internal_error_details()),
    )
        .into_response()
}

async fn unexpected_status() -> Response {
    (
        StatusCode::SERVICE_UNAVAILABLE,
        [(PLUGIN_HEADER, "unexpected-status")],
    )
        .into_response()
}

pub fn router() -> Router {
    Router::new()
        .route("/health", get(|| async { "OK" }))
        // default endpoint: pass-through
        .route(PASS_THROUGH, post(pass_through))
        .route(REPLACE, post(replace))
        .route(TAG, post(tag_response))
        .route(ECHO, post(echo))
        .route(USER_ERROR, post(user_error))
        .route(INTERNAL_ERROR, post(internal_error))
        .route(UNEXPECTED_STATUS, post(unexpected_status))
        .layer(middleware::from_fn(log_request))
}

// This function logs incoming requests
async fn log_request(req: Request<Body>, next: axum::middleware::Next) -> axum::response::Response {
    info!(method = %req.method(), uri = %req.uri(), "Incoming pre-response-plugin request");
    next.run(req).await
}
