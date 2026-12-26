use std::{borrow::Cow, collections::BTreeMap, str::FromStr};

use axum::{
    http::{HeaderMap, HeaderName, StatusCode},
    response::IntoResponse,
};
use reqwest::header::HeaderValue;
use serde::Serialize;

use hasura_authn_core::Session;
use lang_graphql::{ast::common as ast, http::RawRequest};
use open_dds::plugins::LifecyclePreParsePluginHook;
use tracing_util::{
    ErrorVisibility, SpanVisibility, Traceable, TraceableError, set_attribute_on_active_span,
};

/// HTTP status code used by pre-parse plugins to indicate they want to continue
/// processing with a modified request body.
///
/// We use 299 (an unassigned 2xx status code) as a special signal for this.
const CONTINUE_WITH_REQUEST_STATUS: u16 = 299;

#[derive(Debug, thiserror::Error)]
pub enum Error {
    #[error("parsing failed: {0}")]
    GraphqlParse(lang_graphql::ast::spanning::Positioned<lang_graphql::parser::Error>),
    #[error("validation failed: {0}")]
    GraphqlValidation(lang_graphql::validation::Error),
    #[error("Error while making the HTTP request to the pre-parse plugin {0} - {1}")]
    ErrorWhileMakingHTTPRequestToTheHook(String, reqwest::Error),
    #[error("Error while building the request for the pre-parse plugin {0} - {1}")]
    BuildRequestError(String, String),
    #[error("Reqwest error: {0}")]
    ReqwestError(reqwest::Error),
    #[error("Invalid pre-parse plugin response header name: {0}")]
    InvalidResponseHeaderName(String),
    #[error("Unexpected status code: {0}")]
    UnexpectedStatusCode(u16),
    #[error("Error parsing the request: {0}")]
    PluginRequestParseError(serde_json::error::Error),
}

impl Error {
    pub fn is_internal(&self) -> bool {
        match self {
            Error::GraphqlParse(_)
            | Error::GraphqlValidation(_)
            | Error::ErrorWhileMakingHTTPRequestToTheHook(_, _)
            | Error::UnexpectedStatusCode(_) => false,
            Error::BuildRequestError(_, _)
            | Error::ReqwestError(_)
            | Error::PluginRequestParseError(_)
            | Error::InvalidResponseHeaderName(_) => true,
        }
    }

    pub fn into_graphql_error(self) -> lang_graphql::http::GraphQLError {
        lang_graphql::http::GraphQLError {
            message: self.to_string(),
            path: None,
            extensions: None,
            is_internal: self.is_internal(),
        }
    }

    pub fn into_middleware_error(self) -> engine_types::MiddlewareError {
        engine_types::MiddlewareError {
            status: if matches!(self, Self::GraphqlParse(_) | Self::GraphqlValidation(_)) {
                StatusCode::OK
            } else {
                StatusCode::INTERNAL_SERVER_ERROR
            },
            message: self.to_string(),
            is_internal: self.is_internal(),
        }
    }
}

impl TraceableError for Error {
    fn visibility(&self) -> ErrorVisibility {
        match self {
            Self::GraphqlParse(_) | Self::GraphqlValidation(_) => ErrorVisibility::User,
            _ => ErrorVisibility::Internal,
        }
    }
}

#[derive(Debug, Clone)]
pub enum ErrorResponse {
    UserError(serde_json::Value),
    RateLimitExceeded(serde_json::Value),
    InternalError(Option<serde_json::Value>),
}

impl ErrorResponse {
    pub fn into_graphql_error(self, plugin_name: &str) -> lang_graphql::http::GraphQLError {
        match self {
            Self::UserError(error) => lang_graphql::http::GraphQLError {
                message: format!("User error in pre-parse plugin: {plugin_name}"),
                path: None,
                extensions: Some(lang_graphql::http::Extensions { details: error }),
                is_internal: false,
            },
            Self::RateLimitExceeded(error) => lang_graphql::http::GraphQLError {
                message: format!("Rate limit exceeded in pre-parse plugin: {plugin_name}"),
                path: None,
                extensions: Some(lang_graphql::http::Extensions { details: error }),
                is_internal: false,
            },
            Self::InternalError(_error) => lang_graphql::http::GraphQLError {
                message: format!("Internal error in pre-parse plugin: {plugin_name}"),
                path: None,
                extensions: None,
                is_internal: false,
            },
        }
    }
    pub fn to_status_code(&self) -> StatusCode {
        match self {
            Self::UserError(_) => StatusCode::BAD_REQUEST,
            Self::RateLimitExceeded(_) => StatusCode::TOO_MANY_REQUESTS,
            Self::InternalError(_) => StatusCode::INTERNAL_SERVER_ERROR,
        }
    }
}

impl std::fmt::Display for ErrorResponse {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let message = match self {
            ErrorResponse::UserError(error)
            | ErrorResponse::RateLimitExceeded(error)
            | ErrorResponse::InternalError(Some(error)) => error.to_string(),
            ErrorResponse::InternalError(None) => String::new(),
        };
        write!(f, "{message}")
    }
}

impl Traceable for PreParsePluginResponse {
    type ErrorType<'a> = ErrorResponse;

    fn get_error(&self) -> Option<ErrorResponse> {
        match self {
            PreParsePluginResponse::Continue
            | PreParsePluginResponse::Return { .. }
            | PreParsePluginResponse::ContinueWithRequest(_) => None,
            PreParsePluginResponse::ReturnError { error, .. } => Some(error.clone()),
        }
    }
}

impl TraceableError for ErrorResponse {
    fn visibility(&self) -> ErrorVisibility {
        match &self {
            ErrorResponse::UserError(_) | ErrorResponse::RateLimitExceeded(_) => {
                ErrorVisibility::User
            }
            ErrorResponse::InternalError(_) => ErrorVisibility::Internal,
        }
    }
}

#[derive(Debug, Clone)]
pub enum PreParsePluginResponse {
    Return {
        body: Vec<u8>,
        headers: HeaderMap,
    },
    Continue,
    ContinueWithRequest(RawRequest),
    ReturnError {
        plugin_name: String,
        error: ErrorResponse,
        headers: HeaderMap,
    },
}

#[derive(Debug)]
pub enum ProcessedPreParsePluginResponse {
    Continue(Option<RawRequest>),
    Return(axum::response::Response),
}

#[derive(Serialize, serde::Deserialize, Clone, Debug)]
#[serde(rename_all = "camelCase")]
pub struct RawRequestBody {
    pub query: Option<String>,
    pub variables: Option<BTreeMap<ast::Name, serde_json::Value>>,
    pub operation_name: Option<ast::Name>,
}

#[derive(Serialize, serde::Deserialize, Clone, Debug)]
#[serde(rename_all = "camelCase")]
pub struct PreParsePluginRequestBody {
    pub session: Option<Session>,
    pub raw_request: RawRequestBody,
}

fn build_request(
    client_address: std::net::SocketAddr,
    http_client: &reqwest::Client,
    config: &LifecyclePreParsePluginHook,
    client_headers: &HeaderMap,
    session: &Session,
    raw_request: &RawRequest,
) -> Result<reqwest::RequestBuilder, String> {
    let mut pre_plugin_headers = tracing_util::get_trace_headers();
    if let Some(header_config) = config.config.request.headers.as_ref() {
        let mut headers = HeaderMap::new();
        if let Some(additional_headers) = &header_config.additional {
            for (key, value) in &additional_headers.0 {
                let header_name =
                    HeaderName::from_str(key).map_err(|_| format!("Invalid header name {key}"))?;
                let header_value = value
                    .value
                    .parse()
                    .map_err(|_| format!("Invalid value for the header {key}"))?;
                headers.insert(header_name, header_value);
            }
        }
        for header in &header_config.forward {
            if let Some(header_value) = client_headers.get(header) {
                let header_name = HeaderName::from_str(header)
                    .map_err(|_| format!("Invalid header name {header}"))?;
                headers.insert(header_name, header_value.clone());
            }
        }

        pre_plugin_headers.extend(headers);
    }

    if let Ok(header_value) = HeaderValue::from_str(&client_address.ip().to_string()) {
        pre_plugin_headers.insert("X-Forwarded-For", header_value);
    }

    let mut request_builder = http_client
        .post(config.url.value.clone())
        .headers(pre_plugin_headers);
    let mut request_body = PreParsePluginRequestBody {
        session: None,
        raw_request: RawRequestBody {
            query: None,
            variables: None,
            operation_name: raw_request.operation_name.clone(),
        },
    };
    if config.config.request.session.is_some() {
        request_body.session = Some(session.clone());
    }
    if config.config.request.raw_request.query.is_some() {
        request_body.raw_request.query = Some(raw_request.query.clone());
    }
    if config.config.request.raw_request.variables.is_some() {
        request_body
            .raw_request
            .variables
            .clone_from(&raw_request.variables);
    }
    request_builder = request_builder.json(&request_body);
    Ok(request_builder)
}

pub async fn execute_plugin(
    client_address: std::net::SocketAddr,
    http_client: &reqwest::Client,
    config: &LifecyclePreParsePluginHook,
    client_headers: &HeaderMap,
    session: &Session,
    raw_request: &RawRequest,
) -> Result<PreParsePluginResponse, Error> {
    let tracer = tracing_util::global_tracer();
    let response = tracer
        .in_span_async(
            "request_to_webhook",
            "Send request to webhook",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    let http_request_builder = build_request(
                        client_address,
                        http_client,
                        config,
                        client_headers,
                        session,
                        raw_request,
                    )
                    .map_err(|err| Error::BuildRequestError(config.name.clone(), err))?;
                    let req = http_request_builder.build().map_err(Error::ReqwestError)?;
                    http_client.execute(req).await.map_err(|e| {
                        Error::ErrorWhileMakingHTTPRequestToTheHook(config.name.clone(), e)
                    })
                })
            },
        )
        .await?;
    match response.status() {
        StatusCode::NO_CONTENT => Ok(PreParsePluginResponse::Continue),
        StatusCode::OK => {
            let forward = config
                .config
                .response
                .as_ref()
                .map_or(&[][..], |response| response.headers.forward.as_slice());
            let headers =
                plugin_response_headers::select_response_headers(forward, response.headers())
                    .map_err(Error::InvalidResponseHeaderName)?;
            let body = response.bytes().await.map_err(Error::ReqwestError)?;
            Ok(PreParsePluginResponse::Return {
                body: body.to_vec(),
                headers,
            })
        }
        StatusCode::INTERNAL_SERVER_ERROR => {
            let body = response.json().await.map_err(Error::ReqwestError)?;

            Ok(PreParsePluginResponse::ReturnError {
                plugin_name: config.name.clone(),
                error: ErrorResponse::InternalError(Some(body)),
                headers: HeaderMap::new(),
            })
        }
        StatusCode::BAD_REQUEST => {
            let response_json: serde_json::Value =
                response.json().await.map_err(Error::ReqwestError)?;
            Ok(PreParsePluginResponse::ReturnError {
                plugin_name: config.name.clone(),
                error: ErrorResponse::UserError(response_json),
                headers: HeaderMap::new(),
            })
        }
        StatusCode::TOO_MANY_REQUESTS => {
            let forward = config
                .config
                .response
                .as_ref()
                .map_or(&[][..], |response| response.headers.forward.as_slice());
            let headers =
                plugin_response_headers::select_response_headers(forward, response.headers())
                    .map_err(Error::InvalidResponseHeaderName)?;
            let body = response.json().await.map_err(Error::ReqwestError)?;
            Ok(PreParsePluginResponse::ReturnError {
                plugin_name: config.name.clone(),
                error: ErrorResponse::RateLimitExceeded(body),
                headers,
            })
        }
        other_status_code => {
            if other_status_code
                == StatusCode::from_u16(CONTINUE_WITH_REQUEST_STATUS)
                    .expect("CONTINUE_WITH_REQUEST_STATUS should be a valid status code")
            {
                let body: RawRequest = response.json().await.map_err(Error::ReqwestError)?;
                return Ok(PreParsePluginResponse::ContinueWithRequest(body));
            }
            Err(Error::UnexpectedStatusCode(response.status().as_u16()))
        }
    }
}

pub async fn pre_parse_plugins_handler(
    client_address: std::net::SocketAddr,
    pre_parse_plugins_config: &nonempty::NonEmpty<LifecyclePreParsePluginHook>,
    http_client: &reqwest::Client,
    session: Session,
    raw_request_bytes: &axum::body::Bytes,
    headers_map: HeaderMap,
    disable_introspection_for_session: bool,
) -> Result<ProcessedPreParsePluginResponse, Error> {
    let tracer = tracing_util::global_tracer();
    let raw_request = serde_json::from_slice::<RawRequest>(raw_request_bytes)
        .map_err(Error::PluginRequestParseError)?;
    let result = tracer
        .in_span_async(
            "pre_parse_plugin_middleware",
            "Pre-parse Plugin middleware",
            SpanVisibility::User,
            || {
                Box::pin(async {
                    execute_pre_parse_plugins(
                        client_address,
                        pre_parse_plugins_config,
                        http_client,
                        &session,
                        &headers_map,
                        &raw_request,
                        disable_introspection_for_session,
                    )
                    .await
                })
            },
        )
        .await?;

    match result {
        PreParsePluginResponse::Return { body, headers } => {
            let mut plugin_response = axum::response::Response::builder()
                .status(StatusCode::OK)
                .header("Content-Type", "application/json")
                .body(axum::body::Body::from(body))
                .unwrap();
            plugin_response.headers_mut().extend(headers);

            Ok(ProcessedPreParsePluginResponse::Return(plugin_response))
        }
        PreParsePluginResponse::Continue => Ok(ProcessedPreParsePluginResponse::Continue(None)),
        PreParsePluginResponse::ReturnError {
            plugin_name,
            error,
            headers,
        } => {
            let status_code = error.to_status_code();
            let graphql_error = error.into_graphql_error(&plugin_name);
            let mut error_response =
                lang_graphql::http::Response::error_with_status(status_code, graphql_error)
                    .into_response();
            error_response.headers_mut().extend(headers);
            Ok(ProcessedPreParsePluginResponse::Return(error_response))
        }
        PreParsePluginResponse::ContinueWithRequest(new_raw_request) => Ok(
            ProcessedPreParsePluginResponse::Continue(Some(new_raw_request)),
        ),
    }
}

fn set_response_attributes(plugin_response: &Result<PreParsePluginResponse, Error>) {
    match plugin_response {
        Err(err) => {
            set_attribute_on_active_span(
                tracing_util::AttributeVisibility::Default,
                "plugin.error",
                err.to_string(),
            );
        }
        Ok(response) => match response {
            PreParsePluginResponse::Continue => {
                set_attribute_on_active_span(
                    tracing_util::AttributeVisibility::Default,
                    "plugin.response",
                    "continue".to_string(),
                );
            }
            PreParsePluginResponse::ContinueWithRequest(_) => {
                set_attribute_on_active_span(
                    tracing_util::AttributeVisibility::Default,
                    "plugin.response",
                    "continue_with_new_request".to_string(),
                );
            }
            PreParsePluginResponse::Return { .. } => {
                set_attribute_on_active_span(
                    tracing_util::AttributeVisibility::Default,
                    "plugin.response",
                    "return".to_string(),
                );
            }
            PreParsePluginResponse::ReturnError { error, .. } => {
                set_attribute_on_active_span(
                    tracing_util::AttributeVisibility::Default,
                    "plugin.response",
                    "return_error".to_string(),
                );
                match error {
                    ErrorResponse::InternalError(error_value) => {
                        set_attribute_on_active_span(
                            tracing_util::AttributeVisibility::Default,
                            "plugin.internal_error",
                            error_value
                                .as_ref()
                                .unwrap_or(&serde_json::Value::Null)
                                .to_string(),
                        );
                    }
                    ErrorResponse::UserError(error_value)
                    | ErrorResponse::RateLimitExceeded(error_value) => {
                        set_attribute_on_active_span(
                            tracing_util::AttributeVisibility::Default,
                            "plugin.user_error",
                            error_value.to_string(),
                        );
                    }
                }
            }
        },
    }
}

/// Execute all the pre-parse plugins in sequence.
/// If any plugin returns an error, the execution stops and the error is returned.
pub async fn execute_pre_parse_plugins(
    client_address: std::net::SocketAddr,
    pre_parse_plugins_config: &nonempty::NonEmpty<LifecyclePreParsePluginHook>,
    http_client: &reqwest::Client,
    session: &Session,
    headers_map: &HeaderMap,
    raw_request: &RawRequest,
    disable_introspection_for_session: bool,
) -> Result<PreParsePluginResponse, Error> {
    check_request_policy(raw_request, disable_introspection_for_session)?;
    let tracer = tracing_util::global_tracer();
    let mut raw_request = Cow::Borrowed(raw_request);
    for plugin_config in pre_parse_plugins_config {
        let plugin_response = tracer
            .in_span_async(
                "execute_pre_parse_plugin",
                "Execute a Pre-parse Plugin",
                SpanVisibility::User,
                || {
                    Box::pin(async {
                        set_attribute_on_active_span(
                            tracing_util::AttributeVisibility::Default,
                            "plugin.name",
                            plugin_config.name.clone(),
                        );
                        let plugin_response = execute_plugin(
                            client_address,
                            http_client,
                            plugin_config,
                            headers_map,
                            session,
                            &raw_request,
                        )
                        .await;
                        set_response_attributes(&plugin_response);
                        plugin_response
                    })
                },
            )
            .await?; // Short Circuit; stop executing remaining plugins if current one errors.
        match plugin_response {
            PreParsePluginResponse::Continue => (),
            PreParsePluginResponse::ContinueWithRequest(new_raw_request) => {
                // Check immediately: a subsequent cache plugin must not short-circuit
                // an introspection request introduced by a previous rewrite.
                check_request_policy(&new_raw_request, disable_introspection_for_session)?;
                // Update the raw request if it was modified by the plugin
                raw_request = Cow::Owned(new_raw_request);
            }
            // Stop executing the next plugin if current plugin returns an error or a response
            response @ (PreParsePluginResponse::Return { .. }
            | PreParsePluginResponse::ReturnError { .. }) => return Ok(response),
        }
    }
    // If we have an owned request (meaning it was modified), return it
    match raw_request {
        Cow::Owned(modified_request) => Ok(PreParsePluginResponse::ContinueWithRequest(
            modified_request,
        )),
        Cow::Borrowed(_) => Ok(PreParsePluginResponse::Continue),
    }
}

/// Enforce a runtime-only request policy before any plugin or WebSocket poller runs.
/// With introspection enabled this is a no-op, preserving early-hook behavior.
pub fn check_request_policy(
    request: &RawRequest,
    disable_introspection_for_session: bool,
) -> Result<(), Error> {
    // Preserve the historical pre-parse hook contract when introspection is enabled.
    if disable_introspection_for_session {
        let document = lang_graphql::parser::Parser::new(&request.query)
            .parse_executable_document()
            .map_err(Error::GraphqlParse)?;
        lang_graphql::validation::check_introspection_disabled(
            &document,
            request.operation_name.as_ref(),
        )
        .map_err(Error::GraphqlValidation)?;
    }
    Ok(())
}
