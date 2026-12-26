use std::{borrow::Cow, fmt};

use metadata_resolve::data_connectors::NdcVersion;
use reqwest::header::{HeaderMap, HeaderValue};
use serde::de::DeserializeOwned;
use thiserror::Error;

use tokio_util::io::StreamReader;
use tracing_util::{SpanVisibility, Successful};

use super::{
    NdcErrorResponse, NdcExplainResponse, NdcMutationRequest, NdcMutationResponse, NdcQueryRequest,
    NdcQueryResponse,
};

// Add the new type imports
use ndc_models::{
    RelationalDeleteRequest, RelationalDeleteResponse, RelationalInsertRequest,
    RelationalInsertResponse, RelationalUpdateRequest, RelationalUpdateResponse,
};

use futures::TryStreamExt;
use tokio_stream::{Stream, StreamExt};

/// Error type for the NDC API client interactions
#[derive(Debug, thiserror::Error)]
pub enum Error {
    #[error(
        "request to connector failed with status code {status_code}: {0}",
        status_code = .0.status().map_or_else(|| "N/A".to_string(), |s| s.to_string()) 
    )]
    Reqwest(#[from] reqwest::Error),

    #[error("unable to decode JSON response from connector: {0}")]
    Serde(#[from] serde_json::Error),

    #[error("UTF-8 error: {0}")]
    Utf8Error(#[from] std::string::FromUtf8Error),

    #[error("IO error: {0}")]
    IOError(#[from] std::io::Error),

    #[error("invalid status code in connector stream error: {0}")]
    InvalidStreamErrorStatus(u16),

    #[error("invalid connector base URL")]
    InvalidBaseURL,

    #[error("invalid header value characters: {0}")]
    InvalidHeaderValue(#[from] reqwest::header::InvalidHeaderValue),

    #[error("response received from connector is too large: {0}")]
    ResponseTooLarge(String),

    #[error("{0}")]
    Connector(ConnectorError),

    #[error("invalid connector error: {0}")]
    InvalidConnector(InvalidConnectorError),

    #[error("Error while executing pre ndc request plugin: {0}")]
    PreNdcRequestPluginError(#[from] pre_ndc_request_plugin::execute::Error),

    #[error("Error while executing pre ndc response plugin: {0}")]
    PreNdcResponsePluginError(#[from] pre_ndc_response_plugin::execute::Error),
}

impl tracing_util::TraceableError for Error {
    fn visibility(&self) -> tracing_util::ErrorVisibility {
        match self {
            // Invalid connector errors with 5xx status codes are considered user errors
            // (connector implementation issues, not engine issues)
            Self::InvalidConnector(InvalidConnectorError { status, .. })
                if status.is_server_error() =>
            {
                tracing_util::ErrorVisibility::User
            }

            // TODO some of these other cases seem like User errors also...

            // All other errors are internal
            _ => tracing_util::ErrorVisibility::Internal,
        }
    }
}

#[derive(Debug, Clone)]
pub struct ConnectorError {
    pub status: reqwest::StatusCode,
    pub error_response: NdcErrorResponse,
}

impl ConnectorError {
    fn display_message(&self) -> Option<String> {
        let details = self.error_response.details();
        if let Some(cause) = details.get("cause").and_then(|v| v.as_str()) {
            return Some(cause.to_string());
        }
        if let Some(msg) = details.as_str() {
            return Some(msg.to_string());
        }
        None
    }
}

impl fmt::Display for ConnectorError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some(msg) = self.display_message() {
            write!(f, "{msg}")
        } else {
            write!(
                f,
                "connector error: connector returned status code {status} with message: {}, details: {}",
                self.error_response.message(),
                self.error_response.details(),
                status = self.status
            )
        }
    }
}

impl std::error::Error for ConnectorError {}

#[derive(Debug, Clone, Error)]
#[error("invalid connector error with status {status} and {content}")]
pub struct InvalidConnectorError {
    pub status: reqwest::StatusCode,
    pub content: serde_json::Value,
}

/// Configuration for the API client
/// Contains all the information necessary to perform requests.
#[derive(Debug, Clone)]
pub struct Configuration<'s> {
    pub base_path: &'s reqwest::Url,
    pub client: reqwest::Client,
    pub headers: Cow<'s, HeaderMap<HeaderValue>>,
    pub response_size_limit: Option<usize>,
}

/// POST on /query/explain endpoint
///
/// <https://hasura.github.io/ndc-spec/specification/explain.html?highlight=%2Fexplain#request>
pub(crate) async fn explain_query_post(
    configuration: Configuration<'_>,
    query_request: &NdcQueryRequest,
) -> Result<NdcExplainResponse, Error> {
    let tracer = tracing_util::global_tracer();
    tracer
        .in_span_async(
            "explain_query_post",
            "Post explain query",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    let url = append_path(configuration.base_path, &["query", "explain"])?;
                    let response_size_limit = configuration.response_size_limit;

                    match query_request {
                        NdcQueryRequest::V01(req) => {
                            let request = construct_request(
                                configuration,
                                NdcVersion::V01,
                                reqwest::Method::POST,
                                url,
                                |r| r.json(req),
                            );
                            let response = execute_request(
                                request,
                                response_size_limit,
                                NdcErrorResponse::V01,
                            )
                            .await?;
                            Ok(NdcExplainResponse::V01(response))
                        }
                        NdcQueryRequest::V02(req) => {
                            let request = construct_request(
                                configuration,
                                NdcVersion::V02,
                                reqwest::Method::POST,
                                url,
                                |r| r.json(req),
                            );
                            let response = execute_request(
                                request,
                                response_size_limit,
                                NdcErrorResponse::V02,
                            )
                            .await?;
                            Ok(NdcExplainResponse::V02(response))
                        }
                    }
                })
            },
        )
        .await
}

/// POST on /mutation/explain endpoint
///
/// <https://hasura.github.io/ndc-spec/specification/explain.html?highlight=%2Fexplain#request-1>
pub(crate) async fn explain_mutation_post(
    configuration: Configuration<'_>,
    mutation_request: &NdcMutationRequest,
) -> Result<NdcExplainResponse, Error> {
    let tracer = tracing_util::global_tracer();
    tracer
        .in_span_async(
            "explain_mutation_post",
            "Post explain mutation",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    let url = append_path(configuration.base_path, &["mutation", "explain"])?;
                    let response_size_limit = configuration.response_size_limit;

                    match mutation_request {
                        NdcMutationRequest::V01(req) => {
                            let request = construct_request(
                                configuration,
                                NdcVersion::V01,
                                reqwest::Method::POST,
                                url,
                                |r| r.json(req),
                            );
                            let response = execute_request(
                                request,
                                response_size_limit,
                                NdcErrorResponse::V01,
                            )
                            .await?;
                            Ok(NdcExplainResponse::V01(response))
                        }
                        NdcMutationRequest::V02(req) => {
                            let request = construct_request(
                                configuration,
                                NdcVersion::V02,
                                reqwest::Method::POST,
                                url,
                                |r| r.json(req),
                            );
                            let response = execute_request(
                                request,
                                response_size_limit,
                                NdcErrorResponse::V02,
                            )
                            .await?;
                            Ok(NdcExplainResponse::V02(response))
                        }
                    }
                })
            },
        )
        .await
}

/// POST on /mutation endpoint
///
/// <https://hasura.github.io/ndc-spec/specification/mutations/index.html>
pub(crate) async fn mutation_post(
    configuration: Configuration<'_>,
    mutation_request: &NdcMutationRequest,
) -> Result<NdcMutationResponse, Error> {
    let tracer = tracing_util::global_tracer();
    tracer
        .in_span_async(
            "mutation_post",
            "Post request for mutation",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    let url = append_path(configuration.base_path, &["mutation"])?;
                    let response_size_limit = configuration.response_size_limit;

                    match mutation_request {
                        NdcMutationRequest::V01(req) => {
                            let request = construct_request(
                                configuration,
                                NdcVersion::V01,
                                reqwest::Method::POST,
                                url,
                                |r| r.json(req),
                            );
                            let response = execute_request(
                                request,
                                response_size_limit,
                                NdcErrorResponse::V01,
                            )
                            .await?;
                            Ok(NdcMutationResponse::V01(response))
                        }
                        NdcMutationRequest::V02(req) => {
                            let request = construct_request(
                                configuration,
                                NdcVersion::V02,
                                reqwest::Method::POST,
                                url,
                                |r| r.json(req),
                            );
                            let response = execute_request(
                                request,
                                response_size_limit,
                                NdcErrorResponse::V02,
                            )
                            .await?;
                            Ok(NdcMutationResponse::V02(response))
                        }
                    }
                })
            },
        )
        .await
}

/// POST on /query endpoint
///
/// <https://hasura.github.io/ndc-spec/specification/queries/index.html>
pub(crate) async fn query_post(
    configuration: Configuration<'_>,
    query_request: &NdcQueryRequest,
) -> Result<NdcQueryResponse, Error> {
    let tracer = tracing_util::global_tracer();
    tracer
        .in_span_async(
            "query_post",
            "Post request for query",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    let url = append_path(configuration.base_path, &["query"])?;
                    let response_size_limit = configuration.response_size_limit;

                    match query_request {
                        NdcQueryRequest::V01(req) => {
                            let request = construct_request(
                                configuration,
                                NdcVersion::V01,
                                reqwest::Method::POST,
                                url,
                                |r| r.json(req),
                            );
                            let response = execute_request(
                                request,
                                response_size_limit,
                                NdcErrorResponse::V01,
                            )
                            .await?;
                            Ok(NdcQueryResponse::V01(response))
                        }
                        NdcQueryRequest::V02(req) => {
                            let request = construct_request(
                                configuration,
                                NdcVersion::V02,
                                reqwest::Method::POST,
                                url,
                                |r| r.json(req),
                            );
                            let response = execute_request(
                                request,
                                response_size_limit,
                                NdcErrorResponse::V02,
                            )
                            .await?;
                            Ok(NdcQueryResponse::V02(response))
                        }
                    }
                })
            },
        )
        .await
}

/// POST on undocumented /query/rel endpoint
pub async fn query_relational_post(
    configuration: Configuration<'_>,
    request: &ndc_models::RelationalQuery,
) -> Result<ndc_models::RelationalQueryResponse, Error> {
    let tracer = tracing_util::global_tracer();

    tracer
        .in_span_async(
            "query_rel_post",
            "Post relation for query",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    let url = append_path(configuration.base_path, &["query", "relational"])?;
                    let response_size_limit = configuration.response_size_limit;

                    let request = construct_request(
                        configuration,
                        NdcVersion::V02,
                        reqwest::Method::POST,
                        url,
                        |r| r.json(request),
                    );
                    let response =
                        execute_request(request, response_size_limit, NdcErrorResponse::V02)
                            .await?;
                    Ok(response)
                })
            },
        )
        .await
}

/// POST on /mutation/rel/insert endpoint
///
/// Sends a relational insert request to the connector
pub async fn mutation_relational_insert_post(
    configuration: Configuration<'_>,
    request: &RelationalInsertRequest,
) -> Result<RelationalInsertResponse, Error> {
    let tracer = tracing_util::global_tracer();

    tracer
        .in_span_async(
            "mutation_rel_insert_post",
            "Post relational insert mutation",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    let url = append_path(configuration.base_path, &["mutation", "rel", "insert"])?;
                    let response_size_limit = configuration.response_size_limit;

                    let request = construct_request(
                        configuration,
                        NdcVersion::V02,
                        reqwest::Method::POST,
                        url,
                        |r| r.json(request),
                    );
                    let response =
                        execute_request(request, response_size_limit, NdcErrorResponse::V02)
                            .await?;
                    Ok(response)
                })
            },
        )
        .await
}

/// POST on /mutation/rel/update endpoint
///
/// Sends a relational update request to the connector
pub async fn mutation_relational_update_post(
    configuration: Configuration<'_>,
    request: &RelationalUpdateRequest,
) -> Result<RelationalUpdateResponse, Error> {
    let tracer = tracing_util::global_tracer();

    tracer
        .in_span_async(
            "mutation_rel_update_post",
            "Post relational update mutation",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    let url = append_path(configuration.base_path, &["mutation", "rel", "update"])?;
                    let response_size_limit = configuration.response_size_limit;

                    let request = construct_request(
                        configuration,
                        NdcVersion::V02,
                        reqwest::Method::POST,
                        url,
                        |r| r.json(request),
                    );
                    let response =
                        execute_request(request, response_size_limit, NdcErrorResponse::V02)
                            .await?;
                    Ok(response)
                })
            },
        )
        .await
}

/// POST on /mutation/rel/delete endpoint
///
/// Sends a relational delete request to the connector
pub async fn mutation_relational_delete_post(
    configuration: Configuration<'_>,
    request: &RelationalDeleteRequest,
) -> Result<RelationalDeleteResponse, Error> {
    let tracer = tracing_util::global_tracer();

    tracer
        .in_span_async(
            "mutation_rel_delete_post",
            "Post relational delete mutation",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    let url = append_path(configuration.base_path, &["mutation", "rel", "delete"])?;
                    let response_size_limit = configuration.response_size_limit;

                    let request = construct_request(
                        configuration,
                        NdcVersion::V02,
                        reqwest::Method::POST,
                        url,
                        |r| r.json(request),
                    );
                    let response =
                        execute_request(request, response_size_limit, NdcErrorResponse::V02)
                            .await?;
                    Ok(response)
                })
            },
        )
        .await
}

pub async fn query_relational_stream(
    configuration: Configuration<'_>,
    request: &ndc_models::RelationalQuery,
    disjunct_streaming_error: bool,
) -> Result<impl Stream<Item = Result<Vec<serde_json::Value>, Error>> + use<>, Error> {
    let tracer = tracing_util::global_tracer();

    tracer
        .in_span_async(
            "query_rel_stream",
            "Stream relational query",
            SpanVisibility::Internal,
            move || {
                Box::pin(async move {
                    let url =
                        append_path(configuration.base_path, &["query", "relational", "stream"])?;

                    let request_builder = construct_request(
                        configuration,
                        NdcVersion::V02,
                        reqwest::Method::POST,
                        url,
                        |r| r.json(request),
                    );

                    // Inject trace headers so streaming requests propagate the active trace
                    // context to connectors, same as non-streaming requests.
                    let trace_headers = tracing_util::get_trace_headers();
                    let response = request_builder
                        .headers(trace_headers)
                        .send()
                        .await
                        .map_err(Error::Reqwest)?;

                    if !response.status().is_success() {
                        return Err(Error::Connector(ConnectorError {
                            status: response.status(),
                            error_response: NdcErrorResponse::V02(response.json().await?),
                        }));
                    }
                    let byte_stream = response
                        .error_for_status()
                        .map_err(Error::Reqwest)?
                        .bytes_stream()
                        .map_err(std::io::Error::other);
                    let reader = StreamReader::new(byte_stream);
                    let lines = tokio_util::codec::FramedRead::new(
                        reader,
                        tokio_util::codec::LinesCodec::new(),
                    );
                    let parsed_stream = lines.map(
                        move |line_result: Result<String, tokio_util::codec::LinesCodecError>| {
                            let line = line_result
                                .map_err(|e| Error::IOError(std::io::Error::other(e)))?;
                            parse_relational_stream_line(&line, disjunct_streaming_error)
                        },
                    );
                    Ok(parsed_stream)
                })
            },
        )
        .await
}

#[derive(serde::Deserialize)]
#[serde(untagged)]
enum RelationalStreamLine {
    Row(Vec<serde_json::Value>),
    Error(ndc_models::RelationalQueryStreamError),
}

fn parse_relational_stream_line(
    line: &str,
    disjunct_streaming_error: bool,
) -> Result<Vec<serde_json::Value>, Error> {
    if line.is_empty() {
        return Ok(Vec::new());
    }
    if !disjunct_streaming_error {
        if let Some(error) = parse_ndjson_error_line(line) {
            return Err(Error::Connector(error));
        }
        return serde_json::from_str(line).map_err(Error::Serde);
    }
    match serde_json::from_str::<RelationalStreamLine>(line)? {
        RelationalStreamLine::Row(row) => Ok(row),
        RelationalStreamLine::Error(ndc_models::RelationalQueryStreamError::Error {
            status,
            message,
            details,
        }) => {
            let status = reqwest::StatusCode::from_u16(status)
                .ok()
                .filter(|status| status.is_client_error() || status.is_server_error())
                .ok_or(Error::InvalidStreamErrorStatus(status))?;
            Err(Error::Connector(ConnectorError {
                status,
                error_response: NdcErrorResponse::V02(ndc_models::ErrorResponse {
                    message,
                    details,
                }),
            }))
        }
    }
}

/// Parse a line from an NDJSON stream that represents a connector error.
///
/// Connectors may emit error lines as JSON arrays `[<status_code>, "<message>"]`
/// (e.g. `[500, "big internal error"]`). This function detects such lines and
/// converts them into a `ConnectorError` with the appropriate HTTP status code.
fn parse_ndjson_error_line(line: &str) -> Option<ConnectorError> {
    let parsed: (u16, String) = serde_json::from_str(line).ok()?;
    let status = reqwest::StatusCode::from_u16(parsed.0).ok()?;
    if status.is_success() {
        return None;
    }
    Some(ConnectorError {
        status,
        error_response: NdcErrorResponse::V02(ndc_models::ErrorResponse {
            message: parsed.1,
            details: serde_json::Value::Null,
        }),
    })
}

// Private utility functions

/// Append a path to a URL
fn append_path(url: &reqwest::Url, path: &[&str]) -> Result<reqwest::Url, Error> {
    let mut url = url.clone();
    url.path_segments_mut()
        .map_err(|()| Error::InvalidBaseURL)?
        .pop_if_empty()
        .extend(path);
    Ok(url)
}

fn construct_request(
    configuration: Configuration,
    ndc_version: NdcVersion,
    method: reqwest::Method,
    url: reqwest::Url,
    modify: impl FnOnce(reqwest::RequestBuilder) -> reqwest::RequestBuilder,
) -> reqwest::RequestBuilder {
    let tracer = tracing_util::global_tracer();
    tracer
        .in_span(
            "construct_request",
            "Construct request",
            SpanVisibility::Internal,
            || {
                let mut request_builder = configuration.client.request(method, url);
                // Apply customizations
                request_builder = modify(request_builder);
                // Set headers from configuration
                request_builder = request_builder.headers(configuration.headers.into_owned());
                // Set X-Hasura-NDC-Version
                let version = match ndc_version {
                    NdcVersion::V01 => "0.1.0",
                    NdcVersion::V02 => "0.2.0",
                };
                request_builder = request_builder.header(ndc_models::VERSION_HEADER_NAME, version);
                // Return the prepared request
                Successful::new(request_builder)
            },
        )
        .into_inner()
}

/// Execute a request and deserialize the JSON response
async fn execute_request<TResponse, TResponseError, F>(
    request: reqwest::RequestBuilder,
    response_size_limit: Option<usize>,
    to_error: F,
) -> Result<TResponse, Error>
where
    TResponse: DeserializeOwned,
    TResponseError: DeserializeOwned,
    F: FnOnce(TResponseError) -> NdcErrorResponse + Send,
{
    let tracer = tracing_util::global_tracer();

    let response = tracer
        .in_span_async(
            "send_request",
            "Send request",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    // We inject the trace headers here so they are a child of this span.
                    request
                        .headers(tracing_util::get_trace_headers())
                        .send()
                        .await
                        .map_err(Error::from)
                })
            },
        )
        .await?;

    tracer
        .in_span_async(
            "deserialize_response",
            "Deserialize response",
            SpanVisibility::Internal,
            || {
                Box::pin(async {
                    let response_status = response.status();
                    if !response_status.is_client_error() && !response_status.is_server_error() {
                        let result = match response_size_limit {
                            None => response.json().await?,
                            Some(size_limit) => {
                                handle_response_with_size_limit(response, size_limit).await?
                            }
                        };
                        Ok(result)
                    } else {
                        Err(construct_error(response, to_error).await)
                    }
                })
            },
        )
        .await
}

/// Build an error from the response status and content
async fn construct_error<TResponseError, F>(response: reqwest::Response, to_error: F) -> Error
where
    TResponseError: DeserializeOwned,
    F: FnOnce(TResponseError) -> NdcErrorResponse,
{
    let status = response.status();
    match response.json().await {
        Ok(body) => match TResponseError::deserialize(&body) {
            Ok(error_response) => {
                let connector_error = ConnectorError {
                    status,
                    error_response: to_error(error_response),
                };
                Error::Connector(connector_error)
            }
            // If we can't read the error response, respond as-is.
            Err(_) => Error::InvalidConnector(InvalidConnectorError {
                status,
                content: body,
            }),
        },
        // If we can't even parse the JSON response, drop it.
        Err(_) => Error::InvalidConnector(InvalidConnectorError {
            status,
            content: serde_json::Value::Null,
        }),
    }
}

/// Handle response return from an NDC request by applying the size limit and
/// deserializing into a JSON value
async fn handle_response_with_size_limit<T: for<'de> serde::Deserialize<'de>>(
    response: reqwest::Response,
    size_limit: usize,
) -> Result<T, Error> {
    if let Some(content_length) = &response.content_length() {
        // Check with content length
        if *content_length > size_limit as u64 {
            Err(Error::ResponseTooLarge(format!(
                "Received content length {content_length} exceeds the limit {size_limit}"
            )))
        } else {
            Ok(response.json().await?)
        }
    } else {
        // If no content length found, then check chunk-by-chunk
        handle_response_by_chunks_with_size_limit(response, size_limit).await
    }
}

/// Handle response by chunks. For each chunk consumed, check if the total size exceeds the limit.
///
/// This logic is separated in a function to allow testing.
async fn handle_response_by_chunks_with_size_limit<T: for<'de> serde::Deserialize<'de>>(
    response: reqwest::Response,
    size_limit: usize,
) -> Result<T, Error> {
    let mut size = 0;
    let mut buf = bytes::BytesMut::new();
    let mut response = response;
    while let Some(chunk) = response.chunk().await? {
        size += chunk.len();
        if size > size_limit {
            return Err(Error::ResponseTooLarge(format!(
                "Size exceeds the limit {size_limit}"
            )));
        }
        buf.extend_from_slice(&chunk);
    }
    Ok(serde_json::from_slice(&buf)?)
}

#[cfg(test)]
mod tests {
    use super::append_path;

    #[test]
    fn test_append_path() {
        let url = reqwest::Url::parse("http://hasura.io").unwrap();
        let path = "capabilities";
        let result = append_path(&url, &[path]).unwrap();
        assert_eq!(result.as_str(), "http://hasura.io/capabilities");
    }

    #[test]
    fn test_append_path_with_trailing_slash() {
        let url = reqwest::Url::parse("http://hasura.io/").unwrap();
        let path = "capabilities";
        let result = append_path(&url, &[path]).unwrap();
        assert_eq!(result.as_str(), "http://hasura.io/capabilities");
    }

    #[test]
    fn test_append_path_with_non_empty_path() {
        let url = reqwest::Url::parse("http://hasura.io/ndc").unwrap();
        let path = "capabilities";
        let result = append_path(&url, &[path]).unwrap();
        assert_eq!(result.as_str(), "http://hasura.io/ndc/capabilities");
    }

    #[test]
    fn test_append_path_with_non_empty_path_and_trailing_slash() {
        let url = reqwest::Url::parse("http://hasura.io/ndc/").unwrap();
        let path = "capabilities";
        let result = append_path(&url, &[path]).unwrap();
        assert_eq!(result.as_str(), "http://hasura.io/ndc/capabilities");
    }

    #[test]
    fn test_append_paths() {
        let url = reqwest::Url::parse("http://hasura.io/ndc/").unwrap();
        let paths = ["query", "explain"];
        let result = append_path(&url, &paths).unwrap();
        assert_eq!(result.as_str(), "http://hasura.io/ndc/query/explain");
    }

    #[test]
    fn test_object_stream_rows_never_become_errors() {
        for line in [
            r#"[951,"synthetic-value"]"#,
            r#"[500,"Internal error"]"#,
            r#"[400,"text"]"#,
            r#"[100,"text"]"#,
            r#"[200,"text"]"#,
            r#"[300,"text"]"#,
            r#"[1000,"text"]"#,
            r#"[951,"text",true]"#,
            r#"["951","text"]"#,
            r#"[{"type":"error","status":500,"message":"nested data"},null]"#,
            "[]",
        ] {
            let row = super::parse_relational_stream_line(line, true).unwrap();
            assert_eq!(
                row,
                serde_json::from_str::<Vec<serde_json::Value>>(line).unwrap()
            );
        }
        assert!(
            super::parse_relational_stream_line("", true)
                .unwrap()
                .is_empty()
        );
    }

    #[test]
    fn test_disjunct_stream_errors_are_validated() {
        for status in [400, 422, 500, 501, 599] {
            let line = format!(
                r#"{{"type":"error","status":{status},"message":"synthetic failure","details":{{"code":7}}}}"#
            );
            let super::Error::Connector(error) =
                super::parse_relational_stream_line(&line, true).unwrap_err()
            else {
                panic!("expected connector error")
            };
            assert_eq!(error.status.as_u16(), status);
            assert_eq!(error.error_response.message(), "synthetic failure");
            assert_eq!(
                error.error_response.details(),
                &serde_json::json!({"code":7})
            );
        }
        for line in [
            r#"{"type":"error","status":200,"message":"bad"}"#,
            r#"{"type":"error","status":951,"message":"bad"}"#,
            r#"{"type":"error","status":"500","message":"bad"}"#,
            r#"{"type":"error","status":500}"#,
            r#"{"type":"unknown","status":500,"message":"bad"}"#,
            r#"{"status":500,"message":"missing tag"}"#,
            r#"{"unexpected":"object"}"#,
            "null",
            "[1,",
        ] {
            assert!(
                super::parse_relational_stream_line(line, true).is_err(),
                "{line}"
            );
        }
    }

    #[tokio::test]
    async fn test_relational_stream_capability_matrix_over_http() {
        use tokio_stream::StreamExt;
        for advertised in [false, true] {
            for upgraded_connector in [false, true] {
                let mut server = mockito::Server::new_async().await;
                let trailer = if upgraded_connector {
                    "{\"type\":\"error\",\"status\":422,\"message\":\"synthetic failure\",\"details\":{\"code\":7}}\n"
                } else {
                    "[422,\"synthetic failure\"]\n"
                };
                let mock = server
                    .mock("POST", "/query/relational/stream")
                    .match_header(
                        "x-hasura-ndc-stream-error-format",
                        mockito::Matcher::Missing,
                    )
                    .with_body(format!(
                        "[951,\"synthetic-value\"]\n[500,\"also data\"]\n{trailer}"
                    ))
                    .create_async()
                    .await;
                let url = reqwest::Url::parse(&server.url()).unwrap();
                let request = serde_json::from_value(serde_json::json!({"root_relation":{"type":"from","collection":"users","columns":[]}})).unwrap();
                let stream = super::query_relational_stream(
                    super::Configuration {
                        base_path: &url,
                        client: reqwest::Client::new(),
                        headers: std::borrow::Cow::Owned(reqwest::header::HeaderMap::new()),
                        response_size_limit: None,
                    },
                    &request,
                    advertised,
                )
                .await
                .unwrap();
                let results: Vec<_> = stream.collect().await;
                mock.assert_async().await;
                assert_eq!(results.len(), 3);
                if advertised {
                    assert_eq!(
                        results[0].as_ref().unwrap(),
                        &vec![serde_json::json!(951), serde_json::json!("synthetic-value")]
                    );
                    assert!(results[1].is_ok());
                } else {
                    assert!(
                        matches!(&results[0], Err(super::Error::Connector(error)) if error.status.as_u16() == 951)
                    );
                    assert!(results[1].is_err());
                }
                match (advertised, upgraded_connector) {
                    (true, true) | (false, false) => assert!(
                        matches!(&results[2], Err(super::Error::Connector(error)) if error.status.as_u16() == 422)
                    ),
                    // Stale capability after connector rollback: the legacy trailer is data.
                    (true, false) => assert!(results[2].is_ok()),
                    // New connector before metadata refresh: object trailer is rejected.
                    (false, true) => assert!(matches!(&results[2], Err(super::Error::Serde(_)))),
                }
            }
        }
    }

    use pretty_assertions::assert_eq;

    #[tokio::test]
    async fn test_content_length() {
        let mut server = mockito::Server::new_async().await;
        let test_api = server
            .mock("GET", "/test")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(r#"{"message": "hello"}"#)
            .create();
        let response = reqwest::get(server.url() + "/test").await.unwrap();
        test_api.assert();
        let err = super::handle_response_with_size_limit::<serde_json::Value>(response, 10)
            .await
            .unwrap_err();
        assert_eq!(
            err.to_string(),
            "response received from connector is too large: Received content length 20 exceeds the limit 10"
        );
    }

    #[tokio::test]
    async fn test_chunk_by_chunk() {
        let mut server = mockito::Server::new_async().await;
        let test_api = server
            .mock("GET", "/test")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(r#"{"message": "hello"}"#)
            .create();
        let response = reqwest::get(server.url() + "/test").await.unwrap();
        test_api.assert();
        let err =
            super::handle_response_by_chunks_with_size_limit::<serde_json::Value>(response, 5)
                .await
                .unwrap_err();
        assert_eq!(
            err.to_string(),
            "response received from connector is too large: Size exceeds the limit 5"
        );
    }

    #[tokio::test]
    async fn test_success() {
        let json = serde_json::json!(
            [
                {"name": "Alice"},
                {"name": "Bob"},
                {"name": "Charlie"}
            ]
        );
        let mut server = mockito::Server::new_async().await;
        let test_api = server
            .mock("GET", "/test")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(serde_json::to_vec(&json).unwrap())
            .create();
        let response = reqwest::get(server.url() + "/test").await.unwrap();
        test_api.assert();
        let res = super::handle_response_with_size_limit::<serde_json::Value>(response, 100)
            .await
            .unwrap();
        assert_eq!(json, res);
    }

    #[tokio::test]
    async fn test_success_by_chunks() {
        let json = serde_json::json!(
            [
                {"name": "Alice"},
                {"name": "Bob"},
                {"name": "Charlie"}
            ]
        );
        let mut server = mockito::Server::new_async().await;
        let test_api = server
            .mock("GET", "/test")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_body(serde_json::to_vec(&json).unwrap())
            .create();
        let response = reqwest::get(server.url() + "/test").await.unwrap();
        test_api.assert();
        let res =
            super::handle_response_by_chunks_with_size_limit::<serde_json::Value>(response, 100)
                .await
                .unwrap();
        assert_eq!(json, res);
    }

    /// Regression test for zstd-encoded connector responses whose body arrives in more than one
    /// chunk while the response future is polled again in the meantime (for example by sibling
    /// futures in a `join_all`). async-compression <= 0.4.19 failed such responses with
    /// "Operation made no progress over multiple calls, due to input being empty".
    #[tokio::test]
    async fn test_zstd_response_survives_repolls_while_body_is_pending() {
        let rows: Vec<_> = (0u32..25_000)
            .map(|i| {
                serde_json::json!({
                    "id": i,
                    "value": format!("{:08x}-{:08x}", i.wrapping_mul(2_654_435_761), i.wrapping_mul(1_234_567_891).rotate_left(7))
                })
            })
            .collect();
        let json = serde_json::json!([{ "rows": rows }]);
        let compressed = zstd::bulk::compress(&serde_json::to_vec(&json).unwrap(), 3).unwrap();
        assert!(compressed.len() > 1024);
        let pause = std::time::Duration::from_millis(300);

        let mut server = mockito::Server::new_async().await;
        let mock = server
            .mock("GET", "/query")
            .with_status(200)
            .with_header("content-type", "application/json")
            .with_header("content-encoding", "zstd")
            .with_chunked_body(move |w| {
                // Send the first compressed chunk, then pause before sending the rest so the
                // decoder has to wait for input.
                w.write_all(&compressed[..1024])?;
                std::thread::sleep(pause);
                w.write_all(&compressed[1024..])
            })
            .expect(1)
            .create_async()
            .await;

        let request = reqwest::Client::new().get(server.url() + "/query");
        let fetch: std::pin::Pin<Box<dyn std::future::Future<Output = Option<serde_json::Value>>>> =
            Box::pin(async move {
                let result: serde_json::Value =
                    super::execute_request(request, None, super::NdcErrorResponse::V02)
                        .await
                        .expect("zstd-encoded response should decode");
                Some(result)
            });
        // A sibling future that wakes repeatedly while the body is pending. `join_all` re-polls
        // every child on each wake, so the response body is polled while no new input exists.
        let sibling: std::pin::Pin<
            Box<dyn std::future::Future<Output = Option<serde_json::Value>>>,
        > = Box::pin(async move {
            tokio::time::sleep(std::time::Duration::from_millis(30)).await;
            for _ in 0..40 {
                tokio::time::sleep(pause / 42).await;
            }
            None
        });
        let mut results = futures::future::join_all(vec![fetch, sibling]).await;
        mock.assert_async().await;
        assert_eq!(results.swap_remove(0), Some(json));
    }
}
