use axum::http::{HeaderMap, HeaderName};
use std::str::FromStr;

/// Only explicitly configured end-to-end headers may cross the plugin boundary.
/// The engine owns the JSON representation and HTTP framing, not the plugin.
pub fn select_response_headers(
    forward: &[String],
    response_headers: &HeaderMap,
) -> Result<HeaderMap, String> {
    let mut headers = HeaderMap::new();
    for name in forward {
        let name = HeaderName::from_str(name).map_err(|_| name.clone())?;
        if matches!(
            name.as_str(),
            "connection"
                | "keep-alive"
                | "proxy-authenticate"
                | "proxy-authorization"
                | "proxy-connection"
                | "te"
                | "trailer"
                | "transfer-encoding"
                | "upgrade"
                | "content-length"
                | "content-encoding"
                | "content-type"
        ) || response_headers
            .get_all("connection")
            .iter()
            .filter_map(|value| value.to_str().ok())
            .flat_map(|value| value.split(','))
            .any(|token| token.trim().eq_ignore_ascii_case(name.as_str()))
        {
            continue;
        }
        // Avoid multiplying values if a name appears more than once in the allowlist.
        if !headers.contains_key(&name) {
            for value in response_headers.get_all(&name) {
                headers.append(name.clone(), value.clone());
            }
        }
    }
    Ok(headers)
}

#[cfg(test)]
mod tests {
    use super::*;
    use axum::http::HeaderValue;

    #[test]
    fn filters_transfer_encoding_and_connection_nominated_headers() {
        let forward = [
            "Transfer-Encoding",
            "Connection",
            "x-private",
            "X-Other",
            "X-Cache",
        ]
        .map(str::to_owned);
        let mut headers = HeaderMap::new();
        headers.insert("transfer-encoding", HeaderValue::from_static("chunked"));
        headers.append(
            "connection",
            HeaderValue::from_static("keep-alive, X-Private"),
        );
        headers.append("connection", HeaderValue::from_static(" X-Other "));
        headers.insert("x-private", HeaderValue::from_static("secret"));
        headers.insert("x-other", HeaderValue::from_static("secret"));
        headers.insert("x-cache", HeaderValue::from_static("HIT"));
        let forwarded = select_response_headers(&forward, &headers).unwrap();
        assert_eq!(forwarded.len(), 1);
        assert_eq!(forwarded["x-cache"], "HIT");
    }
}
