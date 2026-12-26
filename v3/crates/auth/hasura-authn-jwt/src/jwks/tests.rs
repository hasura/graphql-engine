use super::*;
use mockito::{Mock, Server};

async fn jwks_response(server: &mut Server, path: &str, kid: &str) -> Mock {
    // This fixture uses public dummy verification material; the cache does not sign tokens.
    server
        .mock("GET", path)
        .with_status(200)
        .with_body(serde_json::json!({"keys":[{"kty":"OKP","crv":"Ed25519","kid":kid,"x":"11qYAYKxCrfVS_7TyWQHOg7hcvPapiMlrwIaaPcHURo"}]}).to_string())
        .expect(1)
        .create_async()
        .await
}

#[tokio::test]
async fn concurrent_cold_requests_and_warm_reads_share_a_snapshot() -> anyhow::Result<()> {
    let mut server = Server::new_async().await;
    let response = jwks_response(&mut server, "/jwks", "one").await;
    let url = Url::parse(&format!("{}/jwks", server.url()))?;
    let client = reqwest::Client::new();
    let cache = JwksCache::default();
    let interval = Duration::from_secs(60);
    let (a, b, c) = tokio::join!(
        cache.get(&client, &url, interval),
        cache.get(&client, &url, interval),
        cache.get(&client, &url, interval),
    );
    let keys = a?;
    assert!(keys.find("one").is_some());
    assert!(Arc::ptr_eq(&keys, &b?));
    assert!(Arc::ptr_eq(&keys, &c?));
    assert!(Arc::ptr_eq(
        &keys,
        &cache.get(&client, &url, interval).await?
    ));
    assert!(keys.find("unknown").is_none());
    response.assert_async().await;
    Ok(())
}

#[tokio::test]
async fn scheduled_refresh_replaces_removed_keys_without_an_incoming_request() -> anyhow::Result<()>
{
    let mut server = Server::new_async().await;
    let first = jwks_response(&mut server, "/jwks", "one").await;
    let second = jwks_response(&mut server, "/jwks", "two").await;
    let url = Url::parse(&format!("{}/jwks", server.url()))?;
    let client = reqwest::Client::new();
    let cache = JwksCache::default();
    let interval = Duration::from_millis(80);
    assert!(
        cache
            .get(&client, &url, interval)
            .await?
            .find("one")
            .is_some()
    );
    let entry = {
        Arc::clone(
            &cache.0.lock().unwrap()[&CacheKey {
                url: url.clone(),
                refresh_interval: interval,
            }],
        )
    };
    let mut state = entry.state.subscribe();
    tokio::time::timeout(
        Duration::from_secs(2),
        state.wait_for(|s| {
            s.keys
                .as_ref()
                .is_some_and(|(_, keys)| keys.find("two").is_some())
        }),
    )
    .await??;
    let refreshed = cache.get(&client, &url, interval).await?;
    assert!(refreshed.find("one").is_none());
    assert!(refreshed.find("two").is_some());
    first.assert_async().await;
    second.assert_async().await;
    Ok(())
}

#[tokio::test]
async fn failed_refresh_serves_only_unexpired_snapshots() -> anyhow::Result<()> {
    let mut server = Server::new_async().await;
    let healthy = jwks_response(&mut server, "/jwks", "one").await;
    let invalid = server
        .mock("GET", "/jwks")
        .with_status(200)
        .with_body("invalid JSON")
        .expect(1)
        .create_async()
        .await;
    let url = Url::parse(&format!("{}/jwks", server.url()))?;
    let client = reqwest::Client::new();
    let cache = JwksCache::default();
    let interval = Duration::from_millis(80);
    let first = cache.get(&client, &url, interval).await?;
    let entry = {
        Arc::clone(
            &cache.0.lock().unwrap()[&CacheKey {
                url: url.clone(),
                refresh_interval: interval,
            }],
        )
    };
    let mut state = entry.state.subscribe();
    tokio::time::timeout(
        Duration::from_secs(2),
        state.wait_for(|s| s.error.is_some()),
    )
    .await??;
    assert!(Arc::ptr_eq(
        &first,
        &cache.get(&client, &url, interval).await?
    ));
    entry.state.send_modify(|s| {
        let (fetched, _) = s.keys.as_mut().unwrap();
        *fetched = Instant::now() - MAX_SNAPSHOT_AGE;
    });
    assert!(
        matches!(cache.get(&client, &url, interval).await, Err(InternalError::CachedJWKSetFetch(error)) if matches!(error.as_ref(), InternalError::InvalidJWKSet(_)))
    );
    healthy.assert_async().await;
    invalid.assert_async().await;
    Ok(())
}

#[tokio::test]
async fn expired_snapshot_refreshes_on_demand_before_a_long_interval() -> anyhow::Result<()> {
    let mut server = Server::new_async().await;
    let first = jwks_response(&mut server, "/jwks", "one").await;
    let second = jwks_response(&mut server, "/jwks", "two").await;
    let url = Url::parse(&format!("{}/jwks", server.url()))?;
    let client = reqwest::Client::new();
    let cache = JwksCache::default();
    let interval = Duration::from_secs(u64::MAX);
    let original = cache.get(&client, &url, interval).await?;
    assert!(original.find("one").is_some());

    let entry = {
        Arc::clone(
            &cache.0.lock().unwrap()[&CacheKey {
                url: url.clone(),
                refresh_interval: interval,
            }],
        )
    };
    // Age the snapshot without waking the scheduled worker.
    entry.state.send_if_modified(|s| {
        let (fetched, _) = s.keys.as_mut().unwrap();
        *fetched = Instant::now() - MAX_SNAPSHOT_AGE;
        false
    });
    let (a, b) = tokio::time::timeout(Duration::from_secs(2), async {
        tokio::join!(
            cache.get(&client, &url, interval),
            cache.get(&client, &url, interval),
        )
    })
    .await?;
    let fresh = a?;
    assert!(fresh.find("one").is_none());
    assert!(fresh.find("two").is_some());
    assert!(Arc::ptr_eq(&fresh, &b?));
    first.assert_async().await;
    second.assert_async().await;
    Ok(())
}

#[tokio::test]
async fn different_urls_and_intervals_do_not_share_a_snapshot() -> anyhow::Result<()> {
    let mut server = Server::new_async().await;
    let first = jwks_response(&mut server, "/first", "first").await;
    let first_again = jwks_response(&mut server, "/first", "different-interval").await;
    let second = jwks_response(&mut server, "/second", "second").await;
    let url = Url::parse(&server.url())?;
    let client = reqwest::Client::new();
    let cache = JwksCache::default();
    let interval = Duration::from_secs(60);
    assert!(
        cache
            .get(&client, &url.join("/first")?, interval)
            .await?
            .find("first")
            .is_some()
    );
    assert!(
        cache
            .get(&client, &url.join("/first")?, interval * 2)
            .await?
            .find("different-interval")
            .is_some()
    );
    assert!(
        cache
            .get(&client, &url.join("/second")?, interval)
            .await?
            .find("second")
            .is_some()
    );
    first.assert_async().await;
    first_again.assert_async().await;
    second.assert_async().await;
    Ok(())
}
