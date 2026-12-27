//! Bounded engine-local snapshots for URLs explicitly configured in JWT AuthConfig.

use crate::jwt::{InternalError, fetch_jwk_set};
use jsonwebtoken::jwk::JwkSet;
use std::collections::HashMap;
use std::sync::{Arc, Mutex, Weak};
use std::time::Duration;
use tokio::{sync::watch, time::Instant};
use tracing_util::FutureExt;
use url::Url;

#[cfg(test)]
mod tests;

pub(crate) const DEFAULT_REFRESH_SECONDS: u64 = 600;
pub(crate) const MIN_REFRESH_SECONDS: u64 = 30;
const MAX_SNAPSHOT_AGE: Duration = Duration::from_secs(1200);
const FAILURE_REFRESH_INTERVAL: Duration = Duration::from_secs(30);
const MAX_ENDPOINTS: usize = 1024;

/// Owned by one engine instance, and shared by its HTTP and WebSocket auth paths.
/// The key includes the interval so another build's configuration cannot delay refreshes.
#[derive(Clone, Debug, Default)]
pub struct JwksCache(Arc<Mutex<HashMap<CacheKey, Arc<Entry>>>>);

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct CacheKey {
    url: Url,
    refresh_interval: Duration,
}

#[derive(Debug)]
struct Entry {
    state: watch::Sender<State>,
}

#[derive(Debug)]
struct State {
    last_used: Instant,
    running: bool,
    refresh_requested: bool,
    keys: Option<(Instant, Arc<JwkSet>)>,
    error: Option<Arc<InternalError>>,
}

impl JwksCache {
    pub(crate) async fn get(
        &self,
        client: &reqwest::Client,
        url: &Url,
        refresh_interval: Duration,
    ) -> Result<Arc<JwkSet>, InternalError> {
        let key = CacheKey {
            url: url.clone(),
            refresh_interval,
        };
        let entry = {
            let mut entries = self.0.lock().expect("JWKS cache lock poisoned");
            if !entries.contains_key(&key)
                && entries.len() >= MAX_ENDPOINTS
                && let Some(oldest) = entries
                    .iter()
                    .min_by_key(|(_, entry)| entry.state.borrow().last_used)
                    .map(|(k, _)| k.clone())
            {
                entries.remove(&oldest);
            }
            Arc::clone(entries.entry(key.clone()).or_insert_with(|| {
                Arc::new(Entry {
                    state: watch::Sender::new(State {
                        last_used: Instant::now(),
                        running: false,
                        refresh_requested: false,
                        keys: None,
                        error: None,
                    }),
                })
            }))
        };
        let mut rx = entry.state.subscribe();
        loop {
            let mut answer = None;
            let mut start_worker = false;
            entry.state.send_if_modified(|state| {
                let now = Instant::now();
                state.last_used = now;
                if !state.running {
                    state.running = true;
                    state.refresh_requested = false;
                    state.error = None;
                    start_worker = true;
                }

                // Decide whether to serve the snapshot or request a refresh under the same
                // lock and clock sample, so expiration cannot slip between the two decisions.
                if let Some((fetched, keys)) = &state.keys
                    && now.duration_since(*fetched) < MAX_SNAPSHOT_AGE
                {
                    answer = Some(Ok(Arc::clone(keys)));
                } else if let Some(error) = &state.error {
                    answer = Some(Err(InternalError::CachedJWKSetFetch(Arc::clone(error))));
                } else if !start_worker && state.keys.is_some() && !state.refresh_requested {
                    // If the interval runs past the cutoff, wake the worker rather than
                    // waiting for the next scheduled refresh. Keep the retry delay on errors.
                    state.refresh_requested = true;
                    return true;
                }
                start_worker
            });
            if start_worker {
                // The worker survives a cancelled request, but not an evicted/dropped cache entry.
                tokio::spawn(refresh(
                    Arc::downgrade(&entry),
                    entry.state.subscribe(),
                    client.clone(),
                    key.clone(),
                    tracing_util::Context::current(),
                ));
            }
            if let Some(answer) = answer {
                return answer;
            }
            // The local entry reference keeps the sender alive while this caller is waiting.
            rx.changed()
                .await
                .expect("JWKS refresh state sender dropped");
        }
    }
}

async fn refresh(
    entry: Weak<Entry>,
    mut updates: watch::Receiver<State>,
    client: reqwest::Client,
    key: CacheKey,
    initial_context: tracing_util::Context,
) {
    let mut completed_at = Instant::now();
    let mut delay = Duration::ZERO;
    let mut initial_context = Some(initial_context);
    loop {
        let (idle_for, requested) = {
            let state = updates.borrow_and_update();
            (state.last_used.elapsed(), state.refresh_requested)
        };
        if idle_for >= MAX_SNAPSHOT_AGE {
            let Some(entry) = entry.upgrade() else { return };
            // Recheck under the write lock in case a request just used this entry.
            if entry.state.send_if_modified(|state| {
                if state.last_used.elapsed() < MAX_SNAPSHOT_AGE {
                    return false;
                }
                state.running = false;
                true
            }) {
                return;
            }
            continue;
        }

        let until_fetch = delay.saturating_sub(completed_at.elapsed());
        if !requested && !until_fetch.is_zero() {
            // Bound the sleep by the idle deadline, even for very large configured intervals.
            let sleep_for = until_fetch.min(MAX_SNAPSHOT_AGE.saturating_sub(idle_for));
            tokio::select! {
                () = tokio::time::sleep(sleep_for) => {},
                result = updates.changed() => if result.is_err() { return },
            }
            continue;
        }
        if entry.strong_count() == 0 {
            return;
        }

        // Trace the cold fetch alongside its request; periodic work has no request parent.
        let result = fetch_jwk_set(&client, &key.url)
            .with_context(initial_context.take().unwrap_or_default())
            .await;
        let Some(entry) = entry.upgrade() else { return };
        completed_at = Instant::now();
        delay = if result.is_ok() {
            key.refresh_interval
        } else {
            FAILURE_REFRESH_INTERVAL
        };
        entry.state.send_modify(|state| {
            state.refresh_requested = false;
            match result {
                Ok(keys) => {
                    state.keys = Some((completed_at, Arc::new(keys)));
                    state.error = None;
                }
                Err(error) => state.error = Some(Arc::new(error)),
            }
        });
    }
}
