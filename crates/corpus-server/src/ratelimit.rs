use std::num::NonZeroU32;
use std::sync::Arc;

use governor::clock::{Clock, DefaultClock};
use governor::state::keyed::DashMapStateStore;
use governor::{Quota, RateLimiter};

/// Lock-free keyed token-bucket rate limiter for per-IP and per-API-key quotas.
#[derive(Clone)]
pub struct KeyedLimiter {
    inner: Arc<RateLimiter<String, DashMapStateStore<String>, DefaultClock>>,
    rpm: u32,
}

impl KeyedLimiter {
    pub fn per_minute(rpm: u32) -> Self {
        let rpm = rpm.max(1);
        let nz = NonZeroU32::new(rpm).expect("rpm >= 1");
        let quota = Quota::per_minute(nz);
        Self {
            inner: Arc::new(RateLimiter::dashmap(quota)),
            rpm,
        }
    }

    pub fn rpm(&self) -> u32 {
        self.rpm
    }

    /// Check rate limit for `key`. Returns `Ok(())` if allowed, or `Err(retry_after_secs)`.
    pub fn check(&self, key: &str) -> Result<(), u64> {
        match self.inner.check_key(&key.to_string()) {
            Ok(()) => Ok(()),
            Err(not_until) => {
                let wait = not_until
                    .wait_time_from(DefaultClock::default().now())
                    .as_secs()
                    .max(1);
                Err(wait)
            }
        }
    }
}
