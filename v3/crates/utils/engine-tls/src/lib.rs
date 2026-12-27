//! Process-wide TLS crypto policy. Certificate and JWT algorithms are separate.

use std::sync::Once;

/// AWS-LC's defaults prefer hybrid X25519 + ML-KEM-768 on rustls 0.23.48+,
/// while retaining classical groups for peers without hybrid support.
pub fn crypto_provider() -> rustls::crypto::CryptoProvider {
    rustls::crypto::aws_lc_rs::default_provider()
}

/// Install before constructing any TLS client or server, including reqwest 0.12.
/// Repeated calls (including another workspace's TLS helper) are safe.
/// An existing provider must offer the same ordered key-exchange groups.
/// This checks the TLS policy, not the identity of trait objects or their vtables.
pub fn install_default() {
    static INSTALL: Once = Once::new();
    INSTALL.call_once(|| {
        let expected = crypto_provider();
        if let Err(expected) = expected.install_default() {
            let installed = rustls::crypto::CryptoProvider::get_default().unwrap();
            assert!(
                installed
                    .kx_groups
                    .iter()
                    .map(|group| group.name())
                    .eq(expected.kx_groups.iter().map(|group| group.name())),
                "a different rustls key-exchange policy was installed before AWS-LC"
            );
        }
    });
}
