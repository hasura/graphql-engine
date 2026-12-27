use std::sync::Arc;
use std::time::Duration;

use rcgen::{BasicConstraints, CertificateParams, ExtendedKeyUsagePurpose, IsCa, KeyPair};
use rustls::crypto::CryptoProvider;
use rustls::pki_types::{CertificateDer, PrivatePkcs8KeyDer};
use rustls::{NamedGroup, RootCertStore, ServerConfig};
use tokio::io::{AsyncReadExt, AsyncWriteExt};
use tokio::net::TcpListener;
use tokio_rustls::TlsAcceptor;

use engine_tls::{crypto_provider, install_default};

struct Certificates {
    ca: CertificateDer<'static>,
    server: CertificateDer<'static>,
    server_key: Vec<u8>,
    client_identity: Vec<u8>,
}

impl Certificates {
    fn new() -> Self {
        let ca_key = KeyPair::generate().unwrap();
        let mut ca_params = CertificateParams::new(Vec::<String>::new()).unwrap();
        ca_params.is_ca = IsCa::Ca(BasicConstraints::Unconstrained);
        ca_params.key_usages = vec![
            rcgen::KeyUsagePurpose::KeyCertSign,
            rcgen::KeyUsagePurpose::CrlSign,
        ];
        let ca = ca_params.self_signed(&ca_key).unwrap();

        let server_key = KeyPair::generate().unwrap();
        let mut server_params = CertificateParams::new(vec!["localhost".into()]).unwrap();
        server_params.extended_key_usages = vec![ExtendedKeyUsagePurpose::ServerAuth];
        let server = server_params.signed_by(&server_key, &ca, &ca_key).unwrap();

        let client_key = KeyPair::generate().unwrap();
        let mut client_params = CertificateParams::new(Vec::<String>::new()).unwrap();
        client_params.extended_key_usages = vec![ExtendedKeyUsagePurpose::ClientAuth];
        let client = client_params.signed_by(&client_key, &ca, &ca_key).unwrap();

        Self {
            ca: ca.der().clone(),
            server: server.der().clone(),
            server_key: server_key.serialize_der(),
            client_identity: format!("{}{}", client.pem(), client_key.serialize_pem()).into_bytes(),
        }
    }

    fn server_config(&self, provider: CryptoProvider, require_client: bool) -> ServerConfig {
        let provider = Arc::new(provider);
        let builder = ServerConfig::builder_with_provider(provider.clone())
            .with_protocol_versions(&[&rustls::version::TLS13])
            .unwrap();
        let builder = if require_client {
            let mut roots = RootCertStore::empty();
            roots.add(self.ca.clone()).unwrap();
            let verifier = rustls::server::WebPkiClientVerifier::builder_with_provider(
                Arc::new(roots),
                provider,
            )
            .build()
            .unwrap();
            builder.with_client_cert_verifier(verifier)
        } else {
            builder.with_no_client_auth()
        };
        builder
            .with_single_cert(
                vec![self.server.clone()],
                PrivatePkcs8KeyDer::from(self.server_key.clone()).into(),
            )
            .unwrap()
    }

    fn client(&self) -> reqwest::ClientBuilder {
        install_default();
        reqwest::Client::builder()
            .no_proxy()
            .http1_only()
            .timeout(Duration::from_secs(5))
            .tls_built_in_root_certs(false)
            .add_root_certificate(reqwest::Certificate::from_der(self.ca.as_ref()).unwrap())
    }
}

/// The server records the negotiated group on a real TLS connection. The client
/// uses reqwest's normal TLS builder, not a preconfigured test-only rustls client.
async fn exchange(
    server: ServerConfig,
    client: reqwest::Client,
    hostname: &str,
) -> (Result<(), String>, Result<NamedGroup, String>) {
    tokio::time::timeout(Duration::from_secs(10), async {
        let listener = TcpListener::bind(("127.0.0.1", 0)).await.unwrap();
        let port = listener.local_addr().unwrap().port();
        let peer = tokio::spawn(async move {
            let (stream, _) = listener.accept().await.map_err(|e| e.to_string())?;
            let mut tls = TlsAcceptor::from(Arc::new(server))
                .accept(stream)
                .await
                .map_err(|e| e.to_string())?;
            let session = tls.get_ref().1;
            assert_eq!(
                session.protocol_version(),
                Some(rustls::ProtocolVersion::TLSv1_3)
            );
            let group = session.negotiated_key_exchange_group().unwrap().name();
            let mut request = Vec::new();
            while !request.ends_with(b"\r\n\r\n") {
                let mut byte = [0];
                tls.read_exact(&mut byte).await.map_err(|e| e.to_string())?;
                request.push(byte[0]);
                assert!(request.len() < 8192, "oversized test request");
            }
            tls.write_all(b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok")
                .await
                .map_err(|e| e.to_string())?;
            tls.shutdown().await.map_err(|e| e.to_string())?;
            Ok(group)
        });
        let result = async {
            let response = client
                .get(format!("https://{hostname}:{port}/"))
                .send()
                .await
                .map_err(|e| format!("{e:?}"))?;
            assert_eq!(response.status(), reqwest::StatusCode::OK);
            assert_eq!(response.text().await.map_err(|e| e.to_string())?, "ok");
            Ok(())
        }
        .await;
        (result, peer.await.unwrap())
    })
    .await
    .expect("loopback TLS exchange timed out")
}

#[tokio::test]
async fn reqwest_negotiates_hybrid_tls13() {
    let certs = Certificates::new();
    let (client, peer) = exchange(
        certs.server_config(crypto_provider(), false),
        certs.client().build().unwrap(),
        "localhost",
    )
    .await;
    client.unwrap();
    assert_eq!(peer.unwrap(), NamedGroup::X25519MLKEM768);
}

#[tokio::test]
async fn reqwest_connects_to_classical_only_peer() {
    let certs = Certificates::new();
    // A genuinely classical peer: ring cannot offer ML-KEM groups.
    #[allow(deprecated)] // Deliberately model a classical-only older peer.
    let mut peer_provider = rustls::crypto::ring::default_provider();
    peer_provider.kx_groups = vec![rustls::crypto::ring::kx_group::X25519];
    let (client, peer) = exchange(
        certs.server_config(peer_provider, false),
        certs.client().build().unwrap(),
        "localhost",
    )
    .await;
    client.unwrap();
    assert_eq!(peer.unwrap(), NamedGroup::X25519);
}

#[tokio::test]
async fn reqwest_rejects_untrusted_server() {
    let certs = Certificates::new();
    install_default();
    let client = reqwest::Client::builder()
        .no_proxy()
        .tls_built_in_root_certs(false)
        .build()
        .unwrap();
    let (client, _) = exchange(
        certs.server_config(crypto_provider(), false),
        client,
        "localhost",
    )
    .await;
    let error = client.unwrap_err();
    assert!(
        error.contains("UnknownIssuer"),
        "unexpected failure: {error}"
    );
}

#[tokio::test]
async fn reqwest_rejects_wrong_hostname() {
    let certs = Certificates::new();
    let (client, _) = exchange(
        certs.server_config(crypto_provider(), false),
        certs.client().build().unwrap(),
        "127.0.0.1",
    )
    .await;
    let error = client.unwrap_err();
    assert!(
        error.contains("NotValidForName"),
        "unexpected failure: {error}"
    );
}

#[tokio::test]
async fn hybrid_mtls_accepts_valid_client_certificate() {
    let certs = Certificates::new();
    let client = certs
        .client()
        .identity(reqwest::Identity::from_pem(&certs.client_identity).unwrap())
        .build()
        .unwrap();
    let (client, peer) = exchange(
        certs.server_config(crypto_provider(), true),
        client,
        "localhost",
    )
    .await;
    client.unwrap();
    assert_eq!(peer.unwrap(), NamedGroup::X25519MLKEM768);
}

#[tokio::test]
async fn mtls_rejects_missing_client_certificate() {
    let certs = Certificates::new();
    let (client, peer) = exchange(
        certs.server_config(crypto_provider(), true),
        certs.client().build().unwrap(),
        "localhost",
    )
    .await;
    assert!(
        client.is_err(),
        "request without a client certificate succeeded"
    );
    let error = peer.unwrap_err();
    assert!(
        error.contains("no certificates"),
        "unexpected failure: {error}"
    );
}

#[test]
fn initialization_accepts_existing_aws_lc_provider() {
    let _ = crypto_provider().install_default();
    install_default();
    install_default();
    assert_eq!(
        CryptoProvider::get_default().unwrap().kx_groups[0].name(),
        NamedGroup::X25519MLKEM768,
    );
}

#[test]
fn initialization_rejects_a_competing_ring_provider() {
    const CHILD: &str = "TLS_POLICY_COMPETING_PROVIDER_CHILD";
    if std::env::var_os(CHILD).is_some() {
        #[allow(deprecated)] // Regression: an earlier ring installation must fail closed.
        rustls::crypto::ring::default_provider()
            .install_default()
            .unwrap();
        assert!(std::panic::catch_unwind(install_default).is_err());
    } else {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "handshakes::initialization_rejects_a_competing_ring_provider",
            ])
            .env(CHILD, "1")
            .status()
            .unwrap();
        assert!(status.success());
    }
}

// Delegating adapters have different trait-object identities but the same policy.
#[derive(Debug)]
struct DelegatingRandom;
impl rustls::crypto::SecureRandom for DelegatingRandom {
    fn fill(&self, bytes: &mut [u8]) -> Result<(), rustls::crypto::GetRandomFailed> {
        crypto_provider().secure_random.fill(bytes)
    }
}

#[derive(Debug)]
struct DelegatingKeys;
impl rustls::crypto::KeyProvider for DelegatingKeys {
    fn load_private_key(
        &self,
        key: rustls::pki_types::PrivateKeyDer<'static>,
    ) -> Result<Arc<dyn rustls::sign::SigningKey>, rustls::Error> {
        crypto_provider().key_provider.load_private_key(key)
    }
}

#[test]
fn initialization_accepts_equivalent_provider_without_pointer_identity() {
    const CHILD: &str = "TLS_POLICY_EQUIVALENT_PROVIDER_CHILD";
    if std::env::var_os(CHILD).is_some() {
        let mut provider = crypto_provider();
        provider.secure_random = &DelegatingRandom;
        provider.key_provider = &DelegatingKeys;
        provider.install_default().unwrap();
        install_default();
        install_default();
        assert_eq!(
            CryptoProvider::get_default().unwrap().kx_groups[0].name(),
            NamedGroup::X25519MLKEM768,
        );
    } else {
        let status = std::process::Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "handshakes::initialization_accepts_equivalent_provider_without_pointer_identity",
            ])
            .env(CHILD, "1")
            .status()
            .unwrap();
        assert!(status.success());
    }
}
