module Network.HTTP.Client.CreateManager
  ( mkHttpManager,
  )
where

import Control.Exception (evaluate)
import Data.X509.CertificateStore (CertificateStore)
import Hasura.Prelude
import Network.Connection qualified as NC
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.Blocklisting (Blocklist, block)
import Network.HTTP.Client.DynamicTlsPermissions qualified as HTTP
import Network.HTTP.Client.Restricted qualified as Restricted
import Network.Types.Extended (TlsAllow)
import System.IO.Unsafe (unsafePerformIO)
import System.X509 (getSystemCertificateStore)

-- | This mkHttpManager function takes a mechanism for finding the current allowlist,
-- | Thus allowing it to be coupled from any ref type such as AppStateRef.
-- | A mechanism to block IPs (both IPv4 and IPv6) has also been added to it.
--
-- NOTE: Managers share the process-wide 'sharedSystemCertificateStore' and
-- 'sharedConnectionContext', so creating additional managers (e.g. one per
-- Cloud tenant, or a separate tenant-traffic manager) is cheap.
mkHttpManager :: IO [TlsAllow] -> Blocklist -> IO HTTP.Manager
mkHttpManager currentAllow blocklist = do
  -- Load these eagerly (once per process), as when each manager loaded its
  -- own, rather than adding latency to the first outbound connection:
  void $ evaluate sharedSystemCertificateStore
  void $ evaluate sharedConnectionContext
  HTTP.newManager
    $ Restricted.mkRestrictedManagerSettings
      (block blocklist)
      (Just sharedConnectionContext)
      (Just $ HTTP.dynamicTlsSettings sharedSystemCertificateStore currentAllow)

-- | The system CA store, loaded once per process.
--
-- Loading it reads and decodes every certificate under /etc/ssl/certs (or
-- $SYSTEM_CERTIFICATE_PATH), and the result is retained for the life of any
-- manager using it; this was measurable in our benchmarks when each manager
-- loaded its own copies.
--
-- The tradeoff is that changes to the system certificates on disk are only
-- picked up on restart (previously: whenever a new manager was created).
sharedSystemCertificateStore :: CertificateStore
sharedSystemCertificateStore = unsafePerformIO getSystemCertificateStore
{-# NOINLINE sharedSystemCertificateStore #-}

-- | A 'NC.ConnectionContext', created once per process. Without this,
-- 'Restricted.mkRestrictedManagerSettings' calls 'NC.initConnectionContext'
-- twice per manager (raw and TLS connections), each loading another copy of
-- the system CA store.
--
-- The CA store inside this context is never actually consulted, since we
-- always pass explicit 'NC.TLSSettings' (see 'HTTP.dynamicTlsSettings'), but
-- 'NC.ConnectionContext' has no exported constructor so we can't build one
-- around 'sharedSystemCertificateStore' instead.
--
-- Sharing this process-wide (across managers, and so across Cloud tenants) is
-- only safe because, in crypton-connection 0.4.1, 'NC.ConnectionContext' holds
-- nothing but an immutable 'CertificateStore'. The version is pinned in
-- hasura-extras.cabal for this reason; see the comment there before bumping.
sharedConnectionContext :: NC.ConnectionContext
sharedConnectionContext = unsafePerformIO NC.initConnectionContext
{-# NOINLINE sharedConnectionContext #-}
