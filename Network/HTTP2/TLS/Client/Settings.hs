{-# LANGUAGE RankNTypes #-}

module Network.HTTP2.TLS.Client.Settings where

import Control.Concurrent.STM (STM)
import Data.Maybe (fromMaybe)
import Data.X509.CertificateStore (CertificateStore)
import Data.X509.Validation (validateDefault)
import Network.Socket

import Network.Control
import qualified Network.HTTP2.Client as H2
import Network.Run.TCP (openClientSocketWith)
import Network.TLS (
    Information,
    OnServerCertificate,
    SessionData,
    SessionID,
    SessionManager,
    defaultKeyLogger,
    noSessionManager,
 )

-- | Client settings type.  Durations here are in seconds.
data Settings = Settings
    { settingsKeyLogger :: String -> IO ()
    -- ^ Key logger (TLS and H2)
    --
    -- Applications may wish to set this depending on the SSLKEYLOGFILE environment variable.
    --
    -- Default: do nothing.
    , settingsValidateCert :: Bool
    -- ^ Should we validate TLS certificates? (TLS and H2)
    --
    -- >>> settingsValidateCert defaultSettings
    -- True
    , settingsOnServerCertificate :: OnServerCertificate
    -- ^ How to validate server certificates.
    --
    -- Default: 'validateDefault'
    , settingsCAStore :: CertificateStore
    -- ^ Certificate store used for validation. (TLS and H2)
    --
    -- If empty, the store of the system is used.  It is loaded once and
    -- shared in the process for an hour.
    --
    -- Default: 'mempty'.
    , settingsServerNameOverride :: Maybe HostName
    -- ^ Server name override (H2)
    --
    -- By default, the server name (for TLS SNI) is set based on the
    -- 'Network.HTTP2.Client.authority' without its port, corresponding to the
    -- HTTP2 @:authority@ pseudo-header. In rare circumstances these two values should
    -- be different (for example in the case of domain fronting);
    -- 'settingsServerNameOverride' can be used to give SNI a different value
    -- than @:authority@.
    , settingsUseServerNameIndication :: Bool
    -- ^ If 'True', SNI is used. Otherwise, the SNI extension is not sent.
    -- It is never sent if the server name is an IP address.
    --
    -- Default: 'True'
    , settingsAddrInfoFlags :: [AddrInfoFlag]
    -- ^ Obsoleted.
    , settingsCacheLimit :: Int
    -- ^ How many pushed responses are contained in the cache (H2 and H2c)
    --
    -- >>> settingsCacheLimit defaultSettings
    -- 64
    , settingsConcurrentStreams :: Int
    -- ^ The maximum number of incoming streams on the net (H2 and H2c)
    --
    -- >>> settingsConcurrentStreams defaultSettings
    -- 64
    , settingsStreamWindowSize :: Int
    -- ^ The window size of incoming streams (H2 and H2c)
    --
    -- >>> settingsStreamWindowSize defaultSettings
    -- 262144
    , settingsConnectionWindowSize :: Int
    -- ^ The window size of a connection (H2 and H2c)
    --
    -- >>> settingsConnectionWindowSize defaultSettings
    -- 16777216
    , settingsMaxHeaderListSize :: Int
    -- ^ The maximum size of the headers of an incoming response, decoded: each
    --   field counts its name, its value and 32 bytes.  A stream over it is
    --   reset.  A peer can make us hold this much for each concurrent
    --   stream: mind that in raising it. (H2 and H2c)
    --
    -- >>> settingsMaxHeaderListSize defaultSettings
    -- 65536
    --
    --   @since 0.6.1
    , settingsSessionManager :: SessionManager
    -- ^ TLS session manager (H2 and TLS)
    --
    -- Default: 'noSessionManager'
    , settingsWantSessionResume :: Maybe (SessionID, SessionData)
    -- ^ Try to resume a TLS session (H2 and TLS)
    --
    -- >>> settingsWantSessionResume defaultSettings
    -- Nothing
    , settingsWantSessionResumeList :: [(SessionID, SessionData)]
    -- ^ Try to resume a TLS session (H2 and TLS).
    -- This takes precedence over 'settingsWantSessionResume'.
    --
    -- >>> settingsWantSessionResumeList defaultSettings
    -- []
    , settingsUseEarlyData :: Bool
    -- ^ Try to use 0-RTT (H2 and TLS)
    --
    -- This is only supported for @tls >= 2.0@.
    --
    -- >>> settingsUseEarlyData defaultSettings
    -- False
    , settingsOpenClientSocket
        :: forall g. AddrInfo -> STM g -> IO (Either g Socket)
    -- ^ Function to connect a socket to the server, giving up once the
    --   'STM' action succeeds (All).  To set socket options, use
    --   'openClientSocketWith' with them.  It is called for each address of
    --   the server in turn until one does not throw 'IOException'.
    --
    -- Default: 'openClientSocketWith' []
    , settingsOnServerFinished :: Information -> IO ()
    , settingsPingRateLimit :: Int
    -- ^ Maximum number of pings allowed per second (CVE-2019-9512)
    --
    -- >>> settingsPingRateLimit defaultSettings
    -- 10
    , settingsEmptyFrameRateLimit :: Int
    -- ^ Maximum number of empty data frames allowed per second (CVE-2019-9518)
    --
    -- >>> settingsEmptyFrameRateLimit defaultSettings
    -- 4
    , settingsSettingsRateLimit :: Int
    -- ^ Maximum number of settings frames allowed per second (CVE-2019-9515)
    --
    -- >>> settingsSettingsRateLimit defaultSettings
    -- 4
    , settingsRstRateLimit :: Int
    -- ^ Number of streams which may be reset per second for long
    --   (CVE-2023-44487, CVE-2025-8671).  More of them may be reset at once:
    --   see 'settingsRstBurstLimit'.
    --
    -- >>> settingsRstRateLimit defaultSettings
    -- 33
    , settingsRstBurstLimit :: Int
    -- ^ Number of streams which may be reset at once.  Each reset takes one
    --   from it, and 'settingsRstRateLimit' are given back per second; with
    --   none left, the connection is closed.  'settingsRstRateLimit' is used
    --   if that is larger.  For a strict limit, lower both.
    --
    -- >>> settingsRstBurstLimit defaultSettings
    -- 100
    --
    --   @since 0.6.2
    , settingsTimeout :: Int
    -- ^ Timeout in seconds. Non-positive values mean no timeout.
    -- On 32-bit systems, it is at most about 35 minutes.  It also covers
    -- connecting, whichever addresses are tried, and the TLS handshake. (All)
    --
    -- If nothing is received from the server for this long, the connection is
    -- closed with 'Network.HTTP2.Client.ConnectionIsTimeout'.  Under 'runTLS'
    -- and its variants, what is sent restarts it as well, but nothing asks a
    -- quiet server for a sign of life: an action which leaves the connection
    -- alone for this long is ended, too.
    --
    -- >>> settingsTimeout defaultSettings
    -- 0
    }

{-# DEPRECATED settingsAddrInfoFlags "Not used; it has no effect." #-}

-- | Default settings.
defaultSettings :: Settings
defaultSettings =
    Settings
        { settingsKeyLogger = defaultKeyLogger
        , settingsValidateCert = True
        , settingsOnServerCertificate = validateDefault
        , settingsCAStore = mempty
        , settingsServerNameOverride = Nothing
        , settingsUseServerNameIndication = True
        , settingsAddrInfoFlags = []
        , settingsCacheLimit = H2.cacheLimit H2.defaultClientConfig
        , settingsConcurrentStreams = defaultMaxStreams
        , settingsStreamWindowSize = defaultMaxStreamData
        , settingsConnectionWindowSize = defaultMaxData
        , settingsMaxHeaderListSize = fromMaybe 65536 $ H2.maxHeaderListSize h2
        , settingsSessionManager = noSessionManager
        , settingsWantSessionResume = Nothing
        , settingsWantSessionResumeList = []
        , settingsUseEarlyData = False
        , settingsOpenClientSocket = openClientSocketWith []
        , settingsOnServerFinished = \_ -> return ()
        , settingsPingRateLimit = H2.pingRateLimit h2
        , settingsEmptyFrameRateLimit = H2.emptyFrameRateLimit h2
        , settingsSettingsRateLimit = H2.settingsRateLimit h2
        , settingsRstRateLimit = H2.rstRateLimit h2
        , settingsRstBurstLimit = H2.rstBurstLimit h2
        , settingsTimeout = 0
        }
  where
    h2 = H2.settings H2.defaultClientConfig
