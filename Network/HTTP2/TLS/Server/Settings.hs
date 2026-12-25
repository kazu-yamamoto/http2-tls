module Network.HTTP2.TLS.Server.Settings where

import Control.Exception (SomeException)
import Data.Maybe (fromMaybe)
import Network.Control
import qualified Network.HTTP2.Server as H2
import Network.Socket (SockAddr, Socket, unsafeClose)
import Network.TLS (SessionManager, defaultKeyLogger, noSessionManager)

-- | Server settings type.  Durations here are in seconds.
data Settings = Settings
    { settingsTimeout :: Int
    -- ^ Timeout in seconds. Non-positive values mean no timeout.
    -- On 32-bit systems, it is at most about 35 minutes.  During the TLS
    -- handshake it is a deadline, not reset by progress. (All)
    --
    -- >>> settingsTimeout defaultSettings
    -- 30
    , settingsSendBufferSize :: Int
    -- ^ Send buffer size. (H2 and H2c)  The default is what a TLS record
    --   can carry: one buffer is sent as one record.  At least 1024 is used
    --   whatever is given.
    --
    -- >>> settingsSendBufferSize defaultSettings
    -- 16384
    , settingsSlowlorisSize :: Int
    -- ^ If the size of receiving data is less than or equal,
    --   the timeout is not reset.
    --   ('runTLS' and 'runTLSWithSocket' only)
    --
    -- >>> settingsSlowlorisSize defaultSettings
    -- 50
    , settingsReadBufferSize :: Int
    -- ^ The allocation size for a read buffer.  (All)
    --
    -- >>> settingsReadBufferSize defaultSettings
    -- 16384
    , settingsReadBufferLowerLimit :: Int
    -- ^ When the size of a read buffer is lower than this limit, the buffer is thrown away (and is eventually freed). Then a new buffer is allocated. (All)
    --
    -- >>> settingsReadBufferLowerLimit defaultSettings
    -- 2048
    , settingsKeyLogger :: String -> IO ()
    -- ^ Key logger.
    --
    -- Applications may wish to set this depending on the SSLKEYLOGFILE environment variable. The default is do nothing.
    --
    -- Default: do nothing
    , settingsNumberOfWorkers :: Int
    -- ^ The http2 library now spawns a thread for each connection. Its limit is based on 'settingsConcurrentStreams'.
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
    -- ^ The maximum size of the headers of an incoming request, decoded: each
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
    , settingsEarlyDataSize :: Int
    -- ^ The max size of early data (0-RTT) to be accepted. (H2 and TLS)
    -- 0 means that early data is not accepted.
    --
    -- >>> settingsEarlyDataSize defaultSettings
    -- 0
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
    , settingsInstallShutdownHandler :: IO () -> IO ()
    -- ^ An action to install a handler which stops the server.  The
    --   first argument stops accepting, and the server returns once the
    --   connections being served are done.  Under the entry points which
    --   run HTTP\/2, it also sends each connection GOAWAY, which closes it
    --   once the streams it has taken are done.  The default does nothing.
    --   How long the server waits for them is
    --   'settingsGracefulShutdownTimeout'.
    --
    --   @since 0.5.7
    , settingsGracefulShutdownTimeout :: Maybe Int
    -- ^ Seconds a server told to stop waits for its connections before
    --   killing the ones still there; @Just 0@ kills them at once.
    --   'Nothing', the default, waits until they are done.
    --
    --   @since 0.6.0
    , settingsClose :: Socket -> IO ()
    -- ^ Closing a connection served by 'runTLS' or 'runTLSWithSocket',
    --   which do not know the protocol on top: a graceful close, say
    --   @\\s -> 'unsafeGracefulClose' s 5000@ (in milliseconds, as network
    --   takes it), for one whose server may close while the peer is still
    --   sending.  The entry points which run
    --   HTTP\/2 close gracefully themselves.  The default, 'unsafeClose',
    --   is for an action which leaves no thread waiting on the socket.
    --
    --   @since 0.6.0
    , settingsOnException :: Maybe SockAddr -> SomeException -> IO ()
    -- ^ Called with what ends a connection by an exception, such as a failed
    --   TLS handshake, a broken HTTP\/2 connection or what the action of
    --   'runTLS' throws, and with the peer if it is known.  It is for
    --   reporting only: what it throws is discarded.  A connection closed
    --   by the peer or for being idle under HTTP\/2 is not reported, but one
    --   closed by the peer before it has read everything sent may be, as a
    --   reset.  Nor is what a 'Network.HTTP2.Server.Server' throws, which
    --   GHC's handler of uncaught exceptions is given.  The default does
    --   nothing.
    --
    --   @since 0.6.1
    }

{-# DEPRECATED settingsNumberOfWorkers "This field is meaningless now" #-}

-- | Default settings.
defaultSettings :: Settings
defaultSettings =
    Settings
        { settingsTimeout = 30
        , settingsSendBufferSize = 16384
        , settingsSlowlorisSize = 50
        , settingsReadBufferSize = 16384
        , settingsReadBufferLowerLimit = 2048
        , settingsKeyLogger = defaultKeyLogger
        , settingsNumberOfWorkers = 8 -- dummy
        , settingsConcurrentStreams = defaultMaxStreams
        , settingsStreamWindowSize = defaultMaxStreamData
        , settingsConnectionWindowSize = defaultMaxData
        , settingsMaxHeaderListSize = fromMaybe 65536 $ H2.maxHeaderListSize h2
        , settingsSessionManager = noSessionManager
        , settingsEarlyDataSize = 0
        , settingsPingRateLimit = H2.pingRateLimit h2
        , settingsEmptyFrameRateLimit = H2.emptyFrameRateLimit h2
        , settingsSettingsRateLimit = H2.settingsRateLimit h2
        , settingsRstRateLimit = H2.rstRateLimit h2
        , settingsRstBurstLimit = H2.rstBurstLimit h2
        , settingsInstallShutdownHandler = const $ return ()
        , settingsGracefulShutdownTimeout = Nothing
        , settingsClose = unsafeClose
        , settingsOnException = \_ _ -> return ()
        }
  where
    h2 = H2.settings H2.defaultServerConfig
