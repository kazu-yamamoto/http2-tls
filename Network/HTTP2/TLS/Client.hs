{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Running an HTTP\/2 client over TLS.
module Network.HTTP2.TLS.Client (
    -- * Runners
    run,
    runH2C,
    Client,
    HostName,
    Authority,
    PortNumber,
    runTLS,

    -- ** Generalized API
    ClientConfig,
    defaultClientConfig,
    defaultAuthority,
    runWithConfig,
    runH2CWithConfig,
    runTLSWithConfig,

    -- ** Giving up
    runWith,
    runH2CWith,
    runTLSWith,

    -- * Settings
    Settings,
    defaultSettings,
    settingsKeyLogger,
    settingsValidateCert,
    settingsOnServerCertificate,
    settingsCAStore,
    settingsAddrInfoFlags,
    settingsCacheLimit,
    settingsConcurrentStreams,
    settingsConnectionWindowSize,
    settingsStreamWindowSize,
    settingsMaxHeaderListSize,
    settingsServerNameOverride,
    settingsUseServerNameIndication,
    settingsSessionManager,
    settingsWantSessionResume,
    settingsWantSessionResumeList,
    settingsOpenClientSocket,
    settingsUseEarlyData,
    settingsOnServerFinished,
    settingsTimeout,

    -- ** Rate limits
    settingsPingRateLimit,
    settingsEmptyFrameRateLimit,
    settingsSettingsRateLimit,
    settingsRstRateLimit,
    settingsRstBurstLimit,
) where

import Control.Concurrent.STM (STM, atomically, orElse, retry)
import qualified Control.Exception as E
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS.C8
import Data.IORef
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, maybeToList)
import Data.X509.CertificateStore (isEmptyCertificateStore)
import Network.HTTP2.Client (Authority, Client, ClientConfig)
import qualified Network.HTTP2.Client as H2Client
import Network.Socket
import Network.TLS hiding (HostName)
import System.X509 (getCachedSystemCertificateStore)

import Network.HTTP2.TLS.Client.Settings
import Network.HTTP2.TLS.Config
import Network.HTTP2.TLS.IO
import qualified Network.HTTP2.TLS.Server.Settings as Server
import Network.HTTP2.TLS.Supported
import Network.HTTP2.TLS.Watchdog (
    TLSWatchdog,
    handOver,
    newTLSWatchdog,
    progress,
    supervisedBy,
    timedOutSTM,
 )

----------------------------------------------------------------
-- Default API

-- | Running an HTTP\/2 client over TLS (over TCP).  A server which does not
--   select "h2" with ALPN is refused with 'HandshakeFailed'.  The
--   @:authority@ has the port unless it is 443.
run :: Settings -> HostName -> PortNumber -> Client a -> IO a
run settings serverName port client =
    runWithConfig
        (defaultClientConfig settings $ authorityFor 443 serverName port)
        settings
        serverName
        port
        client

runTLS
    :: Settings
    -> HostName
    -> PortNumber
    -> ByteString
    -- ^ ALPN
    -> (Context -> SockAddr -> SockAddr -> IO a)
    -> IO a
runTLS settings serverName port alpn action =
    runTLSWithConfig
        (defaultClientConfig settings $ defaultAuthority serverName)
        settings
        serverName
        port
        alpn
        action

-- | Running an HTTP\/2 client over TCP.  The @:authority@ has the port
--   unless it is 80.
runH2C :: Settings -> HostName -> PortNumber -> Client a -> IO a
runH2C settings serverName port client =
    runH2CWithConfig
        (defaultClientConfig settings $ authorityFor 80 serverName port)
        settings
        serverName
        port
        client

----------------------------------------------------------------
-- Generalized API

-- | Running a TLS client.
runTLSWithConfig
    :: ClientConfig
    -> Settings
    -> HostName
    -> PortNumber
    -> ByteString
    -- ^ ALPN
    -> (Context -> SockAddr -> SockAddr -> IO a)
    -> IO a
runTLSWithConfig cliconf settings serverName port alpn action =
    runTLSWithBackend False cliconf settings serverName port alpn retry $ \ctx IOBackend{..} ->
        action ctx mySockAddr peerSockAddr

-- | 'runTLSWithConfig', giving up once the 'STM' action succeeds:
--   connecting, the TLS handshake, and what the action sends and
--   receives.  What the action gave is returned as 'Left'.  An action
--   already done by then is not given up on.
--   Resolving the host name and loading the system certificate store
--   cannot be given up on.  The 'STM' action must keep succeeding once
--   it has.
--
--   @since 0.6.0
runTLSWith
    :: ClientConfig
    -> Settings
    -> HostName
    -> PortNumber
    -> ByteString
    -- ^ ALPN
    -> (Context -> SockAddr -> SockAddr -> IO a)
    -> STM g
    -> IO (Either g a)
runTLSWith cliconf settings serverName port alpn action giveUp =
    givingUp giveUp $ \giveUp' ->
        runTLSWithBackend False cliconf settings serverName port alpn giveUp' $ \ctx IOBackend{..} ->
            action ctx mySockAddr peerSockAddr

-- | 'runTLSWithConfig' handing over an 'IOBackend' too, whose send and
--   receive can be given up on, as the server's.  With 'True', the 'STM'
--   action covers connecting and the handshake only: http2 gives up on the
--   rest by itself, with a GOAWAY that a backend given up on cannot send.
runTLSWithBackend
    :: Bool
    -> ClientConfig
    -> Settings
    -> HostName
    -> PortNumber
    -> ByteString
    -> STM ()
    -> (Context -> IOBackend -> IO a)
    -> IO a
runTLSWithBackend h2 cliconf settings@Settings{..} serverName port alpn giveUp action = do
    -- 'settingsTimeout' covers connecting and the handshake too, which
    -- could wait for ever on a silent server.
    wd <- newTLSWatchdog $ microseconds settingsTimeout
    supervisedBy wd $
      withConnected settings giveUp wd serverName port $ \sock -> do
        params0 <- getClientParams settings sni port alpn
        let params = if h2 then onlyH2EarlyData params0 else params0
        -- Without http2, the action uses the context as it is, so what
        -- it sends and receives gives up through the backend.
        established <- newIORef False
        let moved = readIORef established >>= \e -> when e $ progress wd
        backend <-
            mkBackend Server.defaultSettings wd moved (if h2 then retry else giveUp) sock
        ctxRef <- newIORef Nothing
        ctx <- contextNew backend $ if h2 then requiringH2 ctxRef params else params
        writeIORef ctxRef $ Just ctx
        handshakeWithin wd ctx giveUp
        -- http2 supervises the connection with a watchdog of its own.
        -- Otherwise this one goes on, restarted by what is sent or received.
        if h2
            then requireH2 ctx >> handOver wd
            else writeIORef established True >> progress wd
        iobackend <- tlsIOBackend ctx sock
        r <- tellingTimeout wd $ action ctx iobackend
        byeGivingUp ctx
        return r
  where
    sni =
        fromMaybe
            (authorityHost $ H2Client.authority cliconf)
            settingsServerNameOverride

-- | Running an HTTP\/2 client over TLS (over TCP).  A server which does not
--   select "h2" with ALPN is refused with 'HandshakeFailed'.
runWithConfig
    :: ClientConfig -> Settings -> HostName -> PortNumber -> Client a -> IO a
runWithConfig cliconf settings serverName port client =
    runTLSWithBackend True cliconf settings serverName port "h2" retry $ \_ iobackend ->
        run' cliconf' settings iobackend client retry
  where
    cliconf' :: ClientConfig
    cliconf' = cliconf{H2Client.scheme = "https"}

-- | 'runWithConfig', giving up once the 'STM' action succeeds:
--   connecting, the TLS handshake, and the HTTP\/2 connection, which is
--   closed with a GOAWAY of NO_ERROR.  What the action gave is returned
--   as 'Left'.  A client already done by then is not given up on.
--   Resolving the host name and loading the system certificate store
--   cannot be given up on.  The 'STM' action must keep succeeding once
--   it has.
--
--   @since 0.6.0
runWith
    :: ClientConfig
    -> Settings
    -> HostName
    -> PortNumber
    -> Client a
    -> STM g
    -> IO (Either g a)
runWith cliconf settings serverName port client giveUp =
    givingUp giveUp $ \giveUp' ->
        runTLSWithBackend True cliconf settings serverName port "h2" giveUp' $ \_ iobackend ->
            run' cliconf' settings iobackend client giveUp'
  where
    cliconf' :: ClientConfig
    cliconf' = cliconf{H2Client.scheme = "https"}

-- | Running an HTTP\/2 client over TCP.
runH2CWithConfig
    :: ClientConfig -> Settings -> HostName -> PortNumber -> Client a -> IO a
runH2CWithConfig cliconf settings serverName port client =
    runH2C' cliconf settings serverName port client retry

-- | 'runH2CWithConfig', giving up as 'runWith' does.
--
--   @since 0.6.0
runH2CWith
    :: ClientConfig
    -> Settings
    -> HostName
    -> PortNumber
    -> Client a
    -> STM g
    -> IO (Either g a)
runH2CWith cliconf settings serverName port client giveUp =
    givingUp giveUp $ runH2C' cliconf settings serverName port client

runH2C'
    :: ClientConfig -> Settings -> HostName -> PortNumber -> Client a -> STM () -> IO a
runH2C' cliconf settings@Settings{..} serverName port client giveUp = do
    wd <- newTLSWatchdog $ microseconds settingsTimeout
    supervisedBy wd $
      withConnected settings giveUp wd serverName port $ \sock -> do
        handOver wd
        iobackend <- tcpIOBackend Server.defaultSettings wd sock
        run' cliconf' settings iobackend client giveUp
  where
    cliconf' :: ClientConfig
    cliconf' = cliconf{H2Client.scheme = "http"}

run' :: ClientConfig -> Settings -> IOBackend -> Client a -> STM () -> IO a
run' cliconf Settings{..} IOBackend{..} client giveUp =
    E.bracket
        ( allocConfigForClient
            settingsTimeout
            send
            sendWith
            recv
            recvWith
            mySockAddr
            peerSockAddr
        )
        freeConfigForClient
        ( \conf ->
            H2Client.runWith cliconf conf client giveUp
                >>= either (\_ -> E.throwIO GivenUp) return
        )

-- | Running an action with a socket connected to the first address of the
--   host which accepts it.
withConnected
    :: Settings
    -> STM ()
    -> TLSWatchdog
    -> HostName
    -> PortNumber
    -> (Socket -> IO a)
    -> IO a
withConnected Settings{..} giveUp wd host port action = do
    addrs <- getAddrInfo (Just hints) (Just host) (Just $ show port)
    E.bracket (connectAny addrs) close action
  where
    hints = defaultHints{addrSocketType = Stream, addrFlags = [AI_ADDRCONFIG]}
    stop = (Left <$> giveUp) `orElse` (Right <$> timedOutSTM wd)
    stopped =
        either (\_ -> E.throwIO GivenUp) (\_ -> E.throwIO H2Client.ConnectionIsTimeout)
    open ai = settingsOpenClientSocket ai stop >>= either stopped return
    -- If no address accepts it, how the first one failed is told.
    connectAny (ai :| ais) =
        open ai `E.catch` \(e :: E.IOException) -> do
            -- Given up on or timed out meanwhile, no other address is tried.
            atomically ((Just <$> stop) `orElse` return Nothing) >>= mapM_ stopped
            case ais of
                [] -> E.throwIO e
                ai' : ais' ->
                    connectAny (ai' :| ais') `E.catch` \(_ :: E.IOException) -> E.throwIO e

-- | The handshake.  Given up on, it throws 'GivenUp'.
handshakeWithin :: TLSWatchdog -> Context -> STM () -> IO ()
handshakeWithin wd ctx giveUp =
    tellingTimeout wd (handshakeWith ctx giveUp)
        >>= either (\_ -> E.throwIO GivenUp) return

-- | Telling a timeout as 'H2Client.ConnectionIsTimeout' rather than as the
--   'TLSException' tls wraps it in.
tellingTimeout :: TLSWatchdog -> IO a -> IO a
tellingTimeout wd action =
    action `E.catch` \e -> do
        late <- atomically $ (True <$ timedOutSTM wd) `orElse` return False
        if late
            then E.throwIO H2Client.ConnectionIsTimeout
            else E.throwIO (e :: TLSException)

-- | With early data, the server answers after the handshake returned, so
--   ALPN is checked when its Finished comes.  tls checks it only if early
--   data has been sent by then.
requiringH2 :: IORef (Maybe Context) -> ClientParams -> ClientParams
requiringH2 ctxRef params = params{clientHooks = hooks{onServerFinished = finished}}
  where
    hooks = clientHooks params
    finished info = do
        onServerFinished hooks info
        readIORef ctxRef >>= mapM_ requireIfEarly
    requireIfEarly ctx = do
        early <- isEarlyDataOffered ctx
        -- Sent as an alert and thrown as 'HandshakeFailed' by tls.
        when early $ requireNegotiatedH2 Uncontextualized ctx

-- | Early data only for sessions of h2: if it is rejected, tls fails unless
--   the protocol negotiated is the one of the session.
onlyH2EarlyData :: ClientParams -> ClientParams
onlyH2EarlyData params =
    params{clientUseEarlyData = clientUseEarlyData params && all isH2 sessions}
  where
    sessions =
        clientWantSessionResumeList params ++ maybeToList (clientWantSessionResume params)
    isH2 (_, sdata) = sessionALPN sdata == Just "h2"

-- | Thrown inside once given up on, and turned into 'Left' outside.
data GivenUp = GivenUp deriving (Show)

instance E.Exception GivenUp

-- | Running an action with what it gives up on, and returning what the
--   'STM' action gave as 'Left' once it is given up on.  An action
--   already done by then is not given up on.
givingUp :: STM g -> (STM () -> IO a) -> IO (Either g a)
givingUp giveUp action = do
    r <- E.try $ action $ void giveUp
    case r of
        Right x -> return $ Right x
        -- Whatever the action ended with, it was given up on.  Not the
        -- caller being killed, though: that goes on.
        Left (e :: E.SomeException)
            | Just (_ :: E.SomeAsyncException) <- E.fromException e -> E.throwIO e
            | otherwise -> do
                mg <- atomically $ (Just <$> giveUp) `orElse` return Nothing
                maybe (E.throwIO e) (return . Left) mg

defaultClientConfig
    :: Settings
    -> Authority
    -> ClientConfig
defaultClientConfig Settings{..} auth =
    H2Client.defaultClientConfig
        { H2Client.scheme = "https"
        , H2Client.authority = auth
        , H2Client.cacheLimit = settingsCacheLimit
        , H2Client.connectionWindowSize = settingsConnectionWindowSize
        , H2Client.settings =
            (H2Client.settings $ H2Client.defaultClientConfig)
                { H2Client.initialWindowSize = settingsStreamWindowSize
                , H2Client.maxConcurrentStreams = Just settingsConcurrentStreams
                , H2Client.maxHeaderListSize = Just settingsMaxHeaderListSize
                , H2Client.pingRateLimit = settingsPingRateLimit
                , H2Client.emptyFrameRateLimit = settingsEmptyFrameRateLimit
                , H2Client.settingsRateLimit = settingsSettingsRateLimit
                , H2Client.rstRateLimit = settingsRstRateLimit
                , H2Client.rstBurstLimit = settingsRstBurstLimit
                }
        }

-- | Default authority
--
-- When we connect to a server, we can distinguish between three names, all of
-- which may be different:
--
-- 1. The 'HostName', used for the DNS lookup to get the server's IP
-- 2. The HTTP2 @:authority@ pseudo-header
-- 3. The TLS SNI (Server Name Indicator).
--    This is (2) without the port.  It is different only in exceptional
--    circumstances, see 'settingsServerNameOverride'.
--
-- In /most/ cases, however, all three names are identical, and so the default
-- 'Authority' is simply equal to the 'ServerName'.  For a port which is not
-- the default one of the scheme, use @host:port@ instead, as 'run' does.
defaultAuthority :: HostName -> Authority
defaultAuthority = id

-- | The authority of a server: with the port unless it is the default one,
--   which is given first.
authorityFor :: PortNumber -> HostName -> PortNumber -> Authority
authorityFor standard host port
    -- http2 puts an IPv6 address alone in brackets.
    | port == standard = defaultAuthority host
    | ':' `elem` host = "[" ++ host ++ "]:" ++ show port
    | otherwise = host ++ ":" ++ show port

-- | Whether a host is a literal IP address, which is not allowed in SNI
--   (RFC 6066, 3).
isIPAddress :: HostName -> IO Bool
isIPAddress host =
    (found <$> getAddrInfo (Just hints) (Just host) Nothing)
        `E.catch` \(_ :: E.IOException) -> return False
  where
    hints = defaultHints{addrFlags = [AI_NUMERICHOST]}
    found :: [AddrInfo] -> Bool
    found = not . null

-- | The host of an authority, without the port nor the brackets of an IPv6
--   address.
authorityHost :: Authority -> HostName
authorityHost ('[' : rest) = takeWhile (/= ']') rest
authorityHost auth = case break (== ':') auth of
    (host, ':' : port) | ':' `notElem` port -> host
    -- No port, or an IPv6 address without brackets.
    _ -> auth

----------------------------------------------------------------

getClientParams
    :: Settings
    -> HostName
    -- ^ Server name (for TLS SNI)
    -> PortNumber
    -- ^ Port number
    -- This is not used for validation, but improves caching; see documentation of
    -- [ServiceID](https://hackage.haskell.org/package/x509-validation-1.6.12/docs/Data-X509-Validation.html#t:ServiceID).
    -> ByteString
    -- ^ ALPN
    -> IO ClientParams
getClientParams Settings{..} sni port alpn = do
    caStore <-
        if settingsValidateCert
            then
                if isEmptyCertificateStore settingsCAStore
                    then getCachedSystemCertificateStore
                    else return settingsCAStore
            else return mempty
    numeric <- isIPAddress sni
    let shared =
            defaultShared
                { sharedValidationCache = validateCache
                , sharedCAStore = caStore
                , sharedSessionManager = settingsSessionManager
                }
    return
        (defaultParamsClient sni (BS.C8.pack $ show port))
            { clientSupported = supported
            , clientWantSessionResume = settingsWantSessionResume
            , clientWantSessionResumeList = settingsWantSessionResumeList
            , clientUseServerNameIndication =
                settingsUseServerNameIndication && not numeric
            , clientShared = shared
            , clientHooks = hooks
            , clientDebug = debug
            , clientUseEarlyData = settingsUseEarlyData
            }
  where
    supported = strongSupported
    hooks =
        defaultClientHooks
            { onSuggestALPN = return $ Just [alpn]
            , onServerFinished = settingsOnServerFinished
            , onServerCertificate = settingsOnServerCertificate
            }
    validateCache
        | settingsValidateCert = defaultValidationCache
        | otherwise =
            ValidationCache
                (\_ _ _ -> return ValidationCachePass)
                (\_ _ _ -> return ())
    debug =
        defaultDebugParams
            { debugKeyLogger = settingsKeyLogger
            }
