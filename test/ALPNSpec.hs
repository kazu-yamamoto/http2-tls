{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | HTTP\/2 over TLS must be negotiated with ALPN (RFC 9113, 3.3), and on
--   every connection, a resumed one included (RFC 7301, 3.1).
module ALPNSpec (spec) where

import Control.Concurrent
import Control.Concurrent.STM (retry)
import qualified Control.Exception as E
import Control.Monad
import qualified Data.ByteString as BS
import Data.IORef
import Data.List.NonEmpty (NonEmpty (..))
import Network.HTTP.Types
import qualified Network.HTTP2.Client as H2
import qualified Network.HTTP2.Server as H2S
import qualified Network.HTTP2.TLS.Client as C
import qualified Network.HTTP2.TLS.Server as S
import Network.Run.TCP
import Network.Socket
import Network.TLS hiding (HostName)
import Network.TLS.SessionTicket
import System.Timeout
import Test.Hspec

spec :: Spec
spec = do
    clientSpec
    serverSpec

clientSpec :: Spec
clientSpec = describe "client" $ do
    it "is satisfied by a server which selects h2" $ do
        sm <- newSessionTicketManager defaultConfig
        withH2 sm $ \port -> get C.run port settings `shouldReturn` Just ok200

    it "is required on a full handshake" $ do
        withoutALPN noSessionManager $ \port ->
            get C.run port settings `shouldThrow` notNegotiated

    it "is required by runWith too" $ do
        withoutALPN noSessionManager $ \port ->
            get runNeverGivingUp port settings `shouldThrow` notNegotiated

    it "is satisfied on a resumed connection" $
        resuming withH2 $ \port s -> do
            (rsp, mode) <- getWithMode port s
            rsp `shouldBe` Just ok200
            mode `shouldBe` Just PreSharedKey

    it "is satisfied with early data" $
        resuming withH2 $ \port s -> do
            (rsp, mode) <- getWithMode port s{C.settingsUseEarlyData = True}
            rsp `shouldBe` Just ok200
            mode `shouldBe` Just RTT0

    it "is required on a resumed connection" $
        resuming withoutALPN $ \port s ->
            get C.run port s `shouldThrow` notNegotiated

    it "is required with early data" $
        resuming withoutALPN $ \port s ->
            -- Found by tls while http2 is reading.
            get C.run port s{C.settingsUseEarlyData = True}
                `shouldThrow` failedWhileReading

    it "is required with a session made without it" $ do
        sm <- newSessionTicketManager defaultConfig
        withoutALPN sm $ \port -> do
            s <- withSession $ \s -> C.runTLS s host port "h2" $ \ctx _ _ ->
                -- What the server sends brings the session ticket too.
                void $ recvData ctx
            get C.run port s{C.settingsUseEarlyData = True}
                `shouldThrow` notNegotiated

serverSpec :: Spec
serverSpec = describe "server" $ do
    it "is satisfied by a client which offers h2" $
        withH2 noSessionManager $ \port ->
            rawClient port ["h2"] Nothing `shouldNotReturn` ""

    it "is required on a full handshake" $
        withH2 noSessionManager $ \port ->
            rawClient port [] Nothing `shouldReturn` ""

    it "is required on a resumed connection" $ do
        sm <- newSessionTicketManager defaultConfig
        withH2 sm $ \port -> do
            s <- withSession $ \s -> get C.run port s `shouldReturn` Just ok200
            case C.settingsWantSessionResumeList s of
                [session] -> do
                    rawClient port ["h2"] (Just session) `shouldNotReturn` ""
                    rawClient port [] (Just session) `shouldReturn` ""
                _ -> expectationFailure "no session"

-- | What a server says first to a client offering these protocols.  It is
--   SETTINGS if HTTP\/2 is served, and empty if the connection is closed.
rawClient
    :: PortNumber
    -> [BS.ByteString]
    -> Maybe (SessionID, SessionData)
    -> IO BS.ByteString
rawClient port protos session =
    runTCPClient host (show port) $ \sock -> do
        ctx <- contextNew sock params
        handshake ctx
        -- The preface and empty SETTINGS, which the server waits for.
        sendData ctx "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n\0\0\0\4\0\0\0\0\0"
        timeout 3000000 (recvData ctx) >>= maybe (fail "no answer") return
  where
    params =
        (defaultParamsClient host "")
            { clientShared =
                defaultShared
                    { sharedValidationCache =
                        ValidationCache
                            (\_ _ _ -> return ValidationCachePass)
                            (\_ _ _ -> return ())
                    }
            , clientHooks =
                defaultClientHooks
                    { onSuggestALPN =
                        return $ if null protos then Nothing else Just protos
                    }
            , clientWantSessionResume = session
            }

----------------------------------------------------------------

host :: HostName
host = "127.0.0.1"

settings :: C.Settings
settings = C.defaultSettings{C.settingsValidateCert = False}

type Runner =
    C.Settings
    -> HostName
    -> PortNumber
    -> C.Client (Maybe Status)
    -> IO (Maybe Status)

runNeverGivingUp :: Runner
runNeverGivingUp s h p client =
    either id id <$> C.runWith (C.defaultClientConfig s h) s h p client retry

-- | The status of a GET.  'Nothing' is a client left waiting.
get :: Runner -> PortNumber -> C.Settings -> IO (Maybe Status)
get run port s = join <$> timeout 3000000 (run s host port client)
  where
    client :: C.Client (Maybe Status)
    client sendRequest _ =
        sendRequest (H2.requestNoBody methodGet "/" []) $ \rsp -> do
            void $ H2.getResponseBodyChunk rsp
            return $ H2.responseStatus rsp

-- | 'get' telling how the handshake went, too.
getWithMode
    :: PortNumber -> C.Settings -> IO (Maybe Status, Maybe HandshakeMode13)
getWithMode port s = do
    ref <- newIORef Nothing
    let s' = s{C.settingsOnServerFinished = writeIORef ref . infoTLS13HandshakeMode}
    (,) <$> get C.run port s' <*> readIORef ref

-- | A session made over h2, then used on a second server sharing the
--   tickets of the first.
resuming
    :: (SessionManager -> (PortNumber -> IO ()) -> IO ())
    -> (PortNumber -> C.Settings -> IO ())
    -> IO ()
resuming second action = do
    sm <- newSessionTicketManager defaultConfig
    s <- withH2 sm $ \port ->
        withSession $ \s -> get C.run port s `shouldReturn` Just ok200
    second sm $ \port -> action port s

-- | The settings to resume the session which the action has made.
withSession :: (C.Settings -> IO ()) -> IO C.Settings
withSession action = do
    ref <- newIORef []
    let sm =
            noSessionManager
                { sessionEstablish = \sid sdata -> do
                    modifyIORef' ref ((sid, sdata) :)
                    return Nothing
                }
    action settings{C.settingsSessionManager = sm}
    sessions <- readIORef ref
    sessions `shouldNotSatisfy` null
    return settings{C.settingsWantSessionResumeList = take 1 sessions}

failedWhileReading :: Selector H2.HTTP2Error
failedWhileReading (H2.BadThingHappen e)
    | Just (HandshakeFailed _) <- E.fromException e = True
failedWhileReading _ = False

notNegotiated :: Selector TLSException
notNegotiated (HandshakeFailed (Error_Protocol _ NoApplicationProtocol)) = True
notNegotiated _ = False

----------------------------------------------------------------

credentials :: IO Credentials
credentials =
    credentialLoadX509 "test/cert.pem" "test/key.pem"
        >>= either fail (\c -> return $ Credentials [c])

-- | A server which selects h2.
withH2 :: SessionManager -> (PortNumber -> IO a) -> IO a
withH2 sm action = do
    creds <- credentials
    let s =
            S.defaultSettings
                { S.settingsSessionManager = sm
                , S.settingsEarlyDataSize = 4096
                }
    withServer (\sock -> S.runWithSocket s creds sock server) action
  where
    server _ _ sendResponse =
        sendResponse (H2S.responseBuilder ok200 [] "Hello") []

-- | A server which knows no ALPN.  It says a word, for the client to get
--   the session ticket, and then reads for ever without answering.
withoutALPN :: SessionManager -> (PortNumber -> IO a) -> IO a
withoutALPN sm action = do
    creds <- credentials
    let params =
            defaultParamsServer
                { serverShared =
                    defaultShared
                        { sharedCredentials = creds
                        , sharedSessionManager = sm
                        }
                , serverEarlyDataSize = 4096
                }
        serve sock = do
            ctx <- contextNew sock params
            handshake ctx
            sendData ctx "x"
            let loop = recvData ctx >>= \bs -> unless (BS.null bs) loop
            loop
    withServer (`runTCPServerWithSocket` serve) action

-- | Running a server on a port of its own.
withServer :: (Socket -> IO ()) -> (PortNumber -> IO a) -> IO a
withServer server action = E.bracket open close $ \sock -> do
    port <- socketPort sock
    E.bracket (forkIO $ server sock) killThread $ \_ -> action port
  where
    open = do
        let hints = defaultHints{addrSocketType = Stream}
        addr :| _ <- getAddrInfo (Just hints) (Just host) (Just "0")
        openTCPServerSocket addr
