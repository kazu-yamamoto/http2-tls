{-# LANGUAGE OverloadedStrings #-}

-- | 'S.settingsOnException' of a server.
module OnExceptionSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad
import qualified Data.ByteString as BS
import Network.HTTP.Types
import qualified Network.HTTP2.Client as H2
import qualified Network.HTTP2.Server as H2S
import qualified Network.HTTP2.TLS.Client as C
import qualified Network.HTTP2.TLS.Server as S
import Network.Run.TCP
import Network.Socket
import Network.Socket.ByteString (sendAll)
import Network.TLS hiding (HostName)
import System.Timeout
import Test.Hspec

import Util

spec :: Spec
spec = describe "settingsOnException" $ do
    it "is given what the action of runTLS throws"
        $ reported
            ( \s c sock -> S.runTLSWithSocket s c sock "x" $ \_ -> E.throwIO $ userError "oops"
            )
        $ \port next -> do
            void $ C.runTLS settings host port "x" $ \ctx _ _ -> recvData ctx
            (peer, e) <- next
            peer `shouldSatisfy` isPeer
            E.fromException e `shouldBe` Just (userError "oops")

    it "is given the failure of a handshake" $
        reported (\s c sock -> S.runWithSocket s c sock hello) $ \port next -> do
            C.runTLS settings host port "x" (\_ _ _ -> return ())
                `shouldThrow` (\e -> const True (e :: TLSException))
            (peer, e) <- next
            peer `shouldSatisfy` isPeer
            E.fromException e `shouldSatisfy` \me -> case me of
                Just (HandshakeFailed (Error_Protocol _ NoApplicationProtocol)) -> True
                _ -> False

    it "is given a protocol error of h2c" $
        reported (\s _ sock -> S.runH2CWithSocket s sock hello) $ \port next -> do
            -- DATA on stream 0.
            runTCPClient host (show port) $ \sock -> do
                sendAll sock "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n\0\0\0\4\0\0\0\0\0"
                sendAll sock "\0\0\1\0\0\0\0\0\0a"
                (_, e) <- next
                E.fromException e `shouldSatisfy` \me -> case me of
                    Just (H2.ConnectionErrorIsSent H2.ProtocolError _ _) -> True
                    _ -> False

    it "is not called for a connection which ends normally" $
        reported (\s c sock -> S.runWithSocket s c sock hello) $ \port next -> do
            C.run settings host port $ \sendRequest _ ->
                sendRequest (H2.requestNoBody methodGet "/" []) $ \rsp -> do
                    H2.responseStatus rsp `shouldBe` Just ok200
                    -- Closing with something unread would be a reset.
                    let readAll = do
                            bs <- H2.getResponseBodyChunk rsp
                            unless (BS.null bs) readAll
                    readAll
                    threadDelay 100000
            timeout 300000 next >>= maybe (return ()) (expectationFailure . show)
  where
    hello _ _ sendResponse = sendResponse (H2S.responseBuilder ok200 [] "Hello") []
    isPeer mp = case mp of
        Just (SockAddrInet _ _) -> True
        _ -> False

-- | Running a server, and handing over what its hook is given next.
reported
    :: (S.Settings -> Credentials -> Socket -> IO ())
    -> (PortNumber -> IO (Maybe SockAddr, E.SomeException) -> IO a)
    -> IO a
reported server action = do
    creds <- credentials
    q <- newTQueueIO
    let s =
            S.defaultSettings
                { S.settingsOnException = \peer e -> atomically $ writeTQueue q (peer, e)
                }
        next =
            timeout 3000000 (atomically $ readTQueue q)
                >>= maybe (fail "nothing reported") return
    withServer (server s creds) $ \port -> action port next
