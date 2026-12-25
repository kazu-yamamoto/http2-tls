{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

-- | Every way to run a server: it answers, and ends once told to stop.
module RunnersSpec (spec) where

import Control.Concurrent
import qualified Control.Exception as E
import Control.Monad
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Network.HTTP.Types
import qualified Network.HTTP2.Client as H2
import qualified Network.HTTP2.Server as H2S
import qualified Network.HTTP2.TLS.Client as C
import qualified Network.HTTP2.TLS.Server as S
import Network.Run.TCP
import Network.Socket
import Network.TLS hiding (HostName)
import System.Timeout
import Test.Hspec

import Util

spec :: Spec
spec = do
    describe "with an address" $ do
        it "run" $ onPort (get C.run) $ \s c p -> S.run s c host p server
        it "runH2C" $ onPort (get C.runH2C) $ \s _ p -> S.runH2C s host p server
        it "runTLS" $ onPort echoed $ \s c p -> S.runTLS s c host p "echo" echo
        it "runTLSStoppable" $ onPort echoed $ \s c p ->
            S.runTLSStoppable s c host p "echo" $ \b _ -> echo b
    describe "with a socket" $ do
        it "runWithSocket" $ onSocket (get C.run) $ \s c sock ->
            S.runWithSocket s c sock server
        it "runH2CWithSocket" $ onSocket (get C.runH2C) $ \s _ sock ->
            S.runH2CWithSocket s sock server
        it "runTLSWithSocket" $ onSocket echoed $ \s c sock ->
            S.runTLSWithSocket s c sock "echo" echo
        it "runTLSWithSocketStoppable" $ onSocket echoed $ \s c sock ->
            S.runTLSWithSocketStoppable s c sock "echo" $ \b _ -> echo b
        it "runIO" $ onSocket (get C.run) $ \s c sock -> S.runIO s c sock serverIO
        it "runIOH2C" $ onSocket (get C.runH2C) $ \s _ sock ->
            S.runIOH2C s sock serverIO

----------------------------------------------------------------

server :: S.Server
server _ _ respond = respond response []

serverIO :: S.ServerIO S.Stream -> IO (IO ())
serverIO S.ServerIO{..} = return $ forever $ do
    (strm, _) <- sioReadRequest
    sioWriteResponse strm response

response :: H2S.Response
response = H2S.responseBuilder ok200 [] "Hello"

echo :: S.IOBackend -> IO ()
echo backend = S.recv backend >>= S.send backend

get
    :: (C.Settings -> HostName -> PortNumber -> C.Client ByteString -> IO ByteString)
    -> PortNumber
    -> IO ByteString
get run port = run settings host port $ \sendRequest _ ->
    sendRequest (H2.requestNoBody methodGet "/" []) H2.getResponseBodyChunk

echoed :: PortNumber -> IO ByteString
echoed port = C.runTLS settings host port "echo" $ \ctx _ _ ->
    sendData ctx "Hello" >> recvData ctx

----------------------------------------------------------------

onPort
    :: (PortNumber -> IO ByteString)
    -> (S.Settings -> Credentials -> PortNumber -> IO ())
    -> Expectation
onPort client run = do
    -- A port which was free just now.
    port <- E.bracket listening close socketPort
    answersAndStops (client port) $ \s c -> run s c port

onSocket
    :: (PortNumber -> IO ByteString)
    -> (S.Settings -> Credentials -> Socket -> IO ())
    -> Expectation
onSocket client run = E.bracket listening close $ \sock -> do
    port <- socketPort sock
    answersAndStops (client port) $ \s c -> run s c sock

listening :: IO Socket
listening = do
    let hints = defaultHints{addrSocketType = Stream}
    addr :| _ <- getAddrInfo (Just hints) (Just host) (Just "0")
    openTCPServerSocket addr

answersAndStops
    :: IO ByteString -> (S.Settings -> Credentials -> IO ()) -> Expectation
answersAndStops client run = do
    creds <- credentials
    installed <- newEmptyMVar
    ended <- newEmptyMVar
    -- Given once the server is listening.
    let s = S.defaultSettings{S.settingsInstallShutdownHandler = putMVar installed}
    E.bracket (forkFinally (run s creds) (putMVar ended)) killThread $ \_ -> do
        r <- timeout 5000000 $ do
            stop <- takeMVar installed
            client `shouldReturn` "Hello"
            stop
            takeMVar ended >>= either E.throwIO return
        r `shouldBe` Just ()
