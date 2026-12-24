{-# LANGUAGE OverloadedStrings #-}

-- | 'S.closedGracefully': an orderly end is told from a connection cut.
module CloseNotifySpec (spec) where

import Control.Concurrent.STM
import qualified Data.ByteString as BS
import qualified Network.HTTP2.TLS.Server as S
import Network.Run.TCP
import Network.Socket
import Network.TLS
import System.Timeout
import Test.Hspec

import Util

spec :: Spec
spec = describe "closedGracefully" $ do
    it "is True after close_notify" $
        receivedBy S.recv bye `shouldReturn` (False, "Hello", True)

    it "is False for a connection cut" $
        receivedBy S.recv (\_ -> return ()) `shouldReturn` (False, "Hello", False)

    it "is True after close_notify, with recvWith" $
        receivedBy recvWith bye `shouldReturn` (False, "Hello", True)

    it "is False for a connection cut, with recvWith" $
        receivedBy recvWith (\_ -> return ()) `shouldReturn` (False, "Hello", False)
  where
    recvWith b = either id id <$> S.recvWith b retry

-- | What 'S.closedGracefully' says before the end, what a server receives,
--   and what it says after that.  The client sends FIN after the action.
receivedBy
    :: (S.IOBackend -> IO BS.ByteString)
    -> (Context -> IO ())
    -> IO (Bool, BS.ByteString, Bool)
receivedBy receive end = do
    result <- newEmptyTMVarIO
    let server b = do
            early <- S.closedGracefully b
            bs <- untilEOF $ receive b
            late <- S.closedGracefully b
            atomically $ putTMVar result (early, bs, late)
    withRaw server $ \port ->
        runTCPClient host (show port) $ \sock -> do
            ctx <- contextNew sock $ rawParams ["x"]
            handshake ctx
            sendData ctx "Hello"
            end ctx
            shutdown sock ShutdownSend
            timeout 3000000 (atomically $ takeTMVar result)
                >>= maybe (fail "the server has not ended") return
