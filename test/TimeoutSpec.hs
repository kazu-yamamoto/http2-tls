{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | 'C.settingsTimeout' of a client running something other than HTTP\/2.
module TimeoutSpec (spec) where

import Control.Concurrent
import Control.Monad
import qualified Data.ByteString as BS
import Network.HTTP2.Client (HTTP2Error, pattern ConnectionIsTimeout)
import qualified Network.HTTP2.TLS.Client as C
import qualified Network.HTTP2.TLS.Server as S
import Network.Socket
import Network.TLS
import System.Timeout
import Test.Hspec

import Util

spec :: Spec
spec = describe "settingsTimeout of runTLS, for a client," $ do
    it "ends a receive from a silent server" $
        withRaw (\_ -> threadDelay 10000000) $ \port ->
            within5 (C.runTLS oneSecond host port "x" $ \ctx _ _ -> recvData ctx)
                `shouldThrow` timedOut

    it "is restarted by what is received" $
        withRaw (\b -> forM_ letters $ \c -> threadDelay 400000 >> S.send b c) $ \port ->
            within5 (C.runTLS oneSecond host port "x" $ \ctx _ _ -> recvAll ctx)
                `shouldReturn` Just (BS.concat letters)

    it "is restarted by what is sent" $
        withRaw (void . untilEOF . S.recv) $ \port ->
            within5
                ( C.runTLS oneSecond host port "x" $ \ctx _ _ ->
                    forM_ letters $ \c -> threadDelay 400000 >> sendData ctx (BS.fromStrict c)
                )
                `shouldReturn` Just ()
  where
    oneSecond = settings{C.settingsTimeout = 1}
    letters = ["a", "b", "c", "d", "e"]
    within5 = timeout 5000000
    recvAll = untilEOF . recvData
    timedOut :: Selector HTTP2Error
    timedOut e = case e of
        ConnectionIsTimeout -> True
        _ -> False

untilEOF :: IO BS.ByteString -> IO BS.ByteString
untilEOF recv = go []
  where
    go bss = do
        bs <- recv
        if BS.null bs then return $ BS.concat $ reverse bss else go (bs : bss)

-- | A server of something other than HTTP\/2.
withRaw :: (S.IOBackend -> IO ()) -> (PortNumber -> IO a) -> IO a
withRaw action client = do
    creds <- credentials
    withServer
        (\sock -> S.runTLSWithSocket S.defaultSettings creds sock "x" action)
        client
