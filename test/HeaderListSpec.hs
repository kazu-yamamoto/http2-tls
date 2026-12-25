{-# LANGUAGE OverloadedStrings #-}

-- | The limit on the headers which a peer sends.
module HeaderListSpec (spec) where

import qualified Control.Exception as E
import qualified Data.ByteString as BS
import Network.HTTP.Types
import qualified Network.HTTP2.Client as H2C
import qualified Network.HTTP2.Server as H2S
import qualified Network.HTTP2.TLS.Client as C
import qualified Network.HTTP2.TLS.Server as S
import System.Timeout (timeout)
import Test.Hspec

import Util

spec :: Spec
spec = do
    describe "a server" $ limited $ \limit size ->
        exchange S.defaultSettings{S.settingsMaxHeaderListSize = limit} settings size 0
    describe "a client" $ limited $ \limit size ->
        exchange S.defaultSettings settings{C.settingsMaxHeaderListSize = limit} 0 size

    it "has the default of http2" $ do
        let h2s = H2S.maxHeaderListSize $ H2S.settings H2S.defaultServerConfig
            h2c = H2C.maxHeaderListSize $ H2C.settings H2C.defaultClientConfig
        Just (S.settingsMaxHeaderListSize S.defaultSettings) `shouldBe` h2s
        Just (C.settingsMaxHeaderListSize C.defaultSettings) `shouldBe` h2c

-- | Sending headers of a size against a limit.
limited :: (Int -> Int -> IO Bool) -> Spec
limited passes = do
    it "refuses headers over the default limit" $
        passes 65536 100000 `shouldReturn` False
    it "takes them with a larger limit" $
        passes 200000 100000 `shouldReturn` True
    it "refuses smaller ones with a smaller limit" $
        passes 1000 2000 `shouldReturn` False
    it "takes those under the limit" $
        passes 4000 2000 `shouldReturn` True

-- | Whether a request and its response, with headers of these sizes, pass.
exchange :: S.Settings -> C.Settings -> Int -> Int -> IO Bool
exchange ss cs reqSize resSize = do
    creds <- credentials
    withServer (\sock -> S.runWithSocket ss creds sock server) $ \port -> do
        let client send _ = send request $ \r -> return $ H2C.responseStatus r
        r <- E.try $ timeout 5000000 $ C.run cs host port client
        case r of
            Right (Just st) -> return $ st == Just ok200
            Right Nothing -> fail "timeout"
            Left e -> const (return False) (e :: H2C.HTTP2Error)
  where
    -- The same field again and again is small before decoding, for which
    -- http2 has a limit of its own.
    big n = replicate (n `div` 1000) ("x-big", BS.replicate 1000 97)
    request = H2C.requestNoBody methodGet "/" $ big reqSize
    server _ _ respond = respond (H2S.responseNoBody ok200 $ big resSize) []
