{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | The size of the send buffer of a server.
module SendBufferSpec (spec) where

import Control.Monad
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as C8
import Network.HTTP.Types
import qualified Network.HTTP2.Client as H2
import qualified Network.HTTP2.Server as H2S
import qualified Network.HTTP2.TLS.Client as C
import qualified Network.HTTP2.TLS.Server as S
import System.Timeout
import Test.Hspec

import Util

spec :: Spec
spec = describe "settingsSendBufferSize" $
    forM_ [-1, 0, 5, 9, 520, 1024, 100000] $ \size ->
        it ("works with " ++ show size) $
            timeout 3000000 (get size) `shouldReturn` Just (Just ok200, body)

body :: BS.ByteString
body = C8.replicate 40000 'x'

get :: Int -> IO (Maybe Status, BS.ByteString)
get size = do
    creds <- credentials
    let s = S.defaultSettings{S.settingsSendBufferSize = size}
    withServer (\sock -> S.runWithSocket s creds sock server) $ \port ->
        C.run settings host port client
  where
    server _ _ sendResponse =
        sendResponse (H2S.responseBuilder ok200 hdr $ BB.byteString body) []
    hdr = [("x-long", C8.replicate 2000 'y')]
    client :: C.Client (Maybe Status, BS.ByteString)
    client sendRequest _ =
        sendRequest (H2.requestNoBody methodGet "/" []) $ \rsp -> do
            bs <- readAll rsp
            return (H2.responseStatus rsp, bs)
    readAll rsp = do
        bs <- H2.getResponseBodyChunk rsp
        if BS.null bs then return "" else (bs <>) <$> readAll rsp
