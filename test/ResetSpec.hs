{-# LANGUAGE OverloadedStrings #-}

-- | The limits on the streams which a client resets.
module ResetSpec (spec) where

import Control.Concurrent
import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad
import Network.HTTP.Types
import qualified Network.HTTP2.Client as H2C
import qualified Network.HTTP2.Server as H2S
import qualified Network.HTTP2.TLS.Client as C
import qualified Network.HTTP2.TLS.Server as S
import System.Timeout (timeout)
import Test.Hspec

import Util

spec :: Spec
spec = describe "a server" $ do
    it "allows a client to cancel many requests at once" $
        cancelling S.defaultSettings 50 `shouldReturn` True
    it "closes the connection over the limits" $
        cancelling (limits 10 10) 50 `shouldReturn` False
    it "allows as many at once as settingsRstBurstLimit" $
        cancelling (limits 10 60) 50 `shouldReturn` True
  where
    limits rate burst =
        S.defaultSettings
            { S.settingsRstRateLimit = rate
            , S.settingsRstBurstLimit = burst
            }

-- | Whether a request is answered after this many were cancelled at once.
cancelling :: S.Settings -> Int -> IO Bool
cancelling ss n = do
    creds <- credentials
    arrived <- newTVarIO 0
    withServer (\sock -> S.runWithSocket ss creds sock $ server arrived) $ \port -> do
        r <- E.try $ timeout 10000000 $ C.run settings host port $ \send _ -> do
            ts <- replicateM n $ forkIO $ ignoring $ send (get "/wait") $ \_ -> return ()
            atomically $ readTVar arrived >>= check . (>= n)
            mapM_ killThread ts
            threadDelay 200000
            send (get "/") $ return . H2C.responseStatus
        case r of
            Right (Just st) -> return $ st == Just ok200
            Right Nothing -> fail "timeout"
            Left e -> const (return False) (e :: H2C.HTTP2Error)
  where
    get path = H2C.requestNoBody methodGet path []
    server arrived req _ respond = do
        when (H2S.requestPath req == Just "/wait") $ do
            atomically $ modifyTVar' arrived (+ (1 :: Int))
            threadDelay 10000000
        respond (H2S.responseNoBody ok200 []) []
    ignoring act = act `E.catch` \e -> const (return ()) (e :: E.SomeException)
