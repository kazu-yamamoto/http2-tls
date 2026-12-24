{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}

-- | Which addresses of a host a client tries.  How many "localhost" has
--   depends on the environment.
module AddressSpec (spec) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Data.IORef
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Network.HTTP.Types
import Network.HTTP2.Client (HTTP2Error, pattern ConnectionIsTimeout)
import qualified Network.HTTP2.Client as H2
import qualified Network.HTTP2.Server as H2S
import qualified Network.HTTP2.TLS.Client as C
import qualified Network.HTTP2.TLS.Server as S
import Network.Socket
import Test.Hspec

import Util

spec :: Spec
spec = describe "a client" $ do
    it "reaches a server on IPv4 only, with run" $ do
        creds <- credentials
        withServer (\sock -> S.runWithSocket S.defaultSettings creds sock hello) $ \port ->
            C.run settings "localhost" port get `shouldReturn` Just ok200

    it "reaches a server on IPv4 only, with runH2C" $
        withServer (\sock -> S.runH2CWithSocket S.defaultSettings sock hello) $ \port ->
            C.runH2C settings "localhost" port get `shouldReturn` Just ok200

    it "tries every address, and tells how the first one failed" $ do
        addrs <- localhost
        (s, tried) <- opening $ \addr _ -> E.throwIO $ userError $ show addr
        C.run s "localhost" 9 get
            `shouldThrow` (== userError (show $ NE.head addrs))
        tried `shouldReturn` NE.toList addrs

    it "tries no more address once given up on" $ do
        givenUp <- newTVarIO False
        (s, tried) <- opening $ \_ _ -> do
            atomically $ writeTVar givenUp True
            E.throwIO $ userError "refused"
        C.runWith
            (C.defaultClientConfig s "localhost")
            s
            "localhost"
            9
            get
            (readTVar givenUp >>= check)
            `shouldReturn` Left ()
        length <$> tried `shouldReturn` 1

    it "tries no more address once timed out" $ do
        (s, tried) <- opening $ \_ expired -> do
            atomically expired
            E.throwIO $ userError "refused"
        C.run s{C.settingsTimeout = 1} "localhost" 9 get `shouldThrow` timedOut
        length <$> tried `shouldReturn` 1
  where
    hello _ _ sendResponse = sendResponse (H2S.responseNoBody ok200 []) []
    timedOut :: Selector HTTP2Error
    timedOut e = case e of
        ConnectionIsTimeout -> True
        _ -> False

get :: C.Client (Maybe Status)
get sendRequest _ =
    sendRequest (H2.requestNoBody methodGet "/" []) $ return . H2.responseStatus

-- | Settings to connect in this way, and the addresses tried so far.
opening
    :: (SockAddr -> STM () -> IO Socket) -> IO (C.Settings, IO [SockAddr])
opening open = do
    ref <- newIORef []
    let s =
            settings
                { C.settingsOpenClientSocket = \ai giveUp -> do
                    modifyIORef' ref (addrAddress ai :)
                    Right <$> open (addrAddress ai) (() <$ giveUp)
                }
    return (s, reverse <$> readIORef ref)

localhost :: IO (NonEmpty SockAddr)
localhost = NE.map addrAddress <$> getAddrInfo (Just hints) (Just "localhost") (Just "9")
  where
    hints = defaultHints{addrSocketType = Stream, addrFlags = [AI_ADDRCONFIG]}
