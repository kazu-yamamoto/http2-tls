{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | The authority of a client: what is sent as @:authority@, and the server
--   name taken from it.
module AuthoritySpec (spec) where

import Control.Monad
import qualified Data.ByteString.Char8 as C8
import Data.IORef
import Data.X509.CertificateStore (makeCertificateStore)
import Network.HPACK (getFieldValue)
import Network.HPACK.Token (toToken, tokenAuthority)
import Network.HTTP.Types
import qualified Network.HTTP2.Client as H2
import qualified Network.HTTP2.Server as H2S
import qualified Network.HTTP2.TLS.Client as C
import qualified Network.HTTP2.TLS.Server as S
import Network.Run.TCP
import Network.Socket
import Network.TLS hiding (HostName)
import Test.Hspec

import Util

spec :: Spec
spec = describe "authority" $ do
    it "has a port which is not the default one, with run" $
        withH2 $ \port ->
            get (C.run settings host port)
                `shouldReturn` Just (host ++ ":" ++ show port)

    it "has a port which is not the default one, with runH2C" $
        withServer (\sock -> S.runH2CWithSocket S.defaultSettings sock echo) $ \port ->
            get (C.runH2C settings host port)
                `shouldReturn` Just (host ++ ":" ++ show port)

    it "is sent as it is given" $
        withH2 $ \port -> forM_ ["localhost", "localhost:1", "[::1]:1"] $ \auth ->
            get (withAuthority auth settings port) `shouldReturn` Just auth

    it "gives the server name without the port" $
        withH2 $ \port -> do
            let name `isNameOf` auth = serverName auth settings port `shouldReturn` name
            "localhost" `isNameOf` "localhost"
            "localhost" `isNameOf` "localhost:9001"
            "127.0.0.1" `isNameOf` "127.0.0.1:9001"
            "::1" `isNameOf` "::1"
            "::1" `isNameOf` "[::1]"
            "::1" `isNameOf` "[::1]:9001"

    it "is overridden as the server name" $
        withH2 $ \port ->
            serverName
                "localhost:9001"
                settings{C.settingsServerNameOverride = Just "example.com"}
                port
                `shouldReturn` "example.com"

    it "is not sent in SNI if it is an IP address" $ do
        let isSentFor sni auth = sentSNI auth settings `shouldReturn` sni
        Just "localhost" `isSentFor` "localhost:9001"
        Nothing `isSentFor` "127.0.0.1:9001"
        Nothing `isSentFor` "[::1]:9001"
        sentSNI "localhost" settings{C.settingsServerNameOverride = Just "::1"}
            `shouldReturn` Nothing

    it "is validated without the port" $
        withH2 $ \port -> do
            s <- validating
            get (withAuthority "localhost:9001" s port)
                `shouldReturn` Just "localhost:9001"

    it "is validated" $
        withH2 $ \port -> do
            s <- validating
            get (withAuthority "example.com:9001" s port)
                `shouldThrow` (\e -> const True (e :: TLSException))
  where
    withH2 action = do
        creds <- credentials
        withServer (\sock -> S.runWithSocket S.defaultSettings creds sock echo) action

-- | Answering with the authority of the request.
echo :: H2S.Server
echo req _ sendResponse = sendResponse (H2S.responseNoBody ok200 hdr) []
  where
    hdr = [("x-authority", auth) | Just auth <- [authority]]
    authority = getFieldValue tokenAuthority $ snd $ H2S.requestHeaders req

withAuthority :: H2.Authority -> C.Settings -> PortNumber -> C.Client a -> IO a
withAuthority auth s = C.runWithConfig (C.defaultClientConfig s auth) s host

-- | The authority which the server has got.
get :: (C.Client (Maybe String) -> IO (Maybe String)) -> IO (Maybe String)
get run = run client
  where
    client :: C.Client (Maybe String)
    client sendRequest _ =
        sendRequest (H2.requestNoBody methodGet "/" []) $ \rsp ->
            return $ C8.unpack <$> lookupHeader rsp
    lookupHeader rsp =
        getFieldValue (toToken "x-authority") $ snd $ H2.responseHeaders rsp

-- | The name which the certificate is validated against.
serverName :: H2.Authority -> C.Settings -> PortNumber -> IO String
serverName auth s port = do
    ref <- newIORef ""
    let s' =
            s
                { C.settingsOnServerCertificate = \_ _ (name, _) _ -> do
                    writeIORef ref name
                    return []
                }
    void $ get $ withAuthority auth s' port
    readIORef ref

-- | What the server gets as SNI.
sentSNI :: H2.Authority -> C.Settings -> IO (Maybe HostName)
sentSNI auth s = do
    creds <- credentials
    ref <- newIORef Nothing
    let params =
            defaultParamsServer
                { serverShared = defaultShared{sharedCredentials = creds}
                , serverHooks =
                    defaultServerHooks
                        { onServerNameIndication = \sni -> do
                            writeIORef ref sni
                            return $ Credentials []
                        }
                }
        serve sock = do
            ctx <- contextNew sock params
            handshake ctx
            sendData ctx "x"
    withServer (`runTCPServerWithSocket` serve) $ \port ->
        C.runTLSWithConfig (C.defaultClientConfig s auth) s host port "x" $ \ctx _ _ ->
            void $ recvData ctx
    readIORef ref

-- | Trusting the certificate of the server only.
validating :: IO C.Settings
validating = do
    Credentials creds <- credentials
    let certs = concat [cs | (CertificateChain cs, _) <- creds]
    return C.defaultSettings{C.settingsCAStore = makeCertificateStore certs}
