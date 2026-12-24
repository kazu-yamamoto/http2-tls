{-# LANGUAGE OverloadedStrings #-}

-- | The groups for key exchange which a client offers.
module GroupSpec (spec) where

import Data.IORef
import qualified Network.HTTP2.TLS.Client as C
import Network.Run.TCP
import Network.TLS hiding (HostName)
import Test.Hspec

import Util

spec :: Spec
spec = describe "a client" $ do
    it "uses a post-quantum group if the server does" $
        negotiated defaultSupported
            `shouldReturn` (TLS13, Just X25519MLKEM768, Just FullHandshake)

    it "uses X25519 otherwise, without another round trip" $
        negotiated defaultSupported{supportedGroupsTLS13 = [[X25519]]}
            `shouldReturn` (TLS13, Just X25519, Just FullHandshake)

    it "still uses X25519 with TLS 1.2" $
        negotiated defaultSupported{supportedVersions = [TLS12]}
            `shouldReturn` (TLS12, Just X25519, Nothing)

-- | What a client negotiates with a server supporting these.
negotiated :: Supported -> IO (Version, Maybe Group, Maybe HandshakeMode13)
negotiated supported = do
    creds <- credentials
    ref <- newIORef Nothing
    let params =
            defaultParamsServer
                { serverSupported = supported
                , serverShared = defaultShared{sharedCredentials = creds}
                }
        server sock = runTCPServerWithSocket sock $ \conn -> do
            ctx <- contextNew conn params
            handshake ctx
            sendData ctx "Hello"
            bye ctx
        s = settings{C.settingsOnServerFinished = writeIORef ref . Just}
    withServer server $ \port ->
        C.runTLS s host port "x" (\ctx _ _ -> recvData ctx) `shouldReturn` "Hello"
    readIORef ref >>= maybe (fail "no information") (return . summary)
  where
    summary i = (infoVersion i, infoSupportedGroup i, infoTLS13HandshakeMode i)
