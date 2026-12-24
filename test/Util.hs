{-# LANGUAGE OverloadedStrings #-}

module Util (
    host,
    settings,
    credentials,
    withServer,
) where

import Control.Concurrent
import qualified Control.Exception as E
import Data.List.NonEmpty (NonEmpty (..))
import qualified Network.HTTP2.TLS.Client as C
import Network.Run.TCP
import Network.Socket
import Network.TLS hiding (HostName)

host :: HostName
host = "127.0.0.1"

settings :: C.Settings
settings = C.defaultSettings{C.settingsValidateCert = False}

credentials :: IO Credentials
credentials =
    credentialLoadX509 "test/cert.pem" "test/key.pem"
        >>= either fail (\c -> return $ Credentials [c])

-- | Running a server on a port of its own.
withServer :: (Socket -> IO ()) -> (PortNumber -> IO a) -> IO a
withServer server action = E.bracket open close $ \sock -> do
    port <- socketPort sock
    E.bracket (forkIO $ server sock) killThread $ \_ -> action port
  where
    open = do
        let hints = defaultHints{addrSocketType = Stream}
        addr :| _ <- getAddrInfo (Just hints) (Just host) (Just "0")
        openTCPServerSocket addr
