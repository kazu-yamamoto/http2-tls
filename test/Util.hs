{-# LANGUAGE OverloadedStrings #-}

module Util (
    host,
    settings,
    credentials,
    withServer,
    withRaw,
    untilEOF,
    rawParams,
) where

import Control.Concurrent
import qualified Control.Exception as E
import qualified Data.ByteString as BS
import Data.List.NonEmpty (NonEmpty (..))
import qualified Network.HTTP2.TLS.Client as C
import qualified Network.HTTP2.TLS.Server as S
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

-- | For a client using tls directly, offering these protocols.
rawParams :: [BS.ByteString] -> ClientParams
rawParams protos =
    (defaultParamsClient host "")
        { clientShared =
            defaultShared
                { sharedValidationCache =
                    ValidationCache
                        (\_ _ _ -> return ValidationCachePass)
                        (\_ _ _ -> return ())
                }
        , clientHooks =
            defaultClientHooks
                { onSuggestALPN =
                    return $ if null protos then Nothing else Just protos
                }
        }
