{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Network.HTTP2.TLS.Config where

import Control.Concurrent.STM (STM)
import qualified Control.Exception as E
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef
import Foreign.Marshal.Alloc (free, mallocBytes)
import Network.HTTP2.Client (Config)
import qualified Network.HTTP2.Client as C
import Network.Socket (SockAddr)
import Network.Socket.BufferPool

import Network.HTTP2.TLS.Server.Settings

-- | A timeout in seconds to microseconds, capped at 'maxBound' rather than
--   wrapping around: at most about 35 minutes on 32-bit systems.
microseconds :: Int -> Int
microseconds s
    | s > maxBound `div` 1000000 = maxBound
    | otherwise = s * 1000000

allocConfigForServer
    :: Settings
    -> (ByteString -> IO ())
    -> (ByteString -> STM () -> IO (Either () ()))
    -> IO ByteString
    -> (STM () -> IO (Either () ByteString))
    -> SockAddr
    -> SockAddr
    -> IO Config
allocConfigForServer Settings{..} send sendWith recv recvWith mysa peersa = do
    -- http2 flushes the buffer with 512 bytes left, and fails or hangs with
    -- one not larger than that.
    let wbufsiz = max 1024 settingsSendBufferSize
    buf <- mallocBytes wbufsiz
    (recvN, recvNWith) <- makeRecvNs recv recvWith
    let config =
            C.defaultConfig
                { C.confWriteBuffer = buf
                , C.confBufferSize = wbufsiz
                , C.confSendAll = send
                , C.confSendAllWith = Just sendWith
                , C.confReadN = recvN
                , C.confReadNWith = Just recvNWith
                , C.confPositionReadMaker = C.defaultPositionReadMaker
                , C.confTimeout = microseconds settingsTimeout
                , C.confMySockAddr = mysa
                , C.confPeerSockAddr = peersa
                }
    return config

-- | 'makeRecvN' over the receive, and the same over the one which gives
--   up, sharing what is left over.  One given up on part-way answers with
--   'Left', and what it had read is dropped.
makeRecvNs
    :: IO ByteString
    -> (STM () -> IO (Either () ByteString))
    -> IO (RecvN, Int -> STM () -> IO (Either () ByteString))
makeRecvNs recv recvWith = do
    stopRef <- newIORef Nothing
    gaveUpRef <- newIORef False
    let gaveUp = writeIORef gaveUpRef True >> return ""
        recv' = readIORef stopRef >>= maybe recv (\stop -> recvWith stop >>= either (const gaveUp) return)
    recvN <- makeRecvN "" recv'
    let recvNWith n stop = do
            writeIORef gaveUpRef False
            writeIORef stopRef $ Just stop
            bs <- recvN n `E.finally` writeIORef stopRef Nothing
            g <- readIORef gaveUpRef
            return $
                if g
                    then Left ()
                    else Right $ if BS.length bs == n then bs else ""
    return (recvN, recvNWith)

-- | Deallocating the resource of the simple configuration.
freeConfigForServer :: Config -> IO ()
freeConfigForServer conf = free $ C.confWriteBuffer conf

allocConfigForClient
    :: Int
    -> (ByteString -> IO ())
    -> (ByteString -> STM () -> IO (Either () ()))
    -> IO ByteString
    -> (STM () -> IO (Either () ByteString))
    -> SockAddr
    -> SockAddr
    -> IO Config
allocConfigForClient tout send sendWith recv recvWith mysa peersa = do
    let wbufsiz = settingsSendBufferSize defaultSettings
    buf <- mallocBytes wbufsiz
    (recvN, recvNWith) <- makeRecvNs recv recvWith
    let config =
            C.defaultConfig
                { C.confWriteBuffer = buf
                , C.confBufferSize = wbufsiz
                , C.confSendAll = send
                , C.confSendAllWith = Just sendWith
                , C.confReadN = recvN
                , C.confReadNWith = Just recvNWith
                , C.confPositionReadMaker = C.defaultPositionReadMaker
                , C.confTimeout = microseconds tout
                , C.confMySockAddr = mysa
                , C.confPeerSockAddr = peersa
                }
    return config

-- | Deallocating the resource of the simple configuration.
freeConfigForClient :: Config -> IO ()
freeConfigForClient conf = free $ C.confWriteBuffer conf
