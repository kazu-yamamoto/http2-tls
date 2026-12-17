{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

module Client where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.Maybe (isJust)
import Data.UnixTime
import Foreign.C.Types
import Network.HTTP.Types
import System.IO
import System.IO.Error (isEOFError)
import qualified System.ThreadManager as T
import Text.Printf

import Network.HTTP2.Client

import Monitor

data Options = Options
    { optPerformance :: Int
    , optNumOfReqs :: Int
    , optMonitor :: Bool
    , optInteractive :: Bool
    , optKeyLogFile :: Maybe FilePath
    , optValidate :: Bool
    , optResumption :: Bool
    , opt0RTT :: Bool
    , optTimeout :: Maybe Int
    , optIdleTimeout :: Maybe Int
    }
    deriving (Show)

client :: Options -> [Path] -> Client ()
client Options{..} paths sendRequest _aux = do
    labelMe "h2 client"
    let cli
            | optPerformance /= 0 = clientPF optPerformance sendRequest
            | otherwise = clientNReqs optNumOfReqs sendRequest
    ex <- E.try $ mapConcurrentlyManaged_ cli paths
    case ex of
        Right () -> return ()
        Left e -> print (e :: HTTP2Error)

-- | Like 'mapConcurrently_' of async: the first failure is thrown, and the
--   threads still running are killed by the manager.
mapConcurrentlyManaged_ :: (a -> IO ()) -> [a] -> IO ()
mapConcurrentlyManaged_ f xs = T.withThreadManager 1000000 $ \mgr -> do
    ms <- mapM (T.forkManagedResult mgr "h2 client request" . f) xs
    r <- atomically $ do
        rs <- mapM T.pollManagedSTM ms
        case [e | Just (Left e) <- rs] of
            e : _ -> return $ Left e
            []
                | all isJust rs -> return $ Right ()
                | otherwise -> retry
    either E.throwIO return r

clientNReqs :: Int -> SendRequest -> Path -> IO ()
clientNReqs n0 sendRequest path = do
    labelMe "h2 client N requests"
    loop n0
  where
    req = requestNoBody methodGet path []
    loop 0 = return ()
    loop n = do
        sendRequest req $ \rsp -> do
            print $ responseStatus rsp
            getResponseBodyChunk rsp >>= C8.putStrLn
        loop (n - 1)

-- Path is dummy
clientPF :: Int -> SendRequest -> Path -> IO ()
clientPF n sendRequest _ = do
    labelMe "h2 client performance"
    t1 <- getUnixTime
    sendRequest req loop
    t2 <- getUnixTime
    printThroughput t1 t2 n
  where
    req = requestNoBody methodGet path []
    path = "/perf/" <> C8.pack (show n)
    loop rsp = do
        bs <- getResponseBodyChunk rsp
        when (bs /= "") $ loop rsp

printThroughput :: UnixTime -> UnixTime -> Int -> IO ()
printThroughput t1 t2 n =
    printf
        "Throughput %.2f Mbps (%d bytes in %d msecs)\n"
        bytesPerSeconds
        n
        millisecs
  where
    UnixDiffTime (CTime s) u = t2 `diffUnixTime` t1
    millisecs :: Int
    millisecs = fromIntegral s * 1000 + fromIntegral u `div` 1000
    bytesPerSeconds :: Double
    bytesPerSeconds =
        fromIntegral n
            * (1000 :: Double)
            * 8
            / fromIntegral millisecs
            / 1024
            / 1024

console
    :: Options -> [ByteString] -> IO () -> Aux -> IO ()
console _opt paths cli aux = do
    putStrLn "q -- quit"
    putStrLn "g -- get"
    putStrLn "p -- ping"
    loop
  where
    loop = do
        hSetBuffering stdout NoBuffering
        putStr "> "
        hSetBuffering stdout LineBuffering
        -- EOF quits
        ml <- E.tryJust (guard . isEOFError) getLine
        case ml of
            Left () -> putStrLn "bye"
            Right "q" -> putStrLn "bye"
            Right "g" -> do
                mapM_ (\p -> putStrLn $ "GET " ++ C8.unpack p) paths
                cli
                loop
            Right "p" -> do
                putStrLn "Ping"
                auxSendPing aux
                loop
            Right _ -> do
                putStrLn "No such command"
                loop
