{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

module Main where

import Control.Concurrent.STM
import Control.Monad
import qualified Data.ByteString.Char8 as C8
import Data.IORef
import Network.HTTP2.TLS.Client
import Network.TLS
import System.Console.GetOpt
import System.Environment
import System.Exit
import Text.Read (readMaybe)

import Network.HTTP2.Client (Path)

import Client
import Common
import Monitor
import Signal

defaultOptions :: Options
defaultOptions =
    Options
        { optPerformance = 0
        , optNumOfReqs = 1
        , optMonitor = False
        , optInteractive = False
        , optKeyLogFile = Nothing
        , optValidate = False
        , optResumption = False
        , opt0RTT = False
        , optTimeout = Just 30
        , optIdleTimeout = Just 30
        }

usage :: String
usage = "Usage: h2-client [OPTION] addr port [path]"

options :: [OptDescr (Options -> Options)]
options =
    [ Option
        ['t']
        ["performance"]
        (ReqArg (\n o -> o{optPerformance = read n}) "<size>")
        "measure performance"
    , Option
        ['n']
        ["number-of-requests"]
        (ReqArg (\n o -> o{optNumOfReqs = read n}) "<n>")
        "specify the number of requests"
    , Option
        ['m']
        ["monitor"]
        (NoArg (\opts -> opts{optMonitor = True}))
        "run thread monitor"
    , Option
        ['i']
        ["interactive"]
        (NoArg (\o -> o{optInteractive = True}))
        "enter interactive mode"
    , Option
        ['l']
        ["key-log-file"]
        (ReqArg (\file o -> o{optKeyLogFile = Just file}) "<file>")
        "a file to store negotiated secrets"
    , Option
        ['e']
        ["validate"]
        (NoArg (\o -> o{optValidate = True}))
        "validate server's certificate"
    , Option
        ['R']
        ["resumption"]
        (NoArg (\o -> o{optResumption = True}))
        "try session resumption"
    , Option
        ['Z']
        ["0rtt"]
        (NoArg (\o -> o{opt0RTT = True}))
        "try sending early data"
    , Option
        ['T']
        ["timeout"]
        (ReqArg (\n o -> o{optTimeout = readMaybe n}) "<seconds>")
        "give up a connection after this (0: never, default: 30; not with -i)"
    , Option
        ['I']
        ["idle-timeout"]
        (ReqArg (\n o -> o{optIdleTimeout = mfilter (>= 0) $ readMaybe n}) "<seconds>")
        "give up a connection idle for this (0: never, default: 30)"
    ]

showUsageAndExit :: String -> IO a
showUsageAndExit msg = do
    putStrLn msg
    putStrLn $ usageInfo usage options
    exitWith $ ExitFailure 2

clientOpts :: [String] -> IO (Options, [String])
clientOpts argv =
    case getOpt Permute options argv of
        (o, n, []) -> return (foldl (flip id) defaultOptions o, n)
        (_, _, errs) -> showUsageAndExit $ concat errs

main :: IO ()
main = reportingIOErrors $ do
    args <- getArgs
    (opts, ips) <- clientOpts args
    (host, port, paths) <- case ips of
        [] -> showUsageAndExit usage
        _ : [] -> showUsageAndExit usage
        h : p : [] -> return (h, read p, ["/"])
        h : p : ps -> return (h, read p, C8.pack <$> ps)
    timeout <-
        maybe (showUsageAndExit "--timeout takes seconds") return $ optTimeout opts
    idle <-
        maybe (showUsageAndExit "--idle-timeout takes seconds") return $ optIdleTimeout opts
    withMonitor (optMonitor opts) $ do
        ref <- newIORef Nothing
        let keylog = case optKeyLogFile opts of
                Nothing -> settingsKeyLogger defaultSettings
                Just file -> \msg -> appendFile file (msg ++ "\n")
            settings =
                defaultSettings
                    { settingsValidateCert = optValidate opts
                    , settingsKeyLogger = keylog
                    , settingsSessionManager = sessionRef ref
                    , settingsTimeout = idle
                    }
        -- The first Ctrl-C gives up, closing the connection with GOAWAY;
        -- a second one ends the process.
        interrupted <- newTVarIO False
        onInterrupt $ atomically $ writeTVar interrupted True
        let interrupt = readTVar interrupted >>= check
            go settings' = do
                limit <-
                    if optInteractive opts
                        then return retry
                        else deadline timeout
                r <-
                    runWith
                        (defaultClientConfig settings' $ defaultAuthority host)
                        settings'
                        host
                        port
                        (client' opts paths)
                        ((Interrupted <$ interrupt) `orElse` (TimedOut <$ limit))
                case r of
                    Right () -> return ()
                    Left TimedOut -> do
                        putStrLn "Gave up: timeout"
                        exitWith $ ExitFailure 124
                    Left Interrupted -> do
                        putStrLn "Gave up: interrupted"
                        exitWith $ ExitFailure 130
        go settings
        when (optResumption opts || opt0RTT opts) $ do
            mr <- readIORef ref
            case mr of
                Nothing -> do
                    putStrLn "No session data"
                    exitFailure
                _ -> do
                    let settings2 =
                            defaultSettings
                                { settingsValidateCert = optValidate opts
                                , settingsKeyLogger = keylog
                                , settingsWantSessionResume = mr
                                , settingsUseEarlyData = opt0RTT opts
                                , settingsTimeout = idle
                                }
                    go settings2

sessionRef :: IORef (Maybe (SessionID, SessionData)) -> SessionManager
sessionRef ref =
    noSessionManager
        { sessionEstablish = \sid sdata -> do
            writeIORef ref $ Just (sid, sdata)
            return Nothing
        }

client' :: Options -> [Path] -> Client ()
client' opts paths sendRequest _aux
    | optInteractive opts = do
        let action = client opts paths sendRequest _aux
        console opts paths action _aux
        return ()
    | otherwise = client opts paths sendRequest _aux

-- | A give-up which fires once the seconds given have passed; with zero
-- or less, it never fires.
deadline :: Int -> IO (STM ())
deadline n
    | n <= 0 = return retry
    | otherwise = do
        tv <- registerDelay $ min n 2000 * 1000000
        return $ readTVar tv >>= check

data GaveUp = TimedOut | Interrupted
