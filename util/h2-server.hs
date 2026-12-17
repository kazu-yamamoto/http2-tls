{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main (main) where

import Control.Monad (mfilter)
import Network.HTTP2.TLS.Server
import Network.TLS (Credentials (..), credentialLoadX509)
import Network.TLS.SessionTicket
import System.Console.GetOpt
import System.Environment
import System.Exit
import Text.Read (readMaybe)

import Common
import Monitor
import Server
import Signal

options :: [OptDescr (Options -> Options)]
options =
    [ Option
        ['l']
        ["key-log-file"]
        (ReqArg (\file o -> o{optKeyLogFile = Just file}) "<file>")
        "a file to store negotiated secrets"
    , Option
        ['c']
        ["cert"]
        (ReqArg (\fl o -> o{optCertFile = fl}) "<file>")
        "certificate file"
    , Option
        ['k']
        ["key"]
        (ReqArg (\fl o -> o{optKeyFile = fl}) "<file>")
        "key file"
    , Option
        ['m']
        ["monitor"]
        (NoArg (\o -> o{optMonitor = True}))
        "run thread monitor"
    , Option
        ['G']
        ["grace"]
        (ReqArg (\n o -> o{optGrace = mfilter (>= 0) $ readMaybe n}) "<seconds>")
        "wait for connections after a stop (0: close at once, default: 30)"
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

serverOpts :: [String] -> IO (Options, [String])
serverOpts argv =
    case getOpt Permute options argv of
        (o, n, []) -> return (foldl (flip id) defaultOptions o, n)
        (_, _, errs) -> showUsageAndExit $ concat errs

data Options = Options
    { optKeyLogFile :: Maybe FilePath
    , optCertFile :: FilePath
    , optKeyFile :: FilePath
    , optMonitor :: Bool
    , optGrace :: Maybe Int
    , optIdleTimeout :: Maybe Int
    }
    deriving (Show)

defaultOptions :: Options
defaultOptions =
    Options
        { optKeyLogFile = Nothing
        , optCertFile = "servercert.pem"
        , optKeyFile = "serverkey.pem"
        , optMonitor = False
        , optGrace = Just 30
        , optIdleTimeout = Just 30
        }

usage :: String
usage = "Usage: h2-server [OPTION] <addr> <port>"

main :: IO ()
main = reportingIOErrors $ do
    args <- getArgs
    (Options{..}, ips) <- serverOpts args
    (host, port) <- case ips of
        [h, p] -> return (h, p)
        _ -> showUsageAndExit usage
    grace <- maybe (showUsageAndExit "--grace takes seconds") return optGrace
    idle <- maybe (showUsageAndExit "--idle-timeout takes seconds") return optIdleTimeout
    cred@(!_cc, !_priv) <-
        credentialLoadX509 optCertFile optKeyFile >>= either showUsageAndExit return
    sm <- newSessionTicketManager defaultConfig
    let keylog = case optKeyLogFile of
            Nothing -> settingsKeyLogger defaultSettings
            Just file -> \msg -> appendFile file (msg ++ "\n")
        settings =
            defaultSettings
                { settingsKeyLogger = keylog
                , settingsSessionManager = sm
                , settingsEarlyDataSize = 4096
                , settingsGracefulShutdownTimeout = Just grace
                , settingsTimeout = idle
                , settingsInstallShutdownHandler = onInterrupt
                }
        creds = Credentials [cred]
    -- The first signal stops the server gracefully, a second one ends
    -- the process.
    withMonitor optMonitor $ run settings creds host (read port) server

