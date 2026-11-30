{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main (main) where

import Network.HTTP2.TLS.Server
import Network.TLS (Credentials (..), credentialLoadX509)
import Network.TLS.SessionTicket
import System.Console.GetOpt
import System.Environment
import System.Exit
import Text.Read (readMaybe)

import Common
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
        ['G']
        ["grace"]
        (ReqArg (\n o -> o{optGrace = Just $ readMaybe n}) "<seconds>")
        "on a stop, kill connections still there after this (default: wait)"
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
    , optGrace :: Maybe (Maybe Int)
    }
    deriving (Show)

defaultOptions :: Options
defaultOptions =
    Options
        { optKeyLogFile = Nothing
        , optCertFile = "servercert.pem"
        , optKeyFile = "serverkey.pem"
        , optGrace = Nothing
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
    grace <- case optGrace of
        Nothing -> return Nothing
        Just Nothing -> showUsageAndExit "--grace takes seconds"
        Just g -> return g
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
                , settingsGracefulShutdownTimeout = grace
                , settingsInstallShutdownHandler = onInterrupt
                }
        creds = Credentials [cred]
    -- The first signal stops the server gracefully, a second one ends
    -- the process.
    run settings creds host (read port) server

