{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main (main) where

import Network.HTTP2.TLS.Server
import Network.TLS (Credentials (..), credentialLoadX509)
import Network.TLS.SessionTicket
import System.Console.GetOpt
import System.Environment
import System.IO (hPutStrLn, stderr)

import Common
import Monitor
import Server
import Signal

options :: [OptDescr (Opt Options)]
options =
    [ Option
        ['l']
        ["key-log-file"]
        (ReqArg (\file o -> Right o{optKeyLogFile = Just file}) "<file>")
        "a file to store negotiated secrets"
    , Option
        ['c']
        ["cert"]
        (ReqArg (\fl o -> Right o{optCertFile = fl}) "<file>")
        "certificate file"
    , Option
        ['k']
        ["key"]
        (ReqArg (\fl o -> Right o{optKeyFile = fl}) "<file>")
        "key file"
    , Option
        ['m']
        ["monitor"]
        (NoArg (\o -> Right o{optMonitor = True}))
        "run thread monitor"
    , Option
        ['G']
        ["grace"]
        (ReqArg (numArg "grace" $ \n o -> o{optGrace = n}) "<sec>")
        "wait for connections after a stop (0: close at once, default: 30)"
    , Option
        ['I']
        ["idle-timeout"]
        (ReqArg (numArg "idle timeout" $ \n o -> o{optIdleTimeout = n}) "<sec>")
        "give up a connection idle for this (0: never, default: 30)"
    ]

showUsageAndExit :: String -> IO a
showUsageAndExit = exitUsage usage options

serverOpts :: [String] -> IO (Options, [String])
serverOpts = parseOpts usage options defaultOptions

data Options = Options
    { optKeyLogFile :: Maybe FilePath
    , optCertFile :: FilePath
    , optKeyFile :: FilePath
    , optMonitor :: Bool
    , optGrace :: Int
    , optIdleTimeout :: Int
    }
    deriving (Show)

defaultOptions :: Options
defaultOptions =
    Options
        { optKeyLogFile = Nothing
        , optCertFile = "servercert.pem"
        , optKeyFile = "serverkey.pem"
        , optMonitor = False
        , optGrace = 30
        , optIdleTimeout = 30
        }

usage :: String
usage = "Usage: h2-server [OPTION] addr port"

main :: IO ()
main = reportingErrors libError $ do
    args <- getArgs
    (Options{..}, ips) <- serverOpts args
    (host, p) <- case ips of
        [h, p] -> return (h, p)
        _ -> showUsageAndExit ""
    port <- either showUsageAndExit return $ positiveArg "port" const p 0
    cred@(!_cc, !_priv) <-
        credentialLoadX509 optCertFile optKeyFile
            >>= either (exitError . (("cannot load " ++ optCertFile ++ ": ") ++)) return
    sm <- newSessionTicketManager defaultConfig
    let keylog = case optKeyLogFile of
            Nothing -> settingsKeyLogger defaultSettings
            Just file -> \msg -> appendFile file (msg ++ "\n")
        settings =
            defaultSettings
                { settingsKeyLogger = keylog
                , settingsSessionManager = sm
                , settingsEarlyDataSize = 4096
                , settingsGracefulShutdownTimeout = Just optGrace
                , settingsTimeout = optIdleTimeout
                , settingsInstallShutdownHandler = \stop -> onInterrupt $ do
                    hPutStrLn stderr "stopping"
                    stop
                }
        creds = Credentials [cred]
    -- The first signal stops the server gracefully, a second one ends
    -- the process.
    withMonitor optMonitor $ run settings creds host port server
    hPutStrLn stderr "stopped"
