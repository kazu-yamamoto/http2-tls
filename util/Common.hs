module Common (reportingIOErrors) where

import qualified Control.Exception as E
import System.Environment (getProgName)
import System.Exit
import System.IO

-- | Reporting an 'E.IOException' (a refused connection, a port in use)
--   in one line, without a backtrace, and exiting with 1.  So does the
--   second Ctrl-C on Windows, thrown by "Signal" as 'E.UserInterrupt'.
reportingIOErrors :: IO a -> IO a
reportingIOErrors = E.handleJust interrupt (\_ -> exitWith $ ExitFailure 1) . E.handle report
  where
    interrupt e = if e == E.UserInterrupt then Just () else Nothing
    report e = do
        name <- getProgName
        hPutStrLn stderr $ name ++ ": " ++ show (e :: E.IOException)
        exitWith $ ExitFailure 1
