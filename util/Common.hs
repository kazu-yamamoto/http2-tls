module Common (reportingIOErrors) where

import qualified Control.Exception as E
import System.Environment (getProgName)
import System.Exit
import System.IO

-- | Reporting an 'E.IOException' (a refused connection, a port in use)
--   in one line, without a backtrace, and exiting with 1.
reportingIOErrors :: IO a -> IO a
reportingIOErrors = E.handle $ \e -> do
    name <- getProgName
    hPutStrLn stderr $ name ++ ": " ++ show (e :: E.IOException)
    exitWith $ ExitFailure 1
