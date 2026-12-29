module Main (
    main,
) where

import Data.Text.IO qualified as Text
import Hedger.Config (loadCatalog)
import Hedger.Runtime.Server (runServer)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stderr, stdout)

main :: IO ()
main = do
    -- Under systemd stdout is not a terminal, and would hold messages back until exit.
    hSetBuffering stdout LineBuffering
    result <- loadCatalog
    case result of
        Left problem -> Text.hPutStrLn stderr problem >> exitFailure
        Right configuration -> runServer configuration
