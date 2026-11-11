module Main (main) where

import Control.Exception (SomeException, catch)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (stderr, stdin, hIsTerminalDevice)
import System.Process (readProcess)

import Help 
import Lib (runProgramWithLog)

main :: IO ()
main = do
  args <- getArgs
  case args of
    -- Outputs available types
    ["-t"] -> TIO.putStrLn helpTypes
    -- Signatures of a primitive, or every primitive mentioning a type.
    -- E.g. `hsst -h String` or `hsst -h map`
    ["-h", q] -> printOrDie $ help (T.pack q)
    -- Empty `-h` flag - print out all help, sorted by prim name
    ["-h"] -> printOrDie $ help T.empty
    [src] -> do
      -- When stdin is piped or passed in, use it.
      -- isTty means nothing to read from stdin, use pasteboard contents in that case.
      isTty  <- hIsTerminalDevice stdin
      stdin_ <- if isTty then readPasteboard else TIO.getContents
      -- For now, eval is still pure.
      -- tee's log goes to stderr, program result to stdout
      case runProgramWithLog (T.pack src) stdin_ of
        Right (out, logs) -> do
          mapM_ (TIO.hPutStrLn stderr) logs
          TIO.putStrLn out
        Left  err -> TIO.hPutStrLn stderr err >> exitFailure
    _ -> do
      TIO.hPutStrLn stderr "usage: hsst '<program>'\n       hsst -h <primitive | Type>"
      exitFailure

printOrDie :: Either T.Text T.Text -> IO ()
printOrDie r = case r of
  Right out -> TIO.putStrLn out
  Left  err -> TIO.hPutStrLn stderr err >> exitFailure

-- pasteboard or empty string.
readPasteboard :: IO T.Text
readPasteboard =
  (T.pack <$> readProcess "pbpaste" [] "") `catch` \(_ :: SomeException) -> pure ""
