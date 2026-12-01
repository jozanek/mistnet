-- | Run mistnet as a child process.
--
-- The tests do not use the mistnet executable. With
-- @build-tool-depends: mistnet:mistnet@, hdb cannot load this project:
-- hie-bios loads all components in one multi-component REPL, and then
-- cabal cannot build the executable. So the test executable runs
-- 'Cli.main' itself when its first argument is 'cliMarker'. The mistnet
-- executable is only @main = Cli.main@, so the tests run the same code.
module MistnetProcess
  ( mistnetProcess
  , runAsMistnetOr
  ) where

import Mistnet.Cli qualified as Cli
import System.Environment (getArgs, getExecutablePath, withArgs, withProgName)
import System.Process (CreateProcess, proc)

-- | The first argument that makes the test executable run mistnet.
cliMarker :: String
cliMarker = "--run-as-mistnet"

-- | A process that runs mistnet with these arguments.
mistnetProcess :: [String] -> IO CreateProcess
mistnetProcess arguments = do
  self <- getExecutablePath
  pure (proc self (cliMarker : arguments))

-- | Run mistnet when the first argument is 'cliMarker'. Else run the tests.
runAsMistnetOr :: IO () -> IO ()
runAsMistnetOr tests = do
  arguments <- getArgs
  case arguments of
    first : rest | first == cliMarker -> withProgName "mistnet" (withArgs rest Cli.main)
    _ -> tests
