-- | Orchestrates the investigation: re-executes the current binary as
-- the ghc-debug instrumented debuggee, connects to it as debugger and
-- photographs the saved closure at every observation phase.
module InvestigationDriver
  ( runInvestigation
  , investigationEntryPoint
  , renderPhotographReport
  ) where

import Control.Monad (unless)
import GHC.Debug.Client (Debuggee, withDebuggeeConnect)
import PhaseHandshake
import SuspendedFunction (debuggeeMain, debuggeeRoleName)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (Handle)
import System.IO.Temp (getCanonicalTemporaryDirectory, withSystemTempDirectory, withTempDirectory)
import System.Process (ProcessHandle, proc, waitForProcess, withCreateProcess)
import ThunkInspection

-- | Every executable that calls 'runInvestigation' must wrap its main
-- in this: 'runInvestigation' re-executes the current binary with the
-- debuggee role arguments, so the binary has to recognise them before
-- doing anything else (including before tasty parses arguments).
investigationEntryPoint :: IO () -> IO ()
investigationEntryPoint fallbackMain = do
  arguments <- getArgs
  case arguments of
    [roleName, socketPath, handshakeDirectory] ->
      if roleName == debuggeeRoleName
        then debuggeeMain socketPath handshakeDirectory
        else fallbackMain
    _ -> fallbackMain

-- | Spawn the debuggee, photograph all phases, and make sure the
-- debuggee terminated cleanly. Returns one photograph per
-- 'ObservationPhase', in 'allPhases' order.
runInvestigation :: IO [PhasePhotograph]
runInvestigation =
  withSystemTempDirectory "thonked-investigation" runInvestigationInWorkDirectory

runInvestigationInWorkDirectory :: FilePath -> IO [PhasePhotograph]
runInvestigationInWorkDirectory workDirectory = do
  baseDirectory <- socketBaseDirectory
  withTempDirectory baseDirectory "thonked-socket" (investigateInDirectory workDirectory)

-- Decision: unix domain socket paths are limited to roughly 108 bytes
-- by the kernel, but TMPDIR can be arbitrarily deep (sandboxes nest it
-- heavily). So the handshake files live in the system temp directory,
-- while the ghc-debug socket gets its own temp directory under a base
-- that is only the system temp when that is short enough, and /tmp
-- otherwise. Alternatives considered: XDG_RUNTIME_DIR (absent in nix
-- build sandboxes), ghc-debug's socketDirectory (HOME based, HOME is
-- not writable in nix build sandboxes).
socketBaseDirectory :: IO FilePath
socketBaseDirectory = do
  systemTemporaryDirectory <- getCanonicalTemporaryDirectory
  if length systemTemporaryDirectory <= 50
    then pure systemTemporaryDirectory
    else pure "/tmp"

-- | Conservative bound: linux allows 108 byte socket paths, macOS 104.
unixSocketPathLimit :: Int
unixSocketPathLimit = 104

assertSocketPathFits :: FilePath -> IO ()
assertSocketPathFits socketPath =
  unless (length socketPath < unixSocketPathLimit) $
    error ("assertSocketPathFits: socket path exceeds the kernel limit of "
           <> show unixSocketPathLimit <> " bytes: " <> socketPath)

investigateInDirectory :: FilePath -> FilePath -> IO [PhasePhotograph]
investigateInDirectory workDirectory socketDirectory = do
  let socketPath = socketDirectory </> "ghc-debug.socket"
  assertSocketPathFits socketPath
  executablePath <- getExecutablePath
  let debuggeeProcess =
        proc executablePath [debuggeeRoleName, socketPath, workDirectory]
  withCreateProcess debuggeeProcess (photographAllPhases socketPath workDirectory)

photographAllPhases
  :: FilePath
  -> FilePath
  -> Maybe Handle
  -> Maybe Handle
  -> Maybe Handle
  -> ProcessHandle
  -> IO [PhasePhotograph]
photographAllPhases socketPath workDirectory _stdinHandle _stdoutHandle _stderrHandle processHandle = do
  -- The ready file is written after the debug socket is listening and
  -- the closure is saved, so connecting afterwards cannot race.
  awaitPhaseReached workDirectory SuspendedPhase
  photographs <- withDebuggeeConnect socketPath (photographEachPhase workDirectory)
  announceExitAllowed workDirectory
  exitCode <- waitForProcess processHandle
  unless (exitCode == ExitSuccess) $
    error ("photographAllPhases: debuggee exited with " <> show exitCode)
  pure photographs

photographEachPhase :: FilePath -> Debuggee -> IO [PhasePhotograph]
photographEachPhase workDirectory debuggee =
  mapM (photographPhaseThenRelease workDirectory debuggee) allPhases

photographPhaseThenRelease :: FilePath -> Debuggee -> ObservationPhase -> IO PhasePhotograph
photographPhaseThenRelease workDirectory debuggee phase = do
  awaitPhaseReached workDirectory phase
  photograph <- photographSavedClosure phase debuggee
  releasePhase workDirectory phase
  pure photograph

renderPhotographReport :: PhasePhotograph -> String
renderPhotographReport photograph = unlines
  [ "=== " <> phaseSlug (photographPhase photograph) <> " ==="
  , "root closure type (indirections followed): " <> show (photographRootType photograph)
  , "reachable closure type census: " <> show (closureTypeCensus (photographReachableTypes photograph))
  , ""
  , photographRendered photograph
  ]
