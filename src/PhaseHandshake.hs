-- | File based synchronisation between the debuggee process and the
-- debugger process. The debuggee announces it reached an observation
-- phase and then blocks until the debugger releases it, giving the
-- debugger a stable heap to photograph.
module PhaseHandshake
  ( ObservationPhase(..)
  , allPhases
  , phaseSlug
  , announcePhaseReached
  , awaitPhaseRelease
  , awaitPhaseReached
  , releasePhase
  , announceExitAllowed
  , awaitExitAllowed
  ) where

import Control.Concurrent (threadDelay)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

-- | The three moments we photograph the suspended function's heap:
-- freshly built (a thunk), after WHNF forcing it (what the
-- @NFData (a -> b)@ instance deprecated by deepseq issue #16 amounts
-- to), and after actually applying the function to an argument.
data ObservationPhase
  = SuspendedPhase
  | AfterWhnfPhase
  | AfterApplyPhase
  deriving stock (Show, Eq, Enum, Bounded)

allPhases :: [ObservationPhase]
allPhases = [minBound .. maxBound]

phaseSlug :: ObservationPhase -> String
phaseSlug phase = case phase of
  SuspendedPhase -> "suspended"
  AfterWhnfPhase -> "after-whnf"
  AfterApplyPhase -> "after-apply"

readyFile :: FilePath -> ObservationPhase -> FilePath
readyFile handshakeDirectory phase =
  handshakeDirectory </> (phaseSlug phase <> ".ready")

doneFile :: FilePath -> ObservationPhase -> FilePath
doneFile handshakeDirectory phase =
  handshakeDirectory </> (phaseSlug phase <> ".done")

exitFile :: FilePath -> FilePath
exitFile handshakeDirectory = handshakeDirectory </> "exit.allowed"

-- | Debuggee side: mark the phase as reached so the debugger may pause
-- the process and photograph the heap.
announcePhaseReached :: FilePath -> ObservationPhase -> IO ()
announcePhaseReached handshakeDirectory phase =
  writeFile (readyFile handshakeDirectory phase) ""

-- | Debuggee side: block until the debugger finished photographing.
awaitPhaseRelease :: FilePath -> ObservationPhase -> IO ()
awaitPhaseRelease handshakeDirectory phase =
  awaitFile (doneFile handshakeDirectory phase)

-- | Debugger side: block until the debuggee reached the phase.
awaitPhaseReached :: FilePath -> ObservationPhase -> IO ()
awaitPhaseReached handshakeDirectory phase =
  awaitFile (readyFile handshakeDirectory phase)

-- | Debugger side: let the debuggee continue to the next phase.
releasePhase :: FilePath -> ObservationPhase -> IO ()
releasePhase handshakeDirectory phase =
  writeFile (doneFile handshakeDirectory phase) ""

-- | Debugger side: written only after the ghc-debug connection is
-- closed, so the debuggee never disappears under a live connection.
announceExitAllowed :: FilePath -> IO ()
announceExitAllowed handshakeDirectory =
  writeFile (exitFile handshakeDirectory) ""

-- | Debuggee side: block until the debugger disconnected.
awaitExitAllowed :: FilePath -> IO ()
awaitExitAllowed handshakeDirectory = awaitFile (exitFile handshakeDirectory)

pollIntervalMicroseconds :: Int
pollIntervalMicroseconds = 50_000

-- | 120 seconds at 50ms per poll.
pollAttemptLimit :: Int
pollAttemptLimit = 2400

awaitFile :: FilePath -> IO ()
awaitFile path = awaitFileAttempts path pollAttemptLimit

-- | Poll for a file, crash loudly on timeout so a wedged process can
-- never make the pipeline hang silently.
awaitFileAttempts :: FilePath -> Int -> IO ()
awaitFileAttempts path attemptsLeft =
  if attemptsLeft <= 0
    then error ("awaitFileAttempts: timed out waiting for " <> path)
    else do
      exists <- doesFileExist path
      if exists
        then pure ()
        else do
          threadDelay pollIntervalMicroseconds
          awaitFileAttempts path (attemptsLeft - 1)
