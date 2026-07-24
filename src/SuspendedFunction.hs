-- | The debuggee: builds a suspended function, a partial application
-- of @(+)@ to an unevaluated @sum@, and walks it through the three
-- observation phases of 'ObservationPhase' while the debugger
-- photographs the heap from another process.
--
-- This is the subject of deepseq issue #16
-- (https://github.com/haskell/deepseq/issues/16): the
-- @NFData (a -> b)@ instance (rnf = rwhnf, deprecated since deepseq
-- 1.5.2.0 but never removed) can only WHNF-force a function value,
-- it can never reach the thunks captured in the function's
-- environment, so @force@ on a function silently does not normalise.
--
-- Decision: compile this module with -O0 (module pragma) so GHC does
-- not float, inline or eagerly evaluate the subject; the whole point
-- is to look at the naive thunk structure. The NOINLINE pragma keeps
-- the builder opaque to the -O2 modules importing it.
{-# OPTIONS_GHC -O0 #-}
module SuspendedFunction
  ( debuggeeMain
  , debuggeeRoleName
  , capturedUpperBound
  , expectedApplyResult
  ) where

import Control.DeepSeq (rwhnf)
import Control.Exception (evaluate)
import Control.Monad (unless)
import GHC.Debug.Stub (Box(..), saveClosures, withGhcDebugUnix)
import PhaseHandshake

-- | Argument list length of the captured, unevaluated 'sum'.
capturedUpperBound :: Int
capturedUpperBound = 100_000

-- | What @suspendedFunction 1@ must evaluate to.
expectedApplyResult :: Int
expectedApplyResult = sum [1 .. capturedUpperBound] + 1

-- | argv[0] marker under which the debuggee role is entered.
debuggeeRoleName :: String
debuggeeRoleName = "ghc-debug-debuggee"

-- | Returns @(+)@ through an opaque IO boundary so the caller cannot
-- see the function's arity. Measured: when the partial application is
-- written literally as @(+) (sum [1 .. n])@, GHC eta-expands it even
-- at -O0 and the "suspended function" is born as a FUN_1_0 closure,
-- never a thunk, making WHNF forcing a literal no-op. With the
-- operation opaque the partial application stays a genuine THUNK, so
-- the photographs also show what forcing to WHNF does (thunk becomes
-- a PAP) and what it cannot do (reach the captured sum).
{-# NOINLINE chooseBinaryOperation #-}
chooseBinaryOperation :: IO (Int -> Int -> Int)
chooseBinaryOperation = pure (+)

{-# NOINLINE buildSuspendedFunction #-}
buildSuspendedFunction :: (Int -> Int -> Int) -> Int -> IO (Int -> Int)
buildSuspendedFunction binaryOperation upperBound =
  pure (binaryOperation (sum [1 .. upperBound]))

debuggeeMain :: FilePath -> FilePath -> IO ()
debuggeeMain socketPath handshakeDirectory =
  withGhcDebugUnix socketPath (walkObservationPhases handshakeDirectory)

walkObservationPhases :: FilePath -> IO ()
walkObservationPhases handshakeDirectory = do
  binaryOperation <- chooseBinaryOperation
  suspendedFunction <- buildSuspendedFunction binaryOperation capturedUpperBound
  saveClosures [Box suspendedFunction]
  announcePhaseReached handshakeDirectory SuspendedPhase
  awaitPhaseRelease handshakeDirectory SuspendedPhase
  -- Exactly what the instance does (rnf = rwhnf, deprecated since
  -- deepseq 1.5.2.0 but never removed). This forces the partial
  -- application to WHNF but cannot touch the captured sum.
  _ <- evaluate (rwhnf suspendedFunction)
  announcePhaseReached handshakeDirectory AfterWhnfPhase
  awaitPhaseRelease handshakeDirectory AfterWhnfPhase
  applyResult <- evaluate (suspendedFunction 1)
  unless (applyResult == expectedApplyResult) $
    error ("walkObservationPhases: unexpected apply result " <> show applyResult)
  announcePhaseReached handshakeDirectory AfterApplyPhase
  awaitPhaseRelease handshakeDirectory AfterApplyPhase
  awaitExitAllowed handshakeDirectory
