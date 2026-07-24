module Main where

import GHC.Debug.Types.Closures (ClosureType)
import InvestigationDriver
import PhaseHandshake
import Test.Tasty
import Test.Tasty.HUnit
import ThunkInspection

main :: IO ()
main = investigationEntryPoint (defaultMain tests)

tests :: TestTree
tests = testGroup "suspended function heap investigation"
  [ testCase "heap phases show why NFData (a -> b) was removed (deepseq #16)" assertObservationPhases
  ]

assertObservationPhases :: Assertion
assertObservationPhases = do
  photographs <- runInvestigation
  case photographs of
    [suspended, afterWhnf, afterApply] -> do
      map photographPhase photographs @?= allPhases
      assertBool
        "freshly built: the partial application itself is a thunk"
        (isThunkClosureType (photographRootType suspended))
      assertBool
        "after rwhnf (what rnf on functions did): the function is a value in WHNF"
        (isFunctionClosureType (photographRootType afterWhnf))
      assertBool
        "after rwhnf the captured sum must STILL be an unevaluated thunk; \
        \this is exactly why NFData (a -> b) cannot be implemented properly"
        (anyThunkReachable afterWhnf)
      assertBool
        "after actually applying the function no thunk remains reachable"
        (not (anyThunkReachable afterApply))
    unexpected ->
      assertFailure ("expected one photograph per phase, got " <> show (length unexpected))

anyThunkReachable :: PhasePhotograph -> Bool
anyThunkReachable photograph = any isThunkClosureType (reachableTypesOf photograph)

reachableTypesOf :: PhasePhotograph -> [ClosureType]
reachableTypesOf = photographReachableTypes
