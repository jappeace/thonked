module Main where

import InvestigationDriver

main :: IO ()
main = investigationEntryPoint printInvestigation

printInvestigation :: IO ()
printInvestigation = do
  photographs <- runInvestigation
  mapM_ (putStrLn . renderPhotographReport) photographs
