module Main where

import Events.Y2025.Quests qualified as Q
import System.Environment (getArgs)
import TimeQuest (timeQuest)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> timeQuest $ do
      mapM_ Q.runQuest [1 .. 20]
      putStrLn $ replicate 80 '-'
      putStrLn "Completed all quests, total time:"
    (x : _) -> Q.runQuest (read x)
