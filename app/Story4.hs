module Main where

import Stories.S4.Quests qualified as Q
import System.Environment (getArgs)
import TimeQuest (timeQuest)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> timeQuest $ do
      mapM_ Q.runQuest [1 .. 3]
      putStrLn $ replicate 80 '-'
      putStrLn "Completed all quests, total time:"
    (x : _) -> Q.runQuest (read x)
