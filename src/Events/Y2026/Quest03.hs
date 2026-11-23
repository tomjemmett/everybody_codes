module Events.Y2026.Quest03 where

import Common
import Control.Parallel.Strategies (parMap, rseq)
import Data.Char (digitToInt)
import Data.List (find)
import Data.Maybe (catMaybes, isNothing)
import ECSolution (getInput)
import Text.Parsec qualified as P
import Text.Parsec.String (Parser)

quest03 :: String -> IO (Int, Int, Int)
quest03 = getInput 2026 3 part12 part12 part3

part12 :: String -> Int
part12 = sum . parMap rseq calculateVote . parseInput

part3 :: String -> Int
part3 = sum . parMap rseq go . parseInput
  where
    go (i, j) = case r of
      Nothing -> v
      Just _ -> 0
      where
        k = read j :: Int
        v = calculateVote (i, j)
        r = find ((== v) . calculateVote . (i,) . show) [(v - 1) .. (k - 1)]

calculateVote :: (String, String) -> Int
calculateVote (i, j) = sum $ zipWith (*) i' j'
  where
    i' = zipWith (^) (map digitToInt $ take (length j) $ cycle $ reverse i) [0 ..]
    j' = map digitToInt $ reverse j

parseInput :: String -> [(String, String)]
parseInput = parse (pFormat `P.sepBy` P.endOfLine)

pFormat :: Parser (String, String)
pFormat = do
  P.string "ISO"
  P.optional (P.char '2')
  P.char '-'
  i <- P.many1 P.digit <* P.space
  j <- P.many1 P.digit
  pure (i, j)
