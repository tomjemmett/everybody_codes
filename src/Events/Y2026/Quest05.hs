module Events.Y2026.Quest05 where

import Common
import Control.Monad (filterM, forM, forM_, guard)
import Control.Monad.ST
import Control.Monad.State.Strict
import Control.Monad.Trans.Class (lift)
import Data.List (nub)
import Data.Massiv.Array qualified as A
import Data.Massiv.Array.Mutable qualified as MA
import Data.Maybe (catMaybes)
import ECSolution (getInput)

type Point = A.Ix2

type Grid = A.Array A.U Point Char

type GridM s = StateT (A.MArray s A.U Point Char) (ST s)

quest05 :: String -> IO (Int, Int, Int)
quest05 = getInput 2026 5 part1 part2 part3

solve :: (Grid -> Grid) -> Char -> String -> Int
solve f c = countTrue (== c) . A.toList . f . parseInput

part1 :: String -> Int
part1 = solve getLand '#'

part2 :: String -> Int
part2 = solve getSand '='

part3 :: String -> Int
part3 = solve getTrees '@'

parseInput :: String -> Grid
parseInput = A.fromLists' A.Seq . lines

getLand :: Grid -> Grid
getLand grid = runST $ do
  g <- A.thawS grid
  MA.writeM g s '#'
  evalStateT (run sz (/= '#') (/= '0') '#' start) g
  grid' <- A.freezeS g
  pure $ A.computeAs A.U $ A.map (\c -> if c `elem` "01" then '.' else c) grid'
  where
    sz@(A.Sz2 rows cols) = A.size grid
    s = A.Ix2 (rows `div` 2) (cols `div` 2)
    start = point8Neighbours sz s

getSand :: Grid -> Grid
getSand grid = runST $ do
  g <- A.thawS land
  forM_ initialShore $ \p -> MA.writeM g p '='
  evalStateT (run sz (== '#') (/= '#') '=' start) g
  A.freezeS g
  where
    sz@(A.Sz2 rows cols) = A.size grid
    land = getLand grid
    initialShore =
      [ p
      | r <- [0 .. rows - 1],
        c <- [0 .. cols - 1],
        let p = A.Ix2 r c,
        (land A.! p) == '#',
        (< 8) $ countTrue (== '#') $ map (land A.!) $ point8Neighbours sz p
      ]
    start =
      nub
        [ n
        | p <- initialShore,
          n <- point8Neighbours sz p,
          (land A.! n) == '#'
        ]

run :: A.Sz Point -> (Char -> Bool) -> (Char -> Bool) -> Char -> [Point] -> GridM s ()
run sz a b c = go
  where
    go :: [Point] -> GridM s ()
    go [] = pure ()
    go ps = do
      g <- get
      ps' <- catMaybes <$> forM ps canChange
      forM_ ps' $ \(p, _) -> MA.writeM g p c
      candidates <- filterM (fmap a . lift . MA.readM g) (concatMap snd ps')
      go $ nub candidates
    canChange p = do
      g <- get
      let neighbours = point8Neighbours sz p
      s <- countTrue b <$> forM neighbours (lift . MA.readM g)
      if s < 5
        then pure Nothing
        else pure $ Just (p, neighbours)

getTrees :: Grid -> Grid
getTrees grid = runST $ do
  g <- A.thawS s
  evalStateT (start >> grow >> grow) g
  A.freezeS g
  where
    s = getSand grid
    sz@(A.Sz2 rows cols) = A.size grid
    initialLand = do
      r <- [0 .. rows - 1]
      c <- [0 .. cols - 1]
      let p = A.Ix2 r c
      guard $ (s A.! p) == '#'
      pure p

    start :: GridM s ()
    start = do
      g <- get
      t <- forM initialLand $ \p -> do
        let ns = point20Neighbours sz p
        n <- all (== '#') <$> traverse (lift . MA.readM g) ns

        if n
          then pure (Just p)
          else pure Nothing
      forM_ (catMaybes t) $ \p -> MA.writeM g p '@'

    grow :: GridM s ()
    grow = do
      g <- get
      t <- forM initialLand $ \p -> do
        ns <- traverse (lift . MA.readM g) $ point8Neighbours sz p
        let vt = countTrue (== '@') ns
        let vs = countTrue (== '=') ns

        if vt >= 4 && vs == 0
          then pure (Just p)
          else pure Nothing
      forM_ (catMaybes t) $ \p -> MA.writeM g p '@'

point8Neighbours :: A.Sz Point -> Point -> [Point]
point8Neighbours sz (A.Ix2 r c) = do
  dr <- [-1 .. 1]
  dc <- [-1 .. 1]
  guard $ (dr, dc) /= (0, 0)
  let p = A.Ix2 (r + dr) (c + dc)
  guard $ A.isSafeIndex sz p
  pure p

point20Neighbours :: A.Sz Point -> Point -> [Point]
point20Neighbours sz (A.Ix2 r c) = do
  dr <- [-2 .. 2]
  dc <- [-2 .. 2]
  guard $ (dr, dc) /= (0, 0)
  guard $ abs dr + abs dc < 4
  let p' = A.Ix2 (r + dr) (c + dc)
  guard $ A.isSafeIndex sz p'
  pure p'
