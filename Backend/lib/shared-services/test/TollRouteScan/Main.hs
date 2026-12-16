module Main (main) where

import Control.Monad (forM_, unless)
import Data.List (find, nub)
import Toll.SharedLogic.RouteCrossings (scanCrossings, scanCrossingsWithPending)

type Gate = ([Int], [Int])

starts :: Maybe Int -> Int -> Gate -> Bool
starts _ segment = elem segment . fst

ends :: Int -> Gate -> Bool
ends segment = elem segment . snd

scan :: [Int] -> [Gate] -> ([Int], [Int])
scan segments gates =
  let tagged = zip [0 ..] gates
      (matched, pending) = scanCrossings (\p s -> starts p s . snd) (\s -> ends s . snd) Nothing segments tagged
   in (map fst matched, map fst pending)

-- Intentionally slow reference for small fixtures, not production code.
reference :: Bool -> [Int] -> [Gate] -> ([Int], [Int])
reference stopOnUnmatched route gates =
  let (matched, pending) = walk route
   in (matched, nub pending)
  where
    allGates = zip [0 ..] gates
    walk [] = ([], [])
    walk remaining@(s : rest) = case filter (starts Nothing s . snd) allGates of
      [] -> walk rest
      candidates -> case firstExit remaining candidates of
        Just (winner, suffix) ->
          let (matched, pending) = walk suffix
           in (winner : matched, pending)
        Nothing
          | stopOnUnmatched -> ([], map fst candidates)
          | otherwise ->
              let (matched, pending) = walk rest
               in (matched, map fst candidates ++ pending)
    firstExit [] _ = Nothing
    firstExit (s : rest) candidates = case find (ends s . snd) candidates of
      Just (winner, _) -> Just (winner, rest)
      Nothing -> firstExit rest candidates

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect label expected actual =
  unless (actual == expected) $ fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

main :: IO ()
main = do
  let route = [0 .. 6]
      case1 = [([1], []), ([3], [4])]
  expect "old early return stops after the first unmatched gate" ([], [0]) (reference True route case1)
  expect "scan continues and bills the completed toll" ([1], [0]) (scan route case1)
  expect "same-segment start and end" ([0], []) (scan route [([1], [1])])
  expect "same-exit tie preserves order" ([0], []) (scan route [([1], [3]), ([1], [3])])
  expect "earliest exit beats toll order" ([1], []) (scan route [([1], [4]), ([1], [3])])
  expect "an exit before its start never counts" ([], [0]) (scan route [([2], [1])])
  expect "repeated unresolved starts remain pending only once" ([], [0]) (scan route [([1, 2, 3], [])])
  expect "completed crossing consumes the exit segment" ([0], []) (scan route [([1], [3]), ([3], [3])])
  expect "previous segment reaches the first start predicate" ([()], [])
    (scanCrossings (\p s _ -> p == Just (8 :: Int) && s == 9) (\s _ -> s == 10) (Just 8) [9, 10] [()])
  expect "large route with repeated unmatched start still bills a late toll"
    ([1], [0]) (scan [0 .. 9999] [([0, 2 .. 9998], []), ([9998], [9999])])
  let a = ([1], [20])
      alternate = ([1], [21])
      b = ([2], [10])
      c = ([14], [15])
      spanning = ([8], [16])
      scanBatch route' available cached =
        let (matched, pendingStarts, remaining, _) = scanBatchWithRefresh route' available cached
         in (matched, pendingStarts, remaining)
      scanBatchWithRefresh route' available cached =
        scanCrossingsWithPending starts ends (\x y -> fst x == fst y) Nothing route' available cached
      (_, pending, _) = scanBatch [0 .. 4] [a, alternate, b, c] []
  expect "cache independent starts in the first batch" [a, alternate, b] pending
  expect "consume independent pending exits and keep fresh crossing in route order"
    ([b, c, a], [], []) (scanBatch [9 .. 22] [a, alternate, b, c] pending)
  expect "check pending exits inside a fresh crossing's consumed span"
    ([b, spanning, a], [], []) (scanBatch [7 .. 22] [spanning] pending)
  expect "keep unmatched cached entries and alternatives"
    ([b, c], [], [a, alternate]) (scanBatch [9 .. 19] [c] pending)
  expect "an already cached toll is not charged twice when its start is seen again"
    ([b], [], [a, alternate]) (scanBatch [0 .. 12] [b] pending)
  expect "an independent pending exit at the fresh exit segment still counts"
    ([b, ([8], [10])], [], [a, alternate]) (scanBatch [7 .. 12] [([8], [10])] pending)
  expect "repeated pending start requests refresh without adding a toll"
    ([], [], [a, alternate], True) (scanBatchWithRefresh [0 .. 3] [a, alternate] [a, alternate])
  expect "unrelated route leaves pending expiry alone"
    ([], [], [a], False) (scanBatchWithRefresh [5 .. 8] [a] [a])
  expect "cached entry that closes is removed even if its start repeats"
    ([a], [], [], True) (scanBatchWithRefresh [0 .. 22] [a] [a])
  forM_ [1 .. 20000 :: Int] $ \seed -> do
    let stream = tail (iterate (\state -> (16807 * state) `mod` 2147483647) (toInteger seed))
        samples = map (fromInteger . (`mod` 11)) stream :: [Int]
        n = seed `mod` 31
        m = seed `mod` 13
        route' = [0 .. n - 1]
        blocks = take (2 * m) (chunks n samples)
        gates = pair blocks
    expect ("oracle seed " ++ show seed) (reference False route' gates) (scan route' gates)
  putStrLn "19 focused checks and 20,000 oracle comparisons passed"
  where
    chunks 0 _ = repeat []
    chunks n xs = let (a, b) = splitAt n xs in a : chunks n b
    pair (a : b : rest) = (indices a, indices b) : pair rest
    pair _ = []
    indices values = [i | (i, v) <- zip [0 ..] values, v == 0]
