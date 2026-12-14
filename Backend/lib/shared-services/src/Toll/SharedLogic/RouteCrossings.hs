{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NoImplicitPrelude #-}


{-
 Copyright 2022-23, Juspay India Pvt Ltd
 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Toll.SharedLogic.RouteCrossings (scanCrossings, scanCrossingsWithPending) where

import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (foldl', partition)
import Prelude

-- | Scan start and exit gates in route order. The nearest exit is indexed
--   backwards so an unmatched entry never causes another suffix scan.
--   The current segment counts as an exit. Ties preserve toll input order.
scanCrossings ::
  (Maybe segment -> segment -> toll -> Bool) ->
  (segment -> toll -> Bool) ->
  Maybe segment ->
  [segment] ->
  [toll] ->
  ([toll], [toll])
scanCrossings starts ends previous segments tolls =
  let (matched, pending, _, _) = scanCrossingsWithPending starts ends (\_ _ -> False) previous segments tolls []
   in (matched, pending)

-- | Resolve cached exits as the route advances, including within a fresh
-- crossing's consumed span. Cached alternatives sharing an entry resolve once.
-- Return completed tolls, new unmatched starts, remaining cached tolls, and
-- whether the forward scan observed a start that was already cached.
scanCrossingsWithPending ::
  (Maybe segment -> segment -> toll -> Bool) ->
  (segment -> toll -> Bool) ->
  (toll -> toll -> Bool) ->
  Maybe segment ->
  [segment] ->
  [toll] ->
  [toll] ->
  ([toll], [toll], [toll], Bool)
scanCrossingsWithPending _ _ _ _ _ [] [] = ([], [], [], False)
scanCrossingsWithPending starts ends sameEntry previous segments tolls initialPending =
  walk IntSet.empty [] [] indexed initialPending False
  where
    numberedTolls = zip [0 ..] tolls
    numberedSegments = zip3 [0 ..] (previous : map Just segments) segments
    (_, indexed) = foldl' indexSegment (IntMap.empty, []) (reverse numberedSegments)

    indexSegment (!nearest, acc) (i, prev, segment) =
      let !exits = foldl' (rememberExit i segment) nearest numberedTolls
          !candidates = reverse (foldl' (collectCandidate prev segment exits) [] numberedTolls)
       in (exits, (i, segment, candidates) : acc)

    collectCandidate prev segment exits candidates (k, toll)
      | starts prev segment toll =
          let !exit = IntMap.lookup k exits
           in (k, toll, exit) : candidates
      | otherwise = candidates

    rememberExit i segment nearest (k, toll)
      | ends segment toll = IntMap.insert k i nearest
      | otherwise = nearest

    selectExit best (_, toll, exit) = case exit of
      Just j | maybe True ((j <) . fst) best -> Just (j, toll)
      _ -> best

    walk _ matched newPending [] cached refresh = (reverse matched, reverse newPending, cached, refresh)
    walk !seen matched newPending ((i, segment, candidates) : rest) cached !refresh =
      let (matched', cached') = resolveCached segment matched cached
          -- An already-open entry is not a second crossing, even if it
          -- closes on this same segment.
          (repeated, eligible) = partition (\(_, toll, _) -> any (sameEntry toll) cached) candidates
          refresh' = refresh || not (null repeated)
       in case foldl' selectExit Nothing eligible of
            Nothing ->
              let (!seen', pending') = foldl' addPending (seen, newPending) eligible
               in walk seen' matched' pending' rest cached' refresh'
            Just (j, toll) ->
              let (spanSegments, suffix) = splitAt (j - i) rest
                  (matched'', cached'') = foldl' (\(acc, pending) (_, step, _) -> resolveCached step acc pending) (matched', cached') spanSegments
               in walk seen (toll : matched'') newPending suffix cached'' refresh'

    resolveCached segment matched cached = case break (ends segment) cached of
      (_, []) -> (matched, cached)
      (before, toll : after) ->
        resolveCached segment (toll : matched) (filter (not . sameEntry toll) (before ++ after))

    addPending (!seen, pending) (k, toll, _)
      | IntSet.member k seen = (seen, pending)
      | otherwise = (IntSet.insert k seen, toll : pending)
