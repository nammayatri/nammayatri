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

module Toll.SharedLogic.RouteCrossings (scanCrossings) where

import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (foldl')
import Prelude

data Decision toll
  = Skip
  | Wait
  | Charge !Int toll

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
scanCrossings _ _ _ _ [] = ([], [])
scanCrossings starts ends previous segments tolls =
  walk IntSet.empty [] [] decisions
  where
    numberedTolls = zip [0 ..] tolls
    numberedSegments = zip3 [0 ..] (previous : map Just segments) segments
    (_, decisions) = foldl' indexSegment (IntMap.empty, []) (reverse numberedSegments)

    indexSegment (!nearest, acc) (i, prev, segment) =
      let !exits = foldl' (rememberExit i segment) nearest numberedTolls
          candidates = filter (starts prev segment . snd) numberedTolls
          !decision = case candidates of
            [] -> Skip
            _ -> case foldl' (selectExit exits) Nothing candidates of
              Nothing -> Wait
              Just (j, toll) -> Charge j toll
       in (exits, (i, prev, segment, decision) : acc)

    rememberExit i segment nearest (k, toll)
      | ends segment toll = IntMap.insert k i nearest
      | otherwise = nearest

    selectExit exits best (k, toll) = case IntMap.lookup k exits of
      Just j | maybe True ((j <) . fst) best -> Just (j, toll)
      _ -> best

    walk _ matched pending [] = (reverse matched, reverse pending)
    walk !seen matched pending ((i, prev, segment, decision) : rest) = case decision of
      Skip -> walk seen matched pending rest
      Wait ->
        let candidates = filter (starts prev segment . snd) numberedTolls
            (!seen', pending') = foldl' addPending (seen, pending) candidates
         in walk seen' matched pending' rest
      Charge j toll -> walk seen (toll : matched) pending (drop (j - i) rest)

    addPending (!seen, pending) (k, toll)
      | IntSet.member k seen = (seen, pending)
      | otherwise = (IntSet.insert k seen, toll : pending)
