{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Low-rating behaviour (RATING_BEHAVIOR): the city's threshold, its patch check, and the old
-- time counters' settings. A rider's first rating of a ride is recorded in the events window by
-- 'SharedLogic.BehaviourManagement.RecordOffence.recordRating' and judged by the judge
-- ('SharedLogic.Allocator.Jobs.JudgeBehaviour'); no rule runs at rating time.
module SharedLogic.BehaviourManagement.LowRating where

import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude
import qualified Lib.BehaviorTracker.Types as BTT

-- | The threshold of a city whose transporter_config.low_rating_threshold is null. The column is
-- nullable only because new columns must be; its default is the same 3, so this is used only if
-- someone sets it to null.
defaultLowRatingThreshold :: Int
defaultLowRatingThreshold = 3

-- | The city's low-rating threshold: a first rating at or below it is an offence.
lowRatingThresholdOf :: DTC.TransporterConfig -> Int
lowRatingThresholdOf transporterConfig = fromMaybe defaultLowRatingThreshold transporterConfig.lowRatingThreshold

-- | The old counters' action type. Nothing writes them any more; kept so the behaviour tab
-- ('SharedLogic.BehaviourManagement.Visibility') shows the old counts until they expire.
lowRatingActionType :: Text
lowRatingActionType = "LOW_RATING"

-- | The old counters' config (90-day window), kept for 'lowRatingActionType' (see there).
lowRatingCounterConfig :: BTT.CounterConfig
lowRatingCounterConfig =
  BTT.CounterConfig
    { windowSizeDays = 90,
      counters = [BTT.ACTION_COUNT, BTT.ELIGIBLE_COUNT],
      periods = [BTT.mkPeriodConfig "weekly" 7, BTT.mkPeriodConfig "monthly" 30, BTT.mkPeriodConfig "quarterly" 90],
      hashTagEntityId = False
    }

-- | What is wrong with a TransporterConfig patch's low-rating threshold, given the city's value
-- before and after the patch. Only a changed value is checked, so an unrelated patch is never
-- blocked by a value that was already wrong. 5 is refused: every rating would be an offence. Null
-- is allowed ('defaultLowRatingThreshold').
lowRatingThresholdErrors :: Maybe Int -> Maybe Int -> [Text]
lowRatingThresholdErrors current patched
  | patched == current = []
  | Just n <- patched,
    n < 1 || n > 4 =
    [ "lowRatingThreshold must be between 1 and 4 (a first rating at or below it is a low rating), got "
        <> show n
        <> "."
    ]
  | otherwise = []
