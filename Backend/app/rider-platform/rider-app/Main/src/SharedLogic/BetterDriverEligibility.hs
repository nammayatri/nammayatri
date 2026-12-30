{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.BetterDriverEligibility
  ( decideBetterDriverEligibility,
  )
where

import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.RiderConfig as Fields
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import System.Random (randomRIO)

-- | "Find a better driver" rollout gate: decided once per booking, when it gets its driver, and
-- never decided again (Domain.Action.UI.BetterDriverSearch enforces the persisted value).
-- Gated on the city switch too, not just the probability: this value is what the app
-- shows the button from, so marking a booking eligible in a disabled city would show a
-- button whose trigger always errors. Same for the minimum trip distance: the Find API
-- rejects shorter trips, so they are never marked eligible.
-- A swapped booking is never eligible - one search per original booking, so a rider cannot chain
-- swaps and cancel a driver on each hop. To allow repeats later, drop this branch.
-- A scheduled booking is never eligible: its driver is not on the way at assignment time.
decideBetterDriverEligibility :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Bool -> DRB.Booking -> m Bool
decideBetterDriverEligibility isBetterDriverSwap booking
  | isBetterDriverSwap || booking.isScheduled = pure False
  | otherwise = do
    mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
    let mbEnabledProbability = case mbRiderConfig of
          Just riderConfig
            | riderConfig.betterDriverSearchEnabled == Just True,
              fromMaybe 0 (distanceToMeters <$> booking.estimatedDistance) >= fromMaybe 0 riderConfig.minTripDistanceForBetterDriverSearch ->
              riderConfig.betterDriverSearchEligibilityProbability
          _ -> Nothing
    case mbEnabledProbability of
      Nothing -> pure False
      Just probability -> do
        draw <- randomRIO (0 :: Double, 1)
        pure (draw < probability)
