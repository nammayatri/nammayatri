{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Collect-payment preview: why the fare it returns may differ from the one end ride bills, even
-- if the ride ends right away at the same point. An empty list means the preview is the fare end
-- ride would bill.
module Domain.Action.UI.Ride.EndRide.FareChangeReason
  ( FareChangeReason (..),
    FareChangeFacts (..),
    fareChangeReasons,
  )
where

import Kernel.Prelude
import Kernel.Types.Common (Meters)

data FareChangeReason
  = -- | A manual toll declaration is required but the rider has not confirmed it yet: the fare
    -- carries the automatic toll and the declared amount may replace it at end ride.
    TollPendingConfirmation
  | -- | The city recomputes the surge (congestion charge) at end ride from live demand signals, so
    -- the surge in this fare may be different by the time the ride ends.
    SurgeRecomputedAtEnd
  deriving (Generic, Show, Eq, Ord, Enum, Bounded, FromJSON, ToJSON, ToSchema)

data FareChangeFacts = FareChangeFacts
  { tollPendingConfirmation :: Bool,
    -- | The city's fare recompute policy recomputes the congestion charge at end ride.
    recomputeCongestionOnEndRide :: Bool,
    -- | The fare was recomputed (fare params rebuilt). False when the fare policy disables
    -- recompute or no fare product matched: the estimate is billed and its surge is kept.
    fareRecomputed :: Bool,
    chargeableDistance :: Meters,
    -- | The fare policy's dpVersion starts with "FareAdjustment". End ride does not skip the
    -- congestion recompute for these rides at zero distance, so they get it at any distance.
    pricedByFareAdjustment :: Bool
  }

fareChangeReasons :: FareChangeFacts -> [FareChangeReason]
fareChangeReasons facts =
  [TollPendingConfirmation | facts.tollPendingConfirmation]
    <> [SurgeRecomputedAtEnd | surgeRecomputedAtEnd]
  where
    -- Mirrors when end ride recomputes the congestion charge (recalculateFareForDistance): the
    -- policy asks for it, the fare is recomputed, and the distance is not zero (zero distance skips
    -- it) unless the fare policy is a fare adjustment, which is recomputed even at zero distance.
    -- End ride checks the distance before the downward floor, which the preview does not have: a
    -- floored ride whose measured distance is zero still gets the reason (an extra warning only).
    surgeRecomputedAtEnd =
      facts.recomputeCongestionOnEndRide
        && facts.fareRecomputed
        && (facts.chargeableDistance > 0 || facts.pricedByFareAdjustment)
