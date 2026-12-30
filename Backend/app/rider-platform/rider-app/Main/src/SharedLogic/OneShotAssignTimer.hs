{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | TEMPORARY: step timers for the one-shot assign callback ("Domain.Action.Internal.OneShotAssign"), to find its slow
-- calls. Remove by reverting the commit that added this module.
--
-- Booking creation and ride assignment are shared with the Beckn and UI flows, so their steps are timed only when
-- one-shot is the caller. A "parent.child" step runs inside the "parent" step, so the two must not be added together.
-- The outer steps nest too: "total" holds "locked", which holds "process", which holds "lookup.*", "createBooking",
-- "createFareBreakup" and "rideAssigned". The lock wait is "total" minus "locked" minus "finalRideCheck".
--
-- Two steps still hold several reads, made while a database row is parsed, where no timer can be passed:
-- "createBooking.readSearchRequest" and "rideAssigned.activeBookingCache.readBookingsForTtl".
module SharedLogic.OneShotAssignTimer
  ( OneShotTimerFlow,
    StepTimer,
    timeOneShotStep,
    oneShotStepTimer,
    noStepTimer,
  )
where

import Kernel.Prelude
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTimeAPI)

type OneShotTimerFlow m r =
  ( CacheFlow m r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool
  )

-- | Times a named step. Shared helpers take one, so that only their one-shot caller has to know about metrics.
type StepTimer m = forall a. Text -> m a -> m a

timeOneShotStep :: OneShotTimerFlow m r => Bool -> Text -> m a -> m a
timeOneShotStep isOneShot step action
  | isOneShot = withTimeAPI "oneShotAssign" step action
  | otherwise = action

-- | A timer for the steps inside the given parent step.
oneShotStepTimer :: OneShotTimerFlow m r => Bool -> Text -> StepTimer m
oneShotStepTimer isOneShot parent step = timeOneShotStep isOneShot (parent <> "." <> step)

noStepTimer :: StepTimer m
noStepTimer _ action = action
