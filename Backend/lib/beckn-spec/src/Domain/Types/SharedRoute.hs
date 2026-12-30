{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The shared-route spine: a run of a fixed GTFS route driven by our own driver, serving many riders. The run is
-- named by 'sharedRunKey' and described to the driver platform by a 'SharedRunSpec' in a seat's Beckn init (tag group
-- SHARED_RUN_INFO); 'perSeatKey' scopes Beckn lock keys to one seat of a run. 'SharedPassengerState' is what the
-- conductor's manifest says of a passenger.
module Domain.Types.SharedRoute where

import qualified Data.ByteString as BS
import Data.OpenApi (ToSchema)
import qualified Data.Text.Encoding as TE
import Data.Time (Day, UTCTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUIDV5
import Domain.Types.ServiceTierType (ServiceTierType)
import EulerHS.Prelude

-- | Where a passenger of one run stands, as the driver's manifest shows it. Encoded on the rider platform's
-- @frfs_ticket_booking@ and its tickets, no new column:
--
-- * WAITING: @ride_id@ set, no ticket INPROGRESS or USED, booking CONFIRMED.
-- * BOARDED: a ticket INPROGRESS (the driver boarded them, by OTP, code or plain tap).
-- * NO_SHOW: the driver gave up on the passenger at their stop and nothing boarded.
-- * DROPPED: a ticket USED (the driver dropped them, or the run ended with them aboard).
-- * CANCELLED: booking status CANCELLED; the manifest leaves these out.
data SharedPassengerState = WAITING | BOARDED | NO_SHOW | DROPPED | CANCELLED
  deriving stock (Show, Read, Eq, Ord, Generic, Bounded, Enum)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- | One stop of a shared-route run as the rider platform plans it: its code (the GTFS stop id, or the planner's), what
-- the rider sees it called, where it is and when the run is there (UTC). The run's stops come in driving order.
data SharedRunStop = SharedRunStop
  { code :: Text,
    name :: Maybe Text,
    lat :: Double,
    lon :: Double,
    time :: UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON, ToSchema)

-- | A run the rider platform asks the driver platform for, carried in the first seat's Beckn init (tag group
-- SHARED_RUN_INFO): the route, the trip (one run of the route on the service day), the day, the stops, the vehicle the
-- route runs with, and in manual mode the driver ops chose for it. Every seat of the run inits with the same spec; the run is made once.
data SharedRunSpec = SharedRunSpec
  { routeCode :: Text,
    tripId :: Text,
    serviceDate :: Day,
    stops :: [SharedRunStop],
    -- | the vehicle the route runs with, which the rider platform's route decides: the run is made with that tier's
    -- SharedRoute fare product. Nothing (an older rider platform): the city's one run fare product
    vehicleServiceTier :: Maybe ServiceTierType,
    driverMobileNumber :: Maybe Text,
    driverMobileCountryCode :: Maybe Text
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON, ToSchema)

-- | The one id both platforms give a run: a name-based UUID (v5) of the route, the trip and the service day. On the
-- driver platform it is the run's quote id, booking id and transaction id; on the rider platform every seat's quote
-- item id and the booking's BPP booking id, and the entity the run's stops are mapped under. Fits the 36-character id
-- columns, and either side computes it without asking the other.
-- | A Beckn lock or idempotency key for a message about a booking. A ride's key is the booking's alone; a shared-route
-- run is one booking that every seat inits and confirms with a transaction of its own, so a seat's key carries that
-- transaction too, and one seat's message does not drop another's. Only runs get the suffix: a plain ride keeps the
-- key it always had, so pods of different versions in one release agree on it.
perSeatKey :: Bool -> Text -> Text -> Text
perSeatKey isSharedRun key transactionId = if isSharedRun then key <> ":" <> transactionId else key

-- | The cancellation reason a rider platform gives on the Beckn cancel of a seat whose run still carries other riders:
-- the driver platform takes one passenger off the run and goes on with it, instead of cancelling the run; any other
-- cancel of a run (its last seat, ops dropping it) cancels the run for everyone.
seatLeftCancellationReason :: Text
seatLeftCancellationReason = "SHARED_RUN_SEAT_LEFT"

-- | The cancellation reason a rider platform gives on the Beckn cancel of a run it drops to send again (another vehicle,
-- changed stops, a trip restored): its seats end for replacements that follow, so no rider is told of a cancellation;
-- each replacement names the seat it supersedes, and the rider's app follows it there.
runReplacedCancellationReason :: Text
runReplacedCancellationReason = "SHARED_RUN_REPLACED"

sharedRunKey :: Text -> Text -> Day -> Text
sharedRunKey routeCode tripId day =
  UUID.toText . UUIDV5.generateNamed UUID.nil . BS.unpack . TE.encodeUtf8 $
    "sharedRun:" <> routeCode <> ":" <> tripId <> ":" <> show day
