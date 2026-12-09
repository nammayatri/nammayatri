{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The shared-route spine: a run of a fixed GTFS route driven by our own driver, serving many riders.
--
-- The supply knobs live on the driver platform, as JSON on the city's @transporter_config.shared_run_config@:
-- they say how a run is staffed and paid; 'validateSupplyKnobs' rejects pairs that make no sense together.
-- The run itself is named by 'sharedRunKey' and described to the driver platform by a 'SharedRunSpec' in
-- a seat's Beckn init (tag group SHARED_RUN_INFO); 'perSeatKey' scopes Beckn lock keys to one seat of a run.
module Domain.Types.SharedRoute where

import qualified Data.ByteString as BS
import Data.OpenApi (ToSchema)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day, UTCTime)
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUIDV5
import EulerHS.Prelude

-- | Where the departure times come from. TIMETABLED runs exist in the GTFS calendar before anyone books;
-- HEADWAY runs leave every N minutes while there is a vehicle; ON_DEMAND runs start when a driver opens one.
data ScheduleMode = TIMETABLED | HEADWAY | ON_DEMAND
  deriving stock (Show, Read, Eq, Ord, Generic, Bounded, Enum)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- | PRE_BOOK: a ticket before the run leaves. WALK_ON: no ticket in the app, the rider just boards and the
-- driver counts them. BOTH: either. INSTANT: book and board within minutes, the cab is already moving.
data BookingMode = PRE_BOOK | WALK_ON | BOTH | INSTANT
  deriving stock (Show, Read, Eq, Ord, Generic, Bounded, Enum)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- | What proves the rider got on. GATE: the operator's own gate, nothing in our apps. CONDUCTOR_SCAN: a
-- conductor scans the ticket QR. PLATE_CHECKIN: the rider enters the vehicle number. STICKER_CODE: the rider
-- types the code printed in the cab. OTP: the driver enters the rider's per-booking code. NO_CHECK: nobody checks.
data BoardingMode = GATE | CONDUCTOR_SCAN | PLATE_CHECKIN | STICKER_CODE | OTP | NO_CHECK
  deriving stock (Show, Read, Eq, Ord, Generic, Bounded, Enum)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- | What the platform takes from the driver for a run. PER_TICKET: the fare policy's commission on the sum of
-- ticket fares. PER_RUN: a flat amount per run. PLAN_ONLY: nothing per run, the driver pays a subscription
-- plan. NO_FEE: nothing at all (an owned fleet on salary).
data DriverFeeBasis = PER_TICKET | PER_RUN | PLAN_ONLY | NO_FEE
  deriving stock (Show, Read, Eq, Ord, Generic, Bounded, Enum)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- | What a missed boarding costs the rider. FORFEIT_TRIP: one trip comes off the subscription counter.
-- FORFEIT_FARE: the ticket is consumed without refund. STRIKE: counted towards a block, no money moves.
data NoShowConsequence = NO_CONSEQUENCE | FORFEIT_TRIP | FORFEIT_FARE | STRIKE
  deriving stock (Show, Read, Eq, Ord, Generic, Bounded, Enum)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- | Where a passenger of one run stands, as the driver's manifest shows it. Encoded on the rider platform's
-- @frfs_ticket_booking@ and its tickets, no new column:
--
-- * WAITING: @ride_id@ set, no ticket INPROGRESS or USED, booking CONFIRMED.
-- * BOARDED: a ticket INPROGRESS (the driver boarded them, by OTP, code or plain tap).
-- * NO_SHOW: @shared_cab_no_shows@ above zero on this run and nothing boarded.
-- * DROPPED: a ticket USED (the driver dropped them, or the run ended with them aboard).
-- * CANCELLED: booking status CANCELLED; the manifest leaves these out.
data SharedPassengerState = WAITING | BOARDED | NO_SHOW | DROPPED | CANCELLED
  deriving stock (Show, Read, Eq, Ord, Generic, Bounded, Enum)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- | Demand-side knobs, on the rider platform per feed (integrated bpp config).
data SharedSupplyKnobs = SharedSupplyKnobs
  { schedule :: ScheduleMode,
    -- | GTFS feed keys (integrated bpp config @feed_key@, same on both platforms) whose timetables this city
    -- turns into runs. The materialiser reads every route of every feed listed here; a feed not listed is
    -- somebody else's (a government bus feed GIMS also serves, say).
    feeds :: [Text],
    driverFee :: DriverFeeBasis,
    -- | Minutes two runs of one driver must keep apart, over and above travel time between them.
    clashWindowMinutes :: Int,
    -- | Minutes before departure at which an unacknowledged run is handed to the fallback job.
    fallbackWindowMinutes :: Int,
    -- | Minutes before departure at which the assigned driver is asked to acknowledge the run. 0: never asked.
    checkInOffsetMinutes :: Int,
    -- | Seconds the driver waits at a stop for a booked rider who has not boarded before marking a no-show.
    noShowWaitSeconds :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- | Pairs of demand knobs that cannot work together. Checked when the knobs are read, so a bad config fails
-- loudly at the first booking rather than quietly at boarding.
validateSupplyKnobs :: SharedSupplyKnobs -> Either Text ()
validateSupplyKnobs k =
  firstFailure
    [ (k.schedule == TIMETABLED && null k.feeds, "a TIMETABLED city needs at least one GTFS feed in feeds to read its timetable from"),
      (any T.null k.feeds, "feeds must not contain an empty feed key"),
      (k.clashWindowMinutes < 0, "clashWindowMinutes must not be negative"),
      (k.fallbackWindowMinutes < 0, "fallbackWindowMinutes must not be negative"),
      (k.checkInOffsetMinutes < 0, "checkInOffsetMinutes must not be negative"),
      (k.noShowWaitSeconds < 0, "noShowWaitSeconds must not be negative"),
      (k.checkInOffsetMinutes > 0 && k.fallbackWindowMinutes > k.checkInOffsetMinutes, "the fallback cannot fire before the driver was even asked to check in: fallbackWindowMinutes must not exceed checkInOffsetMinutes"),
      (k.schedule == ON_DEMAND && k.checkInOffsetMinutes > 0, "an ON_DEMAND run has no departure to check in for; set checkInOffsetMinutes to 0")
    ]

firstFailure :: [(Bool, Text)] -> Either Text ()
firstFailure checks = case [msg | (failed, msg) <- checks, failed] of
  [] -> Right ()
  msgs -> Left (T.intercalate "; " msgs)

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
-- SHARED_RUN_INFO): the route, the trip (one run of the route on the service day), the day, the stops, and in manual
-- mode the driver ops chose for it. Every seat of the run inits with the same spec; the run is made once.
data SharedRunSpec = SharedRunSpec
  { routeCode :: Text,
    tripId :: Text,
    serviceDate :: Day,
    stops :: [SharedRunStop],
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

sharedRunKey :: Text -> Text -> Day -> Text
sharedRunKey routeCode tripId day =
  UUID.toText . UUIDV5.generateNamed UUID.nil . BS.unpack . TE.encodeUtf8 $
    "sharedRun:" <> routeCode <> ":" <> tripId <> ":" <> show day
