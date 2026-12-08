-- | Zone Live Bookings: the rides of a page's bookings, from ClickHouse.
module Storage.Clickhouse.ZoneLiveRide
  ( ZoneRide (..),
    findAllByBookingIds,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Id

data RideT f = RideT
  { bookingId :: C f (Maybe Text),
    driverId :: C f (Maybe Text),
    status :: C f (Maybe Text),
    createdAt :: C f UTCTime,
    sign :: C f Int
  }
  deriving (Generic)

deriving instance Show Ride

rideTTable :: RideT (FieldModification RideT)
rideTTable =
  RideT
    { bookingId = "booking_id",
      driverId = "driver_id",
      status = "status",
      createdAt = "created_at",
      sign = "sign"
    }

type Ride = RideT Identity

$(TH.mkClickhouseInstances ''RideT 'SELECT_FINAL_MODIFIER)

data ZoneRide = ZoneRide
  { rideBookingId :: Text,
    rideDriverId :: Id DP.Person,
    rideStatus :: DRide.RideStatus
  }

-- | Every ride of these bookings created since @since@ (a ride comes after its booking, so the bound only
-- prunes old partitions). ride is a collapsing table: only rows with sign 1 are live.
findAllByBookingIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  [Text] ->
  m [ZoneRide]
findAllByBookingIds _ [] = pure []
findAllByBookingIds since bookingIds =
  fmap (mapMaybe toZoneRide) . CH.findAll $
    CH.select $
      CH.filter_
        ( \ride ->
            ride.bookingId `CH.in_` map Just bookingIds
              CH.&&. ride.createdAt >=. since
              CH.&&. ride.sign CH.==. 1
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE rideTTable)

toZoneRide :: Ride -> Maybe ZoneRide
toZoneRide row = do
  rowBookingId <- row.bookingId
  rowDriverId <- row.driverId
  rowStatus <- readMaybe . T.unpack =<< row.status
  pure ZoneRide {rideBookingId = rowBookingId, rideDriverId = Id rowDriverId, rideStatus = rowStatus}
