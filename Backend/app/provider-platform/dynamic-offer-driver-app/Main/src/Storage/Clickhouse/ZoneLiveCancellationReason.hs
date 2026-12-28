-- | Zone Live Bookings: the cancellation reasons of a page's bookings, from ClickHouse.
--
-- Only columns both the main and the BT ClickHouse tables have are read: BT has no created_at, so the
-- caller takes the cancelled booking's updated_at as the cancellation time.
module Storage.Clickhouse.ZoneLiveCancellationReason
  ( ZoneCancellation (..),
    findAllByBookingIds,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.BookingCancellationReason as DBCReason
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.ClickhouseV2.UtilsTH as TH
import Kernel.Types.Common (Meters)
import Kernel.Types.Id
import qualified Storage.Clickhouse.ZoneLiveBooking as CHZoneBooking

data BookingCancellationReasonT f = BookingCancellationReasonT
  { bookingId :: C f Text,
    source :: C f (Maybe Text),
    reasonCode :: C f (Maybe Text),
    additionalInfo :: C f (Maybe Text),
    driverId :: C f (Maybe Text),
    driverDistToPickup :: C f (Maybe Meters),
    date :: C f UTCTime
  }
  deriving (Generic)

deriving instance Show BookingCancellationReason

bookingCancellationReasonTTable :: BookingCancellationReasonT (FieldModification BookingCancellationReasonT)
bookingCancellationReasonTTable =
  BookingCancellationReasonT
    { bookingId = "booking_id",
      source = "source",
      reasonCode = "reason_code",
      additionalInfo = "additional_info",
      driverId = "driver_id",
      driverDistToPickup = "driver_dist_to_pickup",
      date = "date"
    }

type BookingCancellationReason = BookingCancellationReasonT Identity

$(TH.mkClickhouseInstances ''BookingCancellationReasonT 'SELECT_FINAL_MODIFIER)

data ZoneCancellation = ZoneCancellation
  { cancelBookingId :: Text,
    cancelSource :: DBCReason.CancellationSource,
    cancelReasonCode :: Maybe Text,
    cancelAdditionalInfo :: Maybe Text,
    cancelDriverId :: Maybe (Id DP.Person),
    cancelDriverDistToPickup :: Maybe Meters
  }

-- | The cancellation reasons of these bookings written since @since@ (written when the booking is
-- cancelled, so after it was created; the bound only prunes old partitions).
findAllByBookingIds ::
  CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m =>
  UTCTime ->
  [Text] ->
  m [ZoneCancellation]
findAllByBookingIds _ [] = pure []
findAllByBookingIds since bookingIds =
  fmap (mapMaybe toZoneCancellation) . (CHZoneBooking.orThrow "cancellation reasons" =<<) . CH.findAllEither $
    CH.select $
      CH.filter_
        ( \reason ->
            reason.bookingId `CH.in_` bookingIds
              CH.&&. reason.date >=. since
        )
        (CH.all_ @CH.APP_SERVICE_CLICKHOUSE bookingCancellationReasonTTable)

-- | A row whose source does not parse is dropped: the source decides who cancelled.
toZoneCancellation :: BookingCancellationReason -> Maybe ZoneCancellation
toZoneCancellation row = do
  rowSource <- readMaybe . T.unpack =<< row.source
  pure
    ZoneCancellation
      { cancelBookingId = row.bookingId,
        cancelSource = rowSource,
        cancelReasonCode = row.reasonCode,
        cancelAdditionalInfo = row.additionalInfo,
        cancelDriverId = Id <$> row.driverId,
        cancelDriverDistToPickup = row.driverDistToPickup
      }
