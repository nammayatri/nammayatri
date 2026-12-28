-- | Pushes about parking to riders: the stay is about to end, and each step of a violation of a plate they parked.
module SharedLogic.ParkingNotification
  ( ParkingPushEntity (..),
    riderConfigOf,
    notifyRider,
    notifyPlateRiders,
  )
where

import qualified Data.List as L
import Domain.Types.EmptyDynamicParam (EmptyDynamicParam (..))
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RiderConfig as DRC
import qualified "this" Domain.Types.TicketBooking as DTTB
import qualified Domain.Types.TicketBookingService as DTBS
import Domain.Types.TranslationKeys (RiderPushKey)
import Environment
import qualified Kernel.External.Notification as Notification
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.PersonExtra as QPerson
import qualified Storage.Queries.TicketBookingExtra as QTBE
import qualified Storage.Queries.TicketBookingServiceExtra as QTBSE
import Tools.Error
import qualified Tools.Notifications as TNotifications

-- | The push's entity data: the app opens the violation, or the parking booking, it names.
data ParkingPushEntity = ParkingPushEntity
  { notificationKey :: Text,
    violationId :: Maybe Text,
    bookingServiceId :: Maybe Text
  }
  deriving (Generic, Show, ToJSON)

riderConfigOf :: Id DMOC.MerchantOperatingCity -> Flow DRC.RiderConfig
riderConfigOf cityId = getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist cityId.getId)

-- | One push; its text is the key's row in the rider's language, and nothing is sent for a key without a row.
notifyRider :: DP.Person -> RiderPushKey -> ParkingPushEntity -> [(Text, Text)] -> Flow ()
notifyRider person key entity params =
  TNotifications.dynamicNotifyPerson
    person
    (TNotifications.createKeyedNotificationReq key identity)
    EmptyDynamicParam
    (Notification.Entity Notification.Product person.id.getId entity)
    Nothing
    params
    Nothing
    Nothing

-- | Tells the riders who parked a plate in the last rider_config.parkingConfig.violationNoticeDays (30 when unset) about a step of
-- its violation. It runs in the background, so the staff action never waits on it or fails with it.
notifyPlateRiders :: Id DMOC.MerchantOperatingCity -> Text -> Text -> RiderPushKey -> [(Text, Text)] -> Flow ()
notifyPlateRiders cityId plate violationId key params = fork ("parking push " <> show key) $ do
  config <- riderConfigOf cityId
  let days = fromMaybe 30 (config.parkingConfig >>= (.violationNoticeDays))
  since <- addUTCTime (negate . fromIntegral $ days * 86400) <$> getCurrentTime
  rows :: [DTBS.TicketBookingService] <- QTBSE.findPaidByVehicleNumberSince plate since
  bookings :: [DTTB.TicketBooking] <- if null rows then pure [] else QTBE.findByIds (L.nub $ (.ticketBookingId) <$> rows)
  riders <- if null bookings then pure [] else QPerson.findAllByPersonIds (L.nub $ (.personId.getId) <$> bookings)
  let entity = ParkingPushEntity {notificationKey = "PARKING", violationId = Just violationId, bookingServiceId = Nothing}
  forM_ riders $ \rider -> notifyRider rider key entity (("vehicleNumber", plate) : params)
