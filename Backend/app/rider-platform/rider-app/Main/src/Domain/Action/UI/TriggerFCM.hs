module Domain.Action.UI.TriggerFCM (postTriggerFCMMessage) where

import qualified API.Types.UI.TriggerFCM
import Data.List (nub)
import qualified Data.Text as T
import qualified Domain.Types.Booking
import Domain.Types.EmptyDynamicParam
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Environment
import EulerHS.Prelude hiding (elem, forM_, id)
import Kernel.Beam.Functions
import qualified Kernel.External.Notification as Notification
import Kernel.External.Notification.Interface.Types
import Kernel.Prelude
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import Tools.Notifications

postTriggerFCMMessage ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    API.Types.UI.TriggerFCM.TriggerFcmReq ->
    Environment.Flow APISuccess.APISuccess
  )
postTriggerFCMMessage (mbPersonId, _) (API.Types.UI.TriggerFCM.TriggerFcmReq {..}) = do
  senderId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  case bookingId of
    Just seatId -> notifyFellowRiders senderId seatId title body
    Nothing -> notifyChatPerson senderId
  return APISuccess.Success
  where
    notifyChatPerson senderId = do
      when (getId chatPersonId == "") $ throwError $ InvalidRequest "chatPersonId cannot be empty"
      person <- runInReplica $ QPerson.findById chatPersonId >>= fromMaybeM (PersonNotFound (getId chatPersonId))
      case person.deviceToken of
        Nothing -> throwError DeviceTokenNotFound
        Just _ -> notifyPerson person.merchantId person.merchantOperatingCityId person.id Nothing (buildNotificationData person senderId) Nothing

    buildNotificationData person senderId =
      Notification.NotificationReq
        { category = Notification.TRIGGER_FCM,
          subCategory = Nothing,
          showNotification = if showNotification == Just False then Notification.DO_NOT_SHOW else Notification.SHOW,
          messagePriority = Nothing,
          entity = Notification.Entity Notification.Product person.id.getId (buildFCMEntityData senderId),
          body = body,
          title = title,
          dynamicParams = EmptyDynamicParam,
          auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
          ttl = Nothing,
          sound = Just "default",
          overlayNotificationData = Nothing
        }

    buildFCMEntityData senderId =
      API.Types.UI.TriggerFCM.FCMEntityData
        { channelId = channelId,
          personId = senderId,
          source = source
        }

-- | A rider's message in the group chat of a shared-route run, pushed to the run's other riders as the driver's messages
-- are (CHAT_MESSAGE), under the sender's name (the app's own title when they have none). Only a rider with a live ride
-- on the run can send one, and only the riders still on it get it; one rider's push failing never stops the others.
notifyFellowRiders :: Id Domain.Types.Person.Person -> Id Domain.Types.Booking.Booking -> Text -> Text -> Environment.Flow ()
notifyFellowRiders senderId seatId title message = do
  seat <- QRB.findById seatId >>= fromMaybeM (BookingDoesNotExist seatId.getId)
  unless (seat.riderId == senderId) $ throwError AccessDenied
  unless (Seats.isSeat seat) $ throwError $ InvalidRequest "Only a shared-route run has a group chat"
  ride <- QRide.findActiveByRBId seat.id >>= fromMaybeM (RideDoesNotExist $ "BookingId: " <> seat.id.getId)
  unless (isLive ride) $ throwError $ RideInvalidStatus ("Cannot send message during this stage of ride: " <> show ride.status)
  sender <- runInReplica $ QPerson.findById senderId >>= fromMaybeM (PersonNotFound senderId.getId)
  let senderName = fromMaybe title $ sender.firstName >>= listToMaybe . T.words
  fork "shared-route run group chat push" $ do
    ridesOnRun <- Seats.ridesOnRun ride.bppRideId
    let fellowRiderIds = nub [s.riderId | (r, s) <- ridesOnRun, isLive r, not (Seats.seatEnded s.status), s.riderId /= senderId]
    forM_ fellowRiderIds $ \riderId ->
      Seats.safely "group chat message" $ notifyChatMessage riderId (Just senderName) message ()
  where
    isLive r = r.status `elem` [DRide.UPCOMING, DRide.NEW, DRide.INPROGRESS]
