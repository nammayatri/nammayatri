{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-deprecations #-}

module Tools.Notifications where

import qualified BecknV2.OnDemand.Enums as BecknEnums
import qualified Data.List as L
import qualified Data.Text as T
import Data.Time hiding (secondsToNominalDiffTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Action.UI.PersonDefaultEmergencyNumber as DPDEN
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingPartiesLink as Fields
import qualified Domain.Types.BppDetails as DBppDetails
import Domain.Types.EmptyDynamicParam
import Domain.Types.Estimate (Estimate)
import qualified Domain.Types.EstimateStatus as DEstimate
import qualified Domain.Types.Extra.RiderPreferences as RP
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.Journey
import qualified Domain.Types.JourneyLeg as Fields
import qualified Domain.Types.LocationAddress as Fields
import Domain.Types.Merchant
import qualified Domain.Types.MerchantMessage as DMM
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import qualified Domain.Types.MerchantPushNotification as Fields
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified Domain.Types.NotificationSoundsConfig as NSC
import Domain.Types.Person as Person
import qualified Domain.Types.PersonDisability as Fields
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.RefundRequest as DRefundRequest
import Domain.Types.RegistrationToken as RegToken
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.Ride as SRide
import Domain.Types.RiderConfig as DRC
import qualified Domain.Types.RiderPreferences as Fields
import qualified Domain.Types.RiderPreferredOption as DRPO
import qualified Domain.Types.SavedReqLocation as DSRL
import Domain.Types.SearchRequest as SearchRequest
import qualified Domain.Types.ServiceTierType as DST
import Domain.Types.TranslationKey (legacyOrKeyName, storedText)
import Domain.Types.TranslationKeys (RiderPushKey (..), RiderTranslationKey (..))
import Domain.Types.Trip (TripCategory)
import qualified Domain.Types.Trip as Trip
import qualified Domain.Types.VehicleVariant as VehicleVariant
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Common
import Kernel.Beam.Functions
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.Notification.FCM.Types as FCMType
import Kernel.External.Types (Language, SchedulerFlow, ServiceFlow)
import Kernel.Prelude (getField)
import qualified Kernel.Prelude as Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto hiding (count, runInReplica)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import qualified Kernel.Types.Price as Price
import Kernel.Utils.Common hiding (getCurrentTime)
import qualified Kernel.Utils.Common as KUC
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Lib.Yudhishthira.Types as LYT
import qualified Safety.Domain.Types.Common as SafetyCommon
import qualified Safety.Domain.Types.PersonDefaultEmergencyNumber as Fields
import qualified Safety.Domain.Types.SafetySettings as Fields
import qualified Safety.Storage.Queries.PersonDefaultEmergencyNumber as QPDEN
import qualified Safety.Storage.Queries.SafetySettingsExtra as Lib
import qualified SharedLogic.FavouriteBusCard as FavBusCard
import SharedLogic.JobScheduler hiding (ScheduleTagActionNotificationJobData (..), ScheduledRideNotificationsToRiderJobData (..))
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified SharedLogic.Person as SLP
import SharedLogic.Quote
import Storage.Beam.SchedulerJob ()
import Storage.Beam.Sos ()
import qualified Storage.CachedQueries.FollowRide as CQFollowRide
import qualified Storage.CachedQueries.JourneyLeg as CQJourneyLeg
import qualified Storage.CachedQueries.Merchant.MerchantMessage as CMM
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import qualified Storage.CachedQueries.RiderPreferences as CQRP
import qualified Storage.CachedQueries.Sos as CQSos
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.Estimate as QEstimate
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Storage.Queries.NotificationSoundsConfig as SQNSC
import qualified Storage.Queries.Person as Person
import qualified Storage.Queries.PersonDisability as PD
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSearchReqLite
import qualified Storage.Queries.Transformers.Booking as TBooking
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.SMS as Sms
import qualified Tools.SharedRedisKeys as SharedRedisKeys
import qualified Tools.Whatsapp as Whatsapp
import qualified UrlShortner.Common as UrlShortner

templateText :: Text -> Text
templateText txt = "{#" <> txt <> "#}"

showLocalTime :: Seconds -> UTCTime -> Text
showLocalTime timeDiffFromUtc time = T.pack $ formatTime defaultTimeLocale "%d %b, %I:%M %p" $ addUTCTime (secondsToNominalDiffTime timeDiffFromUtc) time

-- | A push request for a key. The row is looked up under the key's name, then its legacy name.
createKeyedNotificationReq :: RiderPushKey -> (NotificationRequest -> NotificationRequest) -> NotificationRequest
createKeyedNotificationReq key modifier =
  modifier
    NotificationRequest
      { subCategory = Nothing,
        notificationKey = key,
        priority = Nothing,
        ttl = Nothing,
        showType = Notification.SHOW,
        soundTag = Nothing,
        notificationTypeForSound = Nothing,
        auth = Nothing
      }

data NotificationRequest = NotificationRequest
  { subCategory :: Maybe Notification.SubCategory,
    -- | The key the push row is looked up by.
    notificationKey :: RiderPushKey,
    priority :: Maybe Notification.MessagePriority,
    ttl :: Maybe UTCTime,
    showType :: Notification.ShowNotification,
    soundTag :: Maybe Text,
    notificationTypeForSound :: Maybe Notification.Category,
    auth :: Maybe Notification.Auth
  }
  deriving (Generic, Show, Eq)

-- | The title and body of a code-owned key's row in the reader's language with the parameters
-- filled in, else the code's own English text, so the push is always sent.
buildMerchantPNContentWithFallback :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> Maybe Language -> RiderPushKey -> [(Text, Text)] -> (Text, Text) -> m (Text, Text)
buildMerchantPNContentWithFallback merchantOperatingCityId mbLanguage key templateParams fallback =
  maybe fallback (\merchantPN -> (buildTemplate templateParams merchantPN.title, buildTemplate templateParams merchantPN.body))
    <$> CPN.findMatchingMerchantPNByKey merchantOperatingCityId key Nothing Nothing mbLanguage Nothing

buildTemplate :: [(Text, Text)] -> Text -> Text
buildTemplate paramVars template =
  foldl'
    ( \msg (findKey, replaceVal) ->
        T.replace (templateText findKey) replaceVal msg
    )
    template
    paramVars

buildTrackingUrl :: Id SRide.Ride -> [(Text, Text)] -> Text -> Text
buildTrackingUrl rideId extraQueryParams trackingUrlPattern = (buildTemplate extraQueryParams trackingUrlPattern) <> rideId.getId

-- Raw FCM dispatch, NO rider-preference gate. Exists only so notifyPerson can dispatch
-- after the gate passes -- do not call this from anywhere else. Every genuine send site
-- must go through the gated notifyPerson below.

findNotificationServiceConfig ::
  ServiceFlow m r =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Notification.NotificationService ->
  m Notification.NotificationServiceConfig
findNotificationServiceConfig merchantId merchantOperatingCityId service = do
  merchantNotificationServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.NotificationService service)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "notification" (show service))
  case merchantNotificationServiceConfig.serviceConfig of
    DMSC.NotificationServiceConfig msc -> pure msc
    _ -> throwError $ InternalError "Unknown ServiceConfig"

notifyPersonUnchecked ::
  ( ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Id Person ->
  Notification.NotificationReq a b ->
  Maybe FCMType.LiveActivityReq ->
  m ()
notifyPersonUnchecked merchantId merchantOperatingCityId personId req liveActivityReq = do
  merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
  let providers = fromMaybe [] merchantConfig.notifyPersonProviders
      isProviderCategory = show req.category `elem` fromMaybe [] merchantConfig.notifyPersonProvidersCategories
  if not (null providers) && isProviderCategory
    then Notification.notifyPersonWithAllProviders (handler merchantConfig providers) req liveActivityReq (clearDeviceToken personId)
    else do
      serviceConfig <- findServiceConfig merchantConfig.notifyPerson
      Notification.notifyPerson serviceConfig req liveActivityReq (clearDeviceToken personId)
  where
    findServiceConfig = findNotificationServiceConfig merchantId merchantOperatingCityId
    handler merchantConfig providers = Notification.NotficationServiceHandler {..}
      where
        getNotificationServiceList = pure $ L.nub (merchantConfig.notifyPerson : providers)
        getServiceConfig = findServiceConfig
        iosModifier fcmData = fcmData
{-# WARNING notifyPersonUnchecked "Sends a push with no rider-preference check. Use Tools.Notifications.notifyPerson instead." #-}

-- THE sanctioned entry point for sending a push -- always enforces
-- notificationSendMode. mbCategory should be `Just <precise category>` when the
-- caller already knows it (e.g. dynamicNotifyPerson has merchantPN.notificationCategory
-- in scope); pass `Nothing` to fall back to deriveNotificationCategory req.category.
notifyPerson ::
  ( ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Id Person ->
  Maybe RP.NotificationCategory ->
  Notification.NotificationReq a b ->
  Maybe FCMType.LiveActivityReq ->
  m ()
notifyPerson merchantId merchantOperatingCityId personId mbCategory req liveActivityReq = do
  category <- maybe (deriveNotificationCategory merchantOperatingCityId req.category) pure mbCategory
  sendMode <- notificationSendMode personId merchantOperatingCityId category
  case sendMode of
    Suppress -> logInfo $ "NOTIF_SUPPRESSED_BY_PREFERENCE - category:" <> show category <> " fcmCategory:" <> show req.category <> " personId:" <> personId.getId <> " title:" <> req.title
    SendSilent -> do
      logInfo $ "NOTIF_SILENCED_BY_PREFERENCE - category:" <> show category <> " fcmCategory:" <> show req.category <> " personId:" <> personId.getId <> " title:" <> req.title
      notifyPersonUnchecked merchantId merchantOperatingCityId personId req {Notification.showNotification = Notification.DO_NOT_SHOW} liveActivityReq
    SendNormal -> notifyPersonUnchecked merchantId merchantOperatingCityId personId req liveActivityReq

sendLiveActivityToPerson ::
  ( ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int]
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Id Person ->
  Maybe Text ->
  FCMType.LiveActivityReq ->
  m FCMType.LiveActivityResult
sendLiveActivityToPerson merchantId merchantOperatingCityId personId mbDeviceToken req = do
  merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
  serviceConfig <- findNotificationServiceConfig merchantId merchantOperatingCityId merchantConfig.notifyPerson
  Notification.sendLiveActivity serviceConfig personId.getId mbDeviceToken req

-- | Best effort. Does nothing without a card token (Android ends in FavouriteBusCardSender).
endFavouriteBusCard ::
  ( ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int]
  ) =>
  Person ->
  DSRL.SavedReqLocation ->
  m Bool
endFavouriteBusCard person savedLocation =
  fmap (fromMaybe False) . forM (savedLocation.activityStartedAt >> savedLocation.activityPushToken) $ \cardToken -> do
    nowUnix <- floor . utcTimeToPOSIXSeconds <$> KUC.getCurrentTime
    let endReq =
          FCMType.LiveActivityReq
            { liveActivityToken = cardToken,
              liveActivityReqType = "end",
              liveActivityNotificationType = "BUS_REMINDER",
              -- A final content state: without one the phone can leave the card up.
              liveActivityContentState = Just . toJSON $ FavBusCard.CardState FavBusCard.NONE [],
              liveActivityAttributesType = Nothing,
              liveActivityAttributes = Nothing,
              liveActivityStaleDate = Nothing,
              liveActivityDismissalDate = Just nowUnix,
              liveActivityAlertTitle = Nothing,
              liveActivityAlertBody = Nothing,
              liveActivityAlertSound = Nothing,
              liveActivityApnsPriority = "10"
            }
    result <- try @_ @SomeException $ sendLiveActivityToPerson person.merchantId person.merchantOperatingCityId person.id person.deviceToken endReq
    case result of
      Right FCMType.LiveActivitySent -> logInfo ("FAV_BUS_CARD_ENDED riderId=" <> person.id.getId <> " tag=" <> savedLocation.tag) >> pure True
      Right other -> logError ("FAV_BUS_CARD_END_FAILED riderId=" <> person.id.getId <> " result=" <> show other) >> pure False
      Left err -> logError ("FAV_BUS_CARD_END_FAILED riderId=" <> person.id.getId <> " err=" <> show err) >> pure False

clearDeviceToken :: (MonadFlow m, EsqDBFlow m r) => Id Person -> m ()
clearDeviceToken = Person.clearDeviceTokenByPersonId

-- dynamicNotifyPerson person notificationRequest notifyType dynamicParam entity tripCategory [varparams]
dynamicNotifyPerson ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], ToJSON a, ToJSON b) =>
  Person.Person ->
  NotificationRequest ->
  a ->
  Notification.Entity b ->
  Maybe TripCategory ->
  [(Text, Text)] ->
  Maybe [LYT.ConfigVersionMap] ->
  Maybe FCMType.LiveActivityReq ->
  m ()
dynamicNotifyPerson person notiData dynamicParams entity tripCategory dynamicTemplateParams mbConfigVersionMap liveActivityReq = do
  let merchantOperatingCityId = person.merchantOperatingCityId
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey merchantOperatingCityId notiData.notificationKey tripCategory notiData.subCategory person.language mbConfigVersionMap
  when (EulerHS.Prelude.isNothing mbMerchantPN) $ logError $ "MISSED_FCM - " <> legacyOrKeyName notiData.notificationKey
  whenJust mbMerchantPN \merchantPN -> do
    when (merchantPN.shouldTrigger) $ do
      let soundNotificationType = fromMaybe (merchantPN.fcmNotificationType) notiData.notificationTypeForSound
      notificationSoundFromConfig <- SQNSC.findByNotificationType soundNotificationType merchantOperatingCityId
      notificationSound <- getNotificationSound notiData.soundTag notificationSoundFromConfig
      let title = buildTemplate dynamicTemplateParams merchantPN.title
          body = buildTemplate dynamicTemplateParams merchantPN.body
          notificationData =
            Notification.NotificationReq
              { category = merchantPN.fcmNotificationType,
                subCategory = notiData.subCategory,
                showNotification = notiData.showType,
                messagePriority = notiData.priority,
                entity = entity,
                body = body,
                title = title,
                auth = fromMaybe (Notification.Auth person.id.getId person.deviceToken person.notificationToken) notiData.auth,
                sound = notificationSound,
                ttl = notiData.ttl,
                dynamicParams = dynamicParams,
                overlayNotificationData = Nothing
              }
      --logDebug $ "DFCM - " <> show notiData.notificationKey <> " Title -> " <> show title <> " body - " <> show body
      notifyPerson person.merchantId merchantOperatingCityId person.id (Just merchantPN.notificationCategory) notificationData liveActivityReq

data NotificationSendMode
  = SendNormal
  | SendSilent
  | Suppress
  deriving (Show, Eq)

-- Checked in order: the rider's own preference first (always needed to decide
-- SendNormal vs. not, and typically the only Hedis read on the hot path -- most
-- notifications aren't disabled by the rider), then
-- RiderConfig.alwaysAllowedNotificationCategories only when the rider has disabled the
-- category, to decide SendSilent vs. Suppress. A missing RiderConfig row (lookup
-- failure) is treated as "no override" (Suppress), not as an error -- this gate must
-- never throw and block a send outright over a config-fetch hiccup.
notificationSendMode :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> Id MerchantOperatingCity -> RP.NotificationCategory -> m NotificationSendMode
notificationSendMode personId merchantOperatingCityId category = do
  mbPref <- CQRP.findNotificationPreferenceByRiderId personId
  let riderEnabled = case mbPref of
        Nothing -> True
        Just pref -> case pref.preferenceData of
          RP.NotificationPreference d -> category `elem` d.enabledCategories
          RP.LocationPickupPreference _ -> True
  if riderEnabled
    then pure SendNormal
    else do
      mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
      let alwaysAllowed = maybe False ((category `elem`) . (.alwaysAllowedNotificationCategories)) mbRiderConfig
      pure $ if alwaysAllowed then SendSilent else Suppress

-- Fallback classification used by notifyPerson when a call site doesn't already know
-- its precise RP.NotificationCategory (i.e. passes mbCategory = Nothing).
deriveNotificationCategory :: (CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> Notification.Category -> m RP.NotificationCategory
deriveNotificationCategory merchantOperatingCityId category = do
  merchantPNs <- CPN.findAllByMerchantOpCityId merchantOperatingCityId Nothing
  pure $ maybe RP.RIDE_RELATED (.notificationCategory) (L.find (\pn -> pn.fcmNotificationType == category) merchantPNs)

--------------------------------------------------------------------------------------------------

notifyOnDriverOfferIncoming ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], EsqDBFlow m r, EsqDBReplicaFlow m r) =>
  Id Estimate ->
  Maybe TripCategory ->
  [DQuote.Quote] ->
  Person.Person ->
  [DBppDetails.BppDetails] ->
  m ()
notifyOnDriverOfferIncoming estimateId tripCategory quotes person bppDetailList = do
  isValueAddNPList <- Prelude.for bppDetailList $ \bpp -> CQVAN.isValueAddNP bpp.subscriberId
  quoteEntities <- mkQAPIEntityList Nothing quotes bppDetailList isValueAddNPList
  let entity = Notification.Entity Notification.Product estimateId.getId quoteEntities
      notiReq = createKeyedNotificationReq RiderPush_Quote_DriverIncoming identity
  dynamicNotifyPerson person notiReq EmptyDynamicParam entity tripCategory mempty Nothing Nothing

-- title = "New driver offers incoming!"
-- body = "There are new driver offers! Check the app for details"

notifyOnRideSearchExpired ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], EsqDBFlow m r, EsqDBReplicaFlow m r) =>
  SearchRequest ->
  m ()
notifyOnRideSearchExpired searchReq = do
  logDebug "Sending ride search expired notification"
  let searchRequestId = searchReq.id
  person <- Person.findById searchReq.riderId
  mbJourneyLeg <- QJourneyLeg.findByRideSearchRequest searchReq
  whenJust (mbJourneyLeg >>= (.legPricingId)) $ QEstimate.updateStatus DEstimate.RIDE_SEARCH_EXPIRED . Id
  case person of
    Just personObj -> do
      let entity = Notification.Entity Notification.SearchRequest searchRequestId.getId ()
          dynamicParams = EmptyDynamicParam
          destination = do
            loc <- getField @"toLocation" searchReq
            let addr = getField @"address" loc
            getField @"building" addr
              <|> getField @"title" addr
              <|> getField @"area" addr
              <|> getField @"street" addr
              <|> getField @"city" addr
      liveActivityReq <- forM personObj.liveActivityToken $ \liveActivityToken -> do
        liveActivityCustomMessage <- fromMaybe "Your ride search has expired!!" . storedText <$> CQTranslations.findTextByKey personObj.merchantOperatingCityId personObj.language LiveActivity_Message_SearchExpired
        pure $
          FCMType.LiveActivityReq
            { liveActivityToken,
              liveActivityReqType = "end",
              liveActivityNotificationType = "CANCELLED_PRODUCT",
              liveActivityContentState =
                Just . toJSON $
                  FCMType.LiveActivityContentState
                    { activityStatus = "CANCELLED",
                      driverInfo = Nothing,
                      bookingInfo =
                        Just $
                          FCMType.BookingInfo
                            { vehicleColor = Nothing,
                              vehicleName = Nothing,
                              vehicleNumber = Nothing,
                              vehicleVariant = Nothing,
                              source = Nothing,
                              destination = destination,
                              estimatedFare = Nothing
                            },
                      timerDuration = Nothing,
                      customMessage = Just liveActivityCustomMessage
                    },
              liveActivityAttributesType = Nothing,
              liveActivityAttributes = Nothing,
              liveActivityStaleDate = Nothing,
              liveActivityDismissalDate = Nothing,
              liveActivityAlertTitle = Just "LIVE",
              liveActivityAlertBody = Nothing,
              liveActivityAlertSound = Nothing,
              liveActivityApnsPriority = "10"
            }
      dynamicNotifyPerson
        personObj
        (createKeyedNotificationReq RiderPush_Search_Expired identity)
        dynamicParams
        entity
        Nothing
        []
        (Just searchReq.configInExperimentVersions)
        liveActivityReq
    _ -> pure ()

-- title = "Ride search expired!"
-- body = "Your ride search has expired. Please retry"

data RideAssignedParam = RideAssignedParam
  { driverName :: Text,
    rideTime :: UTCTime,
    bookingId :: Id SRB.Booking,
    isScheduledBooking :: Bool,
    -- | The BPP activated a scheduled ride (UPCOMING to NEW): the app opens the ride's tracking on this push, however
    -- far the pickup still is.
    isScheduledRideActivated :: Bool
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

notifyOnRideAssigned ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  SRide.Ride ->
  m ()
notifyOnRideAssigned = notifyOnDriverAssignedWith Notification.DRIVER_ASSIGNMENT RiderPush_Driver_Assigned False

-- | notifyOnRideAssigned for the activation of a scheduled ride: the same push, marked as the activation.
notifyOnScheduledRideActivated ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  SRide.Ride ->
  m ()
notifyOnScheduledRideActivated = notifyOnDriverAssignedWith Notification.DRIVER_ASSIGNMENT RiderPush_Driver_Assigned True

-- | Same as notifyOnRideAssigned, but tagged as a swap so the client can tell them apart.
notifyOnBetterDriverAssigned ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  SRide.Ride ->
  m ()
notifyOnBetterDriverAssigned = notifyOnDriverAssignedWith Notification.BETTER_DRIVER_ASSIGNED RiderPush_Driver_BetterAssigned False

notifyOnDriverAssignedWith ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Notification.Category ->
  RiderPushKey ->
  Bool ->
  SRB.Booking ->
  SRide.Ride ->
  m ()
notifyOnDriverAssignedWith category pushKey isScheduledRideActivated booking ride = do
  let personId = booking.riderId
      rideId = ride.id
      driverName = ride.driverName
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)

  -- Check if vehicle number matches any special vehicle notification config
  let matchedSpecialVehicleConfig = case riderConfig.specialVehicleNotificationConfigs of
        Just configs -> L.find (\config -> config.vehicleNo == ride.vehicleNumber) configs
        Nothing -> Nothing

  let entity = Notification.Entity Notification.Product rideId.getId (RideAssignedParam driverName booking.startTime booking.id booking.isScheduled isScheduledRideActivated)
      dynamicParams = RideAssignedParam driverName booking.startTime booking.id booking.isScheduled isScheduledRideActivated
  allOtherBookingPartyPersons <- getAllOtherRelatedPartyPersons booking

  forM_ (person : allOtherBookingPartyPersons) $ \person' -> do
    tag <- getDisabilityTag person.hasDisability person'.id

    -- If vehicle number matches, send custom notification first
    whenJust matchedSpecialVehicleConfig $ \specialConfig -> do
      notificationSoundFromConfig <- SQNSC.findByNotificationType category person'.merchantOperatingCityId
      notificationSound <- getNotificationSound tag notificationSoundFromConfig
      let customNotificationData =
            Notification.NotificationReq
              { category = category,
                subCategory = Nothing,
                showNotification = Notification.SHOW,
                messagePriority = Nothing,
                entity = entity,
                body = specialConfig.notificationMessage,
                title = specialConfig.notificationTitle,
                auth = Notification.Auth person'.id.getId person'.deviceToken person'.notificationToken,
                sound = notificationSound,
                ttl = Nothing,
                dynamicParams = dynamicParams,
                overlayNotificationData = Nothing
              }
      notifyPerson person'.merchantId person'.merchantOperatingCityId person'.id Nothing customNotificationData Nothing

    -- Always send the normal driver-assigned notification
    dynamicNotifyPerson
      person'
      (createKeyedNotificationReq pushKey (\r -> r {soundTag = tag}))
      dynamicParams
      entity
      booking.tripCategory
      [("driverName", driverName)]
      (Just booking.configInExperimentVersions)
      ( case person.liveActivityToken of
          Just _liveActivityToken ->
            Just $
              FCMType.LiveActivityReq
                { liveActivityToken = _liveActivityToken,
                  liveActivityReqType = "update",
                  liveActivityNotificationType = legacyOrKeyName pushKey,
                  liveActivityContentState =
                    Just . toJSON $
                      FCMType.LiveActivityContentState
                        { activityStatus = "ASSIGNED",
                          driverInfo =
                            Just $
                              FCMType.DriverInfo
                                { rideOtp = Just (if fromMaybe False ride.enableOtpLessRide then "" else ride.otp),
                                  driverName = Nothing,
                                  distanceLeft = Nothing,
                                  totalDistance = Nothing,
                                  driverNumber = Nothing,
                                  driverProfile = Nothing
                                },
                          bookingInfo =
                            Just $
                              FCMType.BookingInfo
                                { vehicleColor = ride.vehicleColor,
                                  vehicleName = Just ride.vehicleModel,
                                  vehicleNumber = Just ride.vehicleNumber,
                                  vehicleVariant = Just (show ride.vehicleVariant),
                                  source = Nothing,
                                  destination = Nothing,
                                  estimatedFare = Nothing
                                },
                          timerDuration = Nothing,
                          customMessage = Nothing
                        },
                  liveActivityAttributesType = Nothing,
                  liveActivityAttributes = Nothing,
                  liveActivityStaleDate = Nothing,
                  liveActivityDismissalDate = Nothing,
                  liveActivityAlertTitle = Just "LIVE",
                  liveActivityAlertBody = Nothing,
                  liveActivityAlertSound = Nothing,
                  liveActivityApnsPriority = "10"
                }
          _ -> Nothing
      )

notifyOtpRideConfirmed ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  Text ->
  m ()
notifyOtpRideConfirmed booking otp = do
  let personId = booking.riderId
      mbToLocation = case booking.bookingDetails of
        SRB.OneWaySpecialZoneDetails details -> Just details.toLocation
        SRB.OneWayDetails details -> Just details.toLocation
        SRB.DriverOfferDetails details -> Just details.toLocation
        SRB.InterCityDetails details -> Just details.toLocation
        SRB.AmbulanceDetails details -> Just details.toLocation
        SRB.DeliveryDetails details -> Just details.toLocation
        SRB.RentalDetails _ -> Nothing
        _ -> Nothing
      mbDestination = do
        loc <- mbToLocation
        let addr = loc.address
        addr.building <|> addr.title <|> addr.area <|> addr.street <|> addr.city
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product personId.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Ride_OtpConfirmed identity)
    ()
    entity
    booking.tripCategory
    [("otp", otp)]
    (Just booking.configInExperimentVersions)
    ( case person.liveActivityToken of
        Just _liveActivityToken ->
          Just $
            FCMType.LiveActivityReq
              { liveActivityToken = _liveActivityToken,
                liveActivityReqType = "update",
                liveActivityNotificationType = "DRIVER_ASSIGNMENT",
                liveActivityContentState =
                  Just . toJSON $
                    FCMType.LiveActivityContentState
                      { activityStatus = "NEW",
                        driverInfo =
                          Just $
                            FCMType.DriverInfo
                              { rideOtp = Just otp,
                                driverName = Nothing,
                                distanceLeft = Nothing,
                                totalDistance = Nothing,
                                driverNumber = Nothing,
                                driverProfile = Nothing
                              },
                        bookingInfo =
                          Just $
                            FCMType.BookingInfo
                              { vehicleColor = Nothing,
                                vehicleName = Nothing,
                                vehicleNumber = Nothing,
                                vehicleVariant = Just (show (VehicleVariant.castServiceTierToVariant booking.vehicleServiceTierType)),
                                source = Nothing,
                                destination = mbDestination,
                                estimatedFare = Nothing
                              },
                        timerDuration = Nothing,
                        customMessage = Nothing
                      },
                liveActivityAttributesType = Nothing,
                liveActivityAttributes = Nothing,
                liveActivityStaleDate = Nothing,
                liveActivityDismissalDate = Nothing,
                liveActivityAlertTitle = Just "LIVE",
                liveActivityAlertBody = Nothing,
                liveActivityAlertSound = Nothing,
                liveActivityApnsPriority = "10"
              }
        _ -> Nothing
    )

notifyOnScheduledRideAccepted ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  SRide.Ride ->
  m ()
notifyOnScheduledRideAccepted booking ride = do
  let personId = booking.riderId
      rideId = ride.id
      driverName = ride.driverName
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let merchantOperatingCityId = person.merchantOperatingCityId
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOperatingCityId.getId)
  notificationSoundFromConfig <- SQNSC.findByNotificationType Notification.DRIVER_ASSIGNMENT merchantOperatingCityId
  tag <- getDisabilityTag person.hasDisability personId
  notificationSound <- getNotificationSound tag notificationSoundFromConfig
  let startTime = showLocalTime riderConfig.timeDiffFromUtc booking.startTime
  (title, body) <-
    buildMerchantPNContentWithFallback
      merchantOperatingCityId
      person.language
      RiderPush_Driver_AssignedScheduled
      [("driverName", driverName), ("startTime", startTime)]
      ("Driver assigned!", unwords [driverName, "will be your driver for your scheduled trip starting at ", startTime])
  let notificationData =
        Notification.NotificationReq
          { category = Notification.DRIVER_ASSIGNMENT,
            subCategory = Nothing,
            showNotification = Notification.SHOW,
            messagePriority = Nothing,
            entity = Notification.Entity Notification.Product rideId.getId (RideAssignedParam driverName booking.startTime booking.id booking.isScheduled False),
            body = body,
            title = title,
            dynamicParams = RideAssignedParam driverName booking.startTime booking.id booking.isScheduled False,
            auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
            ttl = Nothing,
            sound = notificationSound,
            overlayNotificationData = Nothing
          }
  notifyPerson person.merchantId merchantOperatingCityId person.id Nothing notificationData Nothing

newtype RideStartedParam = RideStartedParam
  { driverName :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

newtype ServiceTierChangedParam = ServiceTierChangedParam
  { serviceTierName :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | The app tells this push from other trip updates by 'notificationKey', not by its text.
data ServiceTierChangedData = ServiceTierChangedData
  { serviceTierName :: Text,
    notificationKey :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

notifyOnServiceTierChange ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  DST.ServiceTierType ->
  Maybe Text ->
  m ()
notifyOnServiceTierChange booking newVehicleServiceTier mbServiceTierName = do
  let personId = booking.riderId
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  newServiceTierName <- serviceTierNameFor person newVehicleServiceTier mbServiceTierName
  let entity = Notification.Entity Notification.Product booking.id.getId (ServiceTierChangedData newServiceTierName (legacyOrKeyName RiderPush_Ride_ServiceTierChanged))
      dynamicParams = ServiceTierChangedParam newServiceTierName
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Ride_ServiceTierChanged identity)
    dynamicParams
    entity
    booking.tripCategory
    [("serviceTierName", newServiceTierName)]
    (Just booking.configInExperimentVersions)
    Nothing

newtype TripAssignedData = TripAssignedData
  { tripCategory :: Maybe TripCategory
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | The tier name the rider sees: the keyed row in their language, else the keyed English row, else the booking's own name, else the type.
serviceTierNameFor :: (CacheFlow m r, EsqDBFlow m r) => Person.Person -> DST.ServiceTierType -> Maybe Text -> m Text
serviceTierNameFor person serviceTierType mbServiceTierName =
  fromMaybe (fromMaybe (show serviceTierType) mbServiceTierName) . storedText <$> CQTranslations.findTextByKey person.merchantOperatingCityId person.language (ServiceTier_Name serviceTierType)

notifyOnRideStarted ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  SRide.Ride ->
  m ()
notifyOnRideStarted booking ride = do
  let personId = booking.riderId
      rideId = ride.id
      driverName = ride.driverName
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product rideId.getId (TripAssignedData booking.tripCategory)
      dynamicParams = RideStartedParam driverName
      toLocationDestination = do
        loc <- ride.toLocation
        let addr = loc.address
        addr.building <|> addr.title <|> addr.area <|> addr.street <|> addr.city
  -- finding other booking parties for delivery --
  allOtherBookingPartyPersons <- getAllOtherRelatedPartyPersons booking
  forM_ (person : allOtherBookingPartyPersons) $ \person' -> do
    tag <- getDisabilityTag person.hasDisability person'.id
    serviceTierName <- serviceTierNameFor person' booking.vehicleServiceTierType booking.serviceTierName
    dynamicNotifyPerson
      person'
      (createKeyedNotificationReq RiderPush_Trip_Started (\r -> r {soundTag = tag}))
      dynamicParams
      entity
      booking.tripCategory
      [ ("driverName", driverName),
        ("serviceTierName", serviceTierName)
      ]
      (Just booking.configInExperimentVersions)
      ( case person.liveActivityToken of
          Just _liveActivityToken ->
            Just $
              FCMType.LiveActivityReq
                { liveActivityToken = _liveActivityToken,
                  liveActivityReqType = "update",
                  liveActivityNotificationType = "TRIP_STARTED",
                  liveActivityContentState =
                    Just . toJSON $
                      FCMType.LiveActivityContentState
                        { activityStatus = "ONRIDE",
                          driverInfo = Nothing,
                          bookingInfo =
                            Just $
                              FCMType.BookingInfo
                                { vehicleColor = ride.vehicleColor,
                                  vehicleName = Just ride.vehicleModel,
                                  vehicleNumber = Just ride.vehicleNumber,
                                  vehicleVariant = Just (show ride.vehicleVariant),
                                  source = Nothing,
                                  destination = toLocationDestination,
                                  estimatedFare = Just (show booking.estimatedFare)
                                },
                          timerDuration = Nothing,
                          customMessage = Nothing
                        },
                  liveActivityAttributesType = Nothing,
                  liveActivityAttributes = Nothing,
                  liveActivityStaleDate = Nothing,
                  liveActivityDismissalDate = Nothing,
                  liveActivityAlertTitle = Just "LIVE",
                  liveActivityAlertBody = Nothing,
                  liveActivityAlertSound = Nothing,
                  liveActivityApnsPriority = "10"
                }
          _ -> Nothing
      )

-- title = "Your {#serviceTierName#} ride has started!"
-- body = "Your {#serviceTierName#} ride with {#driverName#} has started. Enjoy the ride!"

-- | Collect payment: the driver asked for the fare mid-ride, tell the rider what to pay. The text comes from
-- the RiderPush.Ride.FareUpdated row (legacy name RIDE_FARE_UPDATED); no row means no push. Template params:
--   {#fare#}       amount rounded like the rest of the app, without currency (INR: whole rupees, e.g. "57")
--   {#currency#}   e.g. "INR"
--   {#driverName#}
-- e.g. title = "Please pay your driver ₹{#fare#}", body = "You can view more details in the app"
notifyOnRideFareUpdated ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  SRide.Ride ->
  Price.Price ->
  m ()
notifyOnRideFareUpdated booking ride fare = do
  person <- Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  let entity = Notification.Entity Notification.Product ride.id.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Ride_FareUpdated identity)
    EmptyDynamicParam
    entity
    booking.tripCategory
    [ ("fare", Price.highPrecMoneyToText $ Price.roundAmountByCurrency fare.currency fare.amount),
      ("currency", show fare.currency),
      ("driverName", ride.driverName)
    ]
    (Just booking.configInExperimentVersions)
    Nothing

data RideCompleteParam = RideCompleteParam
  { driverName :: Text,
    fare :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

notifyOnRideCompleted ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  SRB.Booking ->
  SRide.Ride ->
  [Person.Person] ->
  HighPrecMoney ->
  m ()
notifyOnRideCompleted booking ride otherParties rideDiscountAmount = do
  let personId = booking.riderId
      rideId = ride.id
      driverName = ride.driverName
      mbTotalFare = ride.totalFare
      grossTotalFare = fromMaybe booking.estimatedFare mbTotalFare
      totalFare = Price.modifyPrice grossTotalFare (\amt -> max 0 (amt - rideDiscountAmount))
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product rideId.getId ()
      dynamicParams = RideCompleteParam driverName $ show totalFare.amountInt
      toLocationDestination = do
        loc <- ride.toLocation
        let addr = loc.address
        addr.building <|> addr.title <|> addr.area <|> addr.street <|> addr.city
  disableFollowRide personId
  Redis.del $ CQSos.mockSosKey personId
  forM_ (person : otherParties) $ \person' -> do
    tag <- getDisabilityTag person.hasDisability person'.id
    dynamicNotifyPerson
      person'
      (createKeyedNotificationReq RiderPush_Trip_Finished (\r -> r {soundTag = tag}))
      dynamicParams
      entity
      booking.tripCategory
      [ ("driverName", driverName),
        ("totalFare", showPriceWithRounding totalFare)
      ]
      (Just booking.configInExperimentVersions)
      ( case person.liveActivityToken of
          Just _liveActivityToken ->
            Just $
              FCMType.LiveActivityReq
                { liveActivityToken = _liveActivityToken,
                  liveActivityReqType = "end",
                  liveActivityNotificationType = "TRIP_FINISHED",
                  liveActivityContentState =
                    Just . toJSON $
                      FCMType.LiveActivityContentState
                        { activityStatus = "COMPLETED",
                          driverInfo = Nothing,
                          bookingInfo =
                            Just $
                              FCMType.BookingInfo
                                { vehicleColor = ride.vehicleColor,
                                  vehicleName = Just ride.vehicleModel,
                                  vehicleNumber = Just ride.vehicleNumber,
                                  vehicleVariant = Just (show ride.vehicleVariant),
                                  source = Nothing,
                                  destination = toLocationDestination,
                                  estimatedFare = Just (showPriceWithRounding totalFare)
                                },
                          timerDuration = Nothing,
                          customMessage = Nothing
                        },
                  liveActivityAttributesType = Nothing,
                  liveActivityAttributes = Nothing,
                  liveActivityStaleDate = Nothing,
                  liveActivityDismissalDate = Nothing,
                  liveActivityAlertTitle = Just "LIVE",
                  liveActivityAlertBody = Nothing,
                  liveActivityAlertSound = Nothing,
                  liveActivityApnsPriority = "10"
                }
          _ -> Nothing
      )

  fork "Create Post ride safety job" $ do
    safetySettings <- Lib.findSafetySettingsWithFallback (cast person.id) (Lib.getDefaultSafetySettings (cast person.id) (Just $ SLP.riderPersonToSafetySettingsPersonDefaults person))
    riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
    now <- getLocalCurrentTime riderConfig.timeDiffFromUtc
    let convertToPersonRideShareOptions :: SafetyCommon.RideShareOptions -> RideShareOptions
        convertToPersonRideShareOptions = \case
          SafetyCommon.ALWAYS_SHARE -> ALWAYS_SHARE
          SafetyCommon.SHARE_WITH_TIME_CONSTRAINTS -> SHARE_WITH_TIME_CONSTRAINTS
          SafetyCommon.NEVER_SHARE -> NEVER_SHARE
    when (checkSafetySettingConstraint (Just $ convertToPersonRideShareOptions safetySettings.enablePostRideSafetyCheck) riderConfig now) $ do
      let scheduleAfter = riderConfig.postRideSafetyNotificationDelay
          postRideSafetyNotificationJobData = PostRideSafetyNotificationJobData {rideId = ride.id, personId = booking.riderId}
      createJobIn @_ @'PostRideSafetyNotification ride.merchantId ride.merchantOperatingCityId scheduleAfter (postRideSafetyNotificationJobData :: PostRideSafetyNotificationJobData)

-- title = "Trip finished!"
-- body = "Hope you enjoyed your trip with {#driverName#}. Total Fare {#totalFare#}"

disableFollowRide ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Id Person ->
  m ()
disableFollowRide personId = do
  emContacts <- QPDEN.findAllByPersonId (cast personId)
  let followingContacts = filter (\item -> item.shareTripWithEmergencyContactOption /= Just SafetyCommon.NEVER_SHARE || item.enableForShareRide) emContacts
  mapM_
    ( \contact -> maybe (pure ()) (updateFollowRideCount . cast) contact.contactPersonId
    )
    followingContacts
  void $ QPDEN.updateShareRideForAll (cast personId) False
  where
    updateFollowRideCount emPersonId = do
      CQFollowRide.updateFollowRideList emPersonId personId False
      list <- CQFollowRide.getFollowRideCounter emPersonId
      when (L.null list) $ do
        CQFollowRide.clearFollowsRideCounter emPersonId
        Person.updateFollowsRide False emPersonId

notifyOnExpiration ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SearchRequest ->
  m ()
notifyOnExpiration searchReq = do
  let searchRequestId = searchReq.id
  let personId = searchReq.riderId
  person <- Person.findById personId
  let tripCategory = case searchReq.riderPreferredOption of
        DRPO.Delivery -> Just (Trip.Delivery Trip.OneWayOnDemandDynamicOffer)
        _ -> Nothing
  case person of
    Just p -> do
      let entity = Notification.Entity Notification.SearchRequest searchRequestId.getId ()
          dynamicParams = EmptyDynamicParam
      dynamicNotifyPerson
        p
        (createKeyedNotificationReq RiderPush_Search_Expired identity)
        dynamicParams
        entity
        tripCategory
        []
        (Just searchReq.configInExperimentVersions)
        Nothing
    _ -> pure ()

-- title = T.pack "Ride expired!"
-- body =
--   unwords
--     [ "Your ride has expired as you did not confirm any offer.",
--       "Please book again to continue."
--     ]

notifyOnRegistration ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  RegistrationToken ->
  Person ->
  Maybe Text ->
  m ()
notifyOnRegistration regToken person mbDeviceToken = do
  let tokenId = RegToken.id regToken
      entity = Notification.Entity Notification.Merchant tokenId.getId ()
      auth = Just $ Notification.Auth person.id.getId mbDeviceToken person.notificationToken
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Account_RegistrationApproved (\r -> r {auth = auth}))
    EmptyDynamicParam
    entity
    Nothing
    []
    Nothing
    Nothing

-- title = T.pack "Registration Completed!"
-- body =
--   unwords
--     [ "Welcome to Yatri.",
--       "Click here to book your first ride with us."
--     ]

data RideCancelParam = RideCancelParam
  { rideTime :: UTCTime,
    bookingId :: Id SRB.Booking
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

notifyOnBookingCancelled ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  SBCR.CancellationSource ->
  DBppDetails.BppDetails ->
  Maybe DRide.Ride ->
  [Person.Person] ->
  m ()
notifyOnBookingCancelled booking cancellationSource bppDetails mbRide otherParties = do
  person <- Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  let notificationSoundType = case cancellationSource of
        SBCR.ByDriver -> do
          case mbRide of
            Nothing -> Notification.CANCELLED_PRODUCT
            Just _ -> Notification.CANCELLED_PRODUCT_DRIVER
        SBCR.ByUser -> Notification.CANCELLED_PRODUCT_USER
        _ -> Notification.CANCELLED_PRODUCT
      (liveActivityMessageKey, liveActivityDefaultMessage) = case cancellationSource of
        SBCR.ByDriver -> do
          case mbRide of
            Nothing -> (LiveActivity_Message_NoDriversFound, "Sorry, No drivers found!")
            Just _ -> (LiveActivity_Message_DriverCancelled, "The driver had to cancel the ride!")
        SBCR.ByUser -> (LiveActivity_Message_UserCancelled, "You have cancelled your ride!")
        _ -> (LiveActivity_Message_NoDriversFound, "Sorry, No drivers found!")
  fork "Disabling share ride" $ do
    disableFollowRide person.id
    Redis.del $ CQSos.mockSosKey person.id
  let notiKey = case mbRide of
        Just _ -> RiderPush_Booking_CancelledWithRide
        Nothing -> RiderPush_Booking_CancelledNoRide
      entity = Notification.Entity Notification.Product booking.id.getId (RideCancelParam booking.startTime booking.id)
      dynamicParams = RideCancelParam booking.startTime booking.id
      toLocationDestination = do
        destinationAdd <- case booking.bookingDetails of
          SRB.RentalDetails _ -> Nothing
          -- Destination-less like Rental — no toLocation to show in the notification.
          SRB.EasyBookingDetails _ -> Nothing
          SRB.OneWayDetails details -> Just details.toLocation
          SRB.DriverOfferDetails details -> Just details.toLocation
          SRB.OneWaySpecialZoneDetails details -> Just details.toLocation
          SRB.InterCityDetails details -> Just details.toLocation
          SRB.AmbulanceDetails details -> Just details.toLocation
          SRB.DeliveryDetails details -> Just details.toLocation
          SRB.MeterRideDetails details -> details.toLocation
        let addr = destinationAdd.address
        addr.building <|> addr.title <|> addr.area <|> addr.street <|> addr.city
  liveActivityReq <- forM person.liveActivityToken $ \liveActivityToken -> do
    liveActivityCustomMessage <- fromMaybe liveActivityDefaultMessage . storedText <$> CQTranslations.findTextByKey person.merchantOperatingCityId person.language liveActivityMessageKey
    pure $
      FCMType.LiveActivityReq
        { liveActivityToken,
          liveActivityReqType = "end",
          liveActivityNotificationType = "CANCELLED_PRODUCT",
          liveActivityContentState =
            Just . toJSON $
              FCMType.LiveActivityContentState
                { activityStatus = "CANCELLED",
                  driverInfo = Nothing,
                  bookingInfo =
                    Just $
                      FCMType.BookingInfo
                        { vehicleColor = Nothing,
                          vehicleName = Nothing,
                          vehicleNumber = Nothing,
                          vehicleVariant = Nothing,
                          source = Nothing,
                          destination = toLocationDestination,
                          estimatedFare = Nothing
                        },
                  timerDuration = Nothing,
                  customMessage = Just liveActivityCustomMessage
                },
          liveActivityAttributesType = Nothing,
          liveActivityAttributes = Nothing,
          liveActivityStaleDate = Nothing,
          liveActivityDismissalDate = Nothing,
          liveActivityAlertTitle = Just "LIVE",
          liveActivityAlertBody = Nothing,
          liveActivityAlertSound = Nothing,
          liveActivityApnsPriority = "10"
        }
  forM_ (person : otherParties) $ \person' -> do
    tag <- getDisabilityTag person.hasDisability person'.id
    dynamicNotifyPerson
      person'
      ( createKeyedNotificationReq
          notiKey
          ( \r ->
              r
                { notificationTypeForSound = Just notificationSoundType,
                  subCategory = Just $ cancellationSourceToSubCategory cancellationSource,
                  soundTag = tag
                }
          )
      )
      dynamicParams
      entity
      booking.tripCategory
      [ ("bookingStartTime", showLocalTime riderConfig.timeDiffFromUtc booking.startTime),
        ("orgName", bppDetails.name)
      ]
      (Just booking.configInExperimentVersions)
      liveActivityReq

cancellationSourceToSubCategory :: SBCR.CancellationSource -> Notification.SubCategory
cancellationSourceToSubCategory = \case
  SBCR.ByUser -> Notification.ByUser
  SBCR.ByMerchant -> Notification.ByMerchant
  SBCR.ByDriver -> Notification.ByDriver
  SBCR.ByAllocator -> Notification.ByAllocator
  SBCR.ByApplication -> Notification.ByApplication

-- Notification.CANCELLED_PRODUCT
-- BOOKING_CANCEL_WITH_RIDE
-- BOOKING_CANCEL_WITH_NO_RIDE
-- getTitle = case mbRide of
--   Just _ -> T.pack "Ride cancelled!"
--   Nothing -> case cancellationSource of
--     SBCR.ByUser -> T.pack "Ride cancelled!"
--     _ -> T.pack "Ride Unavailable!"
-- getCancellationText orgName = case cancellationSource of
--   SBCR.ByUser ->
--     unwords
--       [ "You have cancelled your ride for",
--         showTimeIst (booking.startTime) <> ".",
--         "Check the app for details."
--       ]
--   SBCR.ByMerchant ->
--     unwords
--       [ "\"" <> orgName <> "\" agency had to cancel the ride for",
--         showTimeIst (booking.startTime) <> ".",
--         "Please book again to get another ride."
--       ]
--   SBCR.ByDriver ->
--     case mbRide of
--       Nothing ->
--         unwords
--           [ "Sorry, we could not find any driver for your ride at",
--             showTimeIst (booking.startTime) <> ".",
--             "Please try to book again"
--           ]
--       Just _ ->
--         unwords
--           [ "The driver had to cancel the ride for",
--             showTimeIst (booking.startTime) <> ".",
--             "Please book again to get another ride."
--           ]
--   SBCR.ByAllocator ->
--     unwords
--       [ "The ride for",
--         showTimeIst (booking.startTime),
--         "was cancelled as we could not find a driver.",
--         "Please book again to get another ride."
--       ]
--   SBCR.ByApplication ->
--     case mbRide of
--       Nothing ->
--         unwords
--           [ "Sorry, we could not find any driver for your ride at",
--             showTimeIst (booking.startTime) <> ".",
--             "Please try to book again"
--           ]
--       Just _ ->
--         unwords
--           [ "Sorry your ride for",
--             showTimeIst (booking.startTime),
--             "was cancelled.",
--             "Please try to book again"
--           ]

data BookingReallocatedParam = BookingReallocatedParam
  { rideTime :: UTCTime,
    bookingId :: Id SRB.Booking
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

notifyOnBookingReallocated ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  m ()
notifyOnBookingReallocated booking = do
  person <- Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  let entity = Notification.Entity Notification.Product booking.id.getId ()
      dynamicParams = BookingReallocatedParam booking.startTime booking.id
  allOtherBookingPartyPersons <- getAllOtherRelatedPartyPersons booking
  forM_ (person : allOtherBookingPartyPersons) $ \person' -> do
    tag <- getDisabilityTag person.hasDisability person'.id
    dynamicNotifyPerson
      person'
      (createKeyedNotificationReq RiderPush_Booking_Reallocated (\r -> r {soundTag = tag}))
      dynamicParams
      entity
      booking.tripCategory
      [("bookingStartTime", showLocalTime riderConfig.timeDiffFromUtc booking.startTime)]
      (Just booking.configInExperimentVersions)
      Nothing

-- title = T.pack "Ride cancelled! We are allocating another driver"
-- body =
--   unwords
--     [ "The driver had to cancel the ride for",
--       showTimeIst (booking.startTime) <> ".",
--       "Please wait until we allocate another driver."
--     ]

notifyOnEstOrQuoteReallocated ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], CacheFlow m r) =>
  SBCR.CancellationSource ->
  SRB.Booking ->
  Text ->
  m ()
notifyOnEstOrQuoteReallocated cancellationSource booking estOrQuoteId = do
  person <- Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  tag <- getDisabilityTag person.hasDisability person.id
  batchConfig <- SharedRedisKeys.getBatchConfig booking.transactionId
  let entity = Notification.Entity Notification.Product estOrQuoteId (BookingReallocatedParam booking.startTime booking.id)
      subCategory = cancellationSourceToSubCategory cancellationSource
      toLocationDestination = do
        destinationAdd <- case booking.bookingDetails of
          SRB.RentalDetails _ -> Nothing
          -- Destination-less like Rental — no toLocation to show in the notification.
          SRB.EasyBookingDetails _ -> Nothing
          SRB.OneWayDetails details -> Just details.toLocation
          SRB.DriverOfferDetails details -> Just details.toLocation
          SRB.OneWaySpecialZoneDetails details -> Just details.toLocation
          SRB.InterCityDetails details -> Just details.toLocation
          SRB.AmbulanceDetails details -> Just details.toLocation
          SRB.DeliveryDetails details -> Just details.toLocation
          SRB.MeterRideDetails details -> details.toLocation
        let addr = destinationAdd.address
        addr.building <|> addr.title <|> addr.area <|> addr.street <|> addr.city
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Booking_EstimateReallocated (\r -> r {soundTag = tag, subCategory = Just subCategory}))
    EmptyDynamicParam
    entity
    booking.tripCategory
    [("bookingStartTime", showLocalTime riderConfig.timeDiffFromUtc booking.startTime)]
    (Just booking.configInExperimentVersions)
    ( case person.liveActivityToken of
        Just _liveActivityToken ->
          Just $
            FCMType.LiveActivityReq
              { liveActivityToken = _liveActivityToken,
                liveActivityReqType = "update",
                liveActivityNotificationType = "EST_OR_QUOTE_REALLOCATED",
                liveActivityContentState =
                  Just . toJSON $
                    FCMType.LiveActivityContentState
                      { activityStatus = "REALLOCATION",
                        driverInfo = Nothing,
                        bookingInfo =
                          Just $
                            FCMType.BookingInfo
                              { vehicleColor = Nothing,
                                vehicleName = Nothing,
                                vehicleNumber = Nothing,
                                vehicleVariant = Nothing,
                                source = Nothing,
                                destination = toLocationDestination,
                                estimatedFare = Nothing
                              },
                        timerDuration = batchConfig,
                        customMessage = Nothing
                      },
                liveActivityAttributesType = Nothing,
                liveActivityAttributes = Nothing,
                liveActivityStaleDate = Nothing,
                liveActivityDismissalDate = Nothing,
                liveActivityAlertTitle = Just "LIVE",
                liveActivityAlertBody = Nothing,
                liveActivityAlertSound = Nothing,
                liveActivityApnsPriority = "10"
              }
        _ -> Nothing
    )

-- title = T.pack "Searching for a New Driver!"
-- body = case cancellationSource of
--   SBCR.ByUser ->
--     unwords
--       [ "You have cancelled your ride for",
--         showTimeIst (booking.startTime) <> ".",
--         "Please wait while we allocate you another driver."
--       ]
--   SBCR.ByMerchant ->
--     unwords
--       [ "The ride for",
--         showTimeIst (booking.startTime),
--         "is cancelled. Please wait while we allocate you another driver."
--       ]
--   SBCR.ByDriver ->
--     unwords
--       [ "The driver had cancelled the ride for",
--         showTimeIst (booking.startTime) <> ".",
--         "Please wait while we allocate you another driver."
--       ]
--   SBCR.ByAllocator ->
--     unwords
--       [ "The ride for",
--         showTimeIst (booking.startTime),
--         "is cancelled. Please wait while we allocate you another driver."
--       ]
--   SBCR.ByApplication ->
--     unwords
--       [ "Sorry your ride for",
--         showTimeIst (booking.startTime),
--         "was cancelled.",
--         "Please wait while we allocate you another driver."
--       ]

notifyOnQuoteReceived ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  DQuote.Quote ->
  m ()
notifyOnQuoteReceived quote = do
  searchRequest <- QSearchReqLite.findByIdLite quote.requestId >>= fromMaybeM (SearchRequestDoesNotExist quote.requestId.getId)
  person <- Person.findById searchRequest.riderId >>= fromMaybeM (PersonNotFound searchRequest.riderId.getId)
  let entity = Notification.Entity Notification.Product quote.requestId.getId ()
      dynamicParams = EmptyDynamicParam
      tripCategory = case searchRequest.riderPreferredOption of
        DRPO.Delivery -> Just (Trip.Delivery Trip.OneWayOnDemandDynamicOffer)
        _ -> Nothing
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Quote_Received identity)
    dynamicParams
    entity
    tripCategory
    [("quoteFareEstimate", show quote.estimatedFare)]
    (Just searchRequest.configInExperimentVersions)
    Nothing

-- title = T.pack "Quote received!"
-- body =
--   unwords
--     [ "New quote received with price",
--       show quote.estimatedFare <> "."
--     ]

notifyDriverReachingDestination ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Id Person ->
  Maybe TripCategory ->
  m ()
notifyDriverReachingDestination personId tripCategory = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product personId.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Driver_ReachingDestination identity)
    EmptyDynamicParam
    entity
    tripCategory
    []
    Nothing
    Nothing

notifyDriverOnTheWay ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Id Person ->
  Maybe TripCategory ->
  SRide.Ride ->
  m ()
notifyDriverOnTheWay personId tripCategory ride = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product personId.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Driver_OnTheWay identity)
    EmptyDynamicParam
    entity
    tripCategory
    []
    Nothing
    ( case person.liveActivityToken of
        Just _liveActivityToken ->
          Just $
            FCMType.LiveActivityReq
              { liveActivityToken = _liveActivityToken,
                liveActivityReqType = "update",
                liveActivityNotificationType = "DRIVER_ON_THE_WAY",
                liveActivityContentState =
                  Just . toJSON $
                    FCMType.LiveActivityContentState
                      { activityStatus = "ONWAY",
                        driverInfo =
                          Just $
                            FCMType.DriverInfo
                              { rideOtp = Just (if fromMaybe False ride.enableOtpLessRide then "" else ride.otp),
                                driverName = Nothing,
                                distanceLeft = Nothing,
                                totalDistance = Nothing,
                                driverNumber = Nothing,
                                driverProfile = Nothing
                              },
                        bookingInfo =
                          Just $
                            FCMType.BookingInfo
                              { vehicleColor = ride.vehicleColor,
                                vehicleName = Just ride.vehicleModel,
                                vehicleNumber = Just ride.vehicleNumber,
                                vehicleVariant = Just (show ride.vehicleVariant),
                                source = Nothing,
                                destination = Nothing,
                                estimatedFare = Nothing
                              },
                        timerDuration = Nothing,
                        customMessage = Nothing
                      },
                liveActivityAttributesType = Nothing,
                liveActivityAttributes = Nothing,
                liveActivityStaleDate = Nothing,
                liveActivityDismissalDate = Nothing,
                liveActivityAlertTitle = Just "LIVE",
                liveActivityAlertBody = Nothing,
                liveActivityAlertSound = Nothing,
                liveActivityApnsPriority = "10"
              }
        _ -> Nothing
    )

-- title = T.pack "Driver On The Way!"
-- body =
--   unwords
--     [ "Driver is on the way"
--     ]

data DriverReachedParam = DriverReachedParam
  { vehicleNumber :: Text,
    rideOtp :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

notifyDriverHasReached ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Id Person ->
  Maybe TripCategory ->
  SRide.Ride ->
  m ()
notifyDriverHasReached personId tripCategory ride = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let otpLessRide = fromMaybe False ride.enableOtpLessRide
      otp = if otpLessRide then "" else ride.otp
      notificationKey = if otpLessRide then RiderPush_Driver_ReachedOtpLess else RiderPush_Driver_Reached
      entity = Notification.Entity Notification.Product personId.getId ()
      dynamicParams = DriverReachedParam ride.vehicleNumber otp
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq notificationKey identity)
    dynamicParams
    entity
    tripCategory
    [ ("otp", otp),
      ("vehicleNumber", ride.vehicleNumber)
    ]
    Nothing
    ( case person.liveActivityToken of
        Just _liveActivityToken ->
          Just $
            FCMType.LiveActivityReq
              { liveActivityToken = _liveActivityToken,
                liveActivityReqType = "update",
                liveActivityNotificationType = "DRIVER_HAS_REACHED",
                liveActivityContentState =
                  Just . toJSON $
                    FCMType.LiveActivityContentState
                      { activityStatus = "WAITING",
                        driverInfo =
                          Just $
                            FCMType.DriverInfo
                              { rideOtp = Just otp,
                                driverName = Nothing,
                                distanceLeft = Nothing,
                                totalDistance = Nothing,
                                driverNumber = Nothing,
                                driverProfile = Nothing
                              },
                        bookingInfo =
                          Just $
                            FCMType.BookingInfo
                              { vehicleColor = ride.vehicleColor,
                                vehicleName = Just ride.vehicleModel,
                                vehicleNumber = Just ride.vehicleNumber,
                                vehicleVariant = Just (show ride.vehicleVariant),
                                source = Nothing,
                                destination = Nothing,
                                estimatedFare = Nothing
                              },
                        timerDuration = Nothing,
                        customMessage = Nothing
                      },
                liveActivityAttributesType = Nothing,
                liveActivityAttributes = Nothing,
                liveActivityStaleDate = Nothing,
                liveActivityDismissalDate = Nothing,
                liveActivityAlertTitle = Just "LIVE",
                liveActivityAlertBody = Nothing,
                liveActivityAlertSound = Nothing,
                liveActivityApnsPriority = "10"
              }
        _ -> Nothing
    )

-- title = T.pack "Driver Has Reached!"
-- body =
--   unwords
--     [ "Use OTP " <> otp <> " to verify the ride with Vehicle No. " <> vehicleNumber
--     ]

notifyDriverReaching ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Id Person ->
  Maybe TripCategory ->
  SRide.Ride ->
  m ()
notifyDriverReaching personId tripCategory ride = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product personId.getId ()
      dynamicParams = DriverReachedParam ride.vehicleNumber (if fromMaybe False ride.enableOtpLessRide then "" else ride.otp)
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Driver_Reaching identity)
    dynamicParams
    entity
    tripCategory
    []
    Nothing
    ( case person.liveActivityToken of
        Just _liveActivityToken ->
          Just $
            FCMType.LiveActivityReq
              { liveActivityToken = _liveActivityToken,
                liveActivityReqType = "update",
                liveActivityNotificationType = "DRIVER_ARRIVING",
                liveActivityContentState =
                  Just . toJSON $
                    FCMType.LiveActivityContentState
                      { activityStatus = "ARRIVING",
                        driverInfo =
                          Just $
                            FCMType.DriverInfo
                              { rideOtp = Just (if fromMaybe False ride.enableOtpLessRide then "" else ride.otp),
                                driverName = Nothing,
                                distanceLeft = Nothing,
                                totalDistance = Nothing,
                                driverNumber = Nothing,
                                driverProfile = Nothing
                              },
                        bookingInfo =
                          Just $
                            FCMType.BookingInfo
                              { vehicleColor = ride.vehicleColor,
                                vehicleName = Just ride.vehicleModel,
                                vehicleNumber = Just ride.vehicleNumber,
                                vehicleVariant = Just (show ride.vehicleVariant),
                                source = Nothing,
                                destination = Nothing,
                                estimatedFare = Nothing
                              },
                        timerDuration = Nothing,
                        customMessage = Nothing
                      },
                liveActivityAttributesType = Nothing,
                liveActivityAttributes = Nothing,
                liveActivityStaleDate = Nothing,
                liveActivityDismissalDate = Nothing,
                liveActivityAlertTitle = Just "LIVE",
                liveActivityAlertBody = Nothing,
                liveActivityAlertSound = Nothing,
                liveActivityApnsPriority = "10"
              }
        _ -> Nothing
    )

-- title = T.pack "Driver Arriving Now!"
-- body =
--   unwords
--     [ "Your driver is arriving now! Please be at the pickup location"
--     ]

-- | Dashboard-operator -> rider live-chat push. Wired into
-- @ServiceHandle.mbSendChatNotification@ by @customerIssueHandle@ so the
-- shared @issueAddComment@ flow can fire it after persisting the message.
-- Reuses the existing 'Notification.CHAT_MESSAGE' category so notification
-- sounds / merchant PN templates configured for in-ride driver chat also
-- apply here (operators and drivers are functionally indistinguishable
-- from the rider-device's perspective).
notifyOnIssueChatMessage ::
  ( ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    EsqDBReplicaFlow m r
  ) =>
  Id Person ->
  IssueManagement.Common.ChatNotifPayload ->
  m ()
notifyOnIssueChatMessage personId payload = do
  person <- runInReplica $ Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let merchantOperatingCityId = person.merchantOperatingCityId
  notificationSoundFromConfig <- SQNSC.findByNotificationType Notification.CHAT_MESSAGE merchantOperatingCityId
  let notificationSound = notificationSoundFromConfig >>= NSC.defaultSound
      keyedText key fallback = maybe fallback (.body) <$> CPN.findMatchingMerchantPNByKey merchantOperatingCityId key Nothing Nothing person.language Nothing
  title <- maybe (T.pack "Support") (.title) <$> CPN.findMatchingMerchantPNByKey merchantOperatingCityId RiderPush_IssueChat_Title Nothing Nothing person.language Nothing
  body <-
    case payload.status of
      Just status -> keyedText (RiderPush_IssueStatus status) payload.snippet
      Nothing
        | T.null payload.snippet -> if payload.hasMedia then keyedText RiderPush_IssueChat_ImageFallback "Sent you an image" else keyedText RiderPush_IssueChat_MessageFallback "You have a new message"
        | otherwise -> pure payload.snippet
  let notificationData =
        Notification.NotificationReq
          { category = Notification.CHAT_MESSAGE,
            subCategory = Nothing,
            showNotification = Notification.SHOW,
            messagePriority = Nothing,
            entity = Notification.Entity Notification.Product payload.issueReportId payload,
            body = body,
            title = title,
            dynamicParams = EmptyDynamicParam,
            auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
            ttl = Nothing,
            sound = notificationSound,
            overlayNotificationData = Nothing
          }
  notifyPerson person.merchantId merchantOperatingCityId person.id Nothing notificationData Nothing

notifyOnNewMessage ::
  ( ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    EsqDBReplicaFlow m r
  ) =>
  SRB.Booking ->
  T.Text ->
  m ()
notifyOnNewMessage booking message = notifyChatMessage booking.riderId Nothing message ()

-- | A ride chat message as a CHAT_MESSAGE push, titled with the sender's name: another rider's on a shared-route run, or
-- the driver when none is given. `entityData` rides in the notification's entity data.
notifyChatMessage ::
  ( ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    EsqDBReplicaFlow m r,
    ToJSON a
  ) =>
  Id Person ->
  Maybe T.Text ->
  T.Text ->
  a ->
  m ()
notifyChatMessage riderId mbSenderName message entityData = do
  person <- runInReplica $ Person.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
  let merchantOperatingCityId = person.merchantOperatingCityId
  -- The title names the sender (the driver's from the row); the message itself is the body.
  title <- case mbSenderName of
    Just senderName -> pure senderName
    Nothing -> fst <$> buildMerchantPNContentWithFallback merchantOperatingCityId person.language RiderPush_RideChat_Title [] ("Driver", message)
  notificationSoundFromConfig <- SQNSC.findByNotificationType Notification.CHAT_MESSAGE merchantOperatingCityId
  let notificationSound = maybe Nothing NSC.defaultSound notificationSoundFromConfig
  let notificationData =
        Notification.NotificationReq
          { category = Notification.CHAT_MESSAGE,
            subCategory = Nothing,
            showNotification = Notification.SHOW,
            messagePriority = Nothing,
            entity = Notification.Entity Notification.Product person.id.getId entityData,
            body = body,
            title = title,
            dynamicParams = EmptyDynamicParam,
            auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
            ttl = Nothing,
            sound = notificationSound,
            overlayNotificationData = Nothing
          }
      body =
        unwords
          [ message
          ]
  notifyPerson person.merchantId merchantOperatingCityId person.id Nothing notificationData Nothing

notifySafetyAlert ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  T.Text ->
  m ()
notifySafetyAlert booking code = do
  logDebug "Sending safety alert notification"
  person <- runInReplica $ Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  let entity = Notification.Entity Notification.Product person.id.getId ()
  dynamicNotifyPerson
    person
    (mkSafetyNotificationReq code)
    EmptyDynamicParam
    entity
    booking.tripCategory
    []
    (Just booking.configInExperimentVersions)
    Nothing

-- title = "Everything okay?"
-- body = "We noticed your ride is on a different route. Are you feeling safe on your trip?"

data EarlyRideEndSafetyCheckData = EarlyRideEndSafetyCheckData
  { bookingId :: Id SRB.Booking,
    rideId :: Id SRide.Ride
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

notifyOnEarlyRideEndSafetyCheck ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Person ->
  SRB.Booking ->
  SRide.Ride ->
  m ()
notifyOnEarlyRideEndSafetyCheck person booking ride = do
  let merchantOperatingCityId = person.merchantOperatingCityId
      pushCategory = Notification.EARLY_RIDE_END_SAFETY_CHECK
  (title, body) <-
    buildMerchantPNContentWithFallback
      merchantOperatingCityId
      person.language
      RiderPush_Safety_EarlyRideEndCheck
      []
      ("Did you reach your drop?", "Your ride ended away from your drop location. Are you safe?")
  notificationSoundFromConfig <- SQNSC.findByNotificationType pushCategory merchantOperatingCityId
  let notificationData =
        Notification.NotificationReq
          { category = pushCategory,
            subCategory = Nothing,
            showNotification = Notification.SHOW,
            messagePriority = Nothing,
            entity = Notification.Entity Notification.Product ride.id.getId EarlyRideEndSafetyCheckData {bookingId = booking.id, rideId = ride.id},
            body = body,
            title = title,
            dynamicParams = EmptyDynamicParam,
            auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
            ttl = Nothing,
            sound = NSC.defaultSound =<< notificationSoundFromConfig,
            overlayNotificationData = Nothing
          }
  notifyPerson person.merchantId merchantOperatingCityId person.id (Just RP.SAFETY) notificationData Nothing
  markEarlyRideEndSafetyCheckSent ride.id

markEarlyRideEndSafetyCheckSent :: CacheFlow m r => Id SRide.Ride -> m ()
markEarlyRideEndSafetyCheckSent rideId =
  Redis.setExp (earlyRideEndSafetyCheckSentKey rideId) True earlyRideEndSafetyCheckSentTtlSeconds

wasEarlyRideEndSafetyCheckSent :: CacheFlow m r => Id SRide.Ride -> m Bool
wasEarlyRideEndSafetyCheckSent rideId =
  fromMaybe False <$> Redis.safeGet (earlyRideEndSafetyCheckSentKey rideId)

earlyRideEndSafetyCheckSentKey :: Id SRide.Ride -> Text
earlyRideEndSafetyCheckSentKey rideId = "EarlyRideEndSafetyCheck:Sent:RideId-" <> rideId.getId

earlyRideEndSafetyCheckSentTtlSeconds :: Int
earlyRideEndSafetyCheckSentTtlSeconds = 60 * 60

notifyDriverBirthDay ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Id Person ->
  Maybe TripCategory ->
  Text ->
  m ()
notifyDriverBirthDay personId tripCategory driverName = do
  person <- runInReplica $ Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product personId.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Driver_Birthday identity)
    EmptyDynamicParam
    entity
    tripCategory
    [("driverName", driverName)]
    Nothing
    Nothing

-- title = T.pack "Driver's Birthday!"
-- body =
--   unwords
--     [ "Today is your driver " <> driverName <> "'s birthday, your warm wishes will make their day even more special!"
--     ]

notifyRideStartToEmergencyContacts ::
  ( EsqDBFlow m r,
    EncFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig]
  ) =>
  SRB.Booking ->
  SRide.Ride ->
  m ()
notifyRideStartToEmergencyContacts booking ride = do
  rider <- runInReplica $ Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = rider.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist rider.merchantOperatingCityId.getId)
  now <- getLocalCurrentTime riderConfig.timeDiffFromUtc
  personENList <- DPDEN.findpersonENListWithFallBack booking.riderId (Just rider)
  let followingContacts = filter (\contact -> checkSafetySettingConstraint (DPDEN.fromSafetyRideShare <$> contact.shareTripWithEmergencyContactOption) riderConfig now) personENList
  let shouldShare = not $ null followingContacts
  if shouldShare
    then do
      let trackLink = buildTrackingUrl ride.id [("vp", "shareRide")] riderConfig.trackingShortUrlPattern
      decEmContacts <- decrypt `mapM` followingContacts
      for_ decEmContacts \contact -> do
        case contact.contactPersonId of
          Just contactPersonId -> do
            let personId = cast contactPersonId
            updateFollowsRideCount personId
            person <- runInReplica $ Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
            let entity = Notification.Entity Notification.Product personId.getId ()
            dynamicNotifyPerson
              person
              (createKeyedNotificationReq RiderPush_Safety_FollowRide identity)
              EmptyDynamicParam
              entity
              booking.tripCategory
              [("name", fromMaybe "" rider.firstName)]
              (Just booking.configInExperimentVersions)
              Nothing
          -- title = T.pack "Follow Ride"
          -- body =
          --   unwords
          --     [ fromMaybe "" name,
          --       " wants you to follow their ride"
          --     ]
          Nothing -> sendSMS contact rider.firstName trackLink
    else logInfo "Follow ride is not enabled"
  where
    updateFollowsRideCount emPersonId = do
      void $ CQFollowRide.updateFollowRideList emPersonId booking.riderId True
      Person.updateFollowsRide True emPersonId

    sendSMS emergencyContact name trackLink = do
      shortenedTrackingUrl <- MessageBuilder.shortenTrackingUrl (Just UrlShortner.RIDE_TRACKING) trackLink
      buildSmsReq <-
        MessageBuilder.buildFollowRideStartedMessage booking.merchantOperatingCityId $
          MessageBuilder.BuildFollowRideMessageReq
            { userName = fromMaybe "" name,
              rideLink = shortenedTrackingUrl
            }
      void $
        Sms.sendSMS booking.merchantId booking.merchantOperatingCityId (buildSmsReq emergencyContact.mobileNumber)
          >>= Sms.checkSmsResult

checkSafetySettingConstraint :: Maybe RideShareOptions -> RiderConfig -> UTCTime -> Bool
checkSafetySettingConstraint setting riderConfig now =
  case setting of
    Just ALWAYS_SHARE -> True
    Just SHARE_WITH_TIME_CONSTRAINTS -> checkTimeConstraintForFollowRide riderConfig now
    _ -> False

checkTimeConstraintForFollowRide :: DRC.RiderConfig -> UTCTime -> Bool
checkTimeConstraintForFollowRide config now = do
  let time = timeToTimeOfDay $ utctDayTime now
  isTimeWithinBounds (secondsToTimeOfDay config.safetyCheckStartTime) (secondsToTimeOfDay config.safetyCheckEndTime) time

notifyOnStopReached ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  SRide.Ride ->
  m ()
notifyOnStopReached booking ride = do
  let personId = booking.riderId
      rideId = ride.id
      driverName = ride.driverName
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product rideId.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Ride_StopReached identity)
    EmptyDynamicParam
    entity
    booking.tripCategory
    [("driverName", driverName)]
    (Just booking.configInExperimentVersions)
    Nothing

-- title = T.pack "Stop Reached!"
-- body =
--   unwords
--     [ driverName,
--       "has reached the stop. You may add another stop!"
--     ]

getDisabilityTag :: (ServiceFlow m r) => Maybe Bool -> Id Person -> m (Maybe Text)
getDisabilityTag hasDisability personId = case hasDisability of
  Just True -> runInReplica $ fmap (.tag) <$> PD.findByPersonId personId
  _ -> return Nothing

getNotificationSound :: (ServiceFlow m r) => Maybe Text -> Maybe NSC.NotificationSoundsConfig -> m (Maybe Text)
getNotificationSound tag notificationSoundFromConfig =
  return case (tag, notificationSoundFromConfig) of
    (Just "BLIND_LOW_VISION", Just ns) -> ns.blindSound
    (_, Just ns) -> ns.defaultSound
    (_, _) -> Nothing

data NotifReq = NotifReq
  { title :: Text,
    message :: Text
  }
  deriving (Generic, ToJSON, FromJSON, Show)

notifyPersonOnEvents ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Person ->
  NotifReq ->
  Notification.Category ->
  Maybe RP.NotificationCategory ->
  m ()
notifyPersonOnEvents person entityData notifType mbCategory = do
  let merchantOperatingCityId = person.merchantOperatingCityId
  notificationSoundFromConfig <- SQNSC.findByNotificationType notifType merchantOperatingCityId
  let notificationSound = NSC.defaultSound =<< notificationSoundFromConfig
  let notificationData =
        Notification.NotificationReq
          { category = notifType,
            subCategory = Nothing,
            showNotification = Notification.SHOW,
            messagePriority = Nothing,
            entity = Notification.Entity Notification.Product person.id.getId (),
            body = body,
            title = title,
            dynamicParams = EmptyDynamicParam,
            auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
            ttl = Nothing,
            sound = notificationSound,
            overlayNotificationData = Nothing
          }
      title = entityData.title
      body =
        unwords
          [ entityData.message
          ]
  notifyPerson person.merchantId merchantOperatingCityId person.id mbCategory notificationData Nothing

notifyRiderPayoutStatus ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], EsqDBFlow m r, CacheFlow m r) =>
  Person ->
  RiderPushKey ->
  HighPrecMoney ->
  m ()
notifyRiderPayoutStatus person pnKey amount = do
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey person.merchantOperatingCityId pnKey Nothing Nothing person.language Nothing
  whenJust mbMerchantPN $ \merchantPN ->
    when merchantPN.shouldTrigger $ do
      let params = [("amount", show amount)]
          entityData = NotifReq {title = buildTemplate params merchantPN.title, message = buildTemplate params merchantPN.body}
      notifyPersonOnEvents person entityData merchantPN.fcmNotificationType (Just merchantPN.notificationCategory)

notifyTicketCancelled :: (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], EsqDBFlow m r, EsqDBReplicaFlow m r) => Text -> Text -> Person.Person -> m ()
notifyTicketCancelled ticketBookingId ticketBookingCategoryName person = do
  let entity = Notification.Entity Notification.Product person.id.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Ticket_Cancelled identity)
    EmptyDynamicParam
    entity
    Nothing
    [ ("ticketBookingCategoryName", ticketBookingCategoryName),
      ("ticketBookingId", ticketBookingId)
    ]
    Nothing
    Nothing

-- title = ticketBookingCategoryName <> " Ticket Service is Cancelled"
-- body =
--   unwords
--     [ "Sorry, Ticket Booking " <> ticketBookingId <> " having " <> ticketBookingCategoryName <> " Service is cancelled will be Refunded",
--       "Check the app for details"
--     ]

data FirstRideEvent = FirstRideEvent
  { vehicleCategory :: BecknEnums.VehicleCategory,
    hasTakenFirstValidRide :: Bool
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

notifyFirstRideEvent :: (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], EsqDBFlow m r, EsqDBReplicaFlow m r) => Id Person -> BecknEnums.VehicleCategory -> Maybe TripCategory -> m ()
notifyFirstRideEvent personId vehicleCategory tripCategory = do
  person <- runInReplica $ Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product person.id.getId (FirstRideEvent vehicleCategory True)
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Ride_FirstRide identity)
    EmptyDynamicParam
    entity
    tripCategory
    []
    Nothing
    Nothing

-- title = fromMaybe (T.pack "First Ride Event") mbTitle
-- body = fromMaybe (unwords ["Congratulations! You have taken your first ride with us."]) mbBody

notifyToAllBookingParties :: (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], EsqDBFlow m r, EsqDBReplicaFlow m r) => [Person] -> Maybe TripCategory -> RiderPushKey -> m ()
notifyToAllBookingParties persons tripCategory notikey =
  forM_ persons \person -> do
    when (isJust person.deviceToken) $ do
      let entity = Notification.Entity Notification.Product person.id.getId ()
      dynamicNotifyPerson
        person
        (createKeyedNotificationReq notikey identity)
        EmptyDynamicParam
        entity
        tripCategory
        []
        Nothing
        Nothing

-- | The title and body for an error the BPP sent on a trip update: the code's row in the rider's
-- language, else the English title for the code with the BPP's message as the body. An AC upgrade
-- reads its own codes ('BecknEnums.AcUpgradeError') first, an edit the edit-destination ones. A code
-- this build does not know (an older BPP sends the title itself) is shown as received.
editDestErrorContent :: (CacheFlow m r, EsqDBFlow m r) => Bool -> Person.Person -> Text -> Text -> m (Text, Text)
editDestErrorContent isAcUpgrade person errorCode errorMessage =
  case (readMaybe (T.unpack errorCode), readMaybe (T.unpack errorCode)) of
    (Just acCode, _) | isAcUpgrade -> acContent acCode
    (_, Just code) -> buildMerchantPNContentWithFallback person.merchantOperatingCityId person.language (RiderPush_Ride_EditDestError code) [] (fallbackTitle code, errorMessage)
    (Just acCode, Nothing) -> acContent acCode
    (Nothing, Nothing) -> pure (errorCode, errorMessage)
  where
    acContent acCode = buildMerchantPNContentWithFallback person.merchantOperatingCityId person.language (RiderPush_AcUpgrade_Error acCode) [] (acFallbackTitle acCode, errorMessage)
    acFallbackTitle = \case
      BecknEnums.AC_DECLINED_BY_DRIVER -> "AC upgrade unavailable"
      BecknEnums.AC_UNANSWERED_BY_DRIVER -> "No response yet"
      _ -> "AC Request Not Available"
    fallbackTitle = \case
      BecknEnums.DECLINED_BY_DRIVER -> "Trip Update Request Declined"
      BecknEnums.UNANSWERED_BY_DRIVER -> "Trip Update Request Unanswered"
      _ -> "Trip Update Request Not Available"

notifyOnTripUpdate ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  Maybe SRide.Ride ->
  -- | An error the BPP sent: whether the update is an AC upgrade, its code and its message.
  Maybe (Bool, Text, Text) ->
  m ()
notifyOnTripUpdate booking mbRide err = do
  person <- Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  content <- case err of
    Just (isAcUpgrade, errorCode, errorMessage) -> editDestErrorContent isAcUpgrade person errorCode errorMessage
    Nothing -> do
      mbMerchantPN <- CPN.findMatchingMerchantPNByKey person.merchantOperatingCityId RiderPush_Trip_Updated booking.tripCategory Nothing person.language (Just booking.configInExperimentVersions) >>= fromMaybeM (InternalError "Trip update merchant push notification not found")
      return (mbMerchantPN.title, mbMerchantPN.body)
  sendTripUpdatePush booking mbRide person content

-- | The driver accepted the rider's AC request: the fee is on the fare. Same push type as a trip update, so every app
-- version refreshes the ride, with the AC wording. The booking must carry the new fare: the live activity shows it.
notifyOnAcUpgradeAccepted ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  Maybe SRide.Ride ->
  m ()
notifyOnAcUpgradeAccepted booking mbRide = do
  person <- Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  content <-
    buildMerchantPNContentWithFallback
      person.merchantOperatingCityId
      person.language
      RiderPush_AcUpgrade_Accepted
      []
      ("AC upgrade confirmed!", "Your driver has accepted your request. Enjoy a cooler ride!")
  sendTripUpdatePush booking mbRide person content

-- | Sends a TRIP_UPDATED push with the given title and body, and updates the rider's live activity.
sendTripUpdatePush ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  Maybe SRide.Ride ->
  Person.Person ->
  (Text, Text) ->
  m ()
sendTripUpdatePush booking mbRide person (title, body) = do
  let merchantOperatingCityId = person.merchantOperatingCityId
      entityId = maybe booking.id.getId (.id.getId) mbRide
  notificationSoundFromConfig <- SQNSC.findByNotificationType Notification.TRIP_UPDATED merchantOperatingCityId
  let notificationSound = maybe (Just "default") NSC.defaultSound notificationSoundFromConfig
  let notificationData =
        Notification.NotificationReq
          { category = Notification.TRIP_UPDATED,
            subCategory = Nothing,
            showNotification = Notification.SHOW,
            messagePriority = Nothing,
            entity = Notification.Entity Notification.Product entityId (),
            body,
            title,
            dynamicParams = EmptyDynamicParam,
            auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
            ttl = Nothing,
            sound = notificationSound,
            overlayNotificationData = Nothing
          }
      toLocationDestination = do
        loc <- maybe (TBooking.getToLocation booking.bookingDetails) (.toLocation) mbRide
        let addr = loc.address
        addr.building <|> addr.title <|> addr.area <|> addr.street <|> addr.city
      liveActivityReq =
        ( case person.liveActivityToken of
            Just _liveActivityToken ->
              Just $
                FCMType.LiveActivityReq
                  { liveActivityToken = _liveActivityToken,
                    liveActivityReqType = "update",
                    liveActivityNotificationType = "TRIP_UPDATED",
                    liveActivityContentState =
                      Just . toJSON $
                        FCMType.LiveActivityContentState
                          { activityStatus = "ONRIDE",
                            driverInfo = Nothing,
                            bookingInfo =
                              Just $
                                FCMType.BookingInfo
                                  { vehicleColor = mbRide >>= (.vehicleColor),
                                    vehicleName = (.vehicleModel) <$> mbRide,
                                    vehicleNumber = (.vehicleNumber) <$> mbRide,
                                    vehicleVariant = Just (show (maybe (VehicleVariant.castServiceTierToVariant booking.vehicleServiceTierType) (.vehicleVariant) mbRide)),
                                    source = Nothing,
                                    destination = toLocationDestination,
                                    estimatedFare = Just (show booking.estimatedFare)
                                  },
                            timerDuration = Nothing,
                            customMessage = Nothing
                          },
                    liveActivityAttributesType = Nothing,
                    liveActivityAttributes = Nothing,
                    liveActivityStaleDate = Nothing,
                    liveActivityDismissalDate = Nothing,
                    liveActivityAlertTitle = Just "LIVE",
                    liveActivityAlertBody = Nothing,
                    liveActivityAlertSound = Nothing,
                    liveActivityApnsPriority = "10"
                  }
            _ -> Nothing
        )
  notifyPerson person.merchantId merchantOperatingCityId person.id Nothing notificationData liveActivityReq

--"Destination and Fare Updated" "Your edit request was accepted by your driver!"

notifyAboutScheduledRide :: (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) => SRB.Booking -> m ()
notifyAboutScheduledRide booking = do
  person <- Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  (title, body) <- buildMerchantPNContentWithFallback person.merchantOperatingCityId person.language RiderPush_ScheduledRide_Reminder [] ("Scheduled Ride Reminder", "Your scheduled ride is about to start. Please be ready for the ride.")
  notificationSoundFromConfig <- SQNSC.findByNotificationType Notification.SCHEDULED_RIDE_REMINDER person.merchantOperatingCityId
  let notificationSound = maybe (Just "default") NSC.defaultSound notificationSoundFromConfig
      notificationData =
        Notification.NotificationReq
          { category = Notification.SCHEDULED_RIDE_REMINDER,
            subCategory = Nothing,
            showNotification = Notification.SHOW,
            messagePriority = Nothing,
            entity = Notification.Entity Notification.Product booking.id.getId (),
            body,
            title,
            dynamicParams = EmptyDynamicParam,
            auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
            ttl = Nothing,
            sound = notificationSound,
            overlayNotificationData = Nothing
          }
  notifyPerson person.merchantId person.merchantOperatingCityId person.id Nothing notificationData Nothing

notifyPaymentFulfillment :: (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) => Notification.Category -> Id DOrder.PaymentOrder -> Id Person -> DOrder.PaymentServiceType -> m ()
notifyPaymentFulfillment notifCategory paymentOrderId personId paymentServiceType = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  notificationSoundFromConfig <- SQNSC.findByNotificationType notifCategory person.merchantOperatingCityId
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey person.merchantOperatingCityId (RiderPush_Payment paymentServiceType notifCategory) Nothing Nothing person.language Nothing
  let mbContent = case mbMerchantPN of
        Just merchantPN -> if merchantPN.shouldTrigger then Just (merchantPN.title, merchantPN.body, Just merchantPN.notificationCategory) else Nothing
        Nothing -> (\(t, b) -> (t, b, Nothing)) <$> fallbackContent
  whenJust mbContent \(titleTemplate, bodyTemplate, mbPNCategory) -> do
    let notificationSound = maybe (Just "default") NSC.defaultSound notificationSoundFromConfig
        templateParams = [] :: [(Text, Text)]
        title = buildTemplate templateParams titleTemplate
        body = buildTemplate templateParams bodyTemplate
        notificationData =
          Notification.NotificationReq
            { category = notifCategory,
              subCategory = Nothing,
              showNotification = Notification.SHOW,
              messagePriority = Nothing,
              entity = Notification.Entity Notification.Product paymentOrderId.getId (),
              body,
              title,
              dynamicParams = EmptyDynamicParam,
              auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
              ttl = Nothing,
              sound = notificationSound,
              overlayNotificationData = Nothing
            }
    notifyPerson person.merchantId person.merchantOperatingCityId person.id mbPNCategory notificationData Nothing
  where
    -- Booking-deposit refunds push even when no merchant_push_notification row is configured.
    fallbackContent :: Maybe (Text, Text)
    fallbackContent = case (paymentServiceType, notifCategory) of
      (DOrder.BookingDeposit, Notification.REFUND_PENDING) ->
        Just ("Deposit refund initiated", "Your booking deposit refund has been initiated. It will be credited back to your original payment method.")
      _ -> Nothing

-- | Rider push for a cancellation consequence, keyed by the BPP consequence-matrix
-- row's customerNotificationKey (carried on the on_cancel order tags), or by a typed push key.
-- No matching merchant_push_notification row => silently no push (config-driven).
notifyCancellationConsequence :: (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) => Id Person -> Text -> RiderPushKey -> m ()
notifyCancellationConsequence personId bookingId pnKey = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  notificationSoundFromConfig <- SQNSC.findByNotificationType Notification.CANCELLED_PRODUCT person.merchantOperatingCityId
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey person.merchantOperatingCityId pnKey Nothing Nothing person.language Nothing
  whenJust mbMerchantPN \merchantPN -> do
    when (merchantPN.shouldTrigger) $ do
      let notificationSound = maybe (Just "default") NSC.defaultSound notificationSoundFromConfig
          templateParams = [] :: [(Text, Text)]
          title = buildTemplate templateParams merchantPN.title
          body = buildTemplate templateParams merchantPN.body
          notificationData =
            Notification.NotificationReq
              { category = Notification.CANCELLED_PRODUCT,
                subCategory = Nothing,
                showNotification = Notification.SHOW,
                messagePriority = Nothing,
                entity = Notification.Entity Notification.Product bookingId (),
                body,
                title,
                dynamicParams = EmptyDynamicParam,
                auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
                ttl = Nothing,
                sound = notificationSound,
                overlayNotificationData = Nothing
              }
      notifyPerson person.merchantId person.merchantOperatingCityId person.id (Just merchantPN.notificationCategory) notificationData Nothing

getAllOtherRelatedPartyPersons :: ServiceFlow m r => SRB.Booking -> m [Person]
getAllOtherRelatedPartyPersons booking = do
  case booking.tripCategory of
    Just (Trip.Delivery _) -> do
      allBookingParties <- QBPL.findAllActiveByBookingId booking.id
      let allBookingPartyIds = filter (booking.riderId /=) $ map (.partyId) allBookingParties
      allParty <- catMaybes <$> mapM Person.findById allBookingPartyIds
      pure $ filter (isJust . (.deviceToken)) allParty
    _ -> pure []

mkSafetyNotificationReq :: T.Text -> NotificationRequest
mkSafetyNotificationReq code =
  case readMaybe (T.unpack code) of
    Just BecknEnums.DEVIATION -> createKeyedNotificationReq RiderPush_Safety_AlertDeviation identity
    Just BecknEnums.RIDE_STOPPAGE -> createKeyedNotificationReq RiderPush_Safety_AlertRideStoppage identity
    Nothing -> createKeyedNotificationReq (RiderPush_Untyped code) identity

notifyAboutDeletedPerson :: (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], EsqDBFlow m r, EsqDBReplicaFlow m r) => Id Person -> m ()
notifyAboutDeletedPerson personId = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product person.id.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Account_Deleted identity)
    EmptyDynamicParam
    entity
    Nothing
    []
    Nothing
    Nothing

notifyOnRideEndOffer ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Person ->
  m ()
notifyOnRideEndOffer person = do
  let entity = Notification.Entity Notification.Person person.id.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Ride_EndOffer identity)
    EmptyDynamicParam
    entity
    Nothing
    []
    Nothing
    Nothing

data CustomerCancellationRateNudgeData = CustomerCancellationRateNudgeData
  { customerId :: Text,
    customerCancellationRate :: Int
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

customerCancellationRateNudgeSentKey :: Text -> Text -> Text
customerCancellationRateNudgeSentKey personId notificationKey = "CustomerCancellationRateNudge:" <> personId <> ":" <> notificationKey

-- 24 hours in seconds
customerCancellationRateNudgeTtlSeconds :: Int
customerCancellationRateNudgeTtlSeconds = 24 * 3600

sendCustomerCancellationRateNudge ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], EsqDBFlow m r, CacheFlow m r) =>
  Person ->
  RiderPushKey ->
  Int ->
  m ()
sendCustomerCancellationRateNudge person notificationKey cancellationRate = do
  -- The dedupe entry keeps the row's old name so a release does not nudge twice.
  let key = customerCancellationRateNudgeSentKey person.id.getId (legacyOrKeyName notificationKey)
  alreadyNudged :: (Maybe Bool) <- Redis.get key
  unless (maybe False (const True) alreadyNudged) $ do
    let entityData = CustomerCancellationRateNudgeData {customerId = person.id.getId, customerCancellationRate = cancellationRate}
        entity = Notification.Entity Notification.Person person.id.getId entityData
    dynamicNotifyPerson
      person
      (createKeyedNotificationReq notificationKey identity)
      EmptyDynamicParam
      entity
      Nothing
      []
      Nothing
      Nothing
    Redis.setExp key True customerCancellationRateNudgeTtlSeconds

notifyRefunds ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  DRefundRequest.RefundRequest ->
  m ()
notifyRefunds refundRequest = case refundRequest.status of
  DRefundRequest.APPROVED -> notifyRefunds' RiderPush_Refund_RequestApproved refundRequest
  DRefundRequest.REJECTED -> notifyRefunds' RiderPush_Refund_RequestRejected refundRequest
  DRefundRequest.FAILED -> notifyRefunds' RiderPush_Refund_Failed refundRequest
  DRefundRequest.REFUNDED -> notifyRefunds' RiderPush_Refund_Succeeded refundRequest
  DRefundRequest.OPEN -> pure ()

notifyRefunds' ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  RiderPushKey ->
  DRefundRequest.RefundRequest ->
  m ()
notifyRefunds' pushKey DRefundRequest.RefundRequest {..} = do
  person <- runInReplica $ Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let entity = Notification.Entity Notification.Product personId.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq pushKey identity)
    EmptyDynamicParam
    entity
    Nothing
    [ ("rideId", maybe "" (.getId) orderId), -- should we use rideShortId?
      ("refundPurpose", show refundPurpose),
      ("status", show status),
      ("code", code.getRefundRequestCode),
      ("requestedAmount", Price.showPriceWithRounding . Price.mkPrice (Just currency) $ fromMaybe transactionAmount requestedAmount),
      ("transactionAmount", Price.showPriceWithRounding $ Price.mkPrice (Just currency) transactionAmount),
      ("refundsAmount", Price.showPriceWithRounding . Price.mkPrice (Just currency) $ fromMaybe 0.0 refundsAmount)
    ]
    Nothing
    Nothing

notifyRewardUnlock ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  Person.Person ->
  Text ->
  Text ->
  Text ->
  m ()
notifyRewardUnlock person rewardTitle sponsorName couponCode = do
  let (fcmKey, whatsappMessageKey, templateParams, whatsappVariables) =
        rewardUnlockNotificationConfig rewardTitle sponsorName couponCode
      entity = Notification.Entity Notification.Person person.id.getId EmptyDynamicParam
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq fcmKey identity)
    EmptyDynamicParam
    entity
    Nothing
    templateParams
    Nothing
    Nothing
  when (person.whatsappNotificationEnrollStatus == Just Whatsapp.OPT_IN) $ do
    mbMobileNumber <- mapM decrypt person.mobileNumber
    let mbPhoneNumber = (<>) <$> person.mobileCountryCode <*> mbMobileNumber
    case mbPhoneNumber of
      Nothing ->
        logInfo $
          "rewards.unlock.whatsapp.skipped riderId="
            <> person.id.getId
            <> " reason=noPhone"
      Just phoneNumber -> do
        mbMerchantMessage <-
          CMM.findByMerchantOperatingCityIdAndMessageKeyLanguage person.merchantOperatingCityId whatsappMessageKey person.language Nothing
        case mbMerchantMessage of
          Nothing ->
            logInfo $
              "rewards.unlock.whatsapp.skipped riderId="
                <> person.id.getId
                <> " reason=noTemplate key="
                <> show whatsappMessageKey
          Just merchantMessage
            | T.null merchantMessage.templateId ->
              logInfo $
                "rewards.unlock.whatsapp.skipped riderId="
                  <> person.id.getId
                  <> " reason=emptyTemplateId key="
                  <> show whatsappMessageKey
          Just merchantMessage -> do
            result <-
              try @_ @SomeException $
                Whatsapp.whatsAppSendMessageWithTemplateIdAPI
                  person.merchantId
                  person.merchantOperatingCityId
                  ( Whatsapp.SendWhatsAppMessageWithTemplateIdApIReq
                      phoneNumber
                      merchantMessage.templateId
                      whatsappVariables
                      Nothing
                      Nothing
                      merchantMessage.mediaUrl
                  )
            case result of
              Right resp
                | resp._response.status == "success" ->
                  logInfo $
                    "rewards.unlock.whatsapp.sent riderId="
                      <> person.id.getId
                      <> " key="
                      <> show whatsappMessageKey
              Right resp ->
                logError $
                  "rewards.unlock.whatsapp.failed riderId="
                    <> person.id.getId
                    <> " key="
                    <> show whatsappMessageKey
                    <> " status="
                    <> resp._response.status
              Left e ->
                logError $
                  "rewards.unlock.whatsapp.failed riderId="
                    <> person.id.getId
                    <> " key="
                    <> show whatsappMessageKey
                    <> " err="
                    <> show e

rewardUnlockNotificationConfig ::
  Text ->
  Text ->
  Text ->
  (RiderPushKey, DMM.MessageKey, [(Text, Text)], [Maybe Text])
rewardUnlockNotificationConfig rewardTitle sponsorName couponCode =
  ( RiderPush_Reward_Unlock,
    DMM.WHATSAPP_REWARD_UNLOCK,
    [ ("rewardTitle", rewardTitle),
      ("sponsorName", sponsorName),
      ("couponCode", couponCode)
    ],
    [Just rewardTitle, Just sponsorName, Just couponCode]
  )

notifyRiderOnEKDLiveCallFeedback ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  SRB.Booking ->
  m ()
notifyRiderOnEKDLiveCallFeedback booking = do
  person <- runInReplica $ Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  let entity = Notification.Entity Notification.Product booking.id.getId ()
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Ride_EkdLiveCallFeedback identity)
    EmptyDynamicParam
    entity
    booking.tripCategory
    []
    (Just booking.configInExperimentVersions)
    Nothing

-- Bus FRFS Notifications

data BusTripStartedParam = BusTripStartedParam
  { vehicleNumber :: Text,
    routeName :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data BusNotificationType
  = TRIP_STARTED
  | TRIP_ENDED
  | APPROACHING
  | AT_STOP
  | TRACKING_AVAILABLE_ON_START
  | DETAILS_UPDATED
  | PREV_STOP_CROSSED
  | CANCELLED
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data BusNotificationEntityData = BusNotificationEntityData
  { tripId :: Maybe Text,
    vehicleNumber :: Text,
    routeId :: Text,
    stopCode :: Maybe Text,
    stopName :: Maybe Text,
    notificationType :: BusNotificationType,
    journeyId :: Maybe Text,
    bookingId :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

frfsBookingBusEntityData :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => BusNotificationType -> DFRFSTicketBooking.FRFSTicketBooking -> m BusNotificationEntityData
frfsBookingBusEntityData busNotificationType booking = do
  mbJourneyLeg <- QJourneyLeg.findByLegSearchId (Just booking.searchId.getId)
  pure
    BusNotificationEntityData
      { tripId = booking.tripId,
        vehicleNumber = fromMaybe "" booking.vehicleNumber,
        routeId = fromMaybe "" booking.routeCode,
        stopCode = Nothing,
        stopName = Nothing,
        notificationType = busNotificationType,
        journeyId = (.journeyId.getId) <$> mbJourneyLeg,
        bookingId = Just booking.id.getId
      }

-- | Notify passenger that the bus trip has started
notifyBusTripStarted ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Person.Person ->
  Text ->
  Text ->
  Text ->
  Maybe (Id Domain.Types.Journey.Journey) ->
  m ()
notifyBusTripStarted person vehicleNumber routeName tripId mbJourneyId = do
  let entityData =
        BusNotificationEntityData
          { tripId = Just tripId,
            vehicleNumber = vehicleNumber,
            routeId = routeName,
            stopCode = Nothing,
            stopName = Nothing,
            notificationType = TRIP_STARTED,
            journeyId = mbJourneyId <&> (.getId),
            bookingId = Nothing
          }
  let entity = Notification.Entity Notification.Product person.id.getId entityData
      dynamicParams = BusTripStartedParam vehicleNumber routeName
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Bus_TripStarted identity)
    dynamicParams
    entity
    Nothing
    [("vehicleNumber", vehicleNumber), ("routeName", routeName)]
    Nothing
    Nothing
  -- Secondary channel: WhatsApp for opted-in riders (additive, best-effort).
  -- The `trip_tracking_enabled` template carries a static deep link, so no variables are passed.
  sendWhatsAppTemplateIfOptedIn person DMM.WHATSAPP_BUS_TRIP_STARTED []

notifyBusTripEnded ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Person.Person ->
  Text ->
  Text ->
  Text ->
  Id Domain.Types.Journey.Journey ->
  m ()
notifyBusTripEnded person vehicleNumber routeName tripId journeyId = do
  let entityData =
        BusNotificationEntityData
          { tripId = Just tripId,
            vehicleNumber = vehicleNumber,
            routeId = routeName,
            stopCode = Nothing,
            stopName = Nothing,
            notificationType = TRIP_ENDED,
            journeyId = Just journeyId.getId,
            bookingId = Nothing
          }
  let entity = Notification.Entity Notification.Product person.id.getId entityData
      dynamicParams = BusTripStartedParam vehicleNumber routeName
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Bus_TripEnded (\r -> r {showType = Notification.DO_NOT_SHOW}))
    dynamicParams
    entity
    Nothing
    [("vehicleNumber", vehicleNumber), ("routeName", routeName)]
    Nothing
    Nothing

data BusApproachingParam = BusApproachingParam
  { vehicleNumber :: Text,
    routeName :: Text,
    routeNumber :: Text,
    vehicleTagNumber :: Maybe Text,
    stopName :: Text,
    distanceDisplay :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Push body shows `routeNumber` + `vehicleTagNumber` (if available); `vehicleNumber`/`routeName` are kept only for entity deep-linking.
notifyBusApproachingStop ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Person.Person ->
  Text ->
  Text ->
  Text ->
  Maybe Text ->
  Text ->
  Text ->
  Text ->
  RiderPushKey ->
  Text ->
  Maybe (Id Domain.Types.Journey.Journey) ->
  Maybe Text ->
  m ()
notifyBusApproachingStop person vehicleNumber routeName routeNumber vehicleTagNumber tripId stopCode stopName notificationKey distanceDisplay mbJourneyId mbBookingId = do
  let entityData =
        BusNotificationEntityData
          { tripId = Just tripId,
            vehicleNumber = vehicleNumber,
            routeId = routeName,
            stopCode = Just stopCode,
            stopName = Just stopName,
            notificationType = APPROACHING,
            journeyId = mbJourneyId <&> (.getId),
            bookingId = mbBookingId
          }
  let entity = Notification.Entity Notification.Product person.id.getId entityData
      dynamicParams = BusApproachingParam vehicleNumber routeName routeNumber vehicleTagNumber stopName distanceDisplay
      routeDisplay = case vehicleTagNumber of
        Just tag | not (T.null tag) -> routeNumber <> " (" <> tag <> ")"
        _ -> routeNumber
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq notificationKey (\r -> r {notificationTypeForSound = Just Notification.BUS_APPROACHING}))
    dynamicParams
    entity
    Nothing
    [("routeDisplay", routeDisplay), ("routeName", routeName), ("stopName", stopName), ("distanceDisplay", distanceDisplay)]
    Nothing
    Nothing

data BusPrevStopCrossedParam = BusPrevStopCrossedParam
  { vehicleNumber :: Text,
    routeName :: Text,
    routeNumber :: Text,
    vehicleTagNumber :: Maybe Text,
    prevStopName :: Text,
    stopName :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Notify a rider that the bus just left the stop right before their source.
notifyBusPrevStopCrossed ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Person.Person ->
  Text ->
  Text ->
  Text ->
  Maybe Text ->
  Text ->
  Text ->
  Text ->
  Text ->
  Maybe (Id Domain.Types.Journey.Journey) ->
  Maybe Text ->
  m ()
notifyBusPrevStopCrossed person vehicleNumber routeName routeNumber vehicleTagNumber tripId stopCode prevStopName stopName mbJourneyId mbBookingId = do
  let entityData =
        BusNotificationEntityData
          { tripId = Just tripId,
            vehicleNumber = vehicleNumber,
            routeId = routeName,
            stopCode = Just stopCode,
            stopName = Just stopName,
            notificationType = PREV_STOP_CROSSED,
            journeyId = mbJourneyId <&> (.getId),
            bookingId = mbBookingId
          }
  let entity = Notification.Entity Notification.Product person.id.getId entityData
      dynamicParams = BusPrevStopCrossedParam vehicleNumber routeName routeNumber vehicleTagNumber prevStopName stopName
      routeDisplay = case vehicleTagNumber of
        Just tag | not (T.null tag) -> routeNumber <> " (" <> tag <> ")"
        _ -> routeNumber
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Bus_PrevStopCrossed (\r -> r {notificationTypeForSound = Just Notification.BUS_PREV_STOP_CROSSED}))
    dynamicParams
    entity
    Nothing
    [("routeDisplay", routeDisplay), ("routeName", routeName), ("prevStopName", prevStopName), ("stopName", stopName)]
    Nothing
    Nothing

-- | Notify a passenger that the operator changed the driver and/or bus for their FRFS trip. Push always
-- fires (frontend refetches on it); visible only within frfsDriverDetailsLeadTimeSeconds of departure, else
-- DO_NOT_SHOW (silent refetch).
notifyFrfsTripDetailsUpdated ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Person.Person ->
  Text ->
  Text ->
  Text ->
  Maybe Text ->
  Maybe (Id Domain.Types.Journey.Journey) ->
  Bool ->
  Bool ->
  Maybe UTCTime ->
  m ()
notifyFrfsTripDetailsUpdated person bookingId vehicleNumber routeName mbTripId mbJourneyId driverChanged busChanged mbStartTime = do
  -- The changed part in the rider's language, else the English words; the row takes it as {#updatedField#}.
  updatedField <-
    let (key, english)
          | driverChanged && busChanged = (Frfs_UpdatedField_DriverAndBus, "driver and bus details")
          | busChanged = (Frfs_UpdatedField_BusNumber, "bus number")
          | otherwise = (Frfs_UpdatedField_Driver, "driver details")
     in fromMaybe english . storedText <$> CQTranslations.findTextByKey person.merchantOperatingCityId person.language key
  let entityData =
        BusNotificationEntityData
          { tripId = mbTripId,
            vehicleNumber = vehicleNumber,
            routeId = routeName,
            stopCode = Nothing,
            stopName = Nothing,
            notificationType = DETAILS_UPDATED,
            journeyId = mbJourneyId <&> (.getId),
            bookingId = Just bookingId
          }
      entity = Notification.Entity Notification.Product person.id.getId entityData
  isWithinLeadWindow <- case mbStartTime of
    Nothing -> pure False
    Just startTime -> do
      mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing
      let leadWindow = maybe 1800 (\s -> fromIntegral s.getSeconds) (mbRiderConfig >>= (.frfsDriverDetailsLeadTimeSeconds))
      now <- KUC.getCurrentTime
      let untilDeparture = diffUTCTime startTime now
      pure $ untilDeparture >= 0 && untilDeparture <= leadWindow
  let pushShowType = if isWithinLeadWindow then Notification.SHOW else Notification.DO_NOT_SHOW
  dynamicNotifyPerson
    person
    (createKeyedNotificationReq RiderPush_Frfs_TripDetailsUpdated (\r -> r {showType = pushShowType}))
    EmptyDynamicParam
    entity
    Nothing
    [("updatedField", updatedField), ("vehicleNumber", vehicleNumber), ("routeName", routeName)]
    Nothing
    Nothing
  -- Secondary channel: WhatsApp for opted-in riders (additive, best-effort). Template variables are
  -- positional: {#updatedField#}, {#vehicleNumber#}, {#routeName#}.
  sendWhatsAppTemplateIfOptedIn person DMM.WHATSAPP_FRFS_TRIP_DETAILS_UPDATED [Just updatedField, Just vehicleNumber, Just routeName]

notifyFrfsTripCancelledByOperator :: (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) => DFRFSTicketBooking.FRFSTicketBooking -> RiderPushKey -> DMM.MessageKey -> m ()
notifyFrfsTripCancelledByOperator booking pnKey whatsappKey = do
  person <- Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  pushResult <-
    withTryCatch "notifyFrfsTripCancelledByOperator:push" $ do
      entityData <- frfsBookingBusEntityData CANCELLED booking
      let entity = Notification.Entity Notification.Product person.id.getId entityData
      dynamicNotifyPerson person (createKeyedNotificationReq pnKey identity) EmptyDynamicParam entity Nothing [] Nothing Nothing
  either (\err -> logError $ "FRFS operator cancel push failed for bookingId-" <> booking.id.getId <> ": " <> show err) pure pushResult
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
  let tripTime = showLocalTime (maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig) (fromMaybe booking.createdAt booking.startTime)
  sendWhatsAppTemplateIfOptedIn person whatsappKey [booking.fromStationName, booking.toStationName, Just tripTime]

-- | Dashboard-initiated cancel: tell the rider support (not they themselves) cancelled this booking.
notifyFrfsCancelledByOps :: (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) => DFRFSTicketBooking.FRFSTicketBooking -> m ()
notifyFrfsCancelledByOps booking = do
  person <- Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  let fromStation = fromMaybe "" booking.fromStationName
      toStation = fromMaybe "" booking.toStationName
  pushResult <-
    withTryCatch "notifyFrfsCancelledByOps:push" $ do
      entityData <- frfsBookingBusEntityData CANCELLED booking
      let entity = Notification.Entity Notification.Product person.id.getId entityData
      dynamicNotifyPerson person (createKeyedNotificationReq RiderPush_Frfs_CancelledByOps identity) EmptyDynamicParam entity Nothing [("fromStation", fromStation), ("toStation", toStation)] Nothing Nothing
  either (\err -> logError $ "FRFS ops cancel push failed for bookingId-" <> booking.id.getId <> ": " <> show err) pure pushResult
  sendWhatsAppTemplateIfOptedIn person DMM.WHATSAPP_FRFS_TICKET_CANCELLED_BY_OPS [booking.fromStationName, booking.toStationName]

-- | Dashboard-initiated reschedule: tell the rider support moved this booking to a new trip.
notifyFrfsRescheduledByOps :: (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) => DFRFSTicketBooking.FRFSTicketBooking -> DFRFSTicketBooking.FRFSTicketBooking -> m ()
notifyFrfsRescheduledByOps booking newBooking = do
  person <- Person.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  let fromStation = fromMaybe "" booking.fromStationName
      toStation = fromMaybe "" booking.toStationName
  pushResult <-
    withTryCatch "notifyFrfsRescheduledByOps:push" $ do
      entityData <- frfsBookingBusEntityData DETAILS_UPDATED newBooking
      let entity = Notification.Entity Notification.Product person.id.getId entityData
      dynamicNotifyPerson person (createKeyedNotificationReq RiderPush_Frfs_RescheduledByOps identity) EmptyDynamicParam entity Nothing [("fromStation", fromStation), ("toStation", toStation)] Nothing Nothing
  either (\err -> logError $ "FRFS ops reschedule push failed for bookingId-" <> booking.id.getId <> ": " <> show err) pure pushResult
  sendWhatsAppTemplateIfOptedIn person DMM.WHATSAPP_FRFS_TICKET_RESCHEDULED_BY_OPS [booking.fromStationName, booking.toStationName]

-- | Best-effort opt-in WhatsApp template send. Sends only when the rider is enrolled (`OPT_IN`) and a
-- non-empty template is configured for the given key in their operating city. Any miss (no phone /
-- no template / empty templateId / provider error) degrades to a log line and never throws into the
-- caller, so it is safe to run alongside a push notification.
sendWhatsAppTemplateIfOptedIn ::
  ServiceFlow m r =>
  Person.Person ->
  DMM.MessageKey ->
  [Maybe Text] ->
  m ()
sendWhatsAppTemplateIfOptedIn person messageKey variables = do
  logInfo $ "whatsapp.enter key=" <> show messageKey <> " riderId=" <> person.id.getId <> " cityId=" <> person.merchantOperatingCityId.getId <> " enrollStatus=" <> show person.whatsappNotificationEnrollStatus
  if person.whatsappNotificationEnrollStatus /= Just Whatsapp.OPT_IN
    then logInfo $ "whatsapp.skipped key=" <> show messageKey <> " riderId=" <> person.id.getId <> " reason=notOptedIn"
    else do
      mbMobileNumber <- mapM decrypt person.mobileNumber
      let mbPhoneNumber = (<>) <$> person.mobileCountryCode <*> mbMobileNumber
      case mbPhoneNumber of
        Nothing -> logInfo $ "whatsapp.skipped key=" <> show messageKey <> " riderId=" <> person.id.getId <> " reason=noPhone"
        Just phoneNumber -> do
          mbMerchantMessage <- CMM.findByMerchantOperatingCityIdAndMessageKeyLanguage person.merchantOperatingCityId messageKey person.language Nothing
          case mbMerchantMessage of
            Just merchantMessage
              | not (T.null merchantMessage.templateId) -> do
                logInfo $ "whatsapp.sending key=" <> show messageKey <> " riderId=" <> person.id.getId <> " templateId=" <> merchantMessage.templateId <> " containsUrlButton=" <> show merchantMessage.containsUrlButton <> " numVars=" <> show (length variables)
                result <-
                  try @_ @SomeException $
                    Whatsapp.whatsAppSendMessageWithTemplateIdAPI
                      person.merchantId
                      person.merchantOperatingCityId
                      ( Whatsapp.SendWhatsAppMessageWithTemplateIdApIReq
                          phoneNumber
                          merchantMessage.templateId
                          variables
                          Nothing
                          (Just merchantMessage.containsUrlButton)
                          merchantMessage.mediaUrl
                      )
                case result of
                  Right resp
                    | resp._response.status == "success" ->
                      logInfo $ "whatsapp.sent key=" <> show messageKey <> " riderId=" <> person.id.getId
                  Right resp ->
                    logError $ "whatsapp.failed key=" <> show messageKey <> " riderId=" <> person.id.getId <> " status=" <> resp._response.status <> " resp=" <> show resp
                  Left err ->
                    logError $ "whatsapp.failed key=" <> show messageKey <> " riderId=" <> person.id.getId <> " err=" <> show err
            Just merchantMessage -> logInfo $ "whatsapp.skipped key=" <> show messageKey <> " riderId=" <> person.id.getId <> " reason=emptyTemplateId templateId=" <> show merchantMessage.templateId
            Nothing -> logInfo $ "whatsapp.skipped key=" <> show messageKey <> " riderId=" <> person.id.getId <> " reason=noMerchantMessageRow"

-- | On FRFS shuttle booking confirmation (payment fulfillment success), send the reassurance:
-- push `SHUTTLE_TRACKING_ON_START` (carries journeyId) + opt-in WhatsApp `shuttle_booking_confirmation`
-- ("thanks for booking, live tracking appears once your trip starts"). Gated on the booking's service
-- tier being in RiderConfig.busTrackingNotificationTiers (per-city feature flag).
-- Returns True when it handled a shuttle booking, so the caller SUPPRESSES the generic
-- FULFILLMENT_SUCCESS push; returns False for non-shuttle bookings (caller sends the generic push).
-- Best-effort; never throws.
notifyShuttleBookingConfirmed ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Id Person ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  m Bool
notifyShuttleBookingConfirmed personId bookingId = do
  mbBooking <- QFRFSTicketBooking.findById bookingId
  case mbBooking of
    Nothing -> pure False
    Just booking -> do
      mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      let allowedTiers = fromMaybe [] (mbRiderConfig >>= (.busTrackingNotificationTiers))
          isShuttle = maybe False (`elem` allowedTiers) booking.serviceTierType
      if not isShuttle
        then pure False
        else do
          person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
          mbJourneyId <- CQJourneyLeg.findJourneyIdByLegSearchId booking.searchId.getId
          let routeName = fromMaybe "" booking.routeName
              origin = fromMaybe "" booking.fromStationName
              destination = fromMaybe "" booking.toStationName
              departure = maybe "" (showLocalTime (maybe (Seconds 19800) (.timeDiffFromUtc) mbRiderConfig)) booking.startTime
              entityData =
                BusNotificationEntityData
                  { tripId = Nothing,
                    vehicleNumber = "",
                    routeId = routeName,
                    stopCode = Nothing,
                    stopName = Nothing,
                    notificationType = TRACKING_AVAILABLE_ON_START,
                    journeyId = mbJourneyId <&> (.getId),
                    bookingId = Nothing
                  }
              entity = Notification.Entity Notification.Product person.id.getId entityData
          -- Push (primary): shuttle-only booking-confirmed + tracking-on-start reassurance.
          dynamicNotifyPerson
            person
            (createKeyedNotificationReq RiderPush_Shuttle_TrackingOnStart identity)
            EmptyDynamicParam
            entity
            Nothing
            [("source", origin), ("destination", destination), ("pickupTime", departure)]
            Nothing
            Nothing
          -- template `shuttle_booking_confirmation`: 4 vars (name, source, destination, departure), no vehicle/driver info
          let riderName = fromMaybe "Rider" person.firstName
          sendWhatsAppTemplateIfOptedIn person DMM.WHATSAPP_SHUTTLE_BOOKING_CONFIRMED [Just riderName, Just origin, Just destination, Just departure]
          pure True

-- | What the app gets with the corporate shuttle's trip-planned push: it tells this push apart by notificationKey and
-- opens the ride card for the date and session.
data ShuttleTripPlannedData = ShuttleTripPlannedData
  { notificationKey :: Text,
    serviceDate :: Day,
    session :: Text,
    tripId :: Text,
    stopName :: Text,
    boardingTime :: UTCTime,
    -- | the ride's booking: the app opens it as any scheduled ride (rideBooking/{id})
    bookingId :: Maybe (Id SRB.Booking)
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | The corporate shuttle's daily trip details: sent to each rider once their session is finalised
-- (finaliseBeforeSec before its first departure, or earlier by ops), with the stop they board at and when.
notifyShuttleTripPlanned ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Person ->
  Day ->
  Text ->
  Text ->
  Text ->
  UTCTime ->
  Maybe (Id SRB.Booking) ->
  m ()
notifyShuttleTripPlanned person serviceDate session tripId stopName boardingAt bookingId = do
  let merchantOperatingCityId = person.merchantOperatingCityId
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOperatingCityId.getId)
  let boardingTime = showLocalTime riderConfig.timeDiffFromUtc boardingAt
      payload = ShuttleTripPlannedData {notificationKey = "SHUTTLE_TRIP_PLANNED", serviceDate, session, tripId, stopName, boardingTime = boardingAt, bookingId}
  (title, body) <-
    buildMerchantPNContentWithFallback
      merchantOperatingCityId
      person.language
      RiderPush_Shuttle_TripPlanned
      [("stopName", stopName), ("boardingTime", boardingTime)]
      ("Your shuttle is planned", unwords ["Board at", stopName, "on", boardingTime <> "."])
  let notificationData =
        Notification.NotificationReq
          { category = Notification.PASS_RELATED,
            subCategory = Nothing,
            showNotification = Notification.SHOW,
            messagePriority = Nothing,
            entity = Notification.Entity Notification.Product person.id.getId payload,
            body = body,
            title = title,
            dynamicParams = payload,
            auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
            ttl = Nothing,
            sound = Nothing,
            overlayNotificationData = Nothing
          }
  notifyPerson person.merchantId merchantOperatingCityId person.id Nothing notificationData Nothing

-- | The corporate shuttle's daily trip details on WhatsApp, for a city that sends them there too
-- (corporateShuttleConfig.sendTripPlannedViaWhatsapp): the WHATSAPP_SHUTTLE_TRIP_PLANNED template with the rider's
-- name, the stop they board at and when (the city's local date and time). Riders opted in only; never throws.
whatsappShuttleTripPlanned :: ServiceFlow m r => Person -> Text -> UTCTime -> m ()
whatsappShuttleTripPlanned person stopName boardingAt = do
  let merchantOperatingCityId = person.merchantOperatingCityId
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOperatingCityId.getId)
  let riderName = fromMaybe "Rider" person.firstName
  sendWhatsAppTemplateIfOptedIn person DMM.WHATSAPP_SHUTTLE_TRIP_PLANNED [Just riderName, Just stopName, Just (showLocalTime riderConfig.timeDiffFromUtc boardingAt)]

-- | What the app gets with the corporate shuttle's stop-review push: it tells approved (SHUTTLE_STOP_APPROVED) from
-- rejected (SHUTTLE_STOP_REJECTED) by notificationKey and opens the shuttle preference page. stopCode and stopName: the
-- stop asked for; none for an own location the planner has not given a stop yet.
data ShuttleStopReviewedData = ShuttleStopReviewedData
  { notificationKey :: Text,
    stopCode :: Maybe Text,
    stopName :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | The corporate shuttle: ops approved or rejected the rider's stop request (a GIMS stop or their own location).
notifyShuttleStopReviewed ::
  (ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Person ->
  Bool ->
  Maybe Text ->
  Maybe Text ->
  m ()
notifyShuttleStopReviewed person approved stopCode stopName = do
  let merchantOperatingCityId = person.merchantOperatingCityId
      payload = ShuttleStopReviewedData {notificationKey = if approved then "SHUTTLE_STOP_APPROVED" else "SHUTTLE_STOP_REJECTED", stopCode, stopName}
      place = fromMaybe "pickup location" stopName
  (title, body) <-
    if approved
      then
        buildMerchantPNContentWithFallback
          merchantOperatingCityId
          person.language
          RiderPush_Shuttle_StopApproved
          [("stopName", place)]
          ("Your shuttle stop is approved", unwords ["Your stop", place, "is approved."])
      else
        buildMerchantPNContentWithFallback
          merchantOperatingCityId
          person.language
          RiderPush_Shuttle_StopRejected
          [("stopName", place)]
          ("Your shuttle stop request was not approved", unwords ["Your request for", place, "was not approved. Open the shuttle preference to see why and pick again."])
  let notificationData =
        Notification.NotificationReq
          { category = Notification.PASS_RELATED,
            subCategory = Nothing,
            showNotification = Notification.SHOW,
            messagePriority = Nothing,
            entity = Notification.Entity Notification.Product person.id.getId payload,
            body = body,
            title = title,
            dynamicParams = payload,
            auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
            ttl = Nothing,
            sound = Nothing,
            overlayNotificationData = Nothing
          }
  notifyPerson person.merchantId merchantOperatingCityId person.id Nothing notificationData Nothing
