{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Notifications
  ( EditPickupLocationReq (..),
    CancellationRateBaseNudgeData (..),
    DrunkAndDriveViolationWarningData (..),
    UpdateLocationNotificationReq (..),
    FCMReq (..),
    IssueBreachEntityData (..),
    FeedbackBadgeEntityData (..),
    CancelNotificationEntityData (..),
    RideAssignedNotificationData (..),
    EditDestinationPayload (..),
    UnhygienicVehicleWarningData (..),
    VehicleUnsafeWarningData (..),
    StopReq (..),
    WMBTripAssignedData (..),
    NotifReq,
    OnboardingChangeEntityData (..),
    FleetUnlinkEntityData (..),
    CoinsNotificationData (..),
    PickupInstructionEntityData (..),
    SystemChatMessageEntityData (..),
    DemandNudgeEntityData (..),
    PickupZoneRequestEntityData (..),
    PushContent,
    pushTitle,
    pushBody,
    pushContentOfRow,
    prebuiltPushContent,
    mkNotifReq,
    clearDeviceToken,
    templateText,
    buildTemplate,
    showLocalTime,
    findFCMConfigWithFallback,
    notifyOnNewSearchRequestAvailable,
    notifySoftBlocked,
    sendFeedbackBadgeNotification,
    cancellationSourceToSubCategory,
    notifyOnCancel,
    notifyOnRegistration,
    notifyDriver,
    notifyDriverWithProviders,
    notifyOnIssueChatMessage,
    driverScheduledRideAcceptanceAlert,
    notifyDevice,
    sendNotificationToDriver,
    sendMessageToDriver,
    notifyDriverNewAllocation,
    notifySharedCabCheckIn,
    notifySharedCabDemandNudge,
    SharedCabDemandStopCount (..),
    SharedCabDemandOption (..),
    SharedCabDemandNudgeEntityData (..),
    notifyDriverClearedFare,
    notifyOnCancelSearchRequest,
    notifyPaymentFailed,
    notifyPaymentPending,
    notifyPaymentSuccess,
    notifyPaymentModeManualOnCancel,
    notifyPaymentModeManualOnPause,
    notifyPaymentModeManualOnSuspend,
    sendOverlay,
    sendUpdateLocOverlay,
    trimStopChangeLocations,
    notifyStopsChangeAccepted,
    sendPickupLocationChangedOverlay,
    editDestinationPayloadKey,
    cachePayloadForIOS,
    sendCancellationRateNudgeOverlay,
    sendDemandNudgeOverlay,
    drunkAndDriveViolationWarningOverlay,
    unhygienicVehicleWarningNotify,
    vehicleUnsafeWarningNotify,
    driverStopDetectionAlert,
    mkOverlayReq,
    findSearchRequestPushTemplate,
    buildSendSearchRequestNotificationData,
    sendSearchRequestToDriverNotification,
    sendSearchRequestToDriverNotificationWithPerson,
    notifyStopModification,
    notifyOnRideStarted,
    notifyWmbOnRide,
    getNewMerchantOpCityId,
    cityFallback,
    notifyDriverOnEvents,
    buildMerchantPNContent,
    buildMerchantPNContentWithFallback,
    notifyDriverOnMerchantPN,
    notifyFleetOwnerOnMerchantPN,
    notifyFleetWithGRPCProvider,
    notifyWithGRPCProvider,
    runWithServiceConfigForProviders,
    sendCoinsNotification,
    requestRejectionNotification,
    sendCoinsNotificationV3,
    sendDriverEKDLiveFCM,
    notifyEditDestination,
    sendPickupInstructionNotification,
    sendSystemChatMessage,
    notifyPickupZoneRequest,
    notifyPickupNoShow,
    notifyTicketCreated,
  )
where

import Control.Applicative ((<|>))
import DashboardAlert.Domain.Types.DashboardAlert as DAR
import Data.Aeson
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Map as M
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime)
import qualified Domain.Action.UI.CallFeedbackFCM as CallFeedbackFCM
import Domain.Action.UI.SearchRequestForDriver
import Domain.Types.Booking (Booking)
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingUpdateRequest as DBUR
import Domain.Types.EmptyDynamicParam
import qualified Domain.Types.FleetDriverAssociation as Fields
import Domain.Types.Location
import qualified Domain.Types.Merchant as DM
import Domain.Types.MerchantClientConfig as DMCC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPushNotification as DMPN
import qualified Domain.Types.MerchantServiceConfig as DMSC
import Domain.Types.Message as Message
import qualified Domain.Types.Overlay as DTMO
import Domain.Types.Person as Person
import Domain.Types.RegistrationToken as RegToken
import qualified Domain.Types.Ride as DRide
import Domain.Types.SearchTry
import Domain.Types.ServiceTierType
import Domain.Types.TranslationKey (PushName, legacyOrKeyName, parseKey, pushNameText, untypedPushName)
import Domain.Types.TranslationKeys (DriverPushKey (..), PushWord (..), TranslationKey (..))
import Domain.Types.Trip as Trip
import qualified Domain.Types.TripTransaction as DTT
import qualified EulerHS.Prelude hiding (null)
import qualified IssueManagement.Common as IMCommon
import Kernel.Beam.Functions
import Kernel.External.Maps.Types (LatLong)
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.Notification.FCM.Flow as FCM
import Kernel.External.Notification.FCM.Types as FCM
import Kernel.External.Notification.Interface.FCM as FCMInterface
import Kernel.External.Notification.Interface.GRPC as GRPC
import Kernel.External.Notification.Types (NotificationService (..))
import Kernel.External.Types (Language (..), ServiceFlow)
import Kernel.Prelude hiding (unwords)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Error
import Kernel.Types.Id
import qualified Kernel.Types.Version as Version
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.DriverCoins.Types
import qualified Lib.DriverCoins.Types as DCT
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Yudhishthira.Types as LYT
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.FleetDriverAssociation as QFDA
import qualified Storage.Queries.MerchantClientConfig as QMCC
import qualified Storage.Queries.Person as QPerson
import qualified Tools.Fields as Fields
import Tools.OpenAPIInstances ()

clearDeviceToken :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Hedis.HedisLTSFlowEnv r) => Id Person -> m ()
clearDeviceToken = QPerson.clearDeviceTokenByPersonId

templateText :: Text -> Text
templateText txt = "{#" <> txt <> "#}"

buildTemplate :: [(Text, Text)] -> Text -> Text
buildTemplate paramVars template =
  foldl'
    ( \msg (findKey, replaceVal) ->
        T.replace (templateText findKey) replaceVal msg
    )
    template
    paramVars

-- | The title and body a push carries: a @merchant_push_notification@ row's texts with their placeholders filled
-- ('pushContentOfRow', 'buildMerchantPNContentWithFallback'), or 'prebuiltPushContent' for text that is final
-- before it gets here.
data PushContent = PushContent Text Text

pushTitle :: PushContent -> Text
pushTitle (PushContent title _) = title

pushBody :: PushContent -> Text
pushBody (PushContent _ body) = body

-- | The row's title and body with their @{#name#}@ placeholders filled in.
pushContentOfRow :: DMPN.MerchantPushNotification -> [(Text, Text)] -> PushContent
pushContentOfRow merchantPN dynamicParams = PushContent (buildTemplate dynamicParams merchantPN.title) (buildTemplate dynamicParams merchantPN.body)

-- | For text that is already final: typed by ops (broadcast messages, behaviour rules, config), translated by
-- another table, or a payload the app never shows. Never a string literal: English a user can read belongs in
-- a 'DriverPushKey' row with the code's text as fallback.
prebuiltPushContent :: Text -> Text -> PushContent
prebuiltPushContent = PushContent

data EditPickupLocationReq = EditPickupLocationReq
  { rideId :: Id DRide.Ride,
    origin :: Maybe Location,
    hasAdvanceBooking :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data CancellationRateBaseNudgeData = CancellationRateBaseNudgeData
  { driverId :: Text,
    driverCancellationRate :: Int
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data DrunkAndDriveViolationWarningData = DrunkAndDriveViolationWarningData
  { driverId :: Text,
    drunkAndDriveViolationCount :: Int
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data DemandNudgeEntityData = DemandNudgeEntityData
  { location :: LatLong,
    nudgeId :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

-- FIXME is it correct?
data UpdateLocationNotificationReq = UpdateLocationNotificationReq
  { rideId :: Id DRide.Ride,
    hasAdvanceBooking :: Bool,
    origin :: Maybe Location,
    destination :: Maybe Location,
    stops :: Maybe [Location],
    -- | The ride's stops before a stop change, reached ones included, so the driver app can say what changed.
    -- The push has only their coordinates and area (spoken for a removed stop). Nothing for a destination edit.
    oldStops :: Maybe [Location],
    -- | STOPS for a stop change (stops holds the new list); Nothing for a destination edit. Older driver apps ignore it.
    changeType :: Maybe DBUR.BookingUpdateRequestChangeType,
    bookingUpdateRequestId :: Id DBUR.BookingUpdateRequest,
    newEstimatedDistance :: HighPrecMeters,
    newEstimatedDistanceWithUnit :: Distance,
    newEstimatedFare :: HighPrecMoney,
    oldEstimatedDistance :: HighPrecMeters,
    oldEstimatedDistanceWithUnit :: Distance,
    oldEstimatedFare :: HighPrecMoney,
    validTill :: UTCTime,
    notifiedAt :: Maybe UTCTime
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data FCMReq = FCMReq
  { notificationKey :: DriverPushKey,
    subCategory :: Maybe Notification.SubCategory,
    showType :: FCM.FCMShowNotification,
    entityId :: Text,
    entityType :: FCM.FCMEntityType,
    sound :: Maybe Text,
    overlayReq :: Maybe FCM.FCMOverlayReq,
    priority :: Maybe FCM.FCMAndroidMessagePriority
  }

createFCMReq :: DriverPushKey -> Text -> FCM.FCMEntityType -> (FCMReq -> FCMReq) -> FCMReq
createFCMReq notificationKey entityId entityType modifier =
  modifier $
    FCMReq
      { notificationKey = notificationKey,
        subCategory = Nothing,
        showType = FCM.SHOW,
        entityId = entityId,
        entityType = entityType,
        sound = Nothing,
        overlayReq = Nothing,
        priority = Just FCM.HIGH
      }

showLocalTime :: Seconds -> UTCTime -> Text
showLocalTime timeDiffFromUtc time = T.pack $ formatTime defaultTimeLocale "%d %b, %I:%M %p" $ addUTCTime (secondsToNominalDiffTime timeDiffFromUtc) time

findFCMConfigWithFallback :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Id Person -> m FCMConfig
findFCMConfigWithFallback merchantOpCityId personId = do
  driver <- QPerson.findById personId
  mbClientConfig <- QMCC.findByPackageOSAndService ClientFCMService (driver >>= (.clientDevice) <&> (.deviceType)) (fromMaybe "" (driver >>= (.clientId)))
  case mbClientConfig of
    Just clientConfig -> let (DMCC.ClientFCMServiceConfig fcmCfg) = clientConfig.clientServiceConfig in pure fcmCfg
    Nothing -> getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId) <&> (.fcmConfig)

-- dynamicFCMNotifyPerson
--     merchantOpCityId
--     driverId
--     driver.deviceToken
--     lang
--     Nothing
--     (createFCMReq DriverPush_PickupZone_Request requestId.getId FCM.Person identity)
--     (Nothing :: Maybe EmptyDynamicParam)
--     [ ("gateName", gateName),
--       ("specialLocationName", specialLocationName)
--     ]
--     Nothing

dynamicFCMNotifyPerson ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    ToJSON a,
    FromJSON a,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Maybe FCM.FCMRecipientToken ->
  Language ->
  Maybe Trip.TripCategory ->
  FCMReq ->
  Maybe a ->
  [(Text, Text)] ->
  Maybe [LYT.ConfigVersionMap] ->
  m ()
dynamicFCMNotifyPerson merchantOpCityId personId mbDeviceToken lang tripCategory fcmReq entityData dynamicParams mbConfigInExperimentVersions = do
  fcmConfig <- findFCMConfigWithFallback merchantOpCityId personId
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId fcmReq.notificationKey tripCategory fcmReq.subCategory (Just lang) mbConfigInExperimentVersions
  when (isNothing mbMerchantPN) $ logError $ "MISSED_FCM - " <> legacyOrKeyName fcmReq.notificationKey
  whenJust mbMerchantPN $ \merchantPN -> do
    let title = FCMNotificationTitle $ buildTemplate dynamicParams merchantPN.title
        body = FCMNotificationBody $ buildTemplate dynamicParams merchantPN.body
        notificationData =
          FCM.FCMData
            { fcmNotificationType = merchantPN.fcmNotificationType,
              fcmShowNotification = fcmReq.showType,
              fcmEntityType = fcmReq.entityType,
              fcmEntityIds = fcmReq.entityId,
              fcmEntityData = entityData,
              fcmNotificationJSON = FCM.createAndroidNotification title body merchantPN.fcmNotificationType fcmReq.sound,
              fcmOverlayNotificationJSON = FCM.createAndroidOverlayNotification <$> fcmReq.overlayReq,
              fcmNotificationId = Nothing
            }
    FCM.notifyPersonWithPriority fcmConfig fcmReq.priority (clearDeviceToken personId) notificationData (FCMNotificationRecipient personId.getId mbDeviceToken) EulerHS.Prelude.id

notifyOnNewSearchRequestAvailable ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Maybe FCM.FCMRecipientToken ->
  Language ->
  SearchRequestForDriverAPIEntity ->
  m ()
notifyOnNewSearchRequestAvailable merchantOpCityId personId mbDeviceToken language entityData = do
  dynamicFCMNotifyPerson
    merchantOpCityId
    personId
    mbDeviceToken
    language
    (Just entityData.tripCategory)
    (createFCMReq DriverPush_Ride_NewAvailable entityData.searchTryId.getId FCM.SearchRequest identity)
    (Just entityData)
    [ ("startTime", showTimeIst entityData.startTime),
      ("distanceToPickup", distanceToText entityData.distanceToPickupWithUnit),
      ("baseFare", show entityData.baseFare),
      ("distance", maybe "unknown" distanceToText entityData.distanceWithUnit)
    ]
    Nothing

data IssueBreachEntityData = IssueBreachEntityData
  { ibName :: Text,
    blockExpirationTime :: UTCTime,
    blockedReasonFlag :: Text,
    blockedSTiers :: [ServiceTierType]
  }
  deriving (Generic, ToJSON, Eq, FromJSON, Show)

data FeedbackBadgeEntityData = FeedbackBadgeEntityData
  { badgeKey :: Maybe Text,
    rating :: Int,
    badgeCount :: Maybe Int
  }
  deriving (Generic, ToJSON, Eq, FromJSON, Show)

notifySoftBlocked :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, Hedis.HedisLTSFlowEnv r) => Person -> IssueBreachEntityData -> m ()
notifySoftBlocked person entity =
  -- The job data names the row (@ISSUE_BREACH_<type>@); the key is read back from it.
  case parseKey entity.ibName of
    Nothing -> logError $ "MISSED_FCM - " <> entity.ibName
    Just pushKey -> do
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
      let language = fromMaybe ENGLISH person.language
      blockedSTiers <- T.intercalate ", " <$> forM entity.blockedSTiers (\tier -> fromMaybe (show tier) <$> CQTranslations.findTextByKey (Just person.merchantOperatingCityId) language (ServiceTier_Name tier))
      dynamicFCMNotifyPerson
        person.merchantOperatingCityId
        person.id
        person.deviceToken
        language
        Nothing
        (createFCMReq pushKey person.id.getId FCM.Person identity)
        (Just entity)
        [ ("blockExpirationTime", showLocalTime transporterConfig.timeDiffFromUtc entity.blockExpirationTime),
          ("blockedSTiers", blockedSTiers)
        ]
        Nothing

sendFeedbackBadgeNotification ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  FeedbackBadgeEntityData ->
  m ()
sendFeedbackBadgeNotification merchantOpCityId driver entityData = do
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId DriverPush_Driver_FeedbackBadge Nothing Nothing (Just $ fromMaybe ENGLISH driver.language) Nothing
  when (isNothing mbMerchantPN) $ logError $ "MISSED_FCM - FEEDBACK_BADGE_PN"
  whenJust mbMerchantPN $ \merchantPN -> do
    let dynamicParams = [("rating", show entityData.rating), ("badgeCount", maybe "0" show entityData.badgeCount)]
    notifyDriverWithProviders merchantOpCityId Notification.FEEDBACK_BADGE_PN (pushContentOfRow merchantPN dynamicParams) driver driver.deviceToken Nothing entityData

-- NEW_RIDE_AVAILABLE
-- title = FCMNotificationTitle "New ride available for offering"
-- body =
--   FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "A new ride for",
--         showTimeIst entityData.startTime,
--         "is available",
--         distanceToText entityData.distanceToPickupWithUnit,
--         "away from you. Estimated base fare is",
--         show entityData.baseFare <> " INR, estimated distance is", -- FIXME fix currency
--         maybe "unknown" distanceToText entityData.distanceWithUnit
--       ]

cancellationSourceToSubCategory :: SBCR.CancellationSource -> Notification.SubCategory
cancellationSourceToSubCategory = \case
  SBCR.ByUser -> Notification.ByUser
  SBCR.ByMerchant -> Notification.ByMerchant
  SBCR.ByDriver -> Notification.ByDriver
  SBCR.ByFleetOwner -> Notification.ByDriver
  SBCR.ByApplication -> Notification.ByApplication
  SBCR.ByAllocator -> Notification.ByAllocator

-- | Send FCM/gRPC "cancel" notification to driver
notifyOnCancel ::
  ( ServiceFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id DRide.Ride ->
  Booking ->
  Person ->
  SBCR.CancellationSource ->
  m ()
notifyOnCancel merchantOpCityId rideId booking person cancellationSource = do
  subCategory <- getSubCategory cancellationSource
  notificationData <- buildCancelNotificationData merchantOpCityId person.id person.deviceToken person.language rideId booking subCategory
  runWithServiceConfigForProviders merchantOpCityId person.clientId person.clientDevice notificationData EulerHS.Prelude.id (clearDeviceToken person.id)
  where
    getSubCategory = \case
      SBCR.ByAllocator -> throwError (InternalError "Unexpected cancellation reason.")
      _ -> return $ cancellationSourceToSubCategory cancellationSource

-- | Who cancelled and the trip category, so the driver app can pick its cancel overlay and sound without reading the text.
data CancelNotificationEntityData = CancelNotificationEntityData
  { subCategory :: Notification.SubCategory,
    tripCategory :: Trip.TripCategory
  }
  deriving (Generic, ToJSON, Show)

buildCancelNotificationData ::
  ( ServiceFlow m r,
    ToJSON EmptyDynamicParam
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Maybe FCM.FCMRecipientToken ->
  Maybe Language ->
  Id DRide.Ride ->
  Booking ->
  Notification.SubCategory ->
  m (Notification.NotificationReq CancelNotificationEntityData EmptyDynamicParam)
buildCancelNotificationData merchantOpCityId driverId mbDeviceToken mbLanguage rideId booking subCategory = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let params = [("startTime", showLocalTime transporterConfig.timeDiffFromUtc booking.startTime)]
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId DriverPush_Ride_Cancelled (Just booking.tripCategory) (Just subCategory) mbLanguage (Just booking.configInExperimentVersions) >>= fromMaybeM (InternalError "MerchantPushNotification not found for NOTIFY_DRIVER_ON_CANCEL")
  return $
    Notification.NotificationReq
      { category = Notification.CANCELLED_PRODUCT,
        subCategory = Just subCategory,
        showNotification = Notification.SHOW,
        messagePriority = Nothing,
        entity = Notification.Entity Notification.Product rideId.getId (CancelNotificationEntityData subCategory booking.tripCategory),
        dynamicParams = EmptyDynamicParam,
        body = buildTemplate params mbMerchantPN.body,
        title = buildTemplate params mbMerchantPN.title,
        auth = Notification.Auth driverId.getId ((.getFCMRecipientToken) <$> mbDeviceToken) Nothing,
        ttl = Nothing,
        sound = Nothing,
        overlayNotificationData = Nothing
      }

-- title = FCMNotificationTitle $ T.pack "Ride cancelled!"
-- body = FCMNotificationBody
-- SBCR.ByUser ->
--   return $
--     EulerHS.Prelude.unwords
--       [ "Customer had to cancel your ride for",
--         showTimeIst (booking.startTime) <> ".",
--         "Check the app for more details."
--       ]
-- SBCR.ByMerchant ->
--   return $
--     EulerHS.Prelude.unwords
--       [ "Your agency had to cancel the ride for",
--         showTimeIst (booking.startTime) <> ".",
--         "Check the app for more details."
--       ]
-- SBCR.ByDriver ->
--   return $
--     EulerHS.Prelude.unwords
--       [ "You have cancelled the ride for",
--         showTimeIst (booking.startTime) <> ".",
--         "Check the app for more details."
--       ]
-- SBCR.ByApplication ->
--   return $
--     EulerHS.Prelude.unwords
--       [ "Sorry your ride for",
--         showTimeIst (booking.startTime),
--         "was cancelled.",
--         "Please try to book again"
--       ]
--_ -> throwError (InternalError "Unexpected cancellation reason.")

notifyOnRegistration ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  RegistrationToken ->
  Id Person ->
  Language ->
  Maybe FCM.FCMRecipientToken ->
  m ()
notifyOnRegistration merchantOpCityId regToken personId lang mbToken = do
  let tokenId = RegToken.id regToken
  dynamicFCMNotifyPerson
    merchantOpCityId
    personId
    mbToken
    lang
    Nothing
    (createFCMReq DriverPush_Driver_RegistrationApproved (getId tokenId) FCM.Merchant (\r -> r {priority = Nothing}))
    (Just ())
    []
    Nothing

-- title = FCMNotificationTitle $ T.pack "Registration Completed!"
-- body =
--   FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "Welcome Yatri Partner!",
--         "Click here to set up your account."
--       ]

notifyDriver ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  FCM.FCMNotificationType ->
  PushContent ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  m ()
notifyDriver merchantOpCityId = sendNotificationToDriver merchantOpCityId FCM.SHOW Nothing

rideEntityNotificationCategories :: [Notification.Category]
rideEntityNotificationCategories =
  [ Notification.TRIP_STARTED,
    Notification.DRIVER_ASSIGNMENT,
    Notification.CANCELLED_PRODUCT
  ]

mkNotificationEntity ::
  ToJSON a =>
  Id DMOC.MerchantOperatingCity ->
  Notification.Category ->
  Maybe (Id DRide.Ride) ->
  a ->
  Notification.Entity a
mkNotificationEntity merchantOpCityId category mbRideId dataSend =
  case (category, mbRideId) of
    (cat, Just rideId)
      | cat `elem` rideEntityNotificationCategories ->
        Notification.Entity Notification.Product rideId.getId dataSend
    _ ->
      Notification.Entity Notification.Merchant merchantOpCityId.getId dataSend

-- | Entity payload of the DRIVER_ASSIGNMENT push. The driver never tapped accept on an
-- auto-accepted ride, so the app needs the flag at notification time rather than waiting
-- for the ride screen to mount.
data RideAssignedNotificationData = RideAssignedNotificationData
  { isAutoAccepted :: Bool
  }
  deriving (Generic, ToJSON, Show)

notifyDriverWithProviders ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    ToJSON a,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Notification.Category ->
  PushContent ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  Maybe (Id DRide.Ride) ->
  a ->
  m ()
notifyDriverWithProviders merchantOpCityId category content driver mbDeviceToken mbRideId dataSend =
  runWithServiceConfigForProviders merchantOpCityId driver.clientId driver.clientDevice notificationData EulerHS.Prelude.id (clearDeviceToken driver.id)
  where
    notificationData =
      Notification.NotificationReq
        { category = category,
          subCategory = Nothing,
          showNotification = Notification.SHOW,
          messagePriority = Just Notification.HIGH,
          entity = mkNotificationEntity merchantOpCityId category mbRideId dataSend,
          dynamicParams = EmptyDynamicParam,
          body = pushBody content,
          title = pushTitle content,
          auth = Notification.Auth driver.id.getId ((.getFCMRecipientToken) <$> mbDeviceToken) Nothing,
          ttl = Nothing,
          sound = Nothing,
          overlayNotificationData = Nothing
        }

-- | Sent when a dashboard operator posts a chat message on a driver-side
-- issue. Mirror of the rider-app helper of the same name; routes the FCM
-- through `runWithServiceConfigForProviders` so it goes via the driver's
-- configured provider stack.
notifyOnIssueChatMessage ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id Person ->
  IMCommon.ChatNotifPayload ->
  m ()
notifyOnIssueChatMessage driverId payload = do
  driver <- runInReplica $ QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let merchantOperatingCityId = driver.merchantOperatingCityId
      keyedText key fallback = maybe fallback (.body) <$> CPN.findMatchingMerchantPNByKey merchantOperatingCityId key Nothing Nothing driver.language Nothing
  title <- maybe (T.pack "Support") (.title) <$> CPN.findMatchingMerchantPNByKey merchantOperatingCityId DriverPush_IssueChat_Title Nothing Nothing driver.language Nothing
  body <-
    case payload.status of
      Just status -> keyedText (DriverPush_IssueStatus status) payload.snippet
      Nothing
        | T.null payload.snippet -> if payload.hasMedia then keyedText DriverPush_IssueChat_ImageFallback "Sent you an image" else keyedText DriverPush_IssueChat_MessageFallback "You have a new message"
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
            auth = Notification.Auth driver.id.getId ((.getFCMRecipientToken) <$> driver.deviceToken) Nothing,
            ttl = Nothing,
            sound = Nothing,
            overlayNotificationData = Nothing
          }
  runWithServiceConfigForProviders merchantOperatingCityId driver.clientId driver.clientDevice notificationData EulerHS.Prelude.id (clearDeviceToken driver.id)

driverScheduledRideAcceptanceAlert ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Notification.Category ->
  PushContent ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  m ()
driverScheduledRideAcceptanceAlert merchantOpCityId category content driver mbDeviceToken =
  runWithServiceConfigForProviders merchantOpCityId driver.clientId driver.clientDevice notificationData EulerHS.Prelude.id (clearDeviceToken driver.id)
  where
    notificationData =
      Notification.NotificationReq
        { category = category,
          subCategory = Nothing,
          showNotification = Notification.SHOW,
          messagePriority = Just Notification.HIGH,
          entity = Notification.Entity Notification.Merchant merchantOpCityId.getId EmptyDynamicParam,
          dynamicParams = EmptyDynamicParam,
          body = pushBody content,
          title = pushTitle content,
          auth = Notification.Auth driver.id.getId ((.getFCMRecipientToken) <$> mbDeviceToken) Nothing,
          ttl = Nothing,
          sound = Nothing,
          overlayNotificationData = Nothing
        }

-- Send notification to device, i.e. notifications that should not be shown to the user,
-- but contains payload used by the app
notifyDevice ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  FCM.FCMNotificationType ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  m ()
notifyDevice merchantOpCityId notificationType = sendNotificationToDriver merchantOpCityId FCM.DO_NOT_SHOW (Just FCM.HIGH) notificationType devicePing
  where
    -- DO_NOT_SHOW: the app only wakes on the payload, nobody reads this text.
    devicePing = PushContent "You were inactive" "Please check the app"

sendNotificationToDriver ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  FCM.FCMShowNotification ->
  Maybe FCM.FCMAndroidMessagePriority ->
  FCM.FCMNotificationType ->
  PushContent ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  m ()
sendNotificationToDriver merchantOpCityId displayOption priority notificationType content driver mbToken = do
  let newCityId = cityFallback driver.clientBundleVersion merchantOpCityId
  fcmConfig <- findFCMConfigWithFallback newCityId driver.id -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  FCM.notifyPersonWithPriority fcmConfig priority (clearDeviceToken driver.id) notificationData (FCMNotificationRecipient driver.id.getId mbToken) EulerHS.Prelude.id
  where
    notificationData =
      FCM.FCMData
        { fcmNotificationType = notificationType,
          fcmShowNotification = displayOption,
          fcmEntityType = FCM.Person,
          fcmEntityIds = getId driver.id,
          fcmEntityData = (),
          fcmNotificationJSON = FCM.createAndroidNotification title body notificationType Nothing,
          fcmOverlayNotificationJSON = Nothing,
          fcmNotificationId = Nothing
        }
    title = FCM.FCMNotificationTitle (pushTitle content)
    body =
      FCMNotificationBody (pushBody content)

sendMessageToDriver ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  FCM.FCMShowNotification ->
  Maybe FCM.FCMAndroidMessagePriority ->
  FCM.FCMNotificationType ->
  PushContent ->
  Person ->
  Id Message.Message ->
  m ()
sendMessageToDriver merchantOpCityId displayOption priority notificationType content driver messageId = do
  let newCityId = cityFallback driver.clientBundleVersion merchantOpCityId
  fcmConfig <- findFCMConfigWithFallback newCityId driver.id -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  FCM.notifyPersonWithPriority fcmConfig priority (clearDeviceToken driver.id) notificationData (FCMNotificationRecipient driver.id.getId driver.deviceToken) EulerHS.Prelude.id
  where
    notificationData =
      FCM.FCMData
        { fcmNotificationType = notificationType,
          fcmShowNotification = displayOption,
          fcmEntityType = FCM.Person,
          fcmEntityIds = getId messageId,
          fcmEntityData = (),
          fcmNotificationJSON = FCM.createAndroidNotification title body notificationType Nothing,
          fcmOverlayNotificationJSON = Nothing,
          fcmNotificationId = Nothing
        }
    title = FCM.FCMNotificationTitle (pushTitle content)
    body =
      FCMNotificationBody (pushBody content)

notifyDriverNewAllocation ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Booking ->
  Id Person ->
  Language ->
  Maybe FCM.FCMRecipientToken ->
  m ()
notifyDriverNewAllocation merchantOpCityId booking personId lang mbToken = do
  dynamicFCMNotifyPerson
    merchantOpCityId
    personId
    mbToken
    lang
    (Just booking.tripCategory)
    (createFCMReq DriverPush_Ride_AllocationRequest (getId booking.id) FCM.Product identity)
    (Just ())
    []
    Nothing

-- | rider-app asks the driver of a cab gone off route to confirm the route; the app answers from its session view.
notifySharedCabCheckIn ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Maybe FCM.FCMRecipientToken ->
  Language ->
  Text ->
  Text ->
  m ()
notifySharedCabCheckIn merchantOpCityId personId mbDeviceToken lang routeCode routeName =
  dynamicFCMNotifyPerson
    merchantOpCityId
    personId
    mbDeviceToken
    lang
    Nothing
    (createFCMReq DriverPush_SharedCab_CheckIn personId.getId FCM.Person identity)
    (Just (object ["routeCode" .= routeCode, "routeName" .= routeName]))
    [("routeCode", routeCode), ("routeName", routeName)]
    Nothing

data SharedCabDemandStopCount = SharedCabDemandStopCount
  { stopCode :: Text,
    stopName :: Text,
    count :: Int
  }
  deriving (Generic, ToJSON, FromJSON, Show, Eq)

data SharedCabDemandOption = SharedCabDemandOption
  { routeCode :: Text,
    routeName :: Text,
    nearStopCode :: Text,
    nearStopName :: Text,
    distanceM :: Int,
    waiting :: Int,
    stopsAhead :: [SharedCabDemandStopCount]
  }
  deriving (Generic, ToJSON, FromJSON, Show, Eq)

data SharedCabDemandNudgeEntityData = SharedCabDemandNudgeEntityData
  { notificationType :: Text,
    options :: [SharedCabDemandOption],
    expiresAt :: UTCTime
  }
  deriving (Generic, ToJSON, FromJSON, Show, Eq)

notifySharedCabDemandNudge ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Maybe FCM.FCMRecipientToken ->
  Language ->
  SharedCabDemandNudgeEntityData ->
  m ()
notifySharedCabDemandNudge merchantOpCityId personId mbDeviceToken lang entityData =
  whenJust (listToMaybe entityData.options) $ \primary ->
    dynamicFCMNotifyPerson
      merchantOpCityId
      personId
      mbDeviceToken
      lang
      Nothing
      (createFCMReq DriverPush_SharedCab_DemandNudge ("sharedCabDemand:" <> personId.getId) FCM.Person identity)
      (Just entityData)
      [("waiting", show primary.waiting), ("routeName", primary.routeName), ("stopName", primary.nearStopName)]
      Nothing

-- FCM.ALLOCATION_REQUEST
-- title = FCM.FCMNotificationTitle "New allocation request."
-- body =
--   FCM.FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "New ride request!",
--         "Check the app for more details."
--       ]

-- notifyFarePolicyChange ::
--   ( CacheFlow m r,
--     EsqDBFlow m r
--   ) =>
--   Id DMOC.MerchantOperatingCity ->
--   Id coordinatorId ->
--   Maybe FCM.FCMRecipientToken ->
--   m ()
-- notifyFarePolicyChange merchantOpCityId coordinatorId mbToken = do
--   transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
--   FCM.notifyPerson transporterConfig.fcmConfig (clearDeviceToken coordinatorId) notificationData $ FCMNotificationRecipient coordinatorId.getId mbToken
--   where
--     title = FCM.FCMNotificationTitle "Fare policy changed."
--     body =
--       FCM.FCMNotificationBody $
--         EulerHS.Prelude.unwords
--           [ "Fare has been updated."
--           ]
--     notificationData =
--       FCM.FCMData
--         { fcmNotificationType = FCM.FARE_POLICY_CHANGED,
--           fcmShowNotification = FCM.SHOW,
--           fcmEntityType = FCM.Person,
--           fcmEntityIds = getId coordinatorId,
--           fcmEntityData = (),
--           fcmNotificationJSON = FCM.createAndroidNotification title body FCM.FARE_POLICY_CHANGED Nothing,
--           fcmOverlayNotificationJSON = Nothing,
--           fcmNotificationId = Nothing
--        }

-- notifyDiscountChange ::
--   ( CacheFlow m r,
--     EsqDBFlow m r
--   ) =>
--   Id DMOC.MerchantOperatingCity ->
--   Id coordinatorId ->
--   Maybe FCM.FCMRecipientToken ->
--   m ()
-- notifyDiscountChange merchantOpCityId coordinatorId mbToken = do
--   transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
--   FCM.notifyPerson transporterConfig.fcmConfig (clearDeviceToken coordinatorId) notificationData $ FCMNotificationRecipient coordinatorId.getId mbToken
--   where
--     title = FCM.FCMNotificationTitle "Discount updated."
--     body =
--       FCM.FCMNotificationBody $
--         EulerHS.Prelude.unwords
--           [ "Discount has been changed."
--           ]
--     notificationData =
--       FCM.FCMData
--         { fcmNotificationType = FCM.DISCOUNT_CHANGED,
--           fcmShowNotification = FCM.SHOW,
--           fcmEntityType = FCM.Person,
--           fcmEntityIds = getId coordinatorId,
--           fcmEntityData = (),
--           fcmNotificationJSON = FCM.createAndroidNotification title body FCM.DISCOUNT_CHANGED Nothing,
--           fcmOverlayNotificationJSON = Nothing,
--           fcmNotificationId = Nothing
--         }

notifyDriverClearedFare ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  Id SearchTry ->
  Price ->
  m ()
notifyDriverClearedFare merchantOpCityId driver sReqId _ = do
  notificationData <- buildClearedFareNotificationData merchantOpCityId driver.id driver.language driver.deviceToken sReqId
  runWithServiceConfigForProviders merchantOpCityId driver.clientId driver.clientDevice notificationData EulerHS.Prelude.id (clearDeviceToken driver.id)

buildClearedFareNotificationData ::
  ( ServiceFlow m r,
    ToJSON EmptyDynamicParam
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Maybe Language ->
  Maybe FCM.FCMRecipientToken ->
  Id SearchTry ->
  m (Notification.NotificationReq EmptyDynamicParam EmptyDynamicParam)
buildClearedFareNotificationData merchantOpCityId driverId mbLanguage mbDeviceToken searchRequestId = do
  let params = [("", "")]
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId DriverPush_Ride_ClearedFare Nothing Nothing mbLanguage Nothing >>= fromMaybeM (InternalError "MerchantPushNotification not found for CLEARED_FARE")
  return $
    Notification.NotificationReq
      { category = Notification.CLEARED_FARE,
        subCategory = Nothing,
        showNotification = Notification.DO_NOT_SHOW,
        messagePriority = Just Notification.HIGH,
        entity = Notification.Entity Notification.SearchRequest (getId searchRequestId) EmptyDynamicParam,
        dynamicParams = EmptyDynamicParam,
        body = buildTemplate params mbMerchantPN.body,
        title = buildTemplate params mbMerchantPN.title,
        auth = Notification.Auth driverId.getId ((.getFCMRecipientToken) <$> mbDeviceToken) Nothing,
        ttl = Nothing,
        sound = Nothing,
        overlayNotificationData = Nothing
      }

-- title = FCM.FCMNotificationTitle "Clearing Fare!"
-- body =
--   FCM.FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "Clearing fare - ",
--         show fare.amount <> " " <> show fare.currency <> "."
--       ]

notifyOnCancelSearchRequest ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  Id SearchTry ->
  Trip.TripCategory ->
  m ()
notifyOnCancelSearchRequest merchantOpCityId driver searchTryId tripCategory = do
  notificationData <- buildCancelSearchNotificationData merchantOpCityId driver.id driver.language driver.deviceToken searchTryId tripCategory
  runWithServiceConfigForProviders merchantOpCityId driver.clientId driver.clientDevice notificationData EulerHS.Prelude.id (clearDeviceToken driver.id)

buildCancelSearchNotificationData ::
  ( ServiceFlow m r,
    ToJSON EmptyDynamicParam
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Maybe Language ->
  Maybe FCM.FCMRecipientToken ->
  Id SearchTry ->
  Trip.TripCategory ->
  m (Notification.NotificationReq EmptyDynamicParam EmptyDynamicParam)
buildCancelSearchNotificationData merchantOpCityId driverId mbLanguage mbDeviceToken searchRequestId tripCategory = do
  let params = [("", "")]
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId DriverPush_Ride_SearchCancelled (Just tripCategory) Nothing mbLanguage Nothing >>= fromMaybeM (InternalError "MerchantPushNotification not found for CANCELLED_SEARCH_REQUEST")
  return $
    Notification.NotificationReq
      { category = Notification.CANCELLED_SEARCH_REQUEST,
        subCategory = Nothing,
        showNotification = Notification.DO_NOT_SHOW,
        messagePriority = Just Notification.HIGH,
        entity = Notification.Entity Notification.SearchRequest (getId searchRequestId) EmptyDynamicParam,
        dynamicParams = EmptyDynamicParam,
        body = buildTemplate params mbMerchantPN.body,
        title = buildTemplate params mbMerchantPN.title,
        auth = Notification.Auth driverId.getId ((.getFCMRecipientToken) <$> mbDeviceToken) Nothing,
        ttl = Nothing,
        sound = Nothing,
        overlayNotificationData = Nothing
      }

--notifType = FCM.CANCELLED_SEARCH_REQUEST
-- title = FCMNotificationTitle "Search Request cancelled!"
-- body =
--   FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "Search request has been cancelled by customer"
--       ]

notifyPaymentFailed ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  Id DOrder.PaymentOrder ->
  m ()
notifyPaymentFailed merchantOpCityId person mbDeviceToken orderId = do
  dynamicFCMNotifyPerson
    merchantOpCityId
    person.id
    mbDeviceToken
    (fromMaybe ENGLISH person.language)
    Nothing
    (createFCMReq DriverPush_Payment_Failed orderId.getId FCM.PaymentOrder identity)
    (pure ())
    []
    Nothing

-- PAYMENT_FAILED
-- title = FCMNotificationTitle "Payment Failed!"
-- body =
--   FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "Your payment attempt was unsuccessful."
--       ]

notifyPaymentPending ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  Id DOrder.PaymentOrder ->
  m ()
notifyPaymentPending merchantOpCityId person mbDeviceToken orderId = do
  dynamicFCMNotifyPerson
    merchantOpCityId
    person.id
    mbDeviceToken
    (fromMaybe ENGLISH person.language)
    Nothing
    (createFCMReq DriverPush_Payment_Pending orderId.getId FCM.PaymentOrder identity)
    (pure ())
    []
    Nothing

-- FCM.PAYMENT_PENDING
-- title = FCMNotificationTitle "Payment Pending!"
-- body =
--   FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "To continue taking rides on Namma Yatri, clear you payment dues"
--       ]

notifyPaymentSuccess ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  Id DOrder.PaymentOrder ->
  m ()
notifyPaymentSuccess merchantOpCityId person orderId = do
  let newCityId = cityFallback person.clientBundleVersion merchantOpCityId -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  dynamicFCMNotifyPerson
    newCityId
    person.id
    person.deviceToken
    (fromMaybe ENGLISH person.language)
    Nothing
    (createFCMReq DriverPush_Payment_Success orderId.getId FCM.PaymentOrder identity)
    (pure ())
    []
    Nothing

-- notifType = FCM.PAYMENT_SUCCESS
-- notificationData =
--   FCM.FCMData
--     { fcmNotificationType = notifType,
--       fcmShowNotification = FCM.SHOW,
--       fcmEntityType = FCM.PaymentOrder,
--       fcmEntityIds = orderId.getId,
--       fcmEntityData = (),
--       fcmNotificationJSON = FCM.createAndroidNotification title body notifType Nothing,
--       fcmOverlayNotificationJSON = Nothing,
--       fcmNotificationId = Nothing
--     }
-- title = FCMNotificationTitle "Payment Successful!"
-- body =
--   FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "Your payment has been processed successfully. Start earning with Namma Yatri!"
--       ]

notifyPaymentModeManualOnCancel ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Language ->
  Maybe FCM.FCMRecipientToken ->
  m ()
notifyPaymentModeManualOnCancel merchantOpCityId personId lang mbDeviceToken = do
  dynamicFCMNotifyPerson
    merchantOpCityId
    personId
    mbDeviceToken
    lang
    Nothing
    (createFCMReq DriverPush_Payment_ManualModeOnCancel personId.getId FCM.Person identity)
    (pure ())
    []
    Nothing

-- PAYMENT_MODE_MANUAL_ON_CANCEL
-- notifType = FCM.PAYMENT_MODE_MANUAL
-- title = FCMNotificationTitle "Payment mode changed to manual"
-- body =
--   FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "You have cancelled your UPI Autopay. You can clear your dues manually from the Plan page."
--       ]

notifyPaymentModeManualOnPause ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Language ->
  Maybe FCM.FCMRecipientToken ->
  m ()
notifyPaymentModeManualOnPause merchantOpCityId personId lang mbDeviceToken = do
  dynamicFCMNotifyPerson
    merchantOpCityId
    personId
    mbDeviceToken
    lang
    Nothing
    (createFCMReq DriverPush_Payment_ManualModeOnPause personId.getId FCM.Person identity)
    (pure ())
    []
    Nothing

-- PAYMENT_MODE_MANUAL_ON_PAUSE
-- notifType = FCM.PAYMENT_MODE_MANUAL
-- title = FCMNotificationTitle "Payment mode changed to manual"
-- body =
--   FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "You have paused your UPI Autopay. You can clear your dues manually from the Plan page."
--       ]

notifyPaymentModeManualOnSuspend ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  m ()
notifyPaymentModeManualOnSuspend merchantOpCityId person = do
  let newCityId = cityFallback person.clientBundleVersion merchantOpCityId -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  dynamicFCMNotifyPerson
    newCityId
    person.id
    person.deviceToken
    (fromMaybe ENGLISH person.language)
    Nothing
    (createFCMReq DriverPush_Payment_ManualModeOnSuspend person.id.getId FCM.Person identity)
    (pure ())
    []
    Nothing

-- notifType = FCM.PAYMENT_MODE_MANUAL
-- title = FCMNotificationTitle "Payment mode changed to manual"
-- body =
--   FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ "Your UPI Autopay has been suspended. You can clear your dues manually from the Plan page."
--       ]

sendOverlay ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  FCM.FCMOverlayReq ->
  m ()
sendOverlay merchantOpCityId person req@FCM.FCMOverlayReq {..} = do
  let newCityId = cityFallback person.clientBundleVersion merchantOpCityId -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  fcmConfig <- findFCMConfigWithFallback newCityId person.id
  FCM.notifyPersonWithPriority fcmConfig (Just FCM.HIGH) (clearDeviceToken person.id) notificationData (FCMNotificationRecipient person.id.getId person.deviceToken) EulerHS.Prelude.id
  where
    notifType = FCM.DRIVER_NOTIFY
    notificationData =
      FCM.FCMData
        { fcmNotificationType = notifType,
          fcmShowNotification = if isJust req.title then FCM.SHOW else FCM.DO_NOT_SHOW,
          fcmEntityType = FCM.Person,
          fcmEntityIds = person.id.getId,
          fcmEntityData = (),
          fcmNotificationJSON = FCM.createAndroidNotification notifTitle body notifType Nothing,
          fcmOverlayNotificationJSON = Just $ FCM.createAndroidOverlayNotification req,
          fcmNotificationId = Nothing
        }
    notifTitle = FCMNotificationTitle $ fromMaybe "Title" req.title -- if nothing then anyways fcmShowNotification is false
    body = FCMNotificationBody $ fromMaybe "Description" description

buildOverlayNotificationData :: FCM.FCMOverlayReq -> Notification.OverlayNotificationData
buildOverlayNotificationData FCM.FCMOverlayReq {..} =
  Notification.OverlayNotificationData
    { titleVisibility = isJust title,
      descriptionVisibility = isJust description,
      buttonOkVisibility = isJust okButtonText,
      buttonCancelVisibility = isJust cancelButtonText,
      buttonLayoutVisibility = isJust okButtonText || isJust cancelButtonText,
      imageVisibility = isJust imageUrl,
      ..
    }

sendUpdateLocOverlay ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  FCM.FCMOverlayReq ->
  UpdateLocationNotificationReq ->
  m ()
sendUpdateLocOverlay merchantOpCityId person req@FCM.FCMOverlayReq {..} entityData = do
  let newCityId = cityFallback person.clientBundleVersion merchantOpCityId
  -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  let overlay = buildOverlayNotificationData req
      -- FCM refuses a push over 4 KB, and a stop change went over it: the kernel sends the overlay twice (inside
      -- entity_data and as the push's own driver_notification_payload) next to every stop's full location. So a stop
      -- change sends the overlay only inside entity_data, where the app looks first, and trims the locations.
      (pushEntityData, pushOverlay) = case (entityData.changeType, toJSON entityData) of
        (Just DBUR.STOPS, Object o) -> (Object . AKM.insert "driver_notification_payload" (toJSON overlay) $ trimStopChangeLocations o, Nothing)
        (_, entityJson) -> (entityJson, Just overlay)
      notifReq =
        Notification.NotificationReq
          { category = Notification.DRIVER_NOTIFY_LOCATION_UPDATE,
            subCategory = Nothing,
            showNotification = if isJust title then Notification.SHOW else Notification.DO_NOT_SHOW,
            messagePriority = Just Notification.HIGH,
            entity = Notification.Entity Notification.Person person.id.getId pushEntityData,
            dynamicParams = EmptyDynamicParam,
            body = fromMaybe "Description" description,
            title = fromMaybe "Title" title,
            auth = Notification.Auth person.id.getId ((.getFCMRecipientToken) <$> person.deviceToken) Nothing,
            ttl = Nothing,
            sound = Just "driver_trip_update_pop_up.mp3",
            overlayNotificationData = pushOverlay
          }
  cachePayloadForIOS person.clientDevice (editDestinationPayloadKey person.id entityData.bookingUpdateRequestId) (EditDestinationPayload entityData overlay) entityData.validTill
  runWithServiceConfigForProviders newCityId person.clientId person.clientDevice notifReq trimEditDestinationForIOS (clearDeviceToken person.id)

sendPickupLocationChangedOverlay ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Person ->
  FCM.FCMOverlayReq ->
  EditPickupLocationReq ->
  m ()
sendPickupLocationChangedOverlay person req entityData = do
  let newCityId = cityFallback person.clientBundleVersion person.merchantOperatingCityId -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  let notifReq =
        Notification.NotificationReq
          { category = Notification.EDIT_LOCATION,
            subCategory = Nothing,
            showNotification = Notification.SHOW,
            messagePriority = Just Notification.HIGH,
            entity = Notification.Entity Notification.EditLocation entityData.rideId.getId entityData,
            dynamicParams = EmptyDynamicParam,
            body = fromMaybe "Description" req.description,
            title = fromMaybe "Title" req.title,
            auth = Notification.Auth person.id.getId ((.getFCMRecipientToken) <$> person.deviceToken) Nothing,
            ttl = Nothing,
            sound = Nothing,
            overlayNotificationData = Just $ buildOverlayNotificationData req
          }
  runWithServiceConfigForProviders newCityId person.clientId person.clientDevice notifReq EulerHS.Prelude.id (clearDeviceToken person.id)

trimStopChangeLocations :: Object -> Object
trimStopChangeLocations = AKM.mapWithKey $ \key value -> case value of
  Array locations | key == "stops" -> Array (trimLocation ["fullAddress", "area", "areaCode"] <$> locations)
  Array locations | key == "oldStops" -> Array (trimLocation ["area"] <$> locations)
  _ | key == "destination" -> trimLocation ["fullAddress", "area", "areaCode"] value
  _ -> value
  where
    trimLocation addressKeys = keepKeys ["lat", "lon", "address"] (keepKeys addressKeys EulerHS.Prelude.id)
    keepKeys :: [Key] -> (Value -> Value) -> Value -> Value
    keepKeys keys onValue = \case
      Object o -> Object . fmap onValue $ AKM.filterWithKey (\key value -> key `elem` keys && value /= Null) o
      other -> other

data EditDestinationPayload = EditDestinationPayload
  { details :: UpdateLocationNotificationReq,
    overlay :: Notification.OverlayNotificationData
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

editDestinationPayloadKey :: Id Person -> Id DBUR.BookingUpdateRequest -> Text
editDestinationPayloadKey driverId bookingUpdateReqId = "EditLoc:Dest:" <> driverId.getId <> ":" <> bookingUpdateReqId.getId

cachePayloadForIOS :: (Hedis.HedisFlow m r, MonadTime m, ToJSON a) => Maybe Version.Device -> Text -> a -> UTCTime -> m ()
cachePayloadForIOS mbDevice key payload validTill =
  when ((mbDevice <&> (.deviceType)) == Just Version.IOS) $ do
    now <- getCurrentTime
    Hedis.withCrossAppRedis $ Hedis.setExp key payload (max 1 (ceiling $ diffUTCTime validTill now))

trimEditDestinationForIOS :: FCMData Value -> FCMData Value
trimEditDestinationForIOS fcmData =
  fcmData
    { fcmEntityData = case fcmData.fcmEntityData of
        Object o -> Object (AKM.filterWithKey (\k _ -> AK.toText k `elem` ["rideId", "bookingUpdateRequestId", "validTill", "notifiedAt"]) o)
        other -> other,
      fcmOverlayNotificationJSON = Nothing
    }

sendCancellationRateNudgeOverlay ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  FCM.FCMNotificationType ->
  FCM.FCMOverlayReq ->
  CancellationRateBaseNudgeData ->
  m ()
sendCancellationRateNudgeOverlay mOpCityId person fcmType req entityData = do
  fcmConfig <- findFCMConfigWithFallback mOpCityId person.id
  FCM.notifyPersonWithPriority fcmConfig (Just FCM.HIGH) (clearDeviceToken person.id) notificationData (FCMNotificationRecipient person.id.getId person.deviceToken) EulerHS.Prelude.id
  where
    notificationData =
      FCM.FCMData
        { fcmNotificationType = fcmType,
          fcmShowNotification = FCM.DO_NOT_SHOW,
          fcmEntityType = FCM.Person,
          fcmEntityIds = entityData.driverId,
          fcmEntityData = Just entityData,
          fcmNotificationJSON = FCM.createAndroidNotification notifTitle body fcmType Nothing,
          fcmOverlayNotificationJSON = Just $ FCM.createAndroidOverlayNotification req,
          fcmNotificationId = Nothing
        }
    notifTitle = FCMNotificationTitle $ fromMaybe "Title" req.title
    body = FCMNotificationBody $ fromMaybe "Description" req.description

drunkAndDriveViolationWarningOverlay ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  FCM.FCMOverlayReq ->
  DrunkAndDriveViolationWarningData ->
  m ()
drunkAndDriveViolationWarningOverlay mOpCityId person req entityData = do
  fcmConfig <- findFCMConfigWithFallback mOpCityId person.id
  FCM.notifyPersonWithPriority fcmConfig (Just FCM.HIGH) (clearDeviceToken person.id) notificationData (FCMNotificationRecipient person.id.getId person.deviceToken) EulerHS.Prelude.id
  where
    notificationData =
      FCM.FCMData
        { fcmNotificationType = FCM.DRUNK_AND_DRIVE_VIOLATION_WARNING,
          fcmShowNotification = FCM.SHOW,
          fcmEntityType = FCM.Person,
          fcmEntityIds = entityData.driverId,
          fcmEntityData = Just entityData,
          fcmNotificationJSON = FCM.createAndroidNotification notifTitle body FCM.DRUNK_AND_DRIVE_VIOLATION_WARNING Nothing,
          fcmOverlayNotificationJSON = Just $ FCM.createAndroidOverlayNotification req,
          fcmNotificationId = Nothing
        }
    notifTitle = FCMNotificationTitle $ fromMaybe "Title" req.title
    body = FCMNotificationBody $ fromMaybe "Description" req.description

sendDemandNudgeOverlay ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  FCM.FCMOverlayReq ->
  DemandNudgeEntityData ->
  m ()
sendDemandNudgeOverlay mOpCityId person req entityData = do
  let notifReq =
        Notification.NotificationReq
          { category = Notification.DEMAND_HOTSPOT_NUDGE,
            subCategory = Nothing,
            showNotification = if isJust req.title then Notification.SHOW else Notification.DO_NOT_SHOW,
            messagePriority = Just Notification.HIGH,
            entity = Notification.Entity Notification.Person person.id.getId entityData,
            dynamicParams = EmptyDynamicParam,
            body = fromMaybe "Description" req.description,
            title = fromMaybe "Title" req.title,
            auth = Notification.Auth person.id.getId ((.getFCMRecipientToken) <$> person.deviceToken) Nothing,
            ttl = Nothing,
            sound = Nothing,
            overlayNotificationData = Just $ buildOverlayNotificationData req
          }
  runWithServiceConfigForProviders mOpCityId person.clientId person.clientDevice notifReq EulerHS.Prelude.id (clearDeviceToken person.id)

data UnhygienicVehicleWarningData = UnhygienicVehicleWarningData
  { driverId :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

data VehicleUnsafeWarningData = VehicleUnsafeWarningData
  { driverId :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

unhygienicVehicleWarningNotify ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  UnhygienicVehicleWarningData ->
  m ()
unhygienicVehicleWarningNotify mOpCityId person entityData = do
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey mOpCityId DriverPush_Vehicle_UnhygienicWarning Nothing Nothing (Just $ fromMaybe ENGLISH person.language) Nothing
  whenJust mbMerchantPN $ \merchantPN -> do
    fcmConfig <- findFCMConfigWithFallback mOpCityId person.id
    let notifTitle = FCMNotificationTitle merchantPN.title
        body = FCMNotificationBody merchantPN.body
        notificationData =
          FCM.FCMData
            { fcmNotificationType = FCM.UNHYGIENIC_VEHICLE_WARNING,
              fcmShowNotification = FCM.SHOW,
              fcmEntityType = FCM.Person,
              fcmEntityIds = entityData.driverId,
              fcmEntityData = Just entityData,
              fcmNotificationJSON = FCM.createAndroidNotification notifTitle body FCM.UNHYGIENIC_VEHICLE_WARNING Nothing,
              fcmOverlayNotificationJSON = Nothing,
              fcmNotificationId = Nothing
            }
    FCM.notifyPersonWithPriority fcmConfig (Just FCM.HIGH) (clearDeviceToken person.id) notificationData (FCMNotificationRecipient person.id.getId person.deviceToken) EulerHS.Prelude.id

vehicleUnsafeWarningNotify ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  VehicleUnsafeWarningData ->
  m ()
vehicleUnsafeWarningNotify mOpCityId person entityData = do
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey mOpCityId DriverPush_Vehicle_UnsafeWarning Nothing Nothing (Just $ fromMaybe ENGLISH person.language) Nothing
  whenJust mbMerchantPN $ \merchantPN -> do
    fcmConfig <- findFCMConfigWithFallback mOpCityId person.id
    let notifTitle = FCMNotificationTitle merchantPN.title
        body = FCMNotificationBody merchantPN.body
        notificationData =
          FCM.FCMData
            { fcmNotificationType = FCM.VEHICLE_UNSAFE_WARNING,
              fcmShowNotification = FCM.SHOW,
              fcmEntityType = FCM.Person,
              fcmEntityIds = entityData.driverId,
              fcmEntityData = Just entityData,
              fcmNotificationJSON = FCM.createAndroidNotification notifTitle body FCM.VEHICLE_UNSAFE_WARNING Nothing,
              fcmOverlayNotificationJSON = Nothing,
              fcmNotificationId = Nothing
            }
    FCM.notifyPersonWithPriority fcmConfig (Just FCM.HIGH) (clearDeviceToken person.id) notificationData (FCMNotificationRecipient person.id.getId person.deviceToken) EulerHS.Prelude.id

driverStopDetectionAlert ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Notification.Category ->
  PushContent ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  m ()
driverStopDetectionAlert merchantOpCityId category content driver mbDeviceToken =
  runWithServiceConfigForProviders merchantOpCityId driver.clientId driver.clientDevice notificationData EulerHS.Prelude.id (clearDeviceToken driver.id)
  where
    notificationData =
      Notification.NotificationReq
        { category = category,
          subCategory = Nothing,
          showNotification = Notification.DO_NOT_SHOW,
          messagePriority = Just Notification.HIGH,
          entity = Notification.Entity Notification.Person driver.id.getId EmptyDynamicParam,
          dynamicParams = EmptyDynamicParam,
          title = pushTitle content,
          body = pushBody content,
          auth = Notification.Auth driver.id.getId ((.getFCMRecipientToken) <$> mbDeviceToken) Nothing,
          ttl = Nothing,
          sound = Nothing,
          overlayNotificationData = Nothing
        }

mkOverlayReq :: DTMO.Overlay -> FCM.FCMOverlayReq -- handle mod Title
mkOverlayReq _overlay@DTMO.Overlay {..} =
  FCM.FCMOverlayReq
    { ..
    }

-- new function

findSearchRequestPushTemplate ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe TripCategory ->
  Maybe Language ->
  m DMPN.MerchantPushNotification
findSearchRequestPushTemplate merchantOpCityId tripCategory mbLanguage =
  CPN.findMatchingMerchantPNByKey merchantOpCityId DriverPush_Ride_NewAvailable tripCategory Nothing mbLanguage Nothing >>= fromMaybeM (InternalError "MerchantPushNotification not found for NEW_RIDE_AVAILABLE")

buildSendSearchRequestNotificationData ::
  DMPN.MerchantPushNotification ->
  Seconds ->
  Id Person ->
  Maybe FCM.FCMRecipientToken ->
  SearchRequestForDriverAPIEntity ->
  EmptyDynamicParam ->
  Notification.NotificationReq SearchRequestForDriverAPIEntity EmptyDynamicParam
buildSendSearchRequestNotificationData merchantPN timeDiffFromUtc driverId mbDeviceToken entityData dynamicParam =
  Notification.NotificationReq
    { category = Notification.NEW_RIDE_AVAILABLE,
      subCategory = Nothing,
      showNotification = Notification.SHOW,
      messagePriority = Just Notification.HIGH,
      entity = Notification.Entity Notification.SearchRequest entityData.searchRequestId.getId entityData,
      dynamicParams = dynamicParam,
      body = buildTemplate params merchantPN.body,
      title = buildTemplate params merchantPN.title,
      auth = Notification.Auth driverId.getId ((.getFCMRecipientToken) <$> mbDeviceToken) Nothing,
      ttl = Just entityData.searchRequestValidTill,
      sound = Nothing,
      overlayNotificationData = Nothing
    }
  where
    params =
      [ ("startTime", showLocalTime timeDiffFromUtc entityData.startTime),
        ("distanceToPickup", distanceToText entityData.distanceToPickupWithUnit),
        ("baseFare", show entityData.baseFare),
        ("distance", maybe "unknown" distanceToText entityData.distanceWithUnit)
      ]

-- title = "New ride available for offering"
-- mkBody =
--   cs $
--     EulerHS.Prelude.unwords
--       [ "A new ride for",
--         cs $ showTimeIst entityData.startTime,
--         "is available",
--         distanceToText entityData.distanceToPickupWithUnit,
--         "away from you. Estimated base fare is",
--         show entityData.baseFare <> " INR, estimated distance is", -- FIXME currency
--         maybe "unknown" distanceToText entityData.distanceWithUnit
--       ]

sendSearchRequestToDriverNotification ::
  ( ServiceFlow m r,
    ToJSON SearchRequestForDriverAPIEntity,
    ToJSON EmptyDynamicParam,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Notification.NotificationReq SearchRequestForDriverAPIEntity EmptyDynamicParam ->
  m ()
sendSearchRequestToDriverNotification merchantId merchantOpCityId driverId req = do
  driver <- QPerson.findById driverId
  sendSearchRequestToDriverNotificationWithPerson merchantId merchantOpCityId driverId driver req

-- | Same as 'sendSearchRequestToDriverNotification' for a caller that already loaded the person
-- (the batch fan-out loads all of a batch's drivers in one query).
sendSearchRequestToDriverNotificationWithPerson ::
  ( ServiceFlow m r,
    ToJSON SearchRequestForDriverAPIEntity,
    ToJSON EmptyDynamicParam,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Maybe Person ->
  Notification.NotificationReq SearchRequestForDriverAPIEntity EmptyDynamicParam ->
  m ()
sendSearchRequestToDriverNotificationWithPerson _merchantId merchantOpCityId driverId driver req =
  runWithServiceConfigForProviders merchantOpCityId (driver >>= (.clientId)) (driver >>= (.clientDevice)) req iosModifier (clearDeviceToken driverId)
  where
    iosModifier iosFCMdata = case fromJSON @SearchRequestForDriverAPIEntity iosFCMdata.fcmEntityData of
      Success entity -> iosFCMdata {fcmEntityData = toJSON (modifyEntity entity)}
      Data.Aeson.Error _ -> iosFCMdata
    modifyEntity SearchRequestForDriverAPIEntity {..} = IOSSearchRequestForDriverAPIEntity {..}

data StopReq = StopReq
  { bookingId :: Id Booking,
    stop :: Maybe LocationAPIEntity,
    isEdit :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

notifyStopModification ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  DRide.RideStatus ->
  Person ->
  StopReq ->
  Trip.TripCategory ->
  m ()
notifyStopModification rideStatus person entityData tripCategory = do
  let newCityId = cityFallback person.clientBundleVersion person.merchantOperatingCityId -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  if rideStatus == DRide.NEW
    then do
      fcmConfig <- findFCMConfigWithFallback newCityId person.id
      let (notificationType, notificationKey, fallbackContent) =
            if entityData.isEdit
              then (FCM.EDIT_STOP, DriverPush_Ride_StopEditedBeforeStart, ("Stop Edited", "Customer has edited the stop."))
              else (FCM.ADD_STOP, DriverPush_Ride_StopAddedBeforeStart, ("Stop Added", "Customer has added a new stop."))
      content <- buildMerchantPNContentWithFallback newCityId person.language notificationKey [] fallbackContent
      let title = FCM.FCMNotificationTitle (pushTitle content)
          body = FCM.FCMNotificationBody (pushBody content)
      let notificationData =
            FCM.FCMData
              { fcmNotificationType = notificationType,
                fcmShowNotification = FCM.SHOW,
                fcmEntityType = FCM.Product,
                fcmEntityIds = entityData.bookingId.getId,
                fcmEntityData = Just entityData,
                fcmNotificationJSON = FCM.createAndroidNotification title body notificationType Nothing,
                fcmOverlayNotificationJSON = Nothing,
                fcmNotificationId = Nothing
              }
      FCM.notifyPersonWithPriority fcmConfig (Just FCM.HIGH) (clearDeviceToken person.id) notificationData (FCMNotificationRecipient person.id.getId person.deviceToken) EulerHS.Prelude.id
    else do
      let notificationKey = if entityData.isEdit then DriverPush_Ride_StopEdited else DriverPush_Ride_StopAdded
      dynamicFCMNotifyPerson
        newCityId
        person.id
        person.deviceToken
        (fromMaybe ENGLISH person.language)
        (Just tripCategory)
        (createFCMReq notificationKey entityData.bookingId.getId FCM.Product identity)
        (Just entityData)
        []
        Nothing

-- notifType = if entityData.isEdit then FCM.EDIT_STOP else FCM.ADD_STOP
-- title = FCMNotificationTitle (if entityData.isEdit then "Stop Edited" else "Stop Added")
-- body =
--   FCMNotificationBody $
--     EulerHS.Prelude.unwords
--       [ if entityData.isEdit then "Customer edited stop!" else "Customer added a stop!"
--       ]

notifyOnRideStarted ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  DRide.Ride ->
  DBooking.Booking ->
  m ()
notifyOnRideStarted ride booking = do
  let personId = ride.driverId
      isAirConditioned = fromMaybe False ride.isAirConditioned
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let merchantOperatingCityId = person.merchantOperatingCityId
  merchantOperatingCity <- CQMOC.findById merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOperatingCityId.getId)
  offerAdjective <- fromMaybe (if merchantOperatingCity.language == KANNADA then "sakkath" else "great") <$> CQTranslations.findTextByKey (Just merchantOperatingCityId) (fromMaybe ENGLISH person.language) (PushValue_Word OfferAdjective)
  let notificationKey = if isAirConditioned then DriverPush_Ride_StartedAc else DriverPush_Ride_Started
  mbMerchantPN <- CPN.findMatchingMerchantPNInRideFlowByKey merchantOperatingCityId notificationKey (Just ride.tripCategory) Nothing person.language booking.configInExperimentVersions >>= fromMaybeM (InternalError "MerchantPushNotification not found for notifyOnRideStarted")
  let dynamicParams = [("offerAdjective", offerAdjective)]
  notifyDriverWithProviders merchantOperatingCityId Notification.TRIP_STARTED (pushContentOfRow mbMerchantPN dynamicParams) person person.deviceToken (Just ride.id) EmptyDynamicParam

data WMBTripAssignedData = WMBTripAssignedData
  { tripTransactionId :: Id DTT.TripTransaction,
    routeCode :: Text,
    routeShortname :: Text,
    vehicleNumber :: Text,
    vehicleServiceTierType :: ServiceTierType,
    roundRouteCode :: Maybe Text,
    isFirstBatchTrip :: Bool,
    status :: DTT.TripStatus
  }
  deriving (Generic, Show, FromJSON, ToJSON)

notifyWmbOnRide ::
  ( ServiceFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    ToJSON a,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id Person ->
  Id DMOC.MerchantOperatingCity ->
  DTT.TripStatus ->
  a ->
  m ()
notifyWmbOnRide driverId merchantOperatingCityId status entityData = do
  person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let notify key category fallback = do
        content <- buildMerchantPNContentWithFallback merchantOperatingCityId person.language key [] fallback
        notifyDriverWithProviders merchantOperatingCityId category content person person.deviceToken Nothing entityData
  case status of
    DTT.TRIP_ASSIGNED -> notify DriverPush_BusTrip_Assigned Notification.WMB_TRIP_ASSIGNED ("Ride Assigned", "Ride assigned")
    DTT.COMPLETED -> notify DriverPush_BusTrip_Ended Notification.WMB_TRIP_FINISHED ("Ride Ended", "Your ride has ended")
    DTT.CANCELLED -> notify DriverPush_BusTrip_Cancelled Notification.WMB_TRIP_FINISHED ("Ride Cancelled", "Your ride has been Cancelled") -- TODO :: Change this to WMB_TRIP_CANCELLED
    DTT.IN_PROGRESS -> notify DriverPush_BusTrip_Started Notification.WMB_TRIP_STARTED ("Ride Started", "Your ride has started")
    _ -> pure ()

----------------- we have to remove this once YATRI_PARTNER is migrated to new version ------------------

getNewMerchantOpCityId :: Maybe Version.Version -> Id DMOC.MerchantOperatingCity -> Id DMOC.MerchantOperatingCity
getNewMerchantOpCityId Nothing currentMerchantCityId = currentMerchantCityId
getNewMerchantOpCityId (Just version) currentMerchantCityId = do
  let clientBundleVersion = Version.versionToText version
  let getClientBundleVersion = clientBundleVersion `compare` "1.8.319" ----- 1.8.319 is current client bundle version of the apk in prod
  case getClientBundleVersion of
    GT -> "3a95be1d-9052-4715-8cf5-ea8f68ffc85a" ------------ Namma Yatri HyderaBad city Id as it is common in both
    _ -> currentMerchantCityId

cityFallback :: Maybe Version.Version -> Id DMOC.MerchantOperatingCity -> Id DMOC.MerchantOperatingCity
cityFallback version "2c618bb1-508d-90d6-c8f5-001e9d11c871" = getNewMerchantOpCityId version "2c618bb1-508d-90d6-c8f5-001e9d11c871" ---- PROD Kochi city ID
cityFallback version "1984f6b4-95eb-4683-b6b5-251b1b008566" = getNewMerchantOpCityId version "1984f6b4-95eb-4683-b6b5-251b1b008566" ---- MASTER Kochi city
cityFallback _ currentMerchantCityId = currentMerchantCityId

data NotifReq = NotifReq
  { entityId :: Text,
    title :: Text,
    message :: Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

mkNotifReq :: Text -> PushContent -> NotifReq
mkNotifReq entityId content = NotifReq {entityId, title = pushTitle content, message = pushBody content}

notifyDriverOnEvents ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Maybe FCM.FCMRecipientToken ->
  NotifReq ->
  FCM.FCMNotificationType ->
  m ()
notifyDriverOnEvents merchantOpCityId personId mbDeviceToken entityData notifType = do
  fcmConfig <- findFCMConfigWithFallback merchantOpCityId personId
  FCM.notifyPersonWithPriority fcmConfig (Just FCM.HIGH) (clearDeviceToken personId) notificationData (FCMNotificationRecipient personId.getId mbDeviceToken) EulerHS.Prelude.id
  where
    notificationData =
      FCM.FCMData
        { fcmNotificationType = notifType,
          fcmShowNotification = FCM.SHOW,
          fcmEntityType = FCM.Person,
          fcmEntityIds = entityData.entityId,
          fcmEntityData = (),
          fcmNotificationJSON = FCM.createAndroidNotification title body notifType Nothing,
          fcmOverlayNotificationJSON = Nothing,
          fcmNotificationId = Nothing
        }
    title = FCMNotificationTitle entityData.title
    body =
      FCMNotificationBody $
        EulerHS.Prelude.unwords
          [ entityData.message
          ]

{- Run this to trigger realtime GRPC notifications. `mbTtl` is forwarded to
   notifyWithGRPCProvider; see its docs. -}
data OnboardingChangeEntityData = OnboardingChangeEntityData
  { driverId :: Text,
    driverName :: Text,
    fleetOwnerId :: Maybe Text,
    onboardingAs :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data FleetUnlinkEntityData = FleetUnlinkEntityData
  { driverId :: Maybe Text,
    driverName :: Maybe Text,
    fleetOwnerId :: Maybe Text,
    vehicleNo :: Maybe Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | The title and body of a code-owned key's row, with the dynamic parameters filled in.
buildMerchantPNContent ::
  ( CacheFlow m r,
    EsqDBFlow m r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe Language ->
  DriverPushKey ->
  [(Text, Text)] ->
  m (Maybe PushContent)
buildMerchantPNContent merchantOpCityId mbLanguage key dynamicParams = do
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId key Nothing Nothing (Just $ fromMaybe ENGLISH mbLanguage) Nothing
  case mbMerchantPN of
    Nothing -> do
      logWarning $ "MISSED_FCM - no merchant_push_notification row for key: " <> legacyOrKeyName key
      pure Nothing
    Just merchantPN -> pure $ Just (pushContentOfRow merchantPN dynamicParams)

-- | Like 'buildMerchantPNContent', but a key with no row falls back to the code's own English text,
-- so the push is always sent.
buildMerchantPNContentWithFallback ::
  ( CacheFlow m r,
    EsqDBFlow m r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe Language ->
  DriverPushKey ->
  [(Text, Text)] ->
  (Text, Text) ->
  m PushContent
buildMerchantPNContentWithFallback merchantOpCityId mbLanguage key dynamicParams fallback =
  maybe (uncurry PushContent fallback) (`pushContentOfRow` dynamicParams)
    <$> CPN.findMatchingMerchantPNByKey merchantOpCityId key Nothing Nothing mbLanguage Nothing

notifyDriverOnMerchantPN ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r,
    ToJSON a
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  DriverPushKey ->
  Notification.Category ->
  [(Text, Text)] ->
  a ->
  m ()
notifyDriverOnMerchantPN merchantOpCityId driver key category dynamicParams entityData = do
  mbContent <- buildMerchantPNContent merchantOpCityId driver.language key dynamicParams
  whenJust mbContent $ \content ->
    notifyDriverWithProviders merchantOpCityId category content driver driver.deviceToken Nothing entityData

notifyFleetOwnerOnMerchantPN ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    ToJSON a
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  DriverPushKey ->
  Notification.Category ->
  [(Text, Text)] ->
  a ->
  m ()
notifyFleetOwnerOnMerchantPN merchantOpCityId fleetOwner key category dynamicParams entityData = do
  mbContent <- buildMerchantPNContent merchantOpCityId fleetOwner.language key dynamicParams
  whenJust mbContent $ \content ->
    notifyWithGRPCProvider merchantOpCityId category content fleetOwner.id Nothing entityData

notifyFleetWithGRPCProvider ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    ToJSON a
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Notification.Category ->
  PushContent ->
  Id Person ->
  Maybe UTCTime ->
  a ->
  m ()
notifyFleetWithGRPCProvider merchantOpCityId category content driverId mbTtl entityData = do
  clientId <-
    QFDA.findByDriverId driverId True
      >>= \case
        Just fleetDriverAssociation -> pure (Id fleetDriverAssociation.fleetOwnerId)
        Nothing -> pure driverId
  notifyWithGRPCProvider merchantOpCityId category content clientId mbTtl entityData

{- Run this to trigger realtime GRPC notifications.
   `mbTtl` controls the GRPC NotificationReq.ttl (Maybe UTCTime); pass Nothing to
   preserve historical "no expiry advertised" behaviour. Pass Just <wall-clock>
   to tell the receiver to drop the notification after that instant — used for
   pickup-zone-request banners whose UI lifetime is gate-configured. -}
notifyWithGRPCProvider ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    ToJSON a
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Notification.Category ->
  PushContent ->
  Id Person ->
  Maybe UTCTime ->
  a ->
  m ()
notifyWithGRPCProvider merchantOpCityId category content clientId mbTtl entityData = do
  merchantNotificationServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DMSC.NotificationService Notification.GRPC)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "Notification" "GRPC")
  case merchantNotificationServiceConfig.serviceConfig of
    DMSC.NotificationServiceConfig (Notification.GRPCConfig cfg) -> do
      notificationId <- generateGUID
      GRPC.notifyPerson cfg notificationData notificationId
    _ -> throwError $ InternalError "Unknow Service Config"
  where
    notificationData =
      Notification.NotificationReq
        { category = category,
          subCategory = Nothing,
          showNotification = Notification.SHOW,
          messagePriority = Just Notification.HIGH,
          entity = Notification.Entity Notification.Merchant merchantOpCityId.getId entityData,
          dynamicParams = EmptyDynamicParam,
          body = pushBody content,
          title = pushTitle content,
          auth = Notification.Auth clientId.getId Nothing Nothing,
          ttl = mbTtl,
          sound = Nothing,
          overlayNotificationData = Nothing
        }

extractNotificationSoundIfMatches :: FCM.FCMConfig -> Notification.Category -> Maybe Text
extractNotificationSoundIfMatches fcmCfg category = do
  fcmNotifObj <- FCM.fcmNotificationObj fcmCfg
  let notifType = FCMInterface.interfaceCategoryToFCMNotificationType category
  M.lookup notifType fcmNotifObj

{- Run with service Providers can be used to trigger Critical Notifications over multiple channels FCM & GRPC -}
runWithServiceConfigForProviders ::
  ( ServiceFlow m r,
    ToJSON a,
    ToJSON b,
    ToJSON c,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe Text ->
  Maybe Version.Device ->
  Notification.NotificationReq a b ->
  (FCMData Value -> FCMData c) ->
  m () ->
  m ()
runWithServiceConfigForProviders merchantOpCityId clientId clientDevice req iosModifier clearToken = do
  mbClientConfig <- QMCC.findByPackageOSAndService ClientFCMService (clientDevice <&> (.deviceType)) (fromMaybe "" clientId)
  let notificationSound :: Maybe Text
      notificationSound = do
        clientConfig <- mbClientConfig
        let (DMCC.ClientFCMServiceConfig fcmCfg) = clientConfig.clientServiceConfig
        extractNotificationSoundIfMatches fcmCfg req.category
  let reqWithSound = req {Notification.sound = notificationSound <|> req.sound}
      ent = reqWithSound.entity
      reqValue = reqWithSound {Notification.entity = Notification.Entity ent.entityType ent.entityIds (toJSON ent.entityData)}
  Notification.notifyPersonWithAllProviders (handler mbClientConfig) reqValue Nothing clearToken
  where
    handler mbClientConfig = Notification.NotficationServiceHandler {..}
      where
        getNotificationServiceList = do
          merchantServiceUsageConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
          let sendSearchReqNotificationList = merchantServiceUsageConfig.sendSearchRequestToDriver
          when (null sendSearchReqNotificationList) $ throwError $ InternalError ("No notification service provider configured for the merchant Op city : " <> merchantOpCityId.getId)
          pure sendSearchReqNotificationList

        getServiceConfig FCM =
          case mbClientConfig of
            Just clientConfig -> let (DMCC.ClientFCMServiceConfig fcmCfg) = clientConfig.clientServiceConfig in pure $ Notification.FCMConfig fcmCfg
            Nothing -> do
              merchantNotificationServiceConfig <-
                getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DMSC.NotificationService FCM)}) Nothing
                  >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "Notification" (show FCM))
              case merchantNotificationServiceConfig.serviceConfig of
                DMSC.NotificationServiceConfig nsc -> pure nsc
                _ -> throwError $ InternalError "Unknow Service Config"
        getServiceConfig service = do
          merchantNotificationServiceConfig <-
            getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DMSC.NotificationService service)}) Nothing
              >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "Notification" (show service))
          case merchantNotificationServiceConfig.serviceConfig of
            DMSC.NotificationServiceConfig nsc -> pure nsc
            _ -> throwError $ InternalError "Unknow Service Config"

data CoinsNotificationData = CoinsNotificationData
  { coins :: Int,
    event :: DCT.DriverCoinsFunctionType
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

sendCoinsNotification ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  PushContent ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  CoinsNotificationData ->
  m ()
sendCoinsNotification merchantOpCityId content driver mbToken entityData = do
  let newCityId = cityFallback driver.clientBundleVersion merchantOpCityId -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  fcmConfig <- findFCMConfigWithFallback newCityId driver.id
  FCM.notifyPersonWithPriority fcmConfig Nothing (clearDeviceToken driver.id) notificationData (FCMNotificationRecipient driver.id.getId mbToken) EulerHS.Prelude.id
  where
    notificationData =
      FCM.FCMData
        { fcmNotificationType = FCM.COINS_SUCCESS,
          fcmShowNotification = FCM.SHOW,
          fcmEntityType = FCM.Person,
          fcmEntityIds = getId driver.id,
          fcmEntityData = entityData,
          fcmNotificationJSON = FCM.createAndroidNotification title body FCM.COINS_SUCCESS Nothing,
          fcmOverlayNotificationJSON = Nothing,
          fcmNotificationId = Nothing
        }
    title = FCM.FCMNotificationTitle (pushTitle content)
    body =
      FCMNotificationBody (pushBody content)

requestRejectionNotification ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  PushContent ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  DAR.DashboardAlert ->
  m ()
requestRejectionNotification merchantOpCityId content driver mbToken entityData = do
  let newCityId = cityFallback driver.clientBundleVersion merchantOpCityId -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  fcmConfig <- findFCMConfigWithFallback newCityId driver.id
  FCM.notifyPersonWithPriority fcmConfig Nothing (clearDeviceToken driver.id) notificationData (FCMNotificationRecipient driver.id.getId mbToken) EulerHS.Prelude.id
  where
    notificationData =
      FCM.FCMData
        { fcmNotificationType = FCM.DRIVER_REQUEST_REJECTED,
          fcmShowNotification = FCM.SHOW,
          fcmEntityType = FCM.Person,
          fcmEntityIds = getId driver.id,
          fcmEntityData = entityData,
          fcmNotificationJSON = FCM.createAndroidNotification title body FCM.DRIVER_REQUEST_REJECTED Nothing,
          fcmOverlayNotificationJSON = Nothing,
          fcmNotificationId = Nothing
        }
    title = FCM.FCMNotificationTitle (pushTitle content)
    body =
      FCMNotificationBody (pushBody content)

-- This function is to be removed after next apk deployment
sendCoinsNotificationV3 ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  PushContent ->
  Person ->
  Maybe FCM.FCMRecipientToken ->
  CoinsNotificationData ->
  MetroRideType ->
  m ()
sendCoinsNotificationV3 merchantOpCityId content driver mbToken entityData metroRideType = do
  logDebug $ "We are in metro notification"
  let newCityId = cityFallback driver.clientBundleVersion merchantOpCityId -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  fcmConfig <- findFCMConfigWithFallback newCityId driver.id
  FCM.notifyPersonWithPriority fcmConfig Nothing (clearDeviceToken driver.id) notificationData (FCMNotificationRecipient driver.id.getId mbToken) EulerHS.Prelude.id
  where
    fcmNotificationType = case metroRideType of
      ToMetro -> FCM.TO_METRO_COINS
      FromMetro -> FCM.FROM_METRO_COINS
      _ -> COINS_SUCCESS
    notificationData =
      FCM.FCMData
        { fcmNotificationType = fcmNotificationType,
          fcmShowNotification = FCM.SHOW,
          fcmEntityType = FCM.Person,
          fcmEntityIds = getId driver.id,
          fcmEntityData = entityData,
          fcmNotificationJSON = FCM.createAndroidNotification title body fcmNotificationType Nothing,
          fcmOverlayNotificationJSON = Nothing,
          fcmNotificationId = Nothing
        }
    title = FCM.FCMNotificationTitle (pushTitle content)
    body =
      FCMNotificationBody (pushBody content)

sendDriverEKDLiveFCM ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  Maybe FCM.FCMRecipientToken ->
  Language ->
  CallFeedbackFCM.CallFeedbackEntity ->
  m ()
sendDriverEKDLiveFCM merchantOpCityId driverId mbDeviceToken language entityData = do
  logDebug $ "We are in EKD live call feedback"
  let fcmReq = createFCMReq DriverPush_Ride_EkdLiveCallFeedback driverId.getId FCM.Person (\r -> r {showType = FCM.DO_NOT_SHOW})
  dynamicFCMNotifyPerson
    merchantOpCityId
    driverId
    mbDeviceToken
    language
    Nothing
    fcmReq
    (pure entityData)
    []
    Nothing

notifyEditDestination ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  m ()
notifyEditDestination merchantOpCityId driver = do
  logDebug $ "We are in edit destination when driver accepted edited location"
  notifyEditAccepted merchantOpCityId driver DriverPush_Ride_EditDestinationAccepted ("Edit Destination", "Driver accepted edited destination.")

-- | Same push as an accepted destination edit (DRIVER_ACCEPTED_EDITED_LOCATION, so every app version handles it),
-- with the stop-change wording.
notifyStopsChangeAccepted ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  m ()
notifyStopsChangeAccepted merchantOpCityId driver =
  notifyEditAccepted merchantOpCityId driver DriverPush_Ride_StopsChangeAccepted ("Stops Updated", "You accepted the customer's stop change.")

notifyEditAccepted ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  DriverPushKey ->
  (Text, Text) ->
  m ()
notifyEditAccepted merchantOpCityId driver pushKey fallbackContent = do
  fcmConfig <- findFCMConfigWithFallback merchantOpCityId driver.id
  content <- buildMerchantPNContentWithFallback merchantOpCityId driver.language pushKey [] fallbackContent
  let notificationData =
        FCM.FCMData
          { fcmNotificationType = FCM.DRIVER_ACCEPTED_EDITED_LOCATION,
            fcmShowNotification = FCM.SHOW,
            fcmEntityType = FCM.Person,
            fcmEntityIds = getId driver.id,
            fcmEntityData = (),
            fcmNotificationJSON = FCM.createAndroidNotification (FCM.FCMNotificationTitle (pushTitle content)) (FCMNotificationBody (pushBody content)) FCM.DRIVER_ACCEPTED_EDITED_LOCATION Nothing,
            fcmOverlayNotificationJSON = Nothing,
            fcmNotificationId = Nothing
          }
  FCM.notifyPersonWithPriority fcmConfig (Just FCM.HIGH) (clearDeviceToken driver.id) notificationData (FCMNotificationRecipient driver.id.getId driver.deviceToken) EulerHS.Prelude.id

data PickupInstructionEntityData = PickupInstructionEntityData
  { instruction :: Maybe Text,
    audioUrl :: Maybe Text,
    customerName :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, Show)

sendPickupInstructionNotification ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  PickupInstructionEntityData ->
  m ()
sendPickupInstructionNotification merchantOpCityId driver entityData = do
  let newCityId = cityFallback driver.clientBundleVersion merchantOpCityId -- TODO: Remove this fallback once YATRI_PARTNER_APP is updated To Newer Version
  fcmConfig <- findFCMConfigWithFallback newCityId driver.id
  -- The customer's own instruction is the body when there is one; the row only words the title and the default body.
  content <- buildMerchantPNContentWithFallback newCityId driver.language DriverPush_Ride_PickupInstructions [] ("Pickup Instructions", "You have received pickup instructions")
  -- Build notification data
  let notificationData =
        FCM.FCMData
          { fcmNotificationType = FCM.PICKUP_INSTRUCTIONS,
            fcmShowNotification = FCM.SHOW,
            fcmEntityType = FCM.Person,
            fcmEntityIds = getId driver.id,
            fcmEntityData = entityData,
            fcmNotificationJSON = FCM.createAndroidNotification title body FCM.PICKUP_INSTRUCTIONS Nothing,
            fcmOverlayNotificationJSON = Nothing,
            fcmNotificationId = Nothing
          }
      title = FCM.FCMNotificationTitle (pushTitle content)
      body = FCMNotificationBody $ fromMaybe (pushBody content) entityData.instruction
  logInfo $ "PickupInstructionNotification: Notification data: " <> show notificationData
  -- Send notification
  FCM.notifyPersonWithPriority fcmConfig (Just FCM.HIGH) (clearDeviceToken driver.id) notificationData (FCMNotificationRecipient driver.id.getId driver.deviceToken) EulerHS.Prelude.id

-- | System-originated in-ride chat message (pickup-stall nudges etc.): the driver app
-- renders it as a "System" bubble in the ride chat thread and auto-plays audioUrl,
-- falling back to on-device TTS of the body. Copy and audio resolve per city + driver
-- language from merchant_push_notification (with ENGLISH fallback), so the same key
-- speaks every configured language. Reuses the FCM_CHAT_MESSAGE notification type —
-- the app tells this apart from the legacy call-failure nudge (which shares the type)
-- by the presence of the structured entity payload.
data SystemChatMessageEntityData = SystemChatMessageEntityData
  { messageKey :: Text,
    message :: Text,
    audioUrl :: Maybe Text,
    rideId :: Text,
    -- quick replies offered under the system bubble (and on the background chat
    -- overlay): suggestion keys or plain text, capped at 3; empty = show none
    chatSuggestions :: [Text]
  }
  deriving (Generic, ToJSON, FromJSON, Show)

maxSystemChatSuggestions :: Int
maxSystemChatSuggestions = 3

sendSystemChatMessage ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  PushName ->
  Id DRide.Ride ->
  [Text] ->
  m ()
sendSystemChatMessage merchantOpCityId driver pushName rideId chatSuggestions' = do
  let messageKey = pushNameText pushName
  mbMerchantPN <- CPN.findMatchingMerchantPN merchantOpCityId pushName Nothing Nothing (Just $ fromMaybe ENGLISH driver.language) Nothing
  case mbMerchantPN of
    Nothing -> logWarning $ "No merchant_push_notification row found for system chat message key: " <> messageKey
    Just merchantPN -> do
      fcmConfig <- findFCMConfigWithFallback merchantOpCityId driver.id
      let entityData =
            SystemChatMessageEntityData
              { messageKey = messageKey,
                message = merchantPN.body,
                audioUrl = merchantPN.audioUrl,
                rideId = rideId.getId,
                chatSuggestions = take maxSystemChatSuggestions chatSuggestions'
              }
          title = FCM.FCMNotificationTitle merchantPN.title
          body = FCMNotificationBody merchantPN.body
          notificationData =
            FCM.FCMData
              { fcmNotificationType = FCM.FCM_CHAT_MESSAGE,
                fcmShowNotification = FCM.SHOW,
                fcmEntityType = FCM.Person,
                fcmEntityIds = getId driver.id,
                fcmEntityData = entityData,
                fcmNotificationJSON = FCM.createAndroidNotification title body FCM.FCM_CHAT_MESSAGE Nothing,
                fcmOverlayNotificationJSON = Nothing,
                fcmNotificationId = Nothing
              }
      FCM.notifyPersonWithPriority fcmConfig (Just FCM.HIGH) (clearDeviceToken driver.id) notificationData (FCMNotificationRecipient driver.id.getId driver.deviceToken) EulerHS.Prelude.id

data PickupZoneRequestEntityData = PickupZoneRequestEntityData
  { requestId :: Text,
    gateName :: Text,
    gateAddress :: Maybe Text,
    specialLocationName :: Text,
    specialLocationId :: Text,
    gateId :: Text,
    vehicleType :: Text,
    validTill :: UTCTime,
    notificationDuration :: Int,
    notificationValidTill :: UTCTime,
    requestType :: Text,
    perKmFare :: Maybe HighPrecMoney,
    isDemandHigh :: Bool,
    demandCount :: Int
  }
  deriving (Generic, ToJSON, FromJSON, Show)

notifyPickupZoneRequest ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  PickupZoneRequestEntityData ->
  m ()
notifyPickupZoneRequest merchantOpCityId driverId entityData = do
  driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let lang = fromMaybe ENGLISH driver.language
      templateParams = [("gateName", entityData.gateName), ("specialLocationName", entityData.specialLocationName)]
  dynamicFCMNotifyPerson
    merchantOpCityId
    driverId
    driver.deviceToken
    lang
    Nothing
    (createFCMReq DriverPush_PickupZone_Request entityData.requestId FCM.Person identity)
    (Just entityData)
    templateParams
    Nothing
  -- GRPC backstop: fire alongside FCM so the driver UI can de-dupe by requestId on FCFS.
  -- Isolated via try so a missing/misconfigured GRPC service config never drops the FCM.
  grpcResult <-
    try @_ @SomeException $ do
      content <- buildMerchantPNContentWithFallback merchantOpCityId driver.language DriverPush_PickupZone_RequestToast templateParams ("PICKUP_ZONE_REQUEST", "Move to " <> entityData.gateName <> " at " <> entityData.specialLocationName)
      notifyWithGRPCProvider
        merchantOpCityId
        Notification.PICKUP_ZONE_REQUEST
        content
        driverId
        (Just entityData.notificationValidTill)
        entityData
  case grpcResult of
    Left e -> logWarning $ "GRPC pickup zone notification failed for driver " <> driverId.getId <> ": " <> show e
    Right _ -> pure ()

notifyPickupNoShow ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Id Person ->
  PickupZoneRequestEntityData ->
  m ()
notifyPickupNoShow merchantOpCityId driverId entityData = do
  driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let lang = fromMaybe ENGLISH driver.language
      templateParams = [("gateName", entityData.gateName), ("specialLocationName", entityData.specialLocationName)]
  dynamicFCMNotifyPerson
    merchantOpCityId
    driverId
    driver.deviceToken
    lang
    Nothing
    (createFCMReq DriverPush_PickupZone_NoShow entityData.requestId FCM.Person identity)
    (Just entityData)
    templateParams
    Nothing
  -- Same convention as notifyPickupZoneRequest — bound the no-show toast lifetime.
  grpcResult <-
    try @_ @SomeException $ do
      content <- buildMerchantPNContentWithFallback merchantOpCityId driver.language DriverPush_PickupZone_NoShowToast templateParams ("PICKUP_ZONE_NO_SHOW", "No show to" <> entityData.gateName <> " at " <> entityData.specialLocationName)
      notifyWithGRPCProvider
        merchantOpCityId
        Notification.PICKUP_ZONE_NO_SHOW
        content
        driverId
        (Just entityData.notificationValidTill)
        entityData
  case grpcResult of
    Left e -> logWarning $ "GRPC pickup zone no-show notification failed for driver " <> driverId.getId <> ": " <> show e
    Right _ -> pure ()

notifyTicketCreated ::
  ( ServiceFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Hedis.HedisFlow m r,
    Hedis.HedisLTSFlowEnv r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Person ->
  Text ->
  m ()
notifyTicketCreated merchantOpCityId driver category = do
  let notifKey = "TICKET_CREATED_" <> T.intercalate "_" (T.words (T.toUpper category))
  mbMerchantPN <- CPN.findMatchingMerchantPN merchantOpCityId (untypedPushName notifKey) Nothing Nothing (Just $ fromMaybe ENGLISH driver.language) Nothing
  when (isNothing mbMerchantPN) $ logError $ "MISSED_FCM - " <> notifKey
  whenJust mbMerchantPN $ \merchantPN -> do
    notifyDriverWithProviders merchantOpCityId Notification.DRIVER_NOTIFY (prebuiltPushContent merchantPN.title merchantPN.body) driver driver.deviceToken Nothing EmptyDynamicParam
