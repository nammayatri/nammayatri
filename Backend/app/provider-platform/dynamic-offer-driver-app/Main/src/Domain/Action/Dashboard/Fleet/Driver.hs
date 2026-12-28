{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Fleet.Driver
  ( getDriverFleetAccessList,
    getDriverFleetOwnerList,
    postDriverFleetAccessSelect,
    postDriverFleetV2AccessSelect,
    postDriverFleetAddVehicle,
    postDriverFleetAddRCWithoutDriver,
    getDriverFleetGetAllVehicle,
    getDriverFleetGetAllVehicleForFleets,
    getDriverFleetGetAllDriver,
    getDriverFleetGetAllDriverForFleets,
    getDriverFleetDriverAssociationForFleets,
    getDriverFleetVehicleAssociationForFleets,
    postDriverFleetUnlink,
    postDriverFleetCashRideUpdate,
    getDriverFleetConfig,
    postDriverFleetConfigUpdate,
    getDriverFleetDriverAutoAssign,
    postDriverFleetDriverAutoAssign,
    postDriverFleetRemoveVehicle,
    postDriverFleetRemoveDriver,
    getDriverFleetTotalEarning,
    getDriverFleetVehicleEarning,
    getDriverFleetDriverEarning,
    getDriverFleetBookings,
    getDriverFleetBookingsForFleets,
    getDriverFleetAssignments,
    getDriverFleetAssignmentsForFleets,
    getDriverFleetDriverVehicleAssociation,
    getDriverFleetDriverAssociation,
    getDriverFleetVehicleAssociation,
    getDriverFleetDriverListStats,
    postDriverFleetVehicleDriverRcStatus,
    postDriverFleetVehicleEdit,
    postDriverUpdateFleetOwnerInfo,
    getDriverFleetOwnerInfo,
    postDriverFleetSendJoiningOtp,
    postDriverFleetVerifyJoiningOtp,
    postDriverFleetLinkRCWithDriver,
    getDriverFleetGetDriverRequests,
    getDriverFleetGetDriverRequestsForFleets,
    postDriverFleetRespondDriverRequest,
    postDriverFleetAddVehicles,
    postDriverDashboardFleetWmbTripEnd,
    postDriverFleetAddDrivers,
    getDriverFleetGetAllBadge,
    getDriverFleetGetAllBadgeResolving,
    getDriverFleetRoutes,
    getDriverFleetPossibleRoutes,
    postDriverFleetTripPlanner,
    getDriverFleetTripTransactions,
    getDriverFleetTripTransactionsResolving,
    postDriverFleetAddDriverBusRouteMapping,
    postDriverDashboardFleetTrackDriver,
    castDriverStatus,
    getDriverFleetWmbRouteDetails,
    postDriverFleetGetNearbyDrivers,
    getDriverDashboardInternalHelperGetFleetOwnerId,
    getDriverDashboardInternalHelperGetFleetOwnerIds,
    getDriverFleetStatus,
    postDriverFleetV2AccessMultiOwnerIdSelect,
    validateOperatorToFleetAssoc,
    validateRequestorRoleAndGetEntityId,
    getDriverFleetOperatorInfo,
    checkRCAssociationForFleet,
    postDriverFleetLocationList,
    postDriverFleetGetDriverDetails,
    getDriverFleetDriverDetails,
    postDriverFleetGetNearbyDriversV2,
    getDriverFleetDashboardAnalyticsAllTime,
    getDriverFleetDashboardAnalytics,
    getDriverDashboardFleetTripWaypoints,
    postDriverDashboardFleetEstimateRoute,
    postDriverFleetTripTransactionsV2,
    postDriverFleetTripTransactionsV2Resolving,
    postDriverFleetApproveDriver,
    postDriverFleetOnboardingLinkConsent,
    postDriverFleetDriverUpdate,
    postDriverFleetDriverChangeFleetOwner,
    postDriverFleetVehicleChangeFleetOwner,
    getDriverFleetVehicleListStats,
    getDriverFleetDriverOnboardedDriversAndUnlinkedVehicles,
    getDriverFleetScheduledBookingList,
    postDriverFleetScheduledBookingAssign,
    postDriverFleetScheduledBookingCancel,
    postDriverFleetScheduledBookingReassign,
    postDriverFleetDashboardAnalyticsCache,
    postDriverAddRidePayoutAccountNumber,
    getDriverFleetStatusSummary,
    getDriverFleetStatusSummaryForFleets,
    getDriverVehicleInfo,
    getDriverVehicleInfoInCity,
  )
where

import qualified "this" API.Types.ProviderPlatform.Fleet.Driver as AddVehicleReq (AddVehicleReq (..))
import qualified "this" API.Types.ProviderPlatform.Fleet.Driver as Common
import qualified "this" API.Types.ProviderPlatform.Fleet.Driver as FleetDriverEarningsStatsRes (FleetDriverEarningsStatsRes (..))
import qualified "this" API.Types.ProviderPlatform.Fleet.Driver as FleetDriverMetricsStatsRes (FleetDriverMetricsStatsRes (..))
import qualified API.Types.ProviderPlatform.Fleet.Endpoints.RegistrationV2 as RegV2
import qualified "this" API.Types.ProviderPlatform.Management.DriverRegistration as Common hiding (AddDriversResp, ProcessedDriverInfo)
import "this" API.Types.ProviderPlatform.Management.Ride (CancellationReasonCode (..))
import qualified API.Types.UI.DriverOnboardingV2 as DOVT
import qualified API.Types.UI.FleetOwnerList as FleetOwnerListAPI
import qualified API.Types.UI.WMB as Fields
import qualified Beckn.Types.Core.Taxi.Common.PaymentInstrument as BecknPI
import qualified "lib-dashboard" Dashboard.Common as DC
import qualified "lib-dashboard" Dashboard.Common as DCommonRole (Role (..))
import qualified "lib-dashboard" Dashboard.Common.Driver
import qualified DashboardAlert.Domain.Types.DashboardAlert as DTR
import qualified DashboardAlert.Storage.Queries.DashboardAlert as QAR
import Data.Char (isDigit)
import Data.Coerce (coerce)
import Data.Csv
import qualified Data.HashMap.Strict as HM
import Data.List (groupBy, nub, sortOn, zip4)
import Data.List.NonEmpty (fromList, toList)
import qualified Data.List.NonEmpty as NE
import Data.List.Split (chunksOf)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.String.Conversions (cs)
import qualified Data.Text as T
import Data.Time hiding (getCurrentTime)
import qualified Domain.Action.Dashboard.Common as DCommon
import Domain.Action.Dashboard.Common.BulkUpload (DriverDetails (..), castCommonOnboardingAsToDomain, checkAndUpdateAddDriverLimit, convertToAddVehicleReq, fetchOrCreatePerson, processDriverRows, readDriversCsv, readVehiclesCsv, rowErrorMessage, validateDriverName)
import qualified Domain.Action.Dashboard.Fleet.Access as FleetAccess
import qualified Domain.Action.Dashboard.Fleet.RegistrationV2 as DRegV2
import qualified Domain.Action.Dashboard.Management.Driver as DDriver
import qualified Domain.Action.Dashboard.Management.DriverRegistration as DRegistration
import qualified Domain.Action.Dashboard.Management.Vehicle as DVehicle
import qualified Domain.Action.Dashboard.RideBooking.DriverRegistration as DRBReg
import qualified Domain.Action.Internal.DriverMode as DDriverMode
import qualified Domain.Action.UI.Driver as UIDriver
import Domain.Action.UI.DriverOnboarding.Image (createBulkRcPlaceholderImage)
import qualified Domain.Action.UI.DriverOnboarding.Referral as DOR
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as DomainRC
import qualified Domain.Action.UI.FleetOwnerList as FleetOwnerList
import qualified Domain.Action.UI.Registration as DReg
import qualified Domain.Action.UI.Ride.CancelRide as RideCancel
import qualified Domain.Action.UI.Ride.CancelRide.Internal as RideCancelInternal
import qualified Domain.Action.UI.WMB as DWMB
import qualified Domain.Types as DTC
import qualified Domain.Types.AadhaarCard as Fields
import qualified Domain.Types.Alert as DTA
import Domain.Types.Alert.AlertRequestStatus
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.CancellationReason as DCReason
import qualified Domain.Types.Common as DrInfo
import qualified Domain.Types.DocumentVerificationConfig as DDoc
import qualified Domain.Types.DriverBankAccount as Fields
import qualified Domain.Types.DriverFlowStatus as DDF
import qualified Domain.Types.DriverGstin as Fields
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverLicense as Fields
import qualified Domain.Types.DriverLocation as DDL
import qualified Domain.Types.DriverOperatorAssociation as Fields
import qualified Domain.Types.DriverPanCard as DPanCard
import qualified Domain.Types.DriverPreferenceLock as DPL
import Domain.Types.DriverRCAssociation
import qualified Domain.Types.DriverReferral as Fields
import qualified Domain.Types.DriverRidePayoutBankAccount as DRPB
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.FareParameters as DFareParams
import qualified Domain.Types.FleetBadge as DFB
import qualified Domain.Types.FleetBadgeAssociation as Fields
import qualified Domain.Types.FleetBadgeType as DFBT
import qualified Domain.Types.FleetBookingAssignments as Fields
import Domain.Types.FleetBookingInformation ()
import qualified Domain.Types.FleetBookingInformation as Fields
import qualified Domain.Types.FleetConfig as DFC
import Domain.Types.FleetDriverAssociation
import qualified Domain.Types.FleetDriverAssociation as DFDA
import qualified Domain.Types.FleetMemberAssociation as Fields
import qualified Domain.Types.FleetOperatorAssociation as Fields
import qualified Domain.Types.FleetOperatorStats as Fields
import Domain.Types.FleetOwnerInformation as FOI
import qualified Domain.Types.FleetOwnerInformation as DFOI
import qualified Domain.Types.FleetOwnership as DFO
import Domain.Types.FleetPoolingPriority (FleetPoolingPriority (..), isSupportedPoolingPriorityArea)
import qualified Domain.Types.FleetRCAssociation as Fields
import qualified Domain.Types.FleetRouteAssociation as Fields
import qualified Domain.Types.FleetScopeMode as DFSM
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.Location as DLoc
import Domain.Types.Lockable (ownValue)
import qualified Domain.Types.Merchant as DM
import qualified "lib-dashboard" Domain.Types.Merchant as DDashMerchantFields
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPushNotification as Fields
import qualified Domain.Types.OperationHubRequests as DOHR
import qualified Domain.Types.Person as DP
import qualified "lib-dashboard" Domain.Types.PersonRoleAssignment as DPRA
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.Ride as TR
import qualified Domain.Types.Route as DRoute
import qualified Domain.Types.RouteTripStopMapping as Fields
import Domain.Types.TranslationKey (translatedTextToText)
import Domain.Types.TranslationKeys (DriverPushKey (..))
import qualified Domain.Types.TransporterConfig as DTCConfig
import qualified Domain.Types.TripAlertRequest as Fields
import Domain.Types.TripTransaction
import qualified Domain.Types.TripTransaction as DTT
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleRegistrationCertificate as DVRC
import qualified Domain.Types.VehicleRouteMapping as DVRM
import qualified Domain.Types.VehicleServiceTier as DVST
import qualified Domain.Types.VehicleVariant as DV
import Environment
import EulerHS.Prelude (whenNothing_, (<|>))
import Kernel.Beam.Functions as B
import Kernel.External.Maps.HasCoordinates
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude hiding (toList)
import Kernel.Sms.Config
import qualified Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess
import Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Types.Predicate
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Kernel.Utils.Validation
import Lib.ConfigPilot.Interface.Getter (invalidateConfigInMem)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance.Domain.Types.Account (CounterpartyType (..))
import qualified Lib.Finance.Domain.Types.Account as FinanceAccount
import qualified Lib.Finance.Storage.Queries.Account as QFinanceAccount
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.AcUpgrade as SAcUpgrade
import SharedLogic.Analytics as Analytics
import SharedLogic.AnalyticsExtra as AnalyticsExtra
import qualified SharedLogic.Booking as SBooking
import qualified SharedLogic.DriverFleetOperatorAssociation as SA
import qualified SharedLogic.DriverFlowStatus as SDF
import qualified SharedLogic.DriverIdentityInfo as DIInfo
import SharedLogic.DriverOnboarding
import qualified SharedLogic.DriverOnboarding.Common as SOnbCommon
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import SharedLogic.DriverOnboarding.DocumentProtection (dropImagesProcessingAccess)
import qualified SharedLogic.DriverOnboarding.OnboardingComms as SOnboardingComms
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Flow as OF
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import qualified SharedLogic.DriverOnboarding.VehicleDocs as SVehicleDocs
import SharedLogic.DriverOnboardingDocumentVersion (saveRCVersionMetadata)
import qualified SharedLogic.DriverPreferenceLocks as DPLocks
import qualified SharedLogic.DriverPreferencePolicy as DPP
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified SharedLogic.Finance.Wallet as FWallet
import SharedLogic.Fleet (getFleetOwnerId, getFleetOwnerIds, getFleetOwnersInfoMerchantBased)
import qualified SharedLogic.Fleet as Fields
import qualified SharedLogic.Fleet as SFleetTypes
import qualified SharedLogic.FleetDriverSettings as FDS
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified SharedLogic.MobileNumberValidation as MobileValidation
import SharedLogic.Payout.Bulk.Eligibility (mkBankVerificationStatus)
import qualified SharedLogic.SocialLogin as SSL
import qualified SharedLogic.VehicleServiceTier as SVST
import qualified SharedLogic.WMB as WMB
import Storage.Beam.DashboardAlert ()
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.FleetBadgeAssociation as CFBA
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import qualified Storage.CachedQueries.Route as CQRoute
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import qualified Storage.Clickhouse.DriverEdaKafka as CHDriverEda
import qualified Storage.Clickhouse.DriverInformation as CHDriverInfo
import qualified Storage.Clickhouse.DriverOperatorAssociation as CDOA
import qualified Storage.Clickhouse.FleetDriverAssociation as CFDA
import qualified Storage.Clickhouse.FleetOperatorDailyStats as CFODS
import qualified Storage.Clickhouse.FleetOwnerInformation as CHFOI
import qualified Storage.Clickhouse.FleetRcDailyStats as CFRDSExtra
import qualified Storage.Clickhouse.Person as CHPerson
import qualified Storage.Clickhouse.Ride as CQRide
import Storage.Clickhouse.RideDetails (findIdsByFleetOwner)
import qualified Storage.Clickhouse.VehicleRegistrationCertificate as CHVRC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.AadhaarCard as QAadhaarCard
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverBankAccount as QDBA
import qualified Storage.Queries.DriverGstinExtra as QDGExtra
import qualified Storage.Queries.DriverIdentityInfo as QDII
import qualified Storage.Queries.DriverInformation as QDriverInfo
import qualified Storage.Queries.DriverLicense as QDriverLicense
import qualified Storage.Queries.DriverOperatorAssociation as DOV
import qualified Storage.Queries.DriverOperatorAssociationExtra as QDOAExtra
import qualified Storage.Queries.DriverPanCard as QPanCard
import qualified Storage.Queries.DriverPreferenceLock as QDPL
import qualified Storage.Queries.DriverRCAssociation as DAQuery
import qualified Storage.Queries.DriverRCAssociation as QRCAssociation
import qualified Storage.Queries.DriverRCAssociationExtra as DRCAE
import qualified Storage.Queries.DriverReferral as QDR
import qualified Storage.Queries.DriverRidePayoutBankAccount as QDRPB
import qualified Storage.Queries.FleetBadge as QFB
import qualified Storage.Queries.FleetBadgeAssociation as QFBA
import qualified Storage.Queries.FleetBookingAssignments as QFBA
import qualified Storage.Queries.FleetBookingInformation as QFBI
import qualified Storage.Queries.FleetConfig as QFC
import qualified Storage.Queries.FleetDriverAssociation as FDV
import qualified Storage.Queries.FleetDriverAssociation as QFDV
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDAExtra
import qualified Storage.Queries.FleetMemberAssociation as FMA
import qualified Storage.Queries.FleetOperatorAssociation as FOV
import qualified Storage.Queries.FleetOperatorAssociation as QFleetOperatorAssociation
import qualified Storage.Queries.FleetOperatorDailyStatsExtra as QFODSExtra
import qualified Storage.Queries.FleetOperatorStats as QFleetOperatorStats
import qualified Storage.Queries.FleetOwnerInformation as FOI
import qualified Storage.Queries.FleetRCAssociationExtra as QFRCAE
import Storage.Queries.FleetRcDailyStatsExtra as QFRDSExtra
import qualified Storage.Queries.FleetRouteAssociation as QFRA
import qualified Storage.Queries.Image as QImage
import qualified "lib-dashboard" Storage.Queries.Merchant as QDashMerchant
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PersonExtra as QPersonExtra
import qualified "lib-dashboard" Storage.Queries.PersonRoleAssignment as QDashAssignment
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.Route as QRoute
import qualified Storage.Queries.RouteTripStopMapping as QRTSM
import qualified Storage.Queries.TripAlertRequest as QTAR
import qualified Storage.Queries.TripTransaction as QTT
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleExtra as QVehicleExtra
import qualified Storage.Queries.VehicleRegistrationCertificate as RCQuery
import qualified Storage.Queries.VehicleRegistrationCertificateExtra as VRCQuery
import qualified Storage.Queries.VehicleRouteMapping as VRM
import qualified TempAppCode.Flow as TempAppCode
import qualified "lib-dashboard" Tools.Auth.FleetScope as LibFleetScope
import qualified Tools.Csv as Csv
import Tools.Encryption
import Tools.Error
import qualified Tools.Maps as Maps
import qualified Tools.Notifications as Notification
import Tools.SMS as Sms hiding (Success)

postDriverFleetAddVehicle ::
  AutoApproved ->
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Common.Role ->
  Common.AddVehicleReq ->
  Flow APISuccess
postDriverFleetAddVehicle = postDriverFleetAddVehicleHelper False

type IsBulkUpload = Bool

type AutoApproved = Bool

postDriverFleetAddVehicleHelper ::
  IsBulkUpload ->
  AutoApproved ->
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Common.Role ->
  Common.AddVehicleReq ->
  Flow APISuccess
postDriverFleetAddVehicleHelper isBulkUpload callerMayAutoApprove merchantShortId opCity reqDriverPhoneNo requestorId mbFleetOwnerId mbMobileCountryCode mbRole req = do
  merchant <- findMerchantByShortId merchantShortId
  whenJust mbFleetOwnerId $ \fleetOwnerId -> DCommon.checkFleetOwnerVerification fleetOwnerId merchant.fleetOwnerEnabledCheck
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  merchantOpCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  let mobileCountryCode = fromMaybe (P.getCountryMobileCode merchantOpCity.country) (DCommon.appendPlusInMobileCountryCode mbMobileCountryCode)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  runRequestValidation (Common.validateAddVehicleReq transporterConfig.preProcessDocumentIdentifiers) req
  MobileValidation.validateMobileNumber transporterConfig reqDriverPhoneNo mobileCountryCode merchantOpCity.country
  phoneNumberHash <- getDbHash reqDriverPhoneNo
  entityDetails <- case mbRole of
    Just Common.FLEET -> do
      -- A fleet created beside its owner's first one has no phone of its own, so the owner's number would find the
      -- other fleet. Such a fleet is taken by its id; who may add to it is checked below, as for any other.
      mbNamedFleet <- maybe (pure Nothing) (QPerson.findById . Id) mbFleetOwnerId
      case mbNamedFleet of
        Just namedFleet | DCommon.checkFleetOwnerRole namedFleet.role, isNothing namedFleet.mobileNumber -> pure namedFleet
        _ -> do
          mbFleetOwner <- QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode phoneNumberHash merchant.id DP.FLEET_OWNER
          case mbFleetOwner of
            Just person -> pure person
            Nothing -> QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode phoneNumberHash merchant.id DP.FLEET_BUSINESS >>= fromMaybeM (DriverNotFound reqDriverPhoneNo)
    _ -> QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode phoneNumberHash merchant.id DP.DRIVER >>= fromMaybeM (DriverNotFound reqDriverPhoneNo)
  let merchantId = entityDetails.merchantId
  unless (merchant.id == merchantId && merchantOpCityId == entityDetails.merchantOperatingCityId) $ throwError (PersonDoesNotExist entityDetails.id.getId)
  (getEntityData, getMbFleetOwnerId) <- checkEnitiesAssociationValidation requestorId mbFleetOwnerId entityDetails merchant.fleetOwnerEnabledCheck
  rc <- RCQuery.findLastVehicleRCWrapper req.registrationNo
  let mbVehicleDetails = DCommon.mkDashboardVehicleDetails transporterConfig req
  -- Bulk rows only create vehicles; an existing plate is refused before any placeholder image exists.
  when (isBulkUpload && isJust mbVehicleDetails && isJust rc) $
    throwError (InvalidRequest "RC already exists for this vehicle number")
  -- A bulk row has no photo: its RC gets the shared placeholder image so review, versions and approval work.
  mbPlaceholderImageId <-
    if isBulkUpload
      then Just <$> createBulkRcPlaceholderImage getEntityData.id merchant.id merchantOpCityId
      else pure Nothing
  let vehicleReq = maybe req (\imageId -> (req :: Common.AddVehicleReq) {AddVehicleReq.imageId = Just (cast imageId)}) mbPlaceholderImageId
  -- An admin's add is approved on the spot only where the city allows it and there is an image to approve through, as for a single document register.
  let autoApproved = callerMayAutoApprove && transporterConfig.autoApproveOnAdminUpload == Just True && isJust vehicleReq.imageId
  let register = case (getEntityData.role, getMbFleetOwnerId) of
        (DP.DRIVER, Nothing) -> do
          -- DCO case
          void $ checkRCAssociationForDriver getEntityData.id rc True
          void $ DCommon.runVerifyRCFlow False getEntityData.id merchant merchantOpCityId opCity transporterConfig vehicleReq True isBulkUpload autoApproved Nothing -- Pass fleet.id if addvehicle under fleet or pass driver.id if addvehcile under driver
          logTagInfo "dashboard -> addVehicleUnderDCO : " (show getEntityData.id)
        (_, Just fleetOwnerId) -> do
          -- fleet and fleetDriver case
          let skipFleetChecks = fromMaybe False req.skipFleetChecks
          whenJust rc $ \rcert -> do
            unless skipFleetChecks $ checkRCAssociationForFleet fleetOwnerId rcert
          void $ DCommon.runVerifyRCFlow skipFleetChecks getEntityData.id merchant merchantOpCityId opCity transporterConfig vehicleReq True isBulkUpload autoApproved (Just $ Id @DP.Person fleetOwnerId) -- Pass fleet.id if addvehicle under fleet or pass driver.id if addvehcile under driver
          let logTag = case getEntityData.role of
                role | DCommon.checkFleetOwnerRole role -> "dashboard -> addVehicleUnderFleet"
                DP.DRIVER -> "dashboard -> addVehicleUnderFleetDriver"
                _ -> "dashboard -> addVehicleUnderUnknown"
          logTagInfo logTag (show getEntityData.id)
        _ -> throwError (InvalidRequest "Invalid Data")
  case mbPlaceholderImageId of
    Nothing -> register
    Just imageId ->
      withTryCatch "register:postDriverFleetAddVehicleHelper" register >>= \case
        Right () -> pure ()
        Left err -> do
          -- A row refused before its RC existed leaves no image behind; an image an RC already holds stays.
          mbRc <- VRCQuery.findByAnyImageId imageId
          when (isNothing mbRc) $ QImage.deleteByIdAndPerson imageId getEntityData.id
          throwM err
  -- Only an RC built from the request's details exists at this point; one sent for external verification is settled by the verifier's answer.
  when (autoApproved && isJust mbVehicleDetails) $
    whenJust (fmap cast mbPlaceholderImageId <|> req.imageId) $ \imageId ->
      void $
        DRegistration.postDriverRegistrationDocumentsUpdate merchantShortId opCity $
          Common.Approve (Common.RC (DRegistration.mkRCApproveDetails imageId req.registrationNo mbVehicleDetails))
  pure Success

mapInspectionHubRequestStatusToDashboard :: Maybe DOHR.RequestStatus -> DC.VerificationStatus
mapInspectionHubRequestStatusToDashboard mbRequestStatus = case mbRequestStatus of
  Just DOHR.APPROVED -> DC.VALID
  Just DOHR.PENDING -> DC.PENDING
  Just DOHR.REJECTED -> DC.INVALID
  Nothing -> DC.INVALID

checkRCAssociationForDriver :: Id DP.Person -> Maybe DVRC.VehicleRegistrationCertificate -> Bool -> Flow Bool
checkRCAssociationForDriver driverId mbVehicleRC checkFleet = maybe checkAssociationWithDriver checkAssociationWithDriverAndVehicle mbVehicleRC
  where
    checkAssociationWithDriverAndVehicle :: DVRC.VehicleRegistrationCertificate -> Flow Bool
    checkAssociationWithDriverAndVehicle vehicleRC = do
      when (isJust vehicleRC.fleetOwnerId && checkFleet) $ throwError VehicleBelongsToFleet
      now <- getCurrentTime
      allAssociations <- DRCAE.findValidAssociationsForDriverOrRC driverId vehicleRC.id now
      let exactMatch = find (\assoc -> assoc.driverId == driverId && assoc.rcId == vehicleRC.id) allAssociations
          rcAssociations = filter (\assoc -> assoc.rcId == vehicleRC.id && assoc.driverId /= driverId && assoc.isRcActive) allAssociations
          driverAssociations = filter (\assoc -> assoc.driverId == driverId && assoc.rcId /= vehicleRC.id && assoc.isRcActive) allAssociations
      if isJust exactMatch
        then return True
        else do
          unless (null rcAssociations) $ throwError VehicleAlreadyLinkedToAnotherDriver
          unless (null driverAssociations) $ throwError DriverAlreadyLinkedToAnotherVehicle
          return False

    checkAssociationWithDriver :: Flow Bool
    checkAssociationWithDriver = do
      isDriverAssociated <- QRCAssociation.findActiveAssociationByDriver driverId True
      when (isJust isDriverAssociated) $ throwError DriverAlreadyLinkedToAnotherVehicle
      return False

checkEnitiesAssociationValidation :: Text -> Maybe Text -> DP.Person -> Maybe Bool -> Flow (DP.Person, Maybe Text)
checkEnitiesAssociationValidation requestorId mbFleetOwnerId entityDetails fleetOwnerEnabledCheck = do
  mbRequestedPerson <- QPerson.findById (Id requestorId)
  case mbRequestedPerson of
    Nothing ->
      case mbFleetOwnerId of
        Nothing -> return (entityDetails, Nothing)
        Just fleetOwnerId -> handleFleetOwnerFlow fleetOwnerId
    Just requestedPerson -> do
      case requestedPerson.role of
        -- Fleet add vehcile him or under FleetDriver (Driver who has active association with fleet)
        role | DCommon.checkFleetOwnerRole role -> do
          fleetOwnerId <- case mbFleetOwnerId of -- Have to discuss
            Nothing -> DCommon.checkFleetOwnerVerification requestorId fleetOwnerEnabledCheck >> pure requestorId
            Just val -> if requestorId == val then pure val else throwError AccessDenied
          handleFleetOwnerFlow fleetOwnerId
        -- Operator should add vehcile under DCO (Driver who independent from fleet), Fleet, FleetDriver (Driver who has active association with fleet)
        DP.OPERATOR -> do
          case mbFleetOwnerId of
            Nothing -> handleOperatorToDriverAndFleet requestedPerson entityDetails
            Just fleetOwnerId -> do
              validateOperatorToFleetAssoc requestedPerson.id.getId fleetOwnerId
              handleFleetOwnerFlow fleetOwnerId
        _ -> throwError (InvalidRequesterRole $ show requestedPerson.role)
  where
    handleFleetOwnerFlow :: Text -> Flow (DP.Person, Maybe Text)
    handleFleetOwnerFlow fleetOwnerId =
      case entityDetails.role of
        role | DCommon.checkFleetOwnerRole role -> do
          -- Under Fleet
          unless (fleetOwnerId == entityDetails.id.getId) $
            throwError (InvalidFleetOwner fleetOwnerId)
          pure (entityDetails, Just fleetOwnerId)
        DP.DRIVER -> do
          -- Under FleetDriver
          validateFleetDriverAssociation fleetOwnerId entityDetails.id
          pure (entityDetails, Just fleetOwnerId)
        _ -> throwError (InvalidRoleForVehicleAdd $ show entityDetails.role)

    handleOperatorToDriverAndFleet :: DP.Person -> DP.Person -> Flow (DP.Person, Maybe Text)
    handleOperatorToDriverAndFleet operatorPerson targetPerson = do
      case targetPerson.role of
        DP.DRIVER -> do
          -- Under DCO
          verifyAndAssociateDriver targetPerson.id operatorPerson.id.getId
          pure (targetPerson, Nothing)
        role | DCommon.checkFleetOwnerRole role -> do
          -- Under Fleet
          validateOperatorToFleetAssoc operatorPerson.id.getId targetPerson.id.getId
          pure (targetPerson, Just targetPerson.id.getId)
        _ -> throwError (InvalidRoleForVehicleAdd $ show targetPerson.role)

    -- TODO: We should add notify logic in this function. Have to discuss
    verifyAndAssociateDriver :: Id DP.Person -> Text -> Flow ()
    verifyAndAssociateDriver driverId operatorId = do
      isFleetAssociated <- FDV.findByDriverId driverId True
      when (isJust isFleetAssociated) $
        throwError $ DriverHasActiveLink driverId.getId

      isOperatorAssociated <- DOV.findByDriverId driverId True
      case isOperatorAssociated of
        Just associateData ->
          when (associateData.operatorId /= operatorId) $
            throwError $ DriverHasActiveLink driverId.getId
        Nothing -> throwError $ InvalidRequest "Driver has no active link with any entity"

validateOperatorToFleetAssoc :: Text -> Text -> Flow ()
validateOperatorToFleetAssoc operatorId fleetOwnerId = do
  isAssociated <- FOV.findByFleetIdAndOperatorId fleetOwnerId operatorId True
  when (isNothing isAssociated) $
    throwError (FleetNotActiveInOperator fleetOwnerId operatorId)

validateFleetDriverAssociation :: Text -> Id DP.Person -> Flow ()
validateFleetDriverAssociation fleetOwnerId personId = do
  isAssociated <- FDV.findByDriverIdAndFleetOwnerId personId fleetOwnerId True
  when (isNothing isAssociated) $
    throwError (DriverNotActiveInFleet personId.getId fleetOwnerId)

checkRCAssociationForFleet :: Text -> DVRC.VehicleRegistrationCertificate -> Flow ()
checkRCAssociationForFleet fleetOwnerId vehicleRC = do
  when (isJust vehicleRC.fleetOwnerId && vehicleRC.fleetOwnerId /= Just fleetOwnerId) $ throwError VehicleBelongsToAnotherFleet
  activeAssociationsOfRC <- DRCAE.findAllActiveAssociationByRCId vehicleRC.id
  let rcAssociatedDriverIds = map (.driverId) activeAssociationsOfRC
  forM_ rcAssociatedDriverIds $ \driverId -> do
    isFleetDriver <- FDV.findByDriverIdAndFleetOwnerId driverId fleetOwnerId True
    when (isNothing isFleetDriver) $ throwError VehicleLinkedToInvalidDriver

---------------------------------------------------------------------

getDriverFleetGetDriverRequests :: ShortId DM.Merchant -> Context.City -> Maybe UTCTime -> Maybe UTCTime -> Maybe DTA.AlertRequestType -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe AlertRequestStatus -> Maybe Int -> Maybe Int -> Flow Common.DriverRequestRespT
getDriverFleetGetDriverRequests merchantShortId opCity mbFrom mbTo mbAlertRequestType mbRouteCode mbDriverId mbBadgeName mbFleetOwnerId mbalertStatus mbLimit mbOffset = do
  memberPersonId <- mbFleetOwnerId & fromMaybeM (InvalidRequest "Member person id is required")
  fleetOwnerInfo <- getFleetOwnerIds memberPersonId Nothing
  getDriverFleetGetDriverRequestsForFleets merchantShortId opCity mbFrom mbTo mbAlertRequestType mbRouteCode mbDriverId mbBadgeName mbalertStatus mbLimit mbOffset fleetOwnerInfo

-- | As 'getDriverFleetGetDriverRequests', for fleets (id, name) the caller has already resolved.
getDriverFleetGetDriverRequestsForFleets :: ShortId DM.Merchant -> Context.City -> Maybe UTCTime -> Maybe UTCTime -> Maybe DTA.AlertRequestType -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe AlertRequestStatus -> Maybe Int -> Maybe Int -> [(Text, Text)] -> Flow Common.DriverRequestRespT
getDriverFleetGetDriverRequestsForFleets merchantShortId opCity mbFrom mbTo mbAlertRequestType mbRouteCode mbDriverId mbBadgeName mbalertStatus mbLimit mbOffset fleetOwnerInfo = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let fleetOwnerIds = map fst fleetOwnerInfo
      fleetNameMap = Map.fromList fleetOwnerInfo
  tripAlertRequests <-
    case mbBadgeName of
      Just badgeName -> do
        badges <- QFB.findAllBadgesByNameAndBadgeTypeAndFleetOwnerIds (Id <$> fleetOwnerIds) badgeName DFBT.DRIVER
        let fleetBadgeIds = map (.id) badges
        B.runInReplica $ QTAR.findTripAlertRequestsByFleetOwnerIds merchantOpCityId fleetOwnerIds mbFrom mbTo mbAlertRequestType mbDriverId (Just fleetBadgeIds) mbRouteCode mbalertStatus mbLimit mbOffset
      Nothing -> B.runInReplica $ QTAR.findTripAlertRequestsByFleetOwnerIds merchantOpCityId fleetOwnerIds mbFrom mbTo mbAlertRequestType mbDriverId Nothing mbRouteCode mbalertStatus mbLimit mbOffset
  driverRequestList <-
    mapM
      ( \tripAlertRequest -> do
          alertRequest <- QAR.findByPrimaryKey tripAlertRequest.alertRequestId >>= fromMaybeM (DriverRequestNotFound tripAlertRequest.alertRequestId.getId)
          let fleetOwnerName = fromMaybe "" (Map.lookup tripAlertRequest.fleetOwnerId.getId fleetNameMap)
          buildDriverRequestListItem tripAlertRequest.fleetOwnerId.getId fleetOwnerName tripAlertRequest.tripTransactionId tripAlertRequest.driverId tripAlertRequest.routeCode tripAlertRequest.isViolated alertRequest
      )
      tripAlertRequests
  pure $ Common.DriverRequestRespT driverRequestList
  where
    buildDriverRequestListItem fleetOwnerId fleetOwnerName tripTransactionId driverId routeCode isViolated DTR.DashboardAlert {..} = do
      pure $
        Common.DriverRequestDetailsT
          { raisedAt = createdAt,
            approvalRequestId = id.getId,
            driverId = driverId.getId,
            tripTransactionId = tripTransactionId.getId,
            isViolated = isViolated,
            status = Just status,
            ..
          }

---------------------------------------------------------------------
postDriverFleetRespondDriverRequest ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.RequestRespondReq ->
  Flow APISuccess
postDriverFleetRespondDriverRequest merchantShortId opCity fleetOwnerId req = do
  Redis.whenWithLockRedis (DWMB.driverRequestLockKey req.approvalRequestId) 60 $ do
    merchant <- findMerchantByShortId merchantShortId
    merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
    driverRequest <- B.runInReplica $ QAR.findByPrimaryKey (Id req.approvalRequestId) >>= fromMaybeM (DriverRequestNotFound req.approvalRequestId)
    driver <- B.runInReplica $ QPerson.findById (cast driverRequest.requestorId) >>= fromMaybeM (PersonDoesNotExist driverRequest.requestorId.getId)
    case driverRequest.status of
      DTA.AWAITING_APPROVAL -> WMB.updateAlertRequestStatus req.status (Just req.reason) (Id req.approvalRequestId)
      _ -> throwError $ RequestAlreadyProcessed driverRequest.id.getId
    void $ case req.status of
      DTA.REJECTED -> do
        content <- Notification.buildMerchantPNContentWithFallback merchantOpCityId driver.language DriverPush_Driver_ApprovalRequestRejected [("requestType", requestType driverRequest)] ("Request Rejected!", message driverRequest)
        Notification.requestRejectionNotification merchantOpCityId content driver driver.deviceToken driverRequest{DTR.status = DTA.REJECTED, DTR.reason = Just req.reason}
      DTA.ACCEPTED -> do
        case driverRequest.requestData of
          DTA.EndRide DTA.EndRideData {..} -> do
            fleetConfig <- QFC.findByPrimaryKey (Id fleetOwnerId) >>= fromMaybeM (FleetConfigNotFound fleetOwnerId)
            tripTransaction <- QTT.findByTransactionId (Id tripTransactionId) >>= fromMaybeM (TripTransactionNotFound tripTransactionId)
            void $ WMB.endOngoingTripTransaction fleetConfig tripTransaction (LatLong lat lon) DriverOnApproval False
          _ -> pure ()
      _ -> pure ()
  pure Success
  where
    requestType req_ = show $ DTA.castAlertRequestDataToRequestType req_.requestData
    message req_ =
      cs $
        unwords
          [ "Sorry, your request for",
            requestType req_ <> " has been rejected",
            "Check the app for more details."
          ]

---------------------------------------------------------------------
postDriverFleetAddRCWithoutDriver ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.RegisterRCReq ->
  Flow APISuccess
postDriverFleetAddRCWithoutDriver merchantShortId opCity fleetOwnerId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  DCommon.checkFleetOwnerVerification fleetOwnerId merchant.fleetOwnerEnabledCheck
  let personId = Id fleetOwnerId :: Id DP.Person
  driver <-
    QPerson.findById personId
      >>= fromMaybeM (PersonDoesNotExist personId.getId)
  let merchantId = driver.merchantId
  unless (merchant.id == merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist driver.id.getId)
  rc <- RCQuery.findLastVehicleRCWrapper req.vehicleRegistrationCertNumber
  whenJust rc $ \rcert -> checkRCAssociationForFleet fleetOwnerId rcert
  let rcReq =
        DomainRC.DriverRCReq
          { vehicleRegistrationCertNumber = req.vehicleRegistrationCertNumber,
            imageId = cast req.imageId,
            imageId2 = cast <$> req.imageId2,
            udinNumber = req.udinNumber,
            operatingCity = req.operatingCity,
            dateOfRegistration = req.dateOfRegistration,
            airConditioned = req.airConditioned,
            oxygen = req.oxygen,
            ventilator = req.ventilator,
            vehicleCategory = req.vehicleCategory,
            vehicleDetails = Nothing,
            vehicleClass = Nothing,
            isRCImageValidated = Nothing,
            engineNumber = req.engineNumber,
            chassisNumber = req.chassisNumber,
            previousRcNumber = Nothing
          }
  void $ DomainRC.verifyRC False False (Just merchant) (personId, merchant.id, merchantOpCityId) rcReq False (Just personId)
  logTagInfo "dashboard -> Register RC For Fleet : " (show driver.id)
  pure Success

---------------------------------------------------------------------

getDriverFleetGetAllVehicle ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Common.ApprovalStatusFilter ->
  Maybe Bool ->
  Maybe Text ->
  Flow Common.ListVehicleResT
getDriverFleetGetAllVehicle merchantShortId opCity mbLimit mbOffset mbRegNumberString mbFleetOwnerId mbIsActive mbMemberPersonId mbSendDriverMobileNumber mbVerified mbApprovalStatus mbIsRcActive mbCities = do
  memberPersonId <- mbMemberPersonId & fromMaybeM (InvalidRequest "Member person id is required")
  fleetOwnerInfo <- getFleetOwnerIds memberPersonId mbFleetOwnerId
  getDriverFleetGetAllVehicleForFleets merchantShortId opCity mbCities mbLimit mbOffset mbRegNumberString mbIsActive mbSendDriverMobileNumber mbVerified mbApprovalStatus mbIsRcActive fleetOwnerInfo

-- | The vehicle list for the fleets it is given, with their names. The direct-dashboard handler works
-- out the fleets from the caller's scope and passes them here; 'getDriverFleetGetAllVehicle' works
-- them out from the member association.
getDriverFleetGetAllVehicleForFleets ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe Common.ApprovalStatusFilter ->
  Maybe Bool ->
  [(Text, Text)] ->
  Flow Common.ListVehicleResT
getDriverFleetGetAllVehicleForFleets merchantShortId opCity mbCities mbLimit mbOffset mbRegNumberString mbIsActive mbSendDriverMobileNumber mbVerified mbApprovalStatus mbIsRcActive fleetOwnerInfo = do
  let sendDriverMobileNumber = fromMaybe False mbSendDriverMobileNumber
  let limit = fromMaybe 10 mbLimit
      offset = fromMaybe 0 mbOffset
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let fleetNameMap = Map.fromList fleetOwnerInfo
      fleetOwnerIds = map fst fleetOwnerInfo
  when (merchant.fleetOwnerEnabledCheck == Just True) $
    forM_ fleetOwnerIds $ \foId -> DCommon.checkFleetOwnerVerification foId merchant.fleetOwnerEnabledCheck
  cityIds <- resolveListCities merchant merchantOpCity.id mbCities
  -- The active and inactive lists were never limited to the URL city, so they are narrowed only by cities the request names.
  let mbNamedCityIds = if null (LibFleetScope.requestedCities mbCities) then Nothing else Just (map getId cityIds)
  mbRegNumberStringHash <- mapM getDbHash mbRegNumberString
  -- Explicit isRcActive filter takes precedence over legacy isActive query-split.
  let mbActiveEff = mbIsRcActive <|> mbIsActive
      mbApprovalFilter = approvalStatusFilterToTriState <$> mbApprovalStatus
  case mbActiveEff of
    Just True -> do
      activeVehicleList <- QRCAssociation.findAllActiveAssociationByFleetOwnerIds fleetOwnerIds mbNamedCityIds (Just limit) (Just offset) mbRegNumberString mbRegNumberStringHash mbVerified mbApprovalFilter
      vehicles <- traverse (convertToVehicleAPIEntityTFromAssociation sendDriverMobileNumber fleetNameMap) activeVehicleList
      return $ Common.ListVehicleResT (catMaybes vehicles)
    Just False -> do
      inactiveVehicleList <- QRCAssociation.findAllInactiveAssociationByFleetOwnerIds fleetOwnerIds mbNamedCityIds limit offset mbRegNumberString mbRegNumberStringHash mbVerified mbApprovalFilter
      vehicles <- traverse (convertToVehicleAPIEntityTFromAssociation sendDriverMobileNumber fleetNameMap) inactiveVehicleList
      return $ Common.ListVehicleResT (catMaybes vehicles)
    Nothing -> do
      vehicleList <- RCQuery.findAllValidRcByFleetOwnerIdsAndSearchString (toInteger limit) (toInteger offset) merchant.id (map getId cityIds) fleetOwnerIds mbRegNumberString mbRegNumberStringHash mbVerified mbApprovalFilter
      vehicles <- traverse (convertToVehicleAPIEntityT sendDriverMobileNumber fleetNameMap) vehicleList
      return $ Common.ListVehicleResT (catMaybes vehicles)

convertToVehicleAPIEntityTFromAssociation :: Bool -> Map.Map Text Text -> (DriverRCAssociation, DVRC.VehicleRegistrationCertificate) -> Flow (Maybe Common.VehicleAPIEntityT)
convertToVehicleAPIEntityTFromAssociation sendDriverMobileNumber fleetNameMap (association, rc) = do
  certificateNumber' <- decrypt rc.certificateNumber
  driverDetails <- getDriverDetailsFromRC sendDriverMobileNumber rc.id
  (cityId', cityName') <- cityFields (getId <$> rc.merchantOperatingCityId)
  pure $
    rc.fleetOwnerId >>= \foId ->
      Just $
        Common.VehicleAPIEntityT
          { variant = DCommon.castVehicleVariantDashboard rc.vehicleVariant,
            model = rc.vehicleModel,
            color = rc.vehicleColor,
            registrationNo = certificateNumber',
            isActive = Just association.isRcActive,
            verified = rc.verified,
            approved = rc.approved,
            fleetOwnerId = foId,
            fleetOwnerName = fromMaybe "" (Map.lookup foId fleetNameMap),
            driverName = driverDetails.driverName,
            driverMobileNumber = driverDetails.mobileNumber,
            driverMobileCountryCode = driverDetails.mobileCountryCode,
            driverAccountNumber = driverDetails.accountNumber,
            driverIfscCode = driverDetails.ifscCode,
            vehicleBalance = driverDetails.vehicleBalance,
            vehicleBalanceAdjustmentPercentage = driverDetails.vehicleBalanceAdjustmentPercentage,
            cityId = cityId',
            cityName = cityName'
          }

convertToVehicleAPIEntityT :: Bool -> Map.Map Text Text -> DVRC.VehicleRegistrationCertificate -> Flow (Maybe Common.VehicleAPIEntityT)
convertToVehicleAPIEntityT sendDriverMobileNumber fleetNameMap DVRC.VehicleRegistrationCertificate {..} = do
  certificateNumber' <- decrypt certificateNumber
  mActiveAssociation <- QRCAssociation.findActiveAssociationByRC id True
  let isActive = isJust mActiveAssociation
  driverDetails <- getDriverDetailsFromRC sendDriverMobileNumber id
  (cityId', cityName') <- cityFields (getId <$> merchantOperatingCityId)
  pure $
    fleetOwnerId >>= \foId ->
      Just $
        Common.VehicleAPIEntityT
          { variant = DCommon.castVehicleVariantDashboard vehicleVariant,
            model = vehicleModel,
            color = vehicleColor,
            registrationNo = certificateNumber',
            isActive = Just isActive,
            verified = verified,
            approved = approved,
            fleetOwnerId = foId,
            fleetOwnerName = fromMaybe "" (Map.lookup foId fleetNameMap),
            driverName = driverDetails.driverName,
            driverMobileNumber = driverDetails.mobileNumber,
            driverMobileCountryCode = driverDetails.mobileCountryCode,
            driverAccountNumber = driverDetails.accountNumber,
            driverIfscCode = driverDetails.ifscCode,
            vehicleBalance = driverDetails.vehicleBalance,
            vehicleBalanceAdjustmentPercentage = driverDetails.vehicleBalanceAdjustmentPercentage,
            cityId = cityId',
            cityName = cityName'
          }

data DriverAccountDetails = DriverAccountDetails
  { driverName :: Maybe Text,
    mobileNumber :: Maybe Text,
    mobileCountryCode :: Maybe Text,
    accountNumber :: Maybe Text,
    ifscCode :: Maybe Text,
    vehicleBalance :: Maybe Double,
    vehicleBalanceAdjustmentPercentage :: Maybe Centesimal
  }

getDriverDetailsFromRC :: Bool -> Id DVRC.VehicleRegistrationCertificate -> Flow DriverAccountDetails
getDriverDetailsFromRC sendDriverMobileNumber rcId = do
  if sendDriverMobileNumber
    then do
      mbRCAccountNumber <- QDRPB.findByRcId rcId
      case mbRCAccountNumber of
        Just rcAccountNumber -> do
          person <- QPerson.findById rcAccountNumber.driverId >>= fromMaybeM (PersonDoesNotExist rcAccountNumber.driverId.getId)
          accountNumber <- decrypt `mapM` rcAccountNumber.bankAccountNumber
          ifscCode <- decrypt `mapM` rcAccountNumber.bankIfscCode
          driverMobileNumber <- decrypt `mapM` person.mobileNumber
          pure
            DriverAccountDetails
              { driverName = Just $ T.intercalate " " $ catMaybes [Just person.firstName, person.middleName, person.lastName],
                mobileNumber = driverMobileNumber,
                mobileCountryCode = person.mobileCountryCode,
                accountNumber = accountNumber,
                ifscCode = ifscCode,
                vehicleBalance = realToFrac <$> rcAccountNumber.vehicleBalance,
                vehicleBalanceAdjustmentPercentage = rcAccountNumber.vehicleBalanceAdjustmentPercentage
              }
        Nothing ->
          pure
            DriverAccountDetails
              { driverName = Nothing,
                mobileNumber = Nothing,
                mobileCountryCode = Nothing,
                accountNumber = Nothing,
                ifscCode = Nothing,
                vehicleBalance = Nothing,
                vehicleBalanceAdjustmentPercentage = Nothing
              }
    else
      pure
        DriverAccountDetails
          { driverName = Nothing,
            mobileNumber = Nothing,
            mobileCountryCode = Nothing,
            accountNumber = Nothing,
            ifscCode = Nothing,
            vehicleBalance = Nothing,
            vehicleBalanceAdjustmentPercentage = Nothing
          }

---------------------------------------------------------------------

castDisabledReasonFlag :: DI.DisabledReasonFlag -> Dashboard.Common.Driver.DisabledReasonFlag
castDisabledReasonFlag DI.FleetDisabled = Dashboard.Common.Driver.FleetDisabled
castDisabledReasonFlag DI.AdminDisabled = Dashboard.Common.Driver.AdminDisabled
castDisabledReasonFlag DI.DriverDisabled = Dashboard.Common.Driver.DriverDisabled

getDriverFleetGetAllDriver :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe Text -> Maybe Bool -> Maybe Common.ApprovalStatusFilter -> Maybe Bool -> Maybe Bool -> Maybe Common.OnboardingAs -> Maybe Bool -> Maybe Text -> Flow Common.FleetListDriverResT
getDriverFleetGetAllDriver merchantShortId opCity mblimit mboffset mbMobileNumber mbName mbSearchString mbFleetOwnerId mbIsActive mbMemberPersonId mbVerified mbApprovalStatus mbEnabled mbBlocked mbOnboardingAs mbFleetDriverAssociationConsent mbCities = do
  memberPersonId <- mbMemberPersonId & fromMaybeM (InvalidRequest "Member person id is required")
  fleetOwnerInfo <- getFleetOwnerIds memberPersonId mbFleetOwnerId
  getDriverFleetGetAllDriverForFleets merchantShortId opCity mblimit mboffset mbMobileNumber mbName mbSearchString mbIsActive mbVerified mbApprovalStatus mbEnabled mbBlocked mbOnboardingAs mbFleetDriverAssociationConsent mbCities fleetOwnerInfo

-- | The driver list for the fleets it is given, with their names. See 'getDriverFleetGetAllVehicleForFleets'.
getDriverFleetGetAllDriverForFleets :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe Bool -> Maybe Common.ApprovalStatusFilter -> Maybe Bool -> Maybe Bool -> Maybe Common.OnboardingAs -> Maybe Bool -> Maybe Text -> [(Text, Text)] -> Flow Common.FleetListDriverResT
getDriverFleetGetAllDriverForFleets merchantShortId _opCity mblimit mboffset mbMobileNumber mbName mbSearchString mbIsActive mbVerified mbApprovalStatus mbEnabled mbBlocked mbOnboardingAs mbFleetDriverAssociationConsent mbCities fleetOwnerInfo = do
  merchant <- findMerchantByShortId merchantShortId
  -- No filter by city unless the request names cities (a fleet-bound caller's request always does).
  mbNamedCityIds <- (\ids -> if null ids then Nothing else Just (map getId ids)) <$> resolveNamedCities merchant mbCities
  let fleetOwnerIds = map fst fleetOwnerInfo
      fleetNameMap = Map.fromList fleetOwnerInfo
  when (merchant.fleetOwnerEnabledCheck == Just True) $
    forM_ fleetOwnerIds $ \foId -> DCommon.checkFleetOwnerVerification foId merchant.fleetOwnerEnabledCheck
  let limit = fromMaybe 10 mblimit
      offset = fromMaybe 0 mboffset
  mobileNumberHash <- case mbSearchString of
    Just _ -> pure Nothing
    Nothing -> case mbMobileNumber of
      Just phNo -> Just <$> getDbHash phNo
      Nothing -> pure Nothing
  let mbOnboardingAsDom = castCommonOnboardingAsToDomain <$> mbOnboardingAs
      mbApprovalFilter = approvalStatusFilterToTriState <$> mbApprovalStatus
      -- consent semantic: Just True = consented (isActive=True); Just False = pending consent (isActive=False AND requestReason IS NOT NULL).
      -- When consent is set it overrides mbIsActive; otherwise mbIsActive passes through unchanged.
      (mbIsActiveEff, mbHasRequestReason) = case mbFleetDriverAssociationConsent of
        Just True -> (Just True, Nothing)
        Just False -> (Just False, Just True)
        Nothing -> (mbIsActive, Nothing)
  case mbIsActiveEff of
    Just True -> do
      pairs <- FDV.findAllActiveDriverByFleetOwnerIds fleetOwnerIds mbNamedCityIds (Just limit) (Just offset) mobileNumberHash mbName mbSearchString (Just True) mbVerified mbApprovalFilter mbEnabled mbBlocked mbOnboardingAsDom mbHasRequestReason
      fleetDriversInfos <- mapM (convertToDriverAPIEntityT fleetNameMap) pairs
      return $ Common.FleetListDriverResT fleetDriversInfos
    Just False -> do
      pairs <- FDV.findAllActiveDriverByFleetOwnerIds fleetOwnerIds mbNamedCityIds (Just limit) (Just offset) mobileNumberHash mbName mbSearchString (Just False) mbVerified mbApprovalFilter mbEnabled mbBlocked mbOnboardingAsDom mbHasRequestReason
      fleetDriversInfos <- mapM (convertToDriverAPIEntityT fleetNameMap) pairs
      return $ Common.FleetListDriverResT fleetDriversInfos
    Nothing -> do
      pairs <- FDV.findAllDriverByFleetOwnerIds fleetOwnerIds mbNamedCityIds (Just limit) (Just offset) mobileNumberHash mbName mbSearchString mbVerified mbApprovalFilter mbEnabled mbBlocked mbOnboardingAsDom
      fleetDriversInfos <- mapM (convertToDriverAPIEntityT fleetNameMap) pairs
      return $ Common.FleetListDriverResT fleetDriversInfos

approvalStatusFilterToTriState :: Common.ApprovalStatusFilter -> Maybe Bool
approvalStatusFilterToTriState Common.ApprovedOnly = Just True
approvalStatusFilterToTriState Common.RejectedOnly = Just False
approvalStatusFilterToTriState Common.PendingOnly = Nothing

convertToDriverAPIEntityT :: Map.Map Text Text -> (FleetDriverAssociation, DP.Person) -> Flow Common.FleetDriversAPIEntityT
convertToDriverAPIEntityT fleetNameMap (association, person) = do
  unencryptedMobileNumber <- mapM decrypt person.mobileNumber
  vehicle <- QVehicle.findById person.id
  let isActive = isJust vehicle
  (cityId', cityName') <- cityFields (Just person.merchantOperatingCityId.getId)
  pure $
    Common.FleetDriversAPIEntityT
      { driverId = cast @DP.Person @Common.Driver person.id,
        firstName = person.firstName,
        middleName = person.middleName,
        lastName = person.lastName,
        mobileNumber = unencryptedMobileNumber,
        mobileCountryCode = person.mobileCountryCode,
        isActive = Just isActive,
        fleetOwnerId = association.fleetOwnerId,
        fleetOwnerName = fromMaybe "" (Map.lookup association.fleetOwnerId fleetNameMap),
        cityId = cityId',
        cityName = cityName'
      }

---------------------------------------------------------------------
postDriverFleetUnlink ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Id Common.Driver ->
  Text ->
  Maybe Text ->
  Flow APISuccess
postDriverFleetUnlink merchantShortId opCity requestorId reqDriverId vehicleNo mbFleetOwnerId = do
  (mbEntityRole, mbEntityId) <- validateRequestorRoleAndGetEntityId requestorId mbFleetOwnerId
  merchant <- findMerchantByShortId merchantShortId
  let personId = cast @Common.Driver @DP.Person reqDriverId
  mbRcFleetOwnerId <- case (mbEntityRole, mbEntityId) of
    (Just DP.FLEET_OWNER, Just entityId) -> do
      DCommon.checkFleetOwnerVerification entityId merchant.fleetOwnerEnabledCheck
      isFleetDriver <- FDV.findByDriverIdAndFleetOwnerId personId entityId True
      case isFleetDriver of
        Nothing -> throwError DriverNotPartOfFleet
        Just fleetDriver -> do
          unless fleetDriver.isActive $ throwError DriverNotActiveWithFleet
      unlinkVehicleFromDriver merchant personId vehicleNo opCity DP.FLEET_OWNER
    (Just DP.OPERATOR, Just entityId) -> do
      isDriverOperator <- DDriver.checkDriverOperatorAssociation personId (Id entityId)
      when (not isDriverOperator) $ throwError DriverNotPartOfOperator
      unlinkVehicleFromDriver merchant personId vehicleNo opCity DP.OPERATOR
    _ -> throwError $ InvalidRequest "Invalid Data"
  fork "Fleet vehicle unlink notification" $ do
    merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
    mbDriver <- QPerson.findById personId
    SOnboardingComms.notifyOnVehicleFleetUnlink merchantOpCityId vehicleNo mbRcFleetOwnerId (maybeToList mbDriver)
  pure Success

postDriverFleetCashRideUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Common.UpdateCashRideReq ->
  Flow APISuccess
postDriverFleetCashRideUpdate merchantShortId opCity requestorId mbFleetOwnerId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let maxTargets = fromMaybe 100 (transporterConfig.limitsConfig >>= (.maxCashRideTargetIds))
      syncBatchSize = fromMaybe 100 (transporterConfig.limitsConfig >>= (.cashRideSyncBatchSize))
      enableCashRide = req.enableCashRide
  when (syncBatchSize < 1) $ throwError $ InternalError ("cashRideSyncBatchSize must be at least 1, got " <> show syncBatchSize)
  when (length (fromMaybe [] req.targetIds) > maxTargets) $ throwError $ MaxDriversLimitExceeded maxTargets

  mbRequestor <- QPerson.findById (Id requestorId)
  targetIds <- case (fromMaybe [] req.targetIds, mbRequestor) of
    (ids@(_ : _), _) -> pure ids
    ([], Just requestor) | DCommon.checkFleetOwnerRole requestor.role -> pure [requestor.id.getId]
    ([], _) -> throwError $ InvalidRequest "targetIds must be provided"

  let mbEffectiveFleetOwnerId =
        (case mbRequestor of Just r | DCommon.checkFleetOwnerRole r.role -> Just r.id.getId; _ -> Nothing)
          <|> mbFleetOwnerId

  persons <- QPersonExtra.getDriversByIdIn (Id @DP.Person <$> targetIds)
  let personById = Map.fromList $ map (\p -> (p.id.getId, p)) persons
  targets <- forM targetIds $ \tid -> do
    p <- Map.lookup tid personById & fromMaybeM (PersonDoesNotExist tid)
    unless (merchant.id == p.merchantId && merchantOpCityId == p.merchantOperatingCityId) $ throwError (PersonDoesNotExist tid)
    pure p
  let fleetOwners = filter (DCommon.checkFleetOwnerRole . (.role)) targets
      drivers = filter ((== DP.DRIVER) . (.role)) targets
  whenJust (listToMaybe $ filter (\p -> not (DCommon.checkFleetOwnerRole p.role) && p.role /= DP.DRIVER) targets) $ \p ->
    throwError $ InvalidRequest ("targetId " <> p.id.getId <> " is neither a driver nor a fleet owner")
  whenJust mbRequestor $ \requestor ->
    when (DCommon.checkFleetOwnerRole requestor.role) $ do
      whenJust mbFleetOwnerId $ \foid ->
        unless (requestor.id.getId == foid) $ throwError (InvalidRequesterRole $ show requestor.role)
      forM_ fleetOwners $ \fo -> unless (requestor.id == fo.id) $ throwError (InvalidRequesterRole $ show requestor.role)

  whenJust mbEffectiveFleetOwnerId $ \foid ->
    DCommon.checkFleetOwnerVerification foid merchant.fleetOwnerEnabledCheck

  driverAssocs <- case (mbEffectiveFleetOwnerId, drivers) of
    (Just foid, _ : _) -> do
      when enableCashRide $ do
        mbFoi <- FOI.findByPrimaryKey (Id foid)
        unless (maybe True (fromMaybe True . (.enableCashRide)) mbFoi) $
          throwError (InvalidRequest "Cash rides are disabled for this fleet. Enable it for the fleet before enabling fleet's drivers.")
      assocs <- QFDAExtra.findAllByDriverIds (map (.id) drivers)
      let byDriver = Map.fromList [(a.driverId.getId, a) | a <- assocs, a.fleetOwnerId == foid]
      forM_ drivers $ \d -> unless (Map.member d.id.getId byDriver) $ throwError DriverNotPartOfFleet
      pure byDriver
    _ -> pure Map.empty

  let directDriverIds = if isJust mbEffectiveFleetOwnerId then [] else map (.id) drivers
  unless (null directDriverIds) $ do
    fleetAssocs <- QFDAExtra.findAllByDriverIds directDriverIds
    whenJust (listToMaybe fleetAssocs) $ \a ->
      throwError $ InvalidRequest ("Driver " <> a.driverId.getId <> " is part of fleet " <> a.fleetOwnerId <> "; pass fleetOwnerId to update cash ride")
  unless (null fleetOwners) $
    QFDAExtra.updateEnableCashRideForFleetOwnersWithSync (Just enableCashRide) syncBatchSize (map (.id) fleetOwners)
  unless (Map.null driverAssocs) $
    QFDAExtra.updateEnableCashRideForAssociations (Just enableCashRide) syncBatchSize (Map.elems driverAssocs)
  unless (null directDriverIds) $
    QFDAExtra.updateEnableCashRideForDriversWithSync (Just enableCashRide) syncBatchSize directDriverIds
  pure Success

unlinkVehicleFromDriver :: DM.Merchant -> Id DP.Person -> Text -> Context.City -> DP.Role -> Flow (Maybe Text)
unlinkVehicleFromDriver merchant personId vehicleNo opCity role = do
  driver <-
    QPerson.findById personId
      >>= fromMaybeM (PersonDoesNotExist personId.getId)
  mbVehicle <- QVehicle.findById driver.id
  let isNotVipOfficer = maybe True ((/=) DV.VIP_OFFICER . (.variant)) mbVehicle
  unless (merchant.id == driver.merchantId) $ throwError (PersonDoesNotExist personId.getId)
  rc <- RCQuery.findLastVehicleRCWrapper vehicleNo >>= fromMaybeM (RCNotFound vehicleNo)
  driverInfo <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  SGuard.withOnboardingAction transporterConfig (maybe (SGuard.ActorDriver personId) (\fleetOwnerId -> SGuard.ActorFleetAndDriver (Id fleetOwnerId) personId) rc.fleetOwnerId) SGuard.UnlinkVehicle (SGuard.TargetDriver personId) $ do
    when (transporterConfig.deactivateRCOnUnlink == Just True) $ DomainRC.deactivateCurrentRC transporterConfig personId
    void $ QRCAssociation.endAssociationForRC personId rc.id
    when ((driverInfo.onboardingVehicleCategory /= Just DVC.BUS && isNotVipOfficer) && transporterConfig.disableDriverWhenUnlinkingVehicle == Just True) $
      unless (transporterConfig.unifiedOnboardingFlagsRecompute == Just True) $
        Analytics.updateEnabledVerifiedStateWithAnalytics (Just driverInfo) transporterConfig personId False (Just False)
  logTagInfo (show role <> " -> unlinkVehicle : ") (show personId)
  pure rc.fleetOwnerId

---------------------------------------------------------------------
postDriverFleetRemoveVehicle ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Text ->
  Maybe Text ->
  Flow APISuccess
postDriverFleetRemoveVehicle merchantShortId _ fleetOwnerId_ vehicleNo mbRequestorId = do
  void $ FleetAccess.checkRequestorAccessToFleet False mbRequestorId fleetOwnerId_
  merchant <- findMerchantByShortId merchantShortId
  DCommon.checkFleetOwnerVerification fleetOwnerId_ merchant.fleetOwnerEnabledCheck
  vehicle <- QVehicle.findByRegistrationNo vehicleNo
  whenJust vehicle $ \veh -> do
    isFleetDriver <- FDV.findByDriverIdAndFleetOwnerId veh.driverId fleetOwnerId_ True
    when (isJust isFleetDriver) $ throwError (InvalidRequest "Vehicle is linked/active to a fleet driver, please deactivate/unlink the vehicle from the driver before removing it.")
  vehicleRC <- RCQuery.findLastVehicleRCWrapper vehicleNo >>= fromMaybeM (VehicleDoesNotExist vehicleNo)
  unless (isJust vehicleRC.fleetOwnerId && vehicleRC.fleetOwnerId == Just fleetOwnerId_) $ throwError (FleetOwnerVehicleMismatchError fleetOwnerId_)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant Nothing
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  unlinkedDriverIds <- SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleet $ Id fleetOwnerId_) SGuard.UnlinkVehicle (SGuard.TargetVehicle vehicleNo) $ do
    associations <- QRCAssociation.findAllActiveAssociationByRCId vehicleRC.id ----- Here ending all the association of the vehicle with the fleet drivers
    unlinkedDriverIds <- forM associations $ \assoc -> do
      isFleetDriver <- FDV.findByDriverIdAndFleetOwnerId assoc.driverId fleetOwnerId_ True
      if isJust isFleetDriver
        then QRCAssociation.endAssociationForRC assoc.driverId vehicleRC.id $> Just assoc.driverId
        else pure Nothing
    RCQuery.upsert (updatedVehicleRegistrationCertificate vehicleRC)
    endFleetRCAssociationIfPossible (Id fleetOwnerId_) vehicleRC.id
    pure (catMaybes unlinkedDriverIds)
  fork "Fleet vehicle remove notification" $ do
    unlinkedDrivers <- catMaybes <$> mapM QPerson.findById unlinkedDriverIds
    SOnboardingComms.notifyOnVehicleFleetUnlink merchantOpCityId vehicleNo (Just fleetOwnerId_) unlinkedDrivers
  pure Success
  where
    updatedVehicleRegistrationCertificate DVRC.VehicleRegistrationCertificate {..} = DVRC.VehicleRegistrationCertificate {fleetOwnerId = Nothing, ..}

postDriverAddRidePayoutAccountNumber ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.AddRidePayoutAccountNumberReq ->
  Flow APISuccess
postDriverAddRidePayoutAccountNumber merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  now <- getCurrentTime
  mobileNumberHash <- getDbHash req.driverMobileNumber
  let lookupRoles = [DP.DRIVER, DP.FLEET_OWNER, DP.FLEET_BUSINESS]
  mbPerson <- QPersonExtra.findByMobileNumberAndMerchantAndRoles req.driverMobileNumberCountryCode mobileNumberHash merchant.id lookupRoles
  person <-
    case mbPerson of
      Nothing -> do
        void $
          DRBReg.auth
            merchantShortId
            opCity
            (Common.AuthReq req.driverMobileNumber req.driverMobileNumberCountryCode req.driverName)
        QPersonExtra.findByMobileNumberAndMerchantAndRoles req.driverMobileNumberCountryCode mobileNumberHash merchant.id lookupRoles >>= fromMaybeM (DriverNotFound req.driverMobileNumber)
      Just p -> do
        whenJust req.driverName $ \name -> QPerson.updateName name p.id
        return p
  bankAccountNumber <- encrypt `mapM` req.accountNumber
  bankIfscCode <- encrypt `mapM` req.ifscCode
  rc <- RCQuery.findLastVehicleRCWrapper req.vehicleRegistrationNumber >>= fromMaybeM (RCNotFound req.vehicleRegistrationNumber)
  mbAlreadyExists <- QDRPB.findByRcId rc.id
  id <- generateGUID
  let driverRidePayoutBankAccount =
        DRPB.DriverRidePayoutBankAccount
          { bankAccountNumber = bankAccountNumber,
            bankIfscCode = bankIfscCode,
            driverId = person.id,
            id = maybe id (.id) mbAlreadyExists,
            rcId = rc.id,
            merchantId = Just merchant.id,
            merchantOperatingCityId = Just merchantOpCity.id,
            createdAt = now,
            updatedAt = now,
            vehicleBalance = req.vehicleBalance <|> (mbAlreadyExists >>= (.vehicleBalance)),
            vehicleBalanceAdjustmentPercentage = req.vehicleBalanceAdjustmentPercentage <|> (mbAlreadyExists >>= (.vehicleBalanceAdjustmentPercentage))
          }
  case mbAlreadyExists of
    Just _ -> QDRPB.updateByPrimaryKey driverRidePayoutBankAccount
    Nothing -> QDRPB.create driverRidePayoutBankAccount

  case (req.accountNumber, req.ifscCode) of
    (Just accountNumber, Just ifscCode) -> do
      let payoutVpa = accountNumber <> "@" <> ifscCode <> ".ifsc.npci"
      if DCommon.checkFleetOwnerRole person.role
        then FOI.updatePayoutVpaAndStatus (Just payoutVpa) (Just DFOI.MANUALLY_ADDED) person.id
        else QDriverInfo.updatePayoutVpaAndStatusByDriverIds (Just payoutVpa) (Just DI.MANUALLY_ADDED) [person.id]
    _ -> pure ()
  pure Success

---------------------------------------------------------------------
postDriverFleetAddVehicles ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.CreateVehiclesReq ->
  Flow Common.APISuccessWithUnprocessedEntities
postDriverFleetAddVehicles merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  requestorId <- case req.requestorId of
    Nothing -> throwError $ FleetOwnerOrOperatorIdRequired
    Just id -> pure id
  mbRequestedPerson <- QPerson.findById (Id requestorId)
  rcReq <- readVehiclesCsv transporterConfig merchantOpCity req.file
  let processVehicle func =
        foldlM
          ( \unprocessedEntities (registerRcReq, _, _, mbCountryCode, mbFleetNo, mbDriverNo) -> do
              currProcessEntity <- func (registerRcReq, mbCountryCode, mbFleetNo, mbDriverNo)
              case currProcessEntity of
                Left err -> return $ unprocessedEntities <> [err]
                Right _ -> return unprocessedEntities
          )
          []
          rcReq
  case mbRequestedPerson of
    Nothing -> do
      -- A row without phone numbers goes under the fleet named in the request; the owner's own number and country code stand in.
      mbFleetNoFallback <- forM req.fleetOwnerId $ \fleetOwnerId -> do
        FleetAccess.FleetOwnerInfo {fleetOwner} <- FleetAccess.checkRequestorAccessToFleet False Nothing fleetOwnerId
        unless (fleetOwner.merchantId == merchant.id && fleetOwner.merchantOperatingCityId == merchantOpCity.id) $
          throwError (FleetOwnerNotFound fleetOwnerId)
        fleetNo <- mapM decrypt fleetOwner.mobileNumber >>= fromMaybeM (InvalidRequest "Fleet owner has no mobile number")
        pure (fleetNo, fleetOwner.mobileCountryCode)
      let autoApproved = transporterConfig.autoApproveOnAdminUpload == Just True
      unprocessedRCAdditionEntities <- processVehicle (processVehicleByOperatorOrAdmin merchant transporterConfig merchantOpCity requestorId mbFleetNoFallback autoApproved)
      pure Common.APISuccessWithUnprocessedEntities {unprocessedEntities = unprocessedRCAdditionEntities}
    Just requestedPerson ->
      case requestedPerson.role of
        role | DCommon.checkFleetOwnerRole role -> do
          fleetOwnerId <- maybe (pure requestorId) (\val -> if requestorId == val then pure requestorId else throwError AccessDenied) req.fleetOwnerId
          DCommon.checkFleetOwnerVerification fleetOwnerId merchant.fleetOwnerEnabledCheck
          unprocessedVehicleRouteMappingEntities <-
            if transporterConfig.requireRouteMappingInVehicle
              then processVehicleRouteMappings merchant merchantOpCity fleetOwnerId rcReq
              else pure []
          unprocessedRCAdditionEntities <- processVehicle (processVehicleByFleetOwner merchant transporterConfig merchantOpCity requestorId requestedPerson)
          pure Common.APISuccessWithUnprocessedEntities {unprocessedEntities = unprocessedVehicleRouteMappingEntities <> unprocessedRCAdditionEntities}
        DP.OPERATOR -> do
          unprocessedRCAdditionEntities <- processVehicle (processVehicleByOperatorOrAdmin merchant transporterConfig merchantOpCity requestorId Nothing False)
          pure Common.APISuccessWithUnprocessedEntities {unprocessedEntities = unprocessedRCAdditionEntities}
        _ -> throwError $ InvalidRequest "Invalid Data"
  where
    processVehicleRouteMappings :: DM.Merchant -> DMOC.MerchantOperatingCity -> Text -> [(Common.RegisterRCReq, DbHash, [DRoute.Route], Maybe Text, Maybe Text, Maybe Text)] -> Flow [Text]
    processVehicleRouteMappings merchant merchantOpCity fleetOwnerId rows =
      foldlM
        ( \unprocessedEntities (registerRcReq, vehicleNumberHash, routes, _, _, _) -> do
            unprocessedVehicleRouteMapping <-
              mapM
                ( \route -> do
                    VRM.findOneMapping vehicleNumberHash route.code
                      >>= \case
                        Just vehicleRouteMapping ->
                          if not vehicleRouteMapping.blocked && vehicleRouteMapping.fleetOwnerId.getId /= fleetOwnerId
                            then pure $ Just ("Vehicle Route Mapping for Vehicle: " <> registerRcReq.vehicleRegistrationCertNumber <> ", Route: " <> route.code <> "is linked to another fleet, please delink and try again.")
                            else
                              withTryCatch
                                "buildVehicleRouteMapping"
                                (buildVehicleRouteMapping (Id fleetOwnerId) merchant.id merchantOpCity.id registerRcReq.vehicleRegistrationCertNumber route)
                                >>= \case
                                  Left err -> return $ Just ("Failed to Add Vehicle Route Mapping for Vehicle: " <> registerRcReq.vehicleRegistrationCertNumber <> ", Route: " <> route.code <> ", Error: " <> (T.pack $ displayException err))
                                  Right _ -> pure Nothing
                        Nothing ->
                          withTryCatch
                            "buildVehicleRouteMapping"
                            (buildVehicleRouteMapping (Id fleetOwnerId) merchant.id merchantOpCity.id registerRcReq.vehicleRegistrationCertNumber route)
                            >>= \case
                              Left err -> return $ Just ("Failed to Add Vehicle Route Mapping for Vehicle: " <> registerRcReq.vehicleRegistrationCertNumber <> ", Route: " <> route.code <> ", Error: " <> (T.pack $ displayException err))
                              Right _ -> pure Nothing
                )
                routes
            return $ unprocessedEntities <> catMaybes unprocessedVehicleRouteMapping
        )
        []
        rows

    processVehicleByFleetOwner :: DM.Merchant -> DTCConfig.TransporterConfig -> DMOC.MerchantOperatingCity -> Text -> DP.Person -> (Common.RegisterRCReq, Maybe Text, Maybe Text, Maybe Text) -> Flow (Either Text ())
    processVehicleByFleetOwner merchant transporterConfig merchantOpCity requestorId requestedPerson (registerRcReq, mbCountryCode, mbFleetNo, mbDriverNo) = do
      decryptedMobileNumber <- mapM decrypt requestedPerson.mobileNumber
      case decryptedMobileNumber of
        Nothing -> pure $ Left $ "Person do not have a mobile number " <> requestedPerson.id.getId
        Just mobileNumber ->
          case (mbFleetNo, mbDriverNo) of
            (Nothing, Nothing) -> handleAddVehicleWithTry merchant transporterConfig (requestedPerson.mobileCountryCode <|> mbCountryCode) requestorId registerRcReq mobileNumber Nothing (Just Common.FLEET) merchantOpCity False -- Add vehicles under requested fleet
            (Nothing, Just driverNo) -> handleAddVehicleWithTry merchant transporterConfig mbCountryCode requestorId registerRcReq driverNo (Just mobileNumber) (Just DCommonRole.DRIVER) merchantOpCity False -- Map driver <-> vehicle under requested fleet
            (_, _) -> pure $ Left $ "Unable to add Vehicle (" <> registerRcReq.vehicleRegistrationCertNumber <> "): Invalid request"

    processVehicleByOperatorOrAdmin :: DM.Merchant -> DTCConfig.TransporterConfig -> DMOC.MerchantOperatingCity -> Text -> Maybe (Text, Maybe Text) -> Bool -> (Common.RegisterRCReq, Maybe Text, Maybe Text, Maybe Text) -> Flow (Either Text ())
    processVehicleByOperatorOrAdmin merchant transporterConfig merchantOpCity requestorId mbFleetNoFallback autoApproved (registerRcReq, mbCountryCode, mbFleetNo, mbDriverNo) =
      case (mbFleetNo, mbDriverNo) of
        (Nothing, Nothing) -> case mbFleetNoFallback of
          Just (fleetNo, mbFleetCountryCode) -> handleAddVehicleWithTry merchant transporterConfig (mbFleetCountryCode <|> mbCountryCode) requestorId registerRcReq fleetNo (Just fleetNo) (Just Common.FLEET) merchantOpCity autoApproved -- Add vehicles under the fleet named in the request
          Nothing -> pure $ Left $ "Unable to add Vehicle (" <> registerRcReq.vehicleRegistrationCertNumber <> "): Neither fleet nor driver phone number provided"
        (Just fleetNo, Nothing) -> handleAddVehicleWithTry merchant transporterConfig mbCountryCode requestorId registerRcReq fleetNo (Just fleetNo) (Just Common.FLEET) merchantOpCity autoApproved -- Add vehicles under fleet
        (Nothing, Just driverNo) -> handleAddVehicleWithTry merchant transporterConfig mbCountryCode requestorId registerRcReq driverNo Nothing (Just DCommonRole.DRIVER) merchantOpCity autoApproved -- Add vehicles under DCO
        (Just fleetNo, Just driverNo) -> handleAddVehicleWithTry merchant transporterConfig mbCountryCode requestorId registerRcReq driverNo (Just fleetNo) (Just DCommonRole.DRIVER) merchantOpCity autoApproved -- Map driver <-> vehicle under fleet
    handleAddVehicleWithTry ::
      DM.Merchant ->
      DTCConfig.TransporterConfig ->
      Maybe Text ->
      Text ->
      Common.RegisterRCReq ->
      Text ->
      Maybe Text ->
      Maybe Common.Role ->
      DMOC.MerchantOperatingCity ->
      Bool ->
      Flow (Either Text ())
    handleAddVehicleWithTry merchant transporterConfig mbCountryCode requestorId registerRcReq phoneNo mbFleetNo mbRole merchantOpCity autoApproved = do
      result <- withTryCatch "handleAddVehicleWithTry" $ do
        let mobileCountryCode = fromMaybe (P.getCountryMobileCode merchantOpCity.country) (DCommon.appendPlusInMobileCountryCode mbCountryCode)
        let addVehicleReq = convertToAddVehicleReq registerRcReq
        runRequestValidation (Common.validateAddVehicleReq transporterConfig.preProcessDocumentIdentifiers) addVehicleReq
        MobileValidation.validateMobileNumber transporterConfig phoneNo mobileCountryCode merchantOpCity.country
        whenJust mbFleetNo $ \fleetNo -> MobileValidation.validateMobileNumber transporterConfig fleetNo mobileCountryCode merchantOpCity.country

        when transporterConfig.enableExistingVehicleInBulkUpload $
          isVehicleAlreadyAssociatedWithFleetOrDriver addVehicleReq.registrationNo

        mbFleetOwnerId <- case mbFleetNo of
          Just fleetNo -> do
            phoneHash <- getDbHash fleetNo
            QPerson.findByMobileNumberAndMerchantAndRoles mobileCountryCode phoneHash merchant.id [DP.FLEET_OWNER, DP.FLEET_BUSINESS] >>= fromMaybeM (FleetOwnerNotFound fleetNo) <&> (Just . (.id.getId))
          Nothing -> pure Nothing

        void $ postDriverFleetAddVehicleHelper True autoApproved merchant.shortId opCity phoneNo requestorId mbFleetOwnerId mbCountryCode mbRole addVehicleReq

      case result of
        Left e -> return $ Left $ "Unable to add Vehicle (" <> registerRcReq.vehicleRegistrationCertNumber <> "): " <> rowErrorMessage e
        Right _ -> return $ Right ()

    isVehicleAlreadyAssociatedWithFleetOrDriver :: Text -> Flow () -- checking vehicle present in the system or not
    isVehicleAlreadyAssociatedWithFleetOrDriver vehicleNo = do
      rc <- RCQuery.findLastVehicleRCWrapperWithApproved vehicleNo (Just True)
      case rc of
        Nothing -> throwError $ VehicleDoesNotExist vehicleNo
        Just rcert -> do
          case rcert.verificationStatus of
            Documents.VALID -> pure ()
            _ -> throwError $ VehicleNotVerified vehicleNo

    buildVehicleRouteMapping fleetOwnerId merchantId merchantOperatingCityId vehicleRegistrationNumber route = do
      now <- getCurrentTime
      vehicleNumber <- encrypt vehicleRegistrationNumber
      vehicleNumberHash <- getDbHash vehicleRegistrationNumber
      let vehicleRouteMapping =
            DVRM.VehicleRouteMapping
              { blocked = False,
                routeCode = route.code,
                createdAt = now,
                updatedAt = now,
                ..
              }
      VRM.upsert vehicleRouteMapping vehicleNumberHash

---------------------------------------------------------------------
postDriverFleetRemoveDriver ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Id Common.Driver ->
  Maybe Text ->
  Maybe Text ->
  Flow APISuccess
postDriverFleetRemoveDriver merchantShortId opCity requestorId driverId mbFleetOwnerId operatorCode = do
  (mbEntityRole, mbEntityId) <- validateRequestorRoleAndGetEntityId requestorId mbFleetOwnerId
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  merchantOpCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let personId = cast @Common.Driver @DP.Person driverId
  case (mbEntityRole, mbEntityId) of
    (Just DP.FLEET_OWNER, Just entityId) -> do
      when (merchant.overwriteAssociation == Just True && isNothing operatorCode) $ throwError (InvalidRequest "operatorCode is required")
      mbNewOperator <- forM operatorCode $ SA.resolveOperatorByCode merchantOpCityId

      Redis.withWaitAndLockRedis (driverAssociationC personId) 10 50000 $ do
        mbActiveAssociation <- SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver (Id entityId) personId) SGuard.UnlinkFromFleet (SGuard.TargetDriver personId) $ do
          -- Check if there's an active association before ending it (under the onboarding lock, so a
          -- consent that just completed is seen)
          mbActive <- FDV.findByDriverIdAndFleetOwnerId personId entityId True
          when (isNothing mbActive) $
            ensureRequestorHoldsDriver mbNewOperator personId =<< SA.checkFleetDriverAssociationIgnoringActive (Id entityId) personId
          -- The vehicle goes only if the driver was in this fleet; a pending invite doesn't make it the fleet's.
          when (isJust mbActive) $
            DomainRC.endRCAssociationsAndRemoveVehicle transporterConfig (DomainRC.FleetRC entityId) personId
          FDV.endFleetDriverAssociation entityId personId
          whenJust mbNewOperator $ linkDriverToNewOperator merchant merchantOpCity transporterConfig personId
          pure mbActive
        -- With a new operator the link already marked the driver INDIVIDUAL.
        when (isNothing mbNewOperator) $ SOnboardingComms.resetOnboardingAsIfNoFleet transporterConfig personId
        -- Only decrement analytics if there was an active association
        when (isJust mbActiveAssociation) $ do
          Analytics.handleDriverAnalyticsAndFlowStatus
            transporterConfig
            personId
            Nothing
            ( \_ -> do
                Analytics.decrementFleetOwnerAnalyticsActiveDriverCount transporterConfig (Just entityId) personId
            )
            ( \driverInfo -> do
                DDriverMode.decrementFleetOperatorStatusKeyForDriver DP.FLEET_OWNER entityId driverInfo.driverFlowStatus
            )
        -- Increment analytics for the new operator association, if one was created
        whenJust mbNewOperator $ \newOperator -> do
          adjustOperatorAnalytics transporterConfig personId newOperator.id.getId 1
          DOR.reassignDriverReferredByOperator merchantOpCityId personId newOperator.id
        when (isJust mbActiveAssociation) $
          fork "Driver fleet unlink notification" $ do
            driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
            let initiator = if requestorId == entityId then SOnboardingComms.ByFleetOwner else SOnboardingComms.ByAdmin
            SOnboardingComms.notifyOnDriverFleetUnlink merchantOpCityId driver entityId initiator
    (Just DP.OPERATOR, Just entityId) -> do
      mbNewOperator <- forM operatorCode $ SA.resolveOperatorByCode merchantOpCityId
      case mbNewOperator of
        Just newOperator | newOperator.id.getId == entityId -> throwError (InvalidRequest "Driver is already associated with this operator")
        _ ->
          Redis.withWaitAndLockRedis (driverAssociationC personId) 10 50000 $ do
            SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver (Id entityId) personId) SGuard.UnlinkFromOperator (SGuard.TargetDriver personId) $ do
              -- Check if there's an active association before ending it (under the onboarding lock)
              hasActiveAssociation <- DOV.existsByDriverIdAndOperatorId personId entityId True
              unless hasActiveAssociation $
                ensureRequestorHoldsDriver mbNewOperator personId =<< DOV.existsByDriverIdAndOperatorId personId entityId False
              DOV.endOperatorDriverAssociation entityId personId
              whenJust mbNewOperator $ linkDriverToNewOperator merchant merchantOpCity transporterConfig personId
              when hasActiveAssociation $ adjustOperatorAnalytics transporterConfig personId entityId (-1)
              whenJust mbNewOperator $ \newOperator -> adjustOperatorAnalytics transporterConfig personId newOperator.id.getId 1
            whenJust mbNewOperator $ \newOperator -> DOR.reassignDriverReferredByOperator merchantOpCityId personId newOperator.id
    _ -> throwError (InvalidRequest "Invalid Data")
  pure Success
  where
    driverAssociationC personId = "DriverOperatorAssociationChange:" <> personId.getId

    linkDriverToNewOperator merchant moc transporterConfig personId newOperator = do
      driverPerson <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
      SA.linkDriverToOperator merchant moc transporterConfig driverPerson newOperator

    -- For a requestor without an active link: only a pending invite lets it remove the driver, and it
    -- can't move a driver who is active elsewhere to an operator (the move would end that link).
    -- Called under the onboarding lock, so a concurrent move or consent can't change the holder after it.
    ensureRequestorHoldsDriver mbNewOperator personId hasPendingLink = do
      unless hasPendingLink $ throwError (InvalidRequest "Driver is not associated with the requestor")
      whenJust mbNewOperator $ \_ -> SA.ensureDriverNotActiveElsewhere personId

    adjustOperatorAnalytics = SA.adjustOperatorAnalytics

validateRequestorRoleAndGetEntityId :: Text -> Maybe Text -> Flow (Maybe DP.Role, Maybe Text)
validateRequestorRoleAndGetEntityId requestorId mbFleetOwnerId = do
  reqPerson <- QPerson.findById (Id requestorId)
  case reqPerson of
    Nothing -> do
      fleetOwnerOrOperatorId <- mbFleetOwnerId & fromMaybeM (InvalidRequest "fleetOwnerId required")
      fleetOwnerOrOperator <- QPerson.findById (Id fleetOwnerOrOperatorId) >>= fromMaybeM (PersonNotFound fleetOwnerOrOperatorId)
      case fleetOwnerOrOperator.role of
        role
          | DCommon.checkFleetOwnerRole role ->
            pure (Just DP.FLEET_OWNER, Just fleetOwnerOrOperatorId)
        DP.OPERATOR ->
          pure (Just DP.OPERATOR, Just fleetOwnerOrOperatorId)
        _ ->
          throwError (InvalidRequesterRole $ show fleetOwnerOrOperator.role)
    Just requestedPerson -> do
      case requestedPerson.role of
        role | DCommon.checkFleetOwnerRole role -> do
          -- Fleet Owner tries to do operation
          fleetOwnerid <- maybe (pure requestedPerson.id.getId) (\val -> if requestedPerson.id.getId == val then pure requestedPerson.id.getId else throwError AccessDenied) mbFleetOwnerId
          pure (Just DP.FLEET_OWNER, Just fleetOwnerid)
        DP.OPERATOR -> do
          case mbFleetOwnerId of
            Just fleetOwnerId -> do
              -- Operator tries to do operation on behalf of the fleet
              validateOperatorToFleetAssoc requestedPerson.id.getId fleetOwnerId
              pure (Just DP.FLEET_OWNER, Just fleetOwnerId)
            Nothing -> pure (Just DP.OPERATOR, Just requestedPerson.id.getId) -- Operator tries to do operation
        _ -> throwError (InternalError "Invalid Data")

validateFleetOwnerWithDriverAndVehicle :: Id DP.Person -> Text -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Flow ()
validateFleetOwnerWithDriverAndVehicle personId fleetOwnerId merchantId merchantOpCityId rcNo = do
  rc <- RCQuery.findLastVehicleRCWrapper rcNo >>= fromMaybeM (VehicleDoesNotExist rcNo)
  validateFleetOwnerWithDriverAndRc personId fleetOwnerId merchantId merchantOpCityId rc

-- | Same checks as 'validateFleetOwnerWithDriverAndVehicle' but against a specific RC row (avoids authorizing by latest-by-plate while mutating another 'rcId').
validateFleetOwnerWithDriverAndRc :: Id DP.Person -> Text -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> DVRC.VehicleRegistrationCertificate -> Flow ()
validateFleetOwnerWithDriverAndRc personId fleetOwnerId merchantId merchantOpCityId rc = do
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  isFleetDriver <- FDV.findByDriverIdAndFleetOwnerId personId fleetOwnerId True
  when (isNothing isFleetDriver) $ throwError DriverNotPartOfFleet
  unless (merchantId == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $
    throwError (PersonDoesNotExist personId.getId)
  unless (rc.fleetOwnerId == Just fleetOwnerId) $
    throwError (FleetOwnerVehicleMismatchError fleetOwnerId)

validateOperatorWithDriver :: Id DP.Person -> Text -> Flow ()
validateOperatorWithDriver personId operatorId = do
  isDriverOperator <- DDriver.checkDriverOperatorAssociation personId (Id operatorId)
  when (not isDriverOperator) $ throwError DriverNotPartOfOperator

---------------------------------------------------------------------
getDriverFleetTotalEarning ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Flow Common.FleetTotalEarningResponse
getDriverFleetTotalEarning _merchantShortId _ fleetOwnerId mbFrom mbTo = do
  merchant <- findMerchantByShortId _merchantShortId
  now <- getCurrentTime
  let defaultFrom = UTCTime (utctDay now) 0
      from = fromMaybe defaultFrom mbFrom
      to = fromMaybe now mbTo
  (totalEarning, totalDistanceTravelled, completedRides, cancelledRides) <- CQRide.totalRidesStatsInFleet (Just fleetOwnerId) from to
  totalVehicle <- VRCQuery.countAllActiveRCForFleet fleetOwnerId merchant.id
  let totalRides = completedRides + cancelledRides
  let conversionRate = if totalRides == 0 then 0 else fromIntegral completedRides / fromIntegral totalRides
  let cancellationRate = if totalRides == 0 then 0 else fromIntegral cancelledRides / fromIntegral totalRides
  pure $ Common.FleetTotalEarningResponse {totalDistanceTravelled = fromIntegral totalDistanceTravelled / 1000.0, totalRides = completedRides, ..}

---------------------------------------------------------------------
getDriverFleetVehicleEarning ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Flow Common.FleetEarningListRes
getDriverFleetVehicleEarning _merchantShortId _ fleetOwnerId mbVehicleNumber mbLimit mbOffset mbFrom mbTo = do
  now <- getCurrentTime
  let defaultFrom = UTCTime (utctDay now) 0
      from = fromMaybe defaultFrom mbFrom
      to = fromMaybe now mbTo
  merchant <- findMerchantByShortId _merchantShortId
  listOfAllRc <- getListOfVehicles mbVehicleNumber fleetOwnerId mbLimit mbOffset Nothing merchant.id Nothing Nothing
  res <- forM listOfAllRc $ \rc -> do
    rcNo <- decrypt rc.certificateNumber
    (totalEarning, distanceTravelled, totalRides, cancelledRides, duration) <- CQRide.fleetStatsByVehicle fleetOwnerId rcNo from to
    let totalDuration = calculateTimeDifference duration
    pure $
      Common.FleetEarningRes
        { driverId = Nothing,
          driverName = Nothing,
          totalRides = totalRides,
          totalEarning = totalEarning,
          vehicleNo = Just rcNo,
          status = Nothing,
          vehicleType = DCommon.castVehicleVariantDashboard rc.vehicleVariant,
          totalDuration = totalDuration,
          distanceTravelled = fromIntegral distanceTravelled / 1000.0,
          driverPhoneNo = Nothing,
          cancelledRides = cancelledRides
        }
  let summary = Common.Summary {totalCount = 10000, count = length res}
  pure $ Common.FleetEarningListRes {fleetEarningRes = res, summary}

calculateTimeDifference :: Int -> Common.TotalDuration
calculateTimeDifference diffTime = Common.TotalDuration {..}
  where
    diffTimeInSeconds :: Double
    diffTimeInSeconds = realToFrac diffTime

    hours :: Int
    hours = floor (diffTimeInSeconds / 3600)

    remainingSeconds :: Double
    remainingSeconds = diffTimeInSeconds - fromIntegral (hours * 3600)

    minutes :: Int
    minutes = floor (remainingSeconds / 60)

getListOfVehicles :: Maybe Text -> Text -> Maybe Int -> Maybe Int -> Maybe Common.FleetVehicleStatus -> Id DM.Merchant -> Maybe Text -> Maybe Text -> Flow [DVRC.VehicleRegistrationCertificate]
getListOfVehicles mbVehicleNo fleetOwnerId mbLimit mbOffset mbStatus merchantId mbSearchString statusAwareVehicleNo = do
  let limit = fromIntegral $ min 10 $ fromMaybe 5 mbLimit
      offset = fromIntegral $ fromMaybe 0 mbOffset
  case mbVehicleNo of
    Just vehicleNo -> RCQuery.partialFindLastVehicleRCFleet vehicleNo fleetOwnerId limit offset
    Nothing -> do
      case mbStatus of
        -- This Status is Associated with Driver and
        Just Common.Active -> RCQuery.findAllActiveRCForFleetByLimitOffset fleetOwnerId merchantId limit offset mbSearchString statusAwareVehicleNo
        Just Common.InActive -> RCQuery.findAllInactiveRCForFleet fleetOwnerId limit offset merchantId statusAwareVehicleNo
        -- This Status is only Associated purely with RCs and Not Associated with any Driver

        -- make changes here for onride and tripassigned
        Just Common.OnRide -> RCQuery.findAllVehicleByStatusForFleetByLimitOffset fleetOwnerId merchantId limit offset mbSearchString statusAwareVehicleNo DTT.IN_PROGRESS
        Just Common.TripAssigned -> RCQuery.findAllVehicleByStatusForFleetByLimitOffset fleetOwnerId merchantId limit offset mbSearchString statusAwareVehicleNo DTT.TRIP_ASSIGNED
        Just Common.Valid -> RCQuery.findAllRCByStatusForFleet fleetOwnerId (Just $ castFleetVehicleStatus mbStatus) limit offset merchantId statusAwareVehicleNo
        Just Common.Invalid -> RCQuery.findAllRCByStatusForFleet fleetOwnerId (Just $ castFleetVehicleStatus mbStatus) limit offset merchantId statusAwareVehicleNo
        Just Common.Pending -> RCQuery.findAllRCByStatusForFleet fleetOwnerId (Just $ castFleetVehicleStatus mbStatus) limit offset merchantId statusAwareVehicleNo
        Nothing -> RCQuery.findAllRCByStatusForFleet fleetOwnerId Nothing limit offset merchantId statusAwareVehicleNo

castFleetVehicleStatus :: Maybe Common.FleetVehicleStatus -> Documents.VerificationStatus
castFleetVehicleStatus = \case
  Just Common.Pending -> Documents.PENDING
  Just Common.Invalid -> Documents.INVALID
  _ -> Documents.VALID

---------------------------------------------------------------------
getDriverFleetDriverEarning ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Bool ->
  Maybe Common.SortOn ->
  Flow Common.FleetEarningListRes
getDriverFleetDriverEarning merchantShortId _ fleetOwnerId mbMobileCountryCode mbDriverPhNo mbLimit mbOffset mbFrom mbTo mbSortDesc mbSortOn = do
  now <- getCurrentTime
  let defaultFrom = UTCTime (utctDay now) 0
      from = fromMaybe defaultFrom mbFrom
      to = fromMaybe now mbTo
  merchant <- findMerchantByShortId merchantShortId
  rideIds <- findIdsByFleetOwner (Just fleetOwnerId) from to
  driverId <- case mbDriverPhNo of
    Just driverPhNo -> do
      mobileNumberHash <- getDbHash driverPhNo
      let countryCode = fromMaybe (P.getCountryMobileCode merchant.country) (DCommon.appendPlusInMobileCountryCode mbMobileCountryCode)
      driver <- B.runInReplica $ QPerson.findByMobileNumberAndMerchantAndRole countryCode mobileNumberHash merchant.id DP.DRIVER >>= fromMaybeM (InvalidRequest "Person not found")
      fleetDriverAssociation <- FDV.findByDriverIdAndFleetOwnerId driver.id fleetOwnerId True
      when (isNothing fleetDriverAssociation) $ throwError (DriverNotLinkedToFleet driver.id.getId)
      pure $ Just driver.id
    Nothing -> pure Nothing
  driverStatsList <- CQRide.fleetStatsByDriver rideIds driverId from to mbLimit mbOffset mbSortDesc mbSortOn
  let driverStatsMap = Map.fromList [(driverStatsId, stats) | stats <- driverStatsList, Just driverStatsId <- [stats.driverId']]
      driverIds = Map.keys driverStatsMap

  -- Fetch driver information only for drivers in the stats list
  driverListWithInfo <- QPerson.findAllPersonAndDriverInfoWithDriverIds driverIds

  -- Process each driver with their corresponding stats
  res <- forM driverListWithInfo $ \(driver, driverInfo') -> do
    -- Common data preparation for all drivers
    let driverName = driver.firstName <> " " <> fromMaybe "" driver.lastName
    mobileNumber <- mapM decrypt driver.mobileNumber

    let statsData = Map.lookup (driver.id) driverStatsMap
    pure $
      Common.FleetEarningRes
        { driverId = Just $ cast @DP.Person @Common.Driver driver.id,
          driverName = Just driverName,
          status = Just $ castDriverStatus driverInfo'.mode,
          vehicleNo = Nothing,
          vehicleType = Nothing,
          driverPhoneNo = mobileNumber,
          totalRides = maybe 0 (.completedRides) statsData,
          totalEarning = maybe 0 (.totalEarnings) statsData,
          totalDuration = calculateTimeDifference $ maybe 0 (.totalDuration) statsData,
          distanceTravelled = maybe 0 (\stats -> fromIntegral stats.totalDistanceTravelled / 1000.0) statsData,
          cancelledRides = maybe 0 (.cancelledRides) statsData
        }
  let summary = Common.Summary {totalCount = 10000, count = length res}
  pure $ Common.FleetEarningListRes {fleetEarningRes = res, summary}

castDriverStatus :: Maybe DrInfo.DriverMode -> Common.DriverMode
castDriverStatus = \case
  Just DrInfo.ONLINE -> Common.ONLINE
  Just DrInfo.OFFLINE -> Common.OFFLINE
  Just DrInfo.SILENT -> Common.SILENT
  Nothing -> Common.OFFLINE

---------------------------------------------------------------------
getDriverFleetStatus :: ShortId DM.Merchant -> Context.City -> Text -> Maybe Text -> Flow Common.DriverStatusRes
getDriverFleetStatus merchantShortId opCity requestorId mbFleetOwnerId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let allowCacheDriverFlowStatus = transporterConfig.analyticsConfig.allowCacheDriverFlowStatus
  unless allowCacheDriverFlowStatus $ throwError (InvalidRequest "Cache driver flow status is not allowed in this merchant")
  (mbEntityRole, mbEntityId) <- validateRequestorRoleAndGetEntityId requestorId mbFleetOwnerId
  (entityRole, entityId) <- (,) <$> mbEntityRole <*> mbEntityId & fromMaybeM AccessDenied
  let allKeys = DDF.allKeys entityId
  logTagInfo "DriverStatus" $ "Checking Redis for keys: " <> show allKeys <> ", entityRole: " <> show entityRole <> ", entityId: " <> entityId
  redisCounts <-
    mapM
      ( \key ->
          Redis.get @Int key >>= \v -> do
            logTagInfo "DriverStatus" $ "Redis.get " <> key <> " => " <> show v
            pure v
      )
      allKeys
  if all isJust redisCounts
    then do
      logTagInfo "DriverStatus" $ "Cache hit for all statuses for entityId: " <> entityId <> ", counts: " <> show redisCounts
      pure $ SDF.toDriverStatusRes (zip (map Just DDF.statusList) (map (fromMaybe 0) redisCounts))
    else do
      logTagInfo "DriverStatus" $ "Cache miss for some statuses for entityId: " <> entityId <> ". Checking inProgress key. Redis counts: " <> show redisCounts
      SDF.handleCacheMissForDriverFlowStatus entityRole entityId allKeys

---------------------------------------------------------------------
getDriverFleetDriverVehicleAssociation ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Flow Common.DrivertoVehicleAssociationRes
getDriverFleetDriverVehicleAssociation merchantShortId _opCity fleetOwnerId mbLimit mbOffset mbCountryCode mbPhoneNo mbVehicleNo mbStatus mbFrom mbTo = do
  merchant <- findMerchantByShortId merchantShortId
  DCommon.checkFleetOwnerVerification fleetOwnerId merchant.fleetOwnerEnabledCheck
  (listOfAllDrivers, _, _) <- getListOfDrivers mbCountryCode mbPhoneNo fleetOwnerId merchant.id Nothing mbLimit mbOffset Nothing Nothing Nothing
  listOfAllVehicle <- getListOfVehicles mbVehicleNo fleetOwnerId mbLimit mbOffset Nothing merchant.id Nothing Nothing
  listItems <- createDriverVehicleAssociationListItem listOfAllDrivers listOfAllVehicle
  let filteredItems = filter (.isRcAssociated) listItems
  let summary = Common.Summary {totalCount = 10000, count = length filteredItems}
  pure $ Common.DrivertoVehicleAssociationRes {fleetOwnerId = fleetOwnerId, listItem = filteredItems, summary = summary}
  where
    createDriverVehicleAssociationListItem :: (CacheFlow m r, EsqDBFlow m r, EncFlow m r, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m) => [FleetDriverAssociation] -> [DVRC.VehicleRegistrationCertificate] -> m [Common.DriveVehicleAssociationListItem]
    createDriverVehicleAssociationListItem fdaList vrcaList = do
      now <- getCurrentTime
      let defaultFrom = UTCTime (utctDay now) 0
          from = fromMaybe defaultFrom mbFrom
          to = fromMaybe now mbTo
      fmap concat $
        forM fdaList $ \fda -> do
          forM vrcaList $ \vrca -> do
            let driverId = fda.driverId
            driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
            let driverName = Just driver.firstName
                firstName = Just driver.firstName
                middleName = driver.middleName
                lastName = driver.lastName
                conductorName = driver.lastName
            driverInfo' <- QDriverInfo.findById (cast driverId) >>= fromMaybeM DriverInfoNotFound
            decryptedVehicleRC <- decrypt vrca.certificateNumber
            rcAssociation <- QRCAssociation.findLinkedByRCIdAndDriverId driverId vrca.id now
            let vehicleType = DCommon.castVehicleVariantDashboard vrca.vehicleVariant
            (completedRides, earning) <- case mbStatus of
              Just True -> do
                rides <- CQRide.totalRidesByFleetOwnerPerVehicleAndDriver (Just fleetOwnerId) decryptedVehicleRC driverId from to
                earnings <- CQRide.totalEarningsByFleetOwnerPerVehicleAndDriver (Just fleetOwnerId) decryptedVehicleRC driverId from to
                pure (rides, earnings)
              _ -> pure (0, 0)
            let isDriverActive = fda.isActive
            let isRcAssociated = isJust rcAssociation
            driverPhoneNo <- mapM decrypt driver.mobileNumber
            let listItem =
                  Common.DriveVehicleAssociationListItem
                    { vehicleNo = Just decryptedVehicleRC,
                      status = Just $ castDriverStatus driverInfo'.mode,
                      driverId = Just driverId.getId,
                      createdAt = (.createdAt) <$> rcAssociation,
                      verificationDocsStatus = Nothing,
                      isDriverOnRide = Nothing,
                      isDriverOnPickup = Nothing,
                      upcomingRouteCode = Nothing,
                      ..
                    }
            pure listItem

getListOfDrivers :: Maybe Text -> Maybe Text -> Text -> Id DM.Merchant -> Maybe Bool -> Maybe Int -> Maybe Int -> Maybe Common.DriverMode -> Maybe Text -> Maybe Text -> Flow ([FleetDriverAssociation], [DP.Person], [DI.DriverInformation])
getListOfDrivers _ mbDriverPhNo fleetOwnerId _ mbIsActive mbLimit mbOffset mbMode mbName mbSearchString = do
  let limit = min 10 $ fromMaybe 5 mbLimit
      offset = fromMaybe 0 mbOffset

  mobileNumberHash <- case mbSearchString of
    Just _ -> pure Nothing
    Nothing -> case mbDriverPhNo of
      Just phNo -> Just <$> getDbHash phNo
      Nothing -> pure Nothing

  let mode = castDashboardDriverStatus <$> mbMode
  driverAssociationAndInfo <- FDV.findAllActiveDriverByFleetOwnerIdWithDriverInfo fleetOwnerId limit offset mobileNumberHash mbName mbSearchString mbIsActive mode
  let (fleetDriverAssociation, person, driverInformation) = unzip3 driverAssociationAndInfo
  return (fleetDriverAssociation, person, driverInformation)

castDashboardDriverStatus :: Common.DriverMode -> DrInfo.DriverMode
castDashboardDriverStatus = \case
  Common.ONLINE -> DrInfo.ONLINE
  Common.OFFLINE -> DrInfo.OFFLINE
  Common.SILENT -> DrInfo.SILENT

buildFleetOwnerNameMap :: Map.Map Text (Text, Maybe Text) -> [Text] -> Flow (Map.Map Text (Text, Maybe Text))
buildFleetOwnerNameMap currentMap ownerIds = do
  let missingOwnerIds = filter (`Map.notMember` currentMap) ownerIds
  missingOwners <- QPersonExtra.findAllByPersonIds missingOwnerIds
  missingOwnerInfos <- mapM (\fleetOwner -> (fleetOwner.id.getId,) <$> (FOI.findByPrimaryKey fleetOwner.id)) missingOwners
  let missingOwnerInfoMap = Map.fromList missingOwnerInfos
  let missingOwnerMap =
        Map.fromList $
          map
            ( \fleetOwner ->
                let mbFleetOwnerInfo = Map.lookup fleetOwner.id.getId missingOwnerInfoMap >>= identity
                 in (fleetOwner.id.getId, (fleetOwner.firstName <> maybe "" (" " <>) fleetOwner.lastName, mbFleetOwnerInfo >>= (.fleetName)))
            )
            missingOwners
  pure $ currentMap <> missingOwnerMap

---------------------------------------------------------------------

getDriverFleetDriverAssociation :: ShortId DM.Merchant -> Context.City -> Maybe Bool -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe UTCTime -> Maybe UTCTime -> Maybe Common.DriverMode -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe Bool -> Maybe Bool -> Maybe Text -> Maybe Bool -> Maybe Bool -> Maybe Text -> Maybe Bool -> Maybe Text -> Flow Common.DrivertoVehicleAssociationResT
getDriverFleetDriverAssociation merchantShortId opCity mbIsActive mbLimit mbOffset mbCountryCode mbDriverPhNo mbStats mbFrom mbTo mbMode mbName mbSearchString mbFleetOwnerId mbRequestorId hasFleetMemberHierarchy isRequestorFleerOwner mbHasRequestReason mbServiceTier mbEnabled mbApproved mbDriverId mbPickLatestDoc mbCities = do
  requestorId <- mbRequestorId & fromMaybeM (InvalidRequest "Requestor ID is required")
  let effectiveFleetOwnerId =
        if isRequestorFleerOwner == Just True
          then Just requestorId
          else mbFleetOwnerId
      fleetOwnerIds = maybeToList effectiveFleetOwnerId
  fleetOwnersInfo <- if null fleetOwnerIds then pure [] else getFleetOwnersInfoMerchantBased effectiveFleetOwnerId mbRequestorId hasFleetMemberHierarchy isRequestorFleerOwner
  when (hasFleetMemberHierarchy == Just False && not (null fleetOwnerIds)) $ mapM_ (FleetAccess.checkRequestorAccessToFleet False mbRequestorId . (.fleetOwnerId)) fleetOwnersInfo
  getDriverFleetDriverAssociationForFleets True merchantShortId opCity mbCities mbIsActive mbLimit mbOffset mbCountryCode mbDriverPhNo mbStats mbFrom mbTo mbMode mbName mbSearchString mbHasRequestReason mbServiceTier mbEnabled mbApproved mbDriverId mbPickLatestDoc requestorId fleetOwnersInfo

-- | The core of 'getDriverFleetDriverAssociation' for the fleets it is given, so the direct-dashboard handler can pass the
-- caller's selected fleets. The wrapper above works them out from the request. With @checkEachFleet@ every fleet
-- passed in has to be enabled, where the merchant checks that. The direct handler leaves the disabled ones out of a
-- list over several fleets first, so for it this refuses only a list with no enabled fleet.
getDriverFleetDriverAssociationForFleets :: Bool -> ShortId DM.Merchant -> Context.City -> Maybe Text -> Maybe Bool -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe UTCTime -> Maybe UTCTime -> Maybe Common.DriverMode -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe Text -> Maybe Bool -> Maybe Bool -> Maybe Text -> Maybe Bool -> Text -> [SFleetTypes.FleetOwnerInfo] -> Flow Common.DrivertoVehicleAssociationResT
getDriverFleetDriverAssociationForFleets checkEachFleet merchantShortId opCity mbCities mbIsActive mbLimit mbOffset mbCountryCode mbDriverPhNo mbStats mbFrom mbTo mbMode mbName mbSearchString mbHasRequestReason mbServiceTier mbEnabled mbApproved mbDriverId mbPickLatestDoc requestorId fleetOwnersInfo = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  cityIds <- resolveListCities merchant merchantOpCity.id mbCities
  let fleetOwnerIds = map (.fleetOwnerId) fleetOwnersInfo
  when (checkEachFleet && fromMaybe False merchant.fleetOwnerEnabledCheck && not (null fleetOwnerIds)) $ mapM_ (\info -> DCommon.checkFleetOwnerVerification info.fleetOwnerId merchant.fleetOwnerEnabledCheck) fleetOwnersInfo
  let fleetOwnerNameMapFromRequest = Map.fromList $ map (\info -> (info.fleetOwnerId, (info.fleetOwnerName, info.fleetName))) fleetOwnersInfo
  listOfAllDrivers <- getListOfDriversMultiFleet mbCountryCode mbDriverPhNo fleetOwnerIds merchant.id cityIds mbDriverId mbIsActive mbLimit mbOffset mbMode mbName mbSearchString mbHasRequestReason mbEnabled mbFrom mbTo mbApproved
  filteredDrivers <- filterDriversByServiceTier mbServiceTier listOfAllDrivers
  let (filteredFdaList, _, _) = filteredDrivers
      fleetOwnerIdsFromResponse = nub $ map (.fleetOwnerId) filteredFdaList
  fleetOwnerNameMap <- buildFleetOwnerNameMap fleetOwnerNameMapFromRequest (nub $ fleetOwnerIds <> fleetOwnerIdsFromResponse)
  -- The fleet the response names: the one fleet asked for (with several, none, since no single fleet is named).
  let effectiveFleetOwnerId = case fleetOwnerIds of
        [single] -> Just single
        _ -> Nothing
      mbEffectiveFleetOwnerNames = effectiveFleetOwnerId >>= (`Map.lookup` fleetOwnerNameMap)
  listItems <- createFleetDriverAssociationListItem merchant fleetOwnerNameMap filteredDrivers
  let count = length listItems
      onRideCount = length $ filter (\item -> fromMaybe False item.isDriverOnRide || fromMaybe False item.isDriverOnPickup) listItems
      waitingCount = count - onRideCount
      summary = DC.DriverSummary {totalCount = 10000, count = count, onRideCount = onRideCount, waitingCount = waitingCount}
  pure $
    Common.DrivertoVehicleAssociationResT
      { fleetOwnerId = requestorId, -- Kept for Backward Compatibility, Don't use this Fleet Owner Id for Multiple Fleets
        fleetOwnerName = fst <$> mbEffectiveFleetOwnerNames,
        fleetName = mbEffectiveFleetOwnerNames >>= snd,
        listItem = listItems,
        summary = summary
      }
  where
    filterDriversByServiceTier ::
      Maybe Text ->
      ([FleetDriverAssociation], [DP.Person], [DI.DriverInformation]) ->
      Flow ([FleetDriverAssociation], [DP.Person], [DI.DriverInformation])
    filterDriversByServiceTier Nothing drivers = pure drivers
    filterDriversByServiceTier (Just tierText) (fdaList, personList, driverInfoList) = do
      vehicles <- QVehicle.findAllByDriverIds (map (.id) personList)
      lockedDrivers <- DPLocks.findAllWithPreferenceLocks (DPLocks.driverRecords personList driverInfoList vehicles)
      let tiersByDriver = Map.fromList [(locked.records.vehicle.driverId, locked.selectedServiceTiers) | locked <- lockedDrivers]
          keepFunc (_fda, person, _info) = maybe False (any (\st -> show st == tierText)) (Map.lookup person.id tiersByDriver)
          filteredTriples = filter keepFunc (zip3 fdaList personList driverInfoList)
      pure $ unzip3 filteredTriples

    createFleetDriverAssociationListItem :: DM.Merchant -> Map.Map Text (Text, Maybe Text) -> ([FleetDriverAssociation], [DP.Person], [DI.DriverInformation]) -> Flow [Common.DriveVehicleAssociationListItemT]
    createFleetDriverAssociationListItem merchant fleetOwnerNameMap (fdaList, personList, driverInfoList) = do
      let driverListWithInfo = zip personList driverInfoList
      now <- getCurrentTime
      let defaultFrom = UTCTime (utctDay now) 0
          from = fromMaybe defaultFrom mbFrom
          to = fromMaybe now mbTo
      forM (zip driverListWithInfo fdaList) $ \((driver, driverInfo'), fda) -> do
        mbLockedFda <- DPLocks.lockCashRide driverInfo' (Just fda)
        let fleetOwnerId = fda.fleetOwnerId
        let (fleetOwnerName, fleetName) = fromMaybe ("", Nothing) (Map.lookup fleetOwnerId fleetOwnerNameMap)
        driverRCAssociation <- QRCAssociation.findAllActiveAndInactiveAssociationsByDriverId driver.id
        let rcAssociatedWithFleet = filter (\(_, rc) -> rc.fleetOwnerId == Just fleetOwnerId) driverRCAssociation
        (vehicleNo, vehicleType, rcId, vehicleColor, vehicleMake, vehicleModel, vehicleYear, failedRules, isRcActive) <- case NE.nonEmpty rcAssociatedWithFleet of ---- so the logic is if it have active association with the fleet vehicle return that otherwise return the latest one
          Nothing -> pure (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, False)
          Just associationsNE -> do
            let activeAssociation = find (\(assoc, _) -> assoc.isRcActive) rcAssociatedWithFleet
            case activeAssociation of
              Just (_, rc) -> getVehicleDetails True rc ------- if driver is using fleet vehicle
              Nothing -> getVehicleDetails False $ snd $ NE.head associationsNE -------- otherwise give the latest active association
        let driverName = Just driver.firstName
            firstName = Just driver.firstName
            middleName = driver.middleName
            lastName = driver.lastName
            conductorName = driver.lastName
        driverPhoneNo <- mapM decrypt driver.mobileNumber
        let driverMobileCountryCode = driver.mobileCountryCode
        let driverEmail = driver.email
        let driverDob = driverInfo'.driverDob
        driverLicenseStatus <- do
          mbDl <- B.runInReplica $ QDriverLicense.findByDriverId driver.id
          case mbDl of
            Just dl -> do
              let dlStatus = DCommon.castVerificationStatus dl.verificationStatus
              pure dlStatus
            Nothing -> pure DC.PENDING
        panCardStatus <- do
          mbPan <- B.runInReplica $ QPanCard.findByDriverId driver.id
          case mbPan of
            Just pan -> do
              let panStatus = DCommon.castVerificationStatus pan.verificationStatus
              pure panStatus
            Nothing -> pure DC.PENDING
        aadhaarStatus <- do
          mbAadhaar <- B.runInReplica $ QAadhaarCard.findByPrimaryKey driver.id
          case mbAadhaar of
            Just aadhaar -> do
              let aadhaarStatus = DCommon.castVerificationStatus aadhaar.verificationStatus
              pure aadhaarStatus
            Nothing -> pure DC.PENDING
        driverImages <- do
          transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = driver.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound driver.merchantOperatingCityId.getId)
          QImage.findAllByPersonId transporterConfig driver.id
        driverInspectionHubStatus <- do
          mbRequestStatus <- SStatus.checkInspectionHubRequestCreated DOHR.DRIVER_ONBOARDING_INSPECTION (Just driver.id) Nothing
          pure $ mapInspectionHubRequestStatusToDashboard mbRequestStatus
        let isPickLatest = fromMaybe False mbPickLatestDoc
        let policeVerificationCertificateStatus = getDocStatus isPickLatest DDoc.PoliceVerificationCertificate driverImages
        let localResidenceProofStatus = getDocStatus isPickLatest DDoc.LocalResidenceProof driverImages
        let drivingSchoolCertificateStatus = getDocStatus isPickLatest DDoc.DrivingSchoolCertificate driverImages
        (completedRides, earning) <- case mbStats of
          Just True -> do
            rides <- CQRide.totalRidesByFleetOwnerPerDriver (Just fleetOwnerId) driver.id from to
            earnings <- CQRide.totalEarningsByFleetOwnerPerDriver (Just fleetOwnerId) driver.id from to
            pure (rides, earnings)
          _ -> pure (0, 0)
        let driverStatus = Just $ castDriverStatus driverInfo'.mode -- if isNothing vehicleNo then Nothing else Just $ castDriverStatus driverInfo'.mode
        (isDriverOnPickup, isDriverOnRide, routeCode) <-
          if driverInfo'.onRide
            then do
              currentTripTransaction <- WMB.findNextActiveTripTransaction fleetOwnerId driver.id
              case currentTripTransaction of
                Just tripTransation -> return (tripTransation.status == TRIP_ASSIGNED, tripTransation.status == IN_PROGRESS, Just tripTransation.routeCode)
                Nothing -> return (False, True, Nothing)
            else return (False, False, Nothing)
        let isRcAssociated = isRcActive
            isDriverActive = fda.isActive
            driverId = Just $ driver.id.getId
            requestReason = fda.requestReason
            responseReason = fda.responseReason

        profilePhotoImageId <- case driverId of
          Nothing -> pure Nothing
          Just driverIdText -> do
            profilePhotos <- QImage.findImagesByPersonAndType Nothing Nothing merchant.id (Id @DP.Person driverIdText) DDoc.ProfilePhoto
            pure $ listToMaybe profilePhotos >>= \photo -> Just photo.id.getId

        vehicleIconURL <- case vehicleType of
          Nothing -> pure Nothing
          Just variant -> do
            cityVehicleServiceTiers <- CQVST.findAllByMerchantOpCityId driver.merchantOperatingCityId Nothing
            let mbServiceTierForIcon = find (\vst -> variant `elem` vst.allowedVehicleVariant) cityVehicleServiceTiers
            pure $ mbServiceTierForIcon >>= (.vehicleIconUrl) >>= \url -> Just $ show url

        (cityId', cityName') <- cityFields (Just driver.merchantOperatingCityId.getId)
        let ls =
              Common.DriveVehicleAssociationListItemT
                { cityId = cityId',
                  cityName = cityName',
                  vehicleNo = vehicleNo,
                  rcId = rcId,
                  vehicleColor = vehicleColor,
                  profilePhotoImageId = profilePhotoImageId,
                  vehicleIconURL = vehicleIconURL,
                  vehicleMake = vehicleMake,
                  vehicleModel = vehicleModel,
                  vehicleYear = vehicleYear,
                  status = driverStatus,
                  isDriverActive = isDriverActive,
                  isDriverOnRide = Just isDriverOnRide,
                  isDriverOnPickup = Just isDriverOnPickup,
                  associatedOn = fda.associatedOn,
                  createdAt = Just fda.createdAt,
                  updatedAt = Just fda.updatedAt,
                  upcomingRouteCode = routeCode,
                  verificationDocsStatus =
                    Just
                      Common.VerificationDocsStatus
                        { driverLicense = Just driverLicenseStatus,
                          panCard = Just panCardStatus,
                          aadhaarCard = Just aadhaarStatus,
                          vehicleRegistrationCertificate = Nothing,
                          vehicleFitness = Nothing,
                          vehiclePermit = Nothing,
                          vehiclePUC = Nothing,
                          vehicleInsurance = Nothing,
                          vehicleLeft = Nothing,
                          vehicleRight = Nothing,
                          vehicleFront = Nothing,
                          vehicleBack = Nothing,
                          vehicleFrontInterior = Nothing,
                          vehicleBackInterior = Nothing,
                          odometer = Nothing,
                          driverInspectionHub = Just driverInspectionHubStatus,
                          inspectionHub = Nothing,
                          policeVerificationCertificate = Just policeVerificationCertificateStatus,
                          localResidenceProof = Just localResidenceProofStatus,
                          drivingSchoolCertificate = Just drivingSchoolCertificateStatus
                        },
                  selectedServiceTiers = [],
                  enabled = Just driverInfo'.enabled,
                  verified = Just driverInfo'.verified,
                  approved = driverInfo'.approved,
                  driverId = driverId,
                  driverName = driverName,
                  firstName = firstName,
                  middleName = middleName,
                  lastName = lastName,
                  conductorName = conductorName,
                  driverPhoneNo = driverPhoneNo,
                  driverMobileCountryCode = driverMobileCountryCode,
                  driverEmail = driverEmail,
                  completedRides = completedRides,
                  vehicleType = vehicleType,
                  earning = earning,
                  isRcAssociated = isRcAssociated,
                  fleetOwnerId = fleetOwnerId,
                  fleetOwnerName = fleetOwnerName,
                  fleetName = fleetName,
                  requestReason = requestReason,
                  responseReason = responseReason,
                  driverDob = driverDob,
                  failedRules = failedRules,
                  enableCashRide = Just (fromMaybe True (mbLockedFda >>= ownValue . (.enableCashRide)))
                }
        pure ls
    getVehicleDetails ::
      (CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
      Bool ->
      DVRC.VehicleRegistrationCertificate ->
      m (Maybe Text, Maybe Common.VehicleVariant, Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Int, Maybe [Text], Bool)
    getVehicleDetails isRcActive vrc = do
      decryptedVehicleRC <- decrypt vrc.certificateNumber
      let vehicleType = DCommon.castVehicleVariantDashboard vrc.vehicleVariant
          vehicleYear = vrc.vehicleModelYear <|> ((\(y, _, _) -> fromInteger y) <$> (toGregorian <$> vrc.mYManufacturing))
      pure (Just decryptedVehicleRC, vehicleType, Just vrc.id.getId, vrc.vehicleColor, vrc.vehicleManufacturer, vrc.vehicleModel, vehicleYear, Just vrc.failedRules, isRcActive)

getDocStatus :: Bool -> DDoc.DocumentType -> [DImage.Image] -> DC.VerificationStatus
getDocStatus isPickLatest docType images =
  let filtered = filter (\img -> img.imageType == docType) images
   in if null filtered
        then DC.PENDING
        else
          if isPickLatest
            then
              let latestImg = maximumBy (comparing (.createdAt)) filtered
               in case latestImg.verificationStatus of
                    Just status -> DCommon.castVerificationStatus status
                    Nothing -> DC.PENDING
            else
              if any (\img -> img.verificationStatus == Just Documents.VALID) filtered
                then DC.VALID
                else DC.PENDING

---------------------------------------------------------------------
getDriverFleetVehicleAssociation :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Bool -> Maybe UTCTime -> Maybe UTCTime -> Maybe Common.FleetVehicleStatus -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe Bool -> Maybe Bool -> Maybe Bool -> Maybe Text -> Flow Common.DrivertoVehicleAssociationResT
getDriverFleetVehicleAssociation merchantShortId opCity mbLimit mbOffset mbVehicleNumber mbIncludeStats mbFrom mbTo mbStatus mbSearchString mbStatusAwareVehicleNo mbFleetOwnerId mbRequestorId hasFleetMemberHierarchy isRequestorFleerOwner mbApproved mbPickLatestDoc mbCities = do
  requestorId <- mbRequestorId & fromMaybeM (InvalidRequest "Requestor ID is required")
  let effectiveFleetOwnerId =
        if isRequestorFleerOwner == Just True
          then Just requestorId
          else mbFleetOwnerId
      fleetOwnerIds = maybeToList effectiveFleetOwnerId
  fleetOwnersInfo <- if null fleetOwnerIds then pure [] else getFleetOwnersInfoMerchantBased effectiveFleetOwnerId mbRequestorId hasFleetMemberHierarchy isRequestorFleerOwner
  when (hasFleetMemberHierarchy == Just False && not (null fleetOwnerIds)) $ mapM_ (FleetAccess.checkRequestorAccessToFleet False mbRequestorId . (.fleetOwnerId)) fleetOwnersInfo
  getDriverFleetVehicleAssociationForFleets True merchantShortId opCity mbCities mbLimit mbOffset mbVehicleNumber mbIncludeStats mbFrom mbTo mbStatus mbSearchString mbStatusAwareVehicleNo mbApproved mbPickLatestDoc requestorId fleetOwnersInfo

-- | The core of 'getDriverFleetVehicleAssociation' for the fleets it is given, so the direct-dashboard handler can pass the
-- caller's selected fleets. The wrapper above works them out from the request. With @checkEachFleet@ every fleet
-- passed in has to be enabled, where the merchant checks that. The direct handler leaves the disabled ones out of a
-- list over several fleets first, so for it this refuses only a list with no enabled fleet.
getDriverFleetVehicleAssociationForFleets :: Bool -> ShortId DM.Merchant -> Context.City -> Maybe Text -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Bool -> Maybe UTCTime -> Maybe UTCTime -> Maybe Common.FleetVehicleStatus -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe Bool -> Text -> [SFleetTypes.FleetOwnerInfo] -> Flow Common.DrivertoVehicleAssociationResT
getDriverFleetVehicleAssociationForFleets checkEachFleet merchantShortId opCity mbCities mbLimit mbOffset mbVehicleNumber mbIncludeStats mbFrom mbTo mbStatus mbSearchString mbStatusAwareVehicleNo mbApproved mbPickLatestDoc requestorId fleetOwnersInfo = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  cityIds <- resolveListCities merchant merchantOpCity.id mbCities
  let fleetOwnerIds = map (.fleetOwnerId) fleetOwnersInfo
  when (checkEachFleet && fromMaybe False merchant.fleetOwnerEnabledCheck && not (null fleetOwnerIds)) $ mapM_ (\info -> DCommon.checkFleetOwnerVerification info.fleetOwnerId merchant.fleetOwnerEnabledCheck) fleetOwnersInfo
  let fleetOwnerNameMapFromRequest = Map.fromList $ map (\info -> (info.fleetOwnerId, (info.fleetOwnerName, info.fleetName))) fleetOwnersInfo
  listOfAllVehicleFinal <- getListOfVehiclesMultiFleet mbVehicleNumber fleetOwnerIds mbLimit mbOffset mbStatus merchant.id cityIds mbSearchString mbStatusAwareVehicleNo mbApproved mbFrom mbTo
  let fleetOwnerIdsFromResponse = nub $ mapMaybe (.fleetOwnerId) listOfAllVehicleFinal
  fleetOwnerNameMap <- buildFleetOwnerNameMap fleetOwnerNameMapFromRequest (nub $ fleetOwnerIds <> fleetOwnerIdsFromResponse)
  -- The fleet the response names: the one fleet asked for (with several, none, since no single fleet is named).
  let effectiveFleetOwnerId = case fleetOwnerIds of
        [single] -> Just single
        _ -> Nothing
      mbEffectiveFleetOwnerNames = effectiveFleetOwnerId >>= (`Map.lookup` fleetOwnerNameMap)
  let listOfAllVehicleWithFleetInfo = catMaybes $ map (\vrc -> vrc.fleetOwnerId >>= \fleetOwnerId -> let (fleetOwnerName, fleetName) = fromMaybe ("", Nothing) (Map.lookup fleetOwnerId fleetOwnerNameMap) in Just (vrc, fleetOwnerId, fleetOwnerName, fleetName)) listOfAllVehicleFinal
  listItems <- createFleetVehicleAssociationListItem merchant listOfAllVehicleWithFleetInfo
  let assignedItems = filter (isJust . (.driverId)) listItems
      count = length listItems
      onRideCount = length $ filter (\item -> fromMaybe False item.isDriverOnRide || fromMaybe False item.isDriverOnPickup) assignedItems
      waitingCount = length assignedItems - onRideCount
      summary = DC.DriverSummary {totalCount = 10000, count = count, onRideCount = onRideCount, waitingCount = waitingCount}
  pure $
    Common.DrivertoVehicleAssociationResT
      { fleetOwnerId = requestorId, -- Kept for Backward Compatibility, Don't use this Fleet Owner Id for Multiple Fleets
        fleetOwnerName = fst <$> mbEffectiveFleetOwnerNames,
        fleetName = mbEffectiveFleetOwnerNames >>= snd,
        listItem = listItems,
        summary = summary
      }
  where
    createFleetVehicleAssociationListItem :: DM.Merchant -> [(DVRC.VehicleRegistrationCertificate, Text, Text, Maybe Text)] -> Flow [Common.DriveVehicleAssociationListItemT]
    createFleetVehicleAssociationListItem merchant vrcListWithFleetInfo = do
      now <- getCurrentTime

      -- Pre-fetch all driver IDs to eliminate N+1 queries
      let rcIds = map (\(vrc, _, _, _) -> vrc.id) vrcListWithFleetInfo
      allActiveAssociations <- mapM (\rcId -> QRCAssociation.findActiveAssociationByRC rcId True) rcIds
      allLatestAssociations <-
        mapM
          ( \(rcId, idx) -> case allActiveAssociations !! idx of
              Nothing -> QRCAssociation.findLatestLinkedByRCId rcId now
              _ -> pure Nothing
          )
          (zip rcIds [0 ..])

      -- Collect all driver IDs from associations
      let allDriverIds =
            catMaybes $
              [activeAssoc >>= \assoc -> Just assoc.driverId | activeAssoc <- allActiveAssociations]
                ++ [latestAssoc >>= \assoc -> Just assoc.driverId | latestAssoc <- allLatestAssociations]

      -- Batch fetch all vehicles and persons
      allVehicles <- if null allDriverIds then pure [] else mapM QVehicle.findById allDriverIds
      allPersons <- if null allDriverIds then pure [] else mapM QPerson.findById allDriverIds
      let vehicleMap = Map.fromList [(vId, v) | (vId, mv) <- zip allDriverIds allVehicles, Just v <- [mv]]
      let personMap = Map.fromList [(pId, p) | (pId, mp) <- zip allDriverIds allPersons, Just p <- [mp]]
      -- The drivers' service tiers with their locks applied, read for the whole page at once.
      allDriverInfos <- if null allDriverIds then pure [] else QDriverInfo.findAllByDriverIds (map (.getId) allDriverIds)
      lockedDrivers <- DPLocks.findAllWithPreferenceLocks (DPLocks.driverRecords (Map.elems personMap) allDriverInfos (Map.elems vehicleMap))
      let lockedTiersByDriver = Map.fromList [(locked.records.vehicle.driverId, locked.selectedServiceTiers) | locked <- lockedDrivers]

      -- Group persons by merchant operating city and batch fetch service tiers
      let merchantOpCityIds = nub $ catMaybes [Map.lookup dId personMap >>= \p -> Just p.merchantOperatingCityId | dId <- allDriverIds]
      serviceTiersByCity <-
        if null merchantOpCityIds
          then pure Map.empty
          else Map.fromList <$> mapM (\cityId -> (cityId,) <$> CQVST.findAllByMerchantOpCityId cityId Nothing) merchantOpCityIds

      -- Batch fetch profile photos for all drivers
      allProfilePhotos <-
        if null allDriverIds
          then pure Map.empty
          else do
            photos <- mapM (\dId -> QImage.findImagesByPersonAndType Nothing Nothing merchant.id dId DDoc.ProfilePhoto) allDriverIds
            pure $ Map.fromList [(dId, listToMaybe photo >>= \p -> Just p.id.getId) | (dId, photo) <- zip allDriverIds photos]

      forM (zip4 vrcListWithFleetInfo allActiveAssociations allLatestAssociations ([0 ..] :: [Int])) $ \((vrc, fleetOwnerId, fleetOwnerName, fleetName), mbActiveAssoc, mbLatestAssoc, _) -> do
        decryptedVehicleRC <- decrypt vrc.certificateNumber
        let defaultFrom = UTCTime (utctDay now) 0
            from = fromMaybe defaultFrom mbFrom
            to = fromMaybe now mbTo
        stats <- case mbIncludeStats of
          Just _ -> do
            completedRides <- CQRide.totalRidesByFleetOwnerPerVehicle (Just fleetOwnerId) decryptedVehicleRC from to
            earning <- CQRide.totalEarningsByFleetOwnerPerVehicle (Just fleetOwnerId) decryptedVehicleRC from to
            return (completedRides, earning)
          Nothing -> return (0, 0) ------------ when we are not including stats then we will return 0
        let rcActiveAssociation = mbActiveAssoc
        ((driverName, middleName, conductorName, driverId, driverPhoneNo, driverStatus, isDriverOnPickup, isDriverOnRide, routeCode, enabled), mbAssociatedOn) <- case rcActiveAssociation of
          Just activeAssociation -> do
            driverInfo <- getFleetDriverInfo fleetOwnerId activeAssociation.driverId False
            return (driverInfo, Just activeAssociation.associatedOn)
          ------- when vehicle is in active state
          Nothing -> do
            case mbLatestAssoc of
              Just latestAssoc -> do
                driverInfo <- getFleetDriverInfo fleetOwnerId latestAssoc.driverId False
                return (driverInfo, Just latestAssoc.associatedOn)
              Nothing -> pure ((Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Just False, Just False, Nothing, Nothing), Nothing) -------- when vehicle is unAssigned
        (driverMobileCountryCodeValue, driverEmailValue, firstName, lastName) <- case driverId of
          Just driverIdText -> do
            let mbDriver = Map.lookup (Id @DP.Person driverIdText) personMap
            case mbDriver of
              Just driverPerson -> pure (driverPerson.mobileCountryCode, driverPerson.email, Just driverPerson.firstName, driverPerson.lastName)
              Nothing -> pure (Nothing, Nothing, Nothing, Nothing)
          Nothing -> pure (Nothing, Nothing, Nothing, Nothing)
        let vehicleType = DCommon.castVehicleVariantDashboard vrc.vehicleVariant
        let isDriverActive = isJust driverName -- Check if there is a current active driver
        let isRcAssociated = isJust rcActiveAssociation
        vehicleImages <- QImage.findAllByRcId (Just vrc.id.getId)
        inspectionHubStatus <- do
          mbRequestStatus <- SStatus.checkInspectionHubRequestCreated DOHR.ONBOARDING_INSPECTION Nothing (Just decryptedVehicleRC)
          pure $ mapInspectionHubRequestStatusToDashboard mbRequestStatus
        let isPickLatest = fromMaybe False mbPickLatestDoc
        let verificationDocs =
              Common.VerificationDocsStatus
                { vehicleRegistrationCertificate = Just $ DCommon.castVerificationStatus vrc.verificationStatus,
                  vehiclePermit = Just $ getDocStatus isPickLatest DDoc.VehiclePermit vehicleImages,
                  vehicleInsurance = Just $ getDocStatus isPickLatest DDoc.VehicleInsurance vehicleImages,
                  vehicleFitness = Just $ getDocStatus isPickLatest DDoc.VehicleFitnessCertificate vehicleImages,
                  vehiclePUC = Just $ getDocStatus isPickLatest DDoc.VehiclePUC vehicleImages,
                  vehicleFront = Just $ getDocStatus isPickLatest DDoc.VehicleFront vehicleImages,
                  vehicleBack = Just $ getDocStatus isPickLatest DDoc.VehicleBack vehicleImages,
                  vehicleFrontInterior = Just $ getDocStatus isPickLatest DDoc.VehicleFrontInterior vehicleImages,
                  vehicleBackInterior = Just $ getDocStatus isPickLatest DDoc.VehicleBackInterior vehicleImages,
                  vehicleLeft = Just $ getDocStatus isPickLatest DDoc.VehicleLeft vehicleImages,
                  vehicleRight = Just $ getDocStatus isPickLatest DDoc.VehicleRight vehicleImages,
                  odometer = Just $ getDocStatus isPickLatest DDoc.Odometer vehicleImages,
                  driverLicense = Nothing,
                  panCard = Nothing,
                  aadhaarCard = Nothing,
                  driverInspectionHub = Nothing,
                  inspectionHub = Just inspectionHubStatus,
                  policeVerificationCertificate = Nothing,
                  localResidenceProof = Nothing,
                  drivingSchoolCertificate = Nothing
                }

        (selectedServiceTiers, vehicleIconURL) <- case driverId of
          Nothing -> pure ([], Nothing)
          Just driverIdText -> do
            let mbVehicle = Map.lookup (Id @DP.Person driverIdText) vehicleMap
                mbPerson = Map.lookup (Id @DP.Person driverIdText) personMap
            case (mbVehicle, mbPerson) of
              (Just vehicle, Just person) -> do
                let selectedTiers = Map.findWithDefault [] vehicle.driverId lockedTiersByDriver
                let cityVehicleServiceTiers = fromMaybe [] $ Map.lookup person.merchantOperatingCityId serviceTiersByCity
                let serviceTiers = map (\st -> maybe (show st) (.name) (find (\vst -> vst.serviceTierType == st) cityVehicleServiceTiers)) selectedTiers
                    mbServiceTier = find (\vst -> maybe False (`elem` selectedTiers) (Just vst.serviceTierType)) cityVehicleServiceTiers
                    iconURL = mbServiceTier >>= (.vehicleIconUrl) >>= \url -> Just $ show url
                pure (serviceTiers, iconURL)
              _ -> pure ([], Nothing)

        let profilePhotoImageId = case driverId of
              Nothing -> Nothing
              Just driverIdText -> join $ Map.lookup (Id @DP.Person driverIdText) allProfilePhotos
        (cityId', cityName') <- cityFields (getId <$> vrc.merchantOperatingCityId)
        let ls =
              Common.DriveVehicleAssociationListItemT
                { cityId = cityId',
                  cityName = cityName',
                  vehicleNo = Just decryptedVehicleRC,
                  rcId = Just vrc.id.getId,
                  profilePhotoImageId = profilePhotoImageId,
                  vehicleIconURL = vehicleIconURL,
                  vehicleColor = vrc.vehicleColor,
                  vehicleMake = vrc.vehicleManufacturer,
                  vehicleModel = vrc.vehicleModel,
                  vehicleYear = vrc.vehicleModelYear <|> ((\(y, _, _) -> fromInteger y) <$> (toGregorian <$> vrc.mYManufacturing)),
                  status = Just $ castDriverStatus driverStatus,
                  isDriverOnRide = isDriverOnRide,
                  isDriverOnPickup = isDriverOnPickup,
                  isDriverActive = isDriverActive,
                  earning = snd stats,
                  completedRides = fst stats,
                  vehicleType = vehicleType,
                  verificationDocsStatus = Just verificationDocs,
                  upcomingRouteCode = routeCode,
                  requestReason = Nothing,
                  responseReason = Nothing,
                  associatedOn = mbAssociatedOn,
                  createdAt = Just vrc.createdAt,
                  updatedAt = Just vrc.updatedAt,
                  selectedServiceTiers = selectedServiceTiers,
                  enabled = enabled,
                  verified = vrc.verified,
                  approved = vrc.approved,
                  driverId = driverId,
                  driverName = driverName,
                  firstName = firstName,
                  middleName = middleName,
                  lastName = lastName,
                  conductorName = conductorName,
                  driverPhoneNo = driverPhoneNo,
                  isRcAssociated = isRcAssociated,
                  fleetOwnerId = fleetOwnerId,
                  fleetOwnerName = fleetOwnerName,
                  fleetName = fleetName,
                  driverMobileCountryCode = driverMobileCountryCodeValue,
                  driverEmail = driverEmailValue,
                  driverDob = Nothing,
                  failedRules = Just vrc.failedRules,
                  enableCashRide = Nothing
                }
        pure ls

getFleetAndOperatorIdForDriver :: Id DP.Person -> Flow Text
getFleetAndOperatorIdForDriver driverId = do
  mbFleetDriverAssoc <- B.runInReplica $ QFDAExtra.findByDriverId driverId True
  case mbFleetDriverAssoc of
    Just fda -> pure fda.fleetOwnerId
    Nothing -> do
      mbDriverOpAssoc <- B.runInReplica $ QDOAExtra.findByDriverId driverId True
      case mbDriverOpAssoc of
        Just doa -> pure doa.operatorId
        Nothing -> throwError $ InvalidRequest "No active fleet association or operator link found for this driver"

getDriverFleetDriverListStats ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Day ->
  Maybe Day ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Bool ->
  Maybe Common.FleetDriverListStatsSortOn ->
  Maybe Common.FleetDriverStatsResponseType ->
  Flow Common.FleetDriverStatsListRes
getDriverFleetDriverListStats merchantShortId opCity requestorId mbFrom mbTo mbFleetOwnerId mbSearch mbDriverNumber mbDriverPhoneCountryCode mbLimit mbOffset sortDesc sortOnField mbResponseType = do
  mbRequestor <- B.runInReplica $ QP.findById (Id requestorId :: Id DP.Person)
  let mbRole = (.role) <$> mbRequestor
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  when (not transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics) $ throwError (InvalidRequest "Analytics is not allowed for this merchant")
  let useDBForAnalytics = transporterConfig.analyticsConfig.useDbForEarningAndMetrics

  now <- getCurrentTime
  let fromDay = fromMaybe (utctDay now) mbFrom
      toDay = fromMaybe (utctDay now) mbTo
      limit = max 0 $ min 10 . fromMaybe 10 $ mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
      responseType = fromMaybe Common.METRICS_LIST mbResponseType
      mbDriverNumberTrimmed = do
        raw <- mbDriverNumber
        let trimmed = T.strip raw
        guard (not $ T.null trimmed)
        pure trimmed

  (driverIdObjs, fleetOwnerId) <-
    case mbDriverNumberTrimmed of
      Just driverNumber -> do
        driverNumberHash <- getDbHash driverNumber
        merchantOpCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
        let mobileCountryCode = fromMaybe (P.getCountryMobileCode merchantOpCity.country) (DCommon.appendPlusInMobileCountryCode mbDriverPhoneCountryCode)
        mbPerson <- B.runInReplica $ QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode driverNumberHash merchant.id DP.DRIVER
        case mbPerson of
          Just person -> do
            validateDriverAssociationWithOperator person.id (Id requestorId)
            foId <- case mbFleetOwnerId of
              Just fo -> pure fo
              Nothing -> getFleetAndOperatorIdForDriver person.id
            pure ([person.id], foId)
          Nothing -> pure ([], requestorId)
      Nothing ->
        case (mbRole, mbFleetOwnerId) of
          (Just DP.OPERATOR, Nothing) -> do
            ids <-
              if useDBForAnalytics
                then QDOAExtra.getActiveDriverIdsByOperatorId requestorId
                else CDOA.getDriverIdsByOperatorId requestorId
            pure (ids, requestorId)
          (_, Just foId) -> do
            void $ FleetAccess.checkRequestorAccessToFleet False (Just requestorId) foId
            ids <-
              if useDBForAnalytics
                then QFDAExtra.getActiveDriverIdsByFleetOwnerId foId
                else do
                  maybeDriverIds <- CFDA.getDriverIdsByFleetOwnerId foId
                  pure $ fromMaybe [] maybeDriverIds
            pure (ids, foId)
          (_, Nothing) -> do
            void $ FleetAccess.checkRequestorAccessToFleet False (Just requestorId) requestorId
            ids <-
              if useDBForAnalytics
                then QFDAExtra.getActiveDriverIdsByFleetOwnerId requestorId
                else do
                  maybeDriverIds <- CFDA.getDriverIdsByFleetOwnerId requestorId
                  pure $ fromMaybe [] maybeDriverIds
            pure (ids, requestorId)
  let driverIdTexts = map (.getId) driverIdObjs
      mbSearchTerm = do
        raw <- mbSearch
        let trimmed = T.strip raw
        guard (not $ T.null trimmed)
        pure trimmed

  (filteredDriverIds, preloadedMap) <-
    case mbSearchTerm of
      Nothing -> pure (driverIdTexts, Map.empty)
      Just searchTerm -> do
        mbMobileHash <- hashIfMobile searchTerm
        persons <- fetchPersons driverIdObjs (Just searchTerm) mbMobileHash useDBForAnalytics
        let driverIdsFiltered = map (.personId) persons
            personMap = Map.fromList $ map (\person -> (person.personId, buildDriverFullName person)) persons
        pure (driverIdsFiltered, personMap)

  driverStats <-
    case responseType of
      Common.EARNINGS_LIST -> do
        earningsStats <-
          if useDBForAnalytics
            then QFODSExtra.sumDriverEarningsByFleetOwnerIdAndDriverIdsDB fleetOwnerId filteredDriverIds fromDay toDay limit offset sortDesc sortOnField
            else CFODS.sumDriverEarningsByFleetOwnerIdAndDriverIds fleetOwnerId filteredDriverIds fromDay toDay limit offset sortDesc sortOnField
        nameMap <- ensureNameMap preloadedMap (map (.driverId) earningsStats) useDBForAnalytics
        let statsList = map (buildEarningsResponse transporterConfig) earningsStats
        forM statsList $ \(driverId, statRes) -> do
          let driverName = fromMaybe "Unknown" $ Map.lookup driverId nameMap
          let statRes' = statRes {FleetDriverEarningsStatsRes.driverName = driverName} :: Common.FleetDriverEarningsStatsRes
          pure $ Common.EarningsList statRes'
      Common.METRICS_LIST -> do
        metricsStats <-
          if useDBForAnalytics
            then QFODSExtra.sumDriverMetricsByFleetOwnerIdAndDriverIdsDB fleetOwnerId filteredDriverIds fromDay toDay limit offset sortDesc sortOnField
            else CFODS.sumDriverMetricsByFleetOwnerIdAndDriverIds fleetOwnerId filteredDriverIds fromDay toDay limit offset sortDesc sortOnField
        nameMap <- ensureNameMap preloadedMap (map (.driverId) metricsStats) useDBForAnalytics
        let statsList = map (buildMetricsResponse transporterConfig fromDay toDay) metricsStats
        forM statsList $ \(driverId, statRes) -> do
          let driverName = fromMaybe "Unknown" $ Map.lookup driverId nameMap
          let statRes' = statRes {FleetDriverMetricsStatsRes.driverName = driverName} :: Common.FleetDriverMetricsStatsRes
          pure $ Common.MetricsList statRes'

  let count = length driverStats
      summary = Common.Summary {totalCount = length filteredDriverIds, count}

  pure $ Common.FleetDriverStatsListRes {driverStats, summary}
  where
    hashIfMobile :: Text -> Flow (Maybe DbHash)
    hashIfMobile txt =
      if T.all isDigit txt
        then Just <$> getDbHash txt
        else pure Nothing

    fetchPersons :: [Id DP.Person] -> Maybe Text -> Maybe DbHash -> Bool -> Flow [CHPerson.PersonBasic]
    fetchPersons ids mbNameFilter mbMobileHash useDBForAnalytics =
      if useDBForAnalytics
        then do
          dbPersons <- QPersonExtra.findPersonsByIdsForAnalytics ids mbNameFilter mbMobileHash
          pure $ map personToBasic dbPersons
        else CHPerson.findPersonsByIds ids mbNameFilter mbMobileHash

    ensureNameMap :: Map.Map Text Text -> [Text] -> Bool -> Flow (Map.Map Text Text)
    ensureNameMap existingMap driverIds useDBForAnalytics
      | not (Map.null existingMap) || null driverIds = pure existingMap
      | otherwise = do
        persons <- fetchPersons (map Id driverIds) Nothing Nothing useDBForAnalytics
        pure $ Map.fromList $ map (\person -> (person.personId, buildDriverFullName person)) persons

    buildEarningsResponse :: DTCConfig.TransporterConfig -> QFODSExtra.DriverEarningsAggregated -> (Text, Common.FleetDriverEarningsStatsRes)
    buildEarningsResponse config agg =
      let onlineEarningGross = agg.onlineTotalEarningSum
          cashEarningGross = agg.cashTotalEarningSum
          totalEarningGross = liftA2 (+) onlineEarningGross cashEarningGross
          cashPlatformFees = agg.cashPlatformFeesSum
          onlinePlatformFees = agg.onlinePlatformFeesSum
          platformFeeTotal = liftA2 (+) cashPlatformFees onlinePlatformFees
          totalEarningNet = liftA2 (-) totalEarningGross platformFeeTotal
          inAppEarningGross = onlineEarningGross
          inAppEarningNet = liftA2 (-) inAppEarningGross onlinePlatformFees
          cashEarningNet = liftA2 (-) cashEarningGross cashPlatformFees
       in ( agg.driverId,
            Common.FleetDriverEarningsStatsRes
              { driverName = "", -- Will be set later
                totalEarningGross = totalEarningGross,
                inAppEarningGross = inAppEarningGross,
                cashEarningGross = cashEarningGross,
                platformFeeTotal = platformFeeTotal,
                totalEarningNet = totalEarningNet,
                inAppEarningNet = inAppEarningNet,
                cashEarningNet = cashEarningNet,
                currency = config.currency
              }
          )

    buildMetricsResponse :: DTCConfig.TransporterConfig -> Day -> Day -> QFODSExtra.DriverMetricsAggregated -> (Text, Common.FleetDriverMetricsStatsRes)
    buildMetricsResponse config _ _ agg =
      -- commenting for compilation
      let onlineEarning = agg.onlineTotalEarningSum
          cashEarning = agg.cashTotalEarningSum
          totalEarning = liftA2 (+) onlineEarning cashEarning
          completed = agg.totalCompletedRidesSum
          accepted = agg.acceptationRequestCountSum
          rejected = agg.rejectedRequestCountSum
          passed = agg.pulledRequestCountSum
          driverCanceled = agg.driverCancellationCountSum
          customerCanceled = agg.customerCancellationCountSum
          distance = agg.totalDistanceSum
          onlineDuration = agg.onlineDurationSum
          rideDuration = agg.rideDurationSum
          totalRatingScore = agg.totalRatingScoreSum
          totalRatingCount = agg.totalRatingCountSum
          totalRequests =
            case (accepted, rejected, passed) of
              (Nothing, Nothing, Nothing) -> Nothing
              _ ->
                Just $
                  fromMaybe 0 accepted
                    + fromMaybe 0 rejected
                    + fromMaybe 0 passed
          acceptanceRate =
            totalRequests >>= \tr ->
              if tr > 0
                then accepted >>= \a -> Just (fromIntegral a / fromIntegral tr * 100)
                else Nothing
          completionRate =
            totalRequests >>= \tr ->
              if tr > 0
                then completed >>= \c -> Just (fromIntegral c / fromIntegral tr * 100)
                else Nothing
          onlineDurationInSeconds = onlineDuration <&> getSeconds
          rideDurationInSeconds = rideDuration <&> getSeconds
          utilization =
            rideDurationInSeconds >>= \rd ->
              onlineDurationInSeconds >>= \od ->
                if od > 0 then Just (fromIntegral rd / fromIntegral od * 100) else Nothing
          distanceKm =
            distance <&> \d -> fromIntegral (getMeters d) / 1000.0
          earningPerKm =
            distanceKm >>= \dkm ->
              if dkm > 0
                then totalEarning >>= \te -> Just (te / HighPrecMoney dkm)
                else Nothing
          -- Rating: totalRatingScore / completedRides
          rating =
            totalRatingCount >>= \trc ->
              totalRatingScore >>= \trs ->
                if trc > 0 && trs > 0
                  then Just (fromIntegral trs / fromIntegral trc)
                  else Nothing
       in ( agg.driverId,
            Common.FleetDriverMetricsStatsRes
              { driverName = "", -- Will be set later
                rating = rating,
                acceptedRideRequests = accepted,
                rejectedRideRequests = rejected,
                passedRideRequests = passed,
                acceptanceRate = acceptanceRate,
                completedRides = completed,
                driverCanceledRides = driverCanceled,
                customerCanceledRides = customerCanceled,
                completionRate = completionRate,
                onlineDuration = onlineDuration,
                rideDuration = rideDuration,
                utilization = utilization,
                distance = distance,
                earnings = fmap (`PriceAPIEntity` config.currency) totalEarning,
                earningPerKm = fmap (`PriceAPIEntity` config.currency) earningPerKm
              }
          )

    buildDriverFullName :: CHPerson.PersonBasic -> Text
    buildDriverFullName person =
      let nameParts = mapMaybe (fmap T.strip) [Just person.firstNameValue, person.middleNameValue, person.lastNameValue]
          nameText = T.unwords $ filter (not . T.null) nameParts
       in if T.null nameText then "Unknown" else nameText

    personToBasic :: DP.Person -> CHPerson.PersonBasic
    personToBasic person =
      CHPerson.PersonBasic
        { personId = person.id.getId,
          firstNameValue = person.firstName,
          middleNameValue = person.middleName,
          lastNameValue = person.lastName
        }

validateDriverAssociationWithOperator ::
  Id DP.Person ->
  Id DP.Person ->
  Flow ()
validateDriverAssociationWithOperator driverId operatorId = do
  isLinkedDirectly <- B.runInReplica $ DOV.existsByDriverIdAndOperatorId driverId operatorId.getId True
  unless isLinkedDirectly $ do
    fleetAssocs <- B.runInReplica $ QFDAExtra.findAllByDriverId driverId True
    let fleetOwnerIds = map (.fleetOwnerId) fleetAssocs
    results <- mapM (checkFleetOperatorLink operatorId) fleetOwnerIds
    unless (or results) $
      throwError (InvalidRequest "Driver is not associated with this operator directly or through any fleet")
  where
    checkFleetOperatorLink opId foId = do
      mbFOA <- B.runInReplica $ QFleetOperatorAssociation.findByFleetOwnerIdAndOperatorId (Id foId) opId True
      pure $ isJust mbFOA

getFleetDriverInfo :: Text -> Id DP.Person -> Bool -> Flow (Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe DrInfo.DriverMode, Maybe Bool, Maybe Bool, Maybe Text, Maybe Bool)
getFleetDriverInfo fleetOwnerId driverId isDriver = do
  mbDriver <- QPerson.findById driverId
  mbDriverInfo' <- QDriverInfo.findById driverId
  case (mbDriverInfo', mbDriver) of
    (Just driverInfo', Just driver) -> do
      currentTripTransaction <- WMB.findNextActiveTripTransaction fleetOwnerId driver.id
      mode <-
        if isDriver
          then return (driverInfo'.mode)
          else return Nothing
      (isDriverOnPickup, isDriverOnRide, routeCode) <-
        if driverInfo'.onRide
          then do
            case currentTripTransaction of
              Just tripTransation -> return (tripTransation.status == TRIP_ASSIGNED, tripTransation.status == IN_PROGRESS, Just tripTransation.routeCode)
              Nothing -> return (False, True, Nothing)
          else return (False, False, Nothing)
      mobileNumber <- mapM decrypt driver.mobileNumber
      return (Just driver.firstName, driver.middleName, driver.lastName, Just driver.id.getId, mobileNumber, mode, Just isDriverOnPickup, Just isDriverOnRide, routeCode, Just driverInfo'.enabled)
    (_, _) -> pure (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)

---------------------------------------------------------------------
postDriverFleetVehicleDriverRcStatus ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Text ->
  Maybe Text ->
  Common.RCStatusReq ->
  Flow APISuccess
postDriverFleetVehicleDriverRcStatus merchantShortId opCity reqDriverId requestorId mbFleetOwnerId req = do
  (mbEntityRole, mbEntityId) <- validateRequestorRoleAndGetEntityId requestorId mbFleetOwnerId
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person reqDriverId
  case (mbEntityRole, mbEntityId) of
    (Just DP.FLEET_OWNER, Just entityId) -> do
      DCommon.checkFleetOwnerVerification entityId merchant.fleetOwnerEnabledCheck
      validateFleetOwnerWithDriverAndVehicle personId entityId merchant.id merchantOpCityId req.rcNo
    (Just DP.OPERATOR, Just entityId) -> validateOperatorWithDriver personId entityId
    _ -> throwError (InvalidRequest "Invalid Data")
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let actor = maybe SGuard.None (\entityId -> SGuard.ActorFleetAndDriver (Id entityId) personId) mbEntityId
  SGuard.withOnboardingAction transporterConfig actor (if req.isActivate then SGuard.ActivateVehicle else SGuard.DeactivateVehicle) (SGuard.TargetDriverVehicle personId req.rcNo) $
    void $ DomainRC.linkRCStatus (personId, merchant.id, merchantOpCityId) DomainRC.Fleet (DomainRC.RCStatusReq {isActivate = req.isActivate, rcNo = req.rcNo, supportsTakeoverPhoto = Nothing})
  logTagInfo "dashboard -> addVehicle : " (show personId)
  pure Success

---------------------------------------------------------------------
postDriverFleetVehicleEdit ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Common.EditVehicleReq ->
  Flow APISuccess
postDriverFleetVehicleEdit merchantShortId opCity requestorId _mbFleetOwnerId _mbDriverId mbVehicleNo mbRcId Common.EditVehicleReq {..} = do
  vehicleNoGuard <- mbVehicleNo & fromMaybeM (InvalidRequest "vehicleNo is required")
  rcIdText <- mbRcId & fromMaybeM (InvalidRequest "rcId is required")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  rc <- RCQuery.findById (Id rcIdText) >>= fromMaybeM (RCNotFound rcIdText)
  vehicleRequestorId <- SStatus.rcRequestorId rc
  vrcConfigs <-
    DocConfigs.findDocConfigs
      DocConfigs.DocConfigContext
        { merchantOperatingCityId = merchantOpCityId,
          requestorId = vehicleRequestorId,
          docsRequired = DocConfigs.Vehicle,
          documentType = Just DDoc.VehicleRegistrationCertificate,
          vehicleCategory = Nothing
        }
  when (any (\cfg -> cfg.isImageValidationRequired || cfg.doStrictVerifcation) vrcConfigs) $
    throwError (InvalidRequest "Fleet vehicle edit requires isImageValidationRequired and doStrictVerifcation to be false")
  currentCert <- decrypt rc.certificateNumber
  unless (currentCert == vehicleNoGuard) $ throwError (InvalidRequest "vehicleNo does not match RC certificate on record")
  mbRequestor <- B.runInReplica $ QPerson.findById (Id requestorId)
  whenJust rc.fleetOwnerId $ \fleetOwnerId -> do
    case mbRequestor of
      Nothing -> DCommon.checkFleetOwnerVerification fleetOwnerId merchant.fleetOwnerEnabledCheck
      Just requestor -> do
        (mbRole, mbEntityId) <- validateRequestorRoleAndGetEntityId requestor.id.getId (Just fleetOwnerId)
        case (mbRole, mbEntityId) of
          (Just DP.FLEET_OWNER, Just eid) -> DCommon.checkFleetOwnerVerification eid merchant.fleetOwnerEnabledCheck
          (Just DP.OPERATOR, Just _) -> pure ()
          _ -> throwError (InvalidRequest "Invalid Data")
  now <- getCurrentTime
  let mbCert = nonEmptyStripMb certificateNumber
  (encCert, displayCert) <- case mbCert of
    Nothing -> pure (rc.certificateNumber, currentCert)
    Just cn -> do
      enc <- encrypt cn
      when ((enc & hash) /= (rc.certificateNumber & hash)) $ do
        mbDup <- VRCQuery.findLastVehicleRCWrapper cn
        whenJust mbDup $ \existingRC ->
          when (existingRC.id /= rc.id) $
            throwError (InvalidRequest "RC with this certificate number already exists")
      pure (enc, cn)
  let docStatus = if isNothing mbRequestor then Documents.VALID else Documents.MANUAL_VERIFICATION_REQUIRED
      mbMake = nonEmptyStripMb manufacturer
      mbModel = nonEmptyStripMb model
      mbColor = nonEmptyStripMb color
  QImage.updateVerificationStatusByIdAndType docStatus rc.documentImageId DDoc.VehicleRegistrationCertificate
  let updRc =
        rc
          { DVRC.certificateNumber = encCert,
            DVRC.unencryptedCertificateNumber = Just displayCert,
            DVRC.vehicleManufacturer = mbMake <|> rc.vehicleManufacturer,
            DVRC.vehicleModel = mbModel <|> rc.vehicleModel,
            DVRC.vehicleColor = mbColor <|> rc.vehicleColor,
            DVRC.vehicleModelYear = year <|> rc.vehicleModelYear,
            DVRC.verificationStatus = docStatus,
            DVRC.updatedAt = now
          }
  RCQuery.updateByPrimaryKey updRc
  void $ withTryCatch "postDriverFleetVehicleEdit:dropImagesProcessingAccess" $ dropImagesProcessingAccess (rc.documentImageId : maybeToList rc.documentImageId2)
  saveRCVersionMetadata updRc
  QVehicleExtra.updateVehicleFromRcEdit vehicleNoGuard displayCert mbMake mbModel mbColor year
  logTagInfo "dashboard -> fleetVehicleEdit" (rc.id.getId <> " " <> vehicleNoGuard)
  pure Success
  where
    nonEmptyStripMb :: Maybe Text -> Maybe Text
    nonEmptyStripMb Nothing = Nothing
    nonEmptyStripMb (Just t) =
      let s = T.strip t
       in if T.null s then Nothing else Just s

---------------------------------------------------------------------
postDriverUpdateFleetOwnerInfo ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Common.UpdateFleetOwnerInfoReq ->
  Flow APISuccess
postDriverUpdateFleetOwnerInfo merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  merchantOpCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let validateFn = if transporterConfig.isStrongNameCheckRequired then Common.validateUpdateFleetOwnerInfoReq else Common.validateUpdateFleetOwnerInfoReqWithLooseCheck
  runRequestValidation (validateFn merchantOpCity.country) req
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  let mobileCountryCode =
        fromMaybe (P.getCountryMobileCode merchantOpCity.country) $
          DCommon.appendPlusInMobileCountryCode req.mobileCountryCode <|> driver.mobileCountryCode
  whenJust req.mobileNo $ \reqMobileNo -> do
    mobileNumberHash <- getDbHash reqMobileNo
    person <- QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode mobileNumberHash merchant.id driver.role
    whenJust person $ \existing ->
      when (existing.id /= personId) $ throwError (MobileNumberAlreadyLinked reqMobileNo)
  whenJust req.email $ \reqEmail -> do
    person <- QPerson.findByEmailAndMerchantIdAndRole (Just reqEmail) merchant.id driver.role
    whenJust person $ \existing ->
      when (existing.id /= personId) $ throwError (EmailAlreadyLinked reqEmail)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  encNewPhoneNumber <- forM req.mobileNo encrypt
  let emailChanged = isJust req.email && (SSL.normalizeEmail <$> req.email) /= (SSL.normalizeEmail <$> driver.email)
      updDriver =
        driver
          { DP.mobileCountryCode = Just mobileCountryCode,
            DP.mobileNumber = encNewPhoneNumber,
            DP.email = req.email,
            DP.emailVerified = if emailChanged then Just False else driver.emailVerified,
            DP.emailSource = if emailChanged then Nothing else driver.emailSource,
            DP.firstName = fromMaybe driver.firstName req.firstName,
            DP.lastName = req.lastName
          }
  -- Update fleet owner info only if the record exists (fleet owners have it, operators don't)
  mbFleetOwnerInfo <- B.runInReplica (FOI.findByPrimaryKey personId)
  whenJust mbFleetOwnerInfo $ \fleetOwnerInfo -> do
    -- The fleet's contact number follows the same rules as setting it on its own ('DRegV2.updateFleetContact'): a
    -- blank one is refused, and a number is stored with a country code, the one sent, else the fleet's stored one,
    -- else the owner's own, else the merchant's. Checked before anything below is written.
    sentContactNumber <- DRegV2.validContactNumber req.contactMobileNo
    contactCountryCode <- case sentContactNumber of
      Just _ ->
        Just
          <$> DRegV2.contactCountryCodeOrMerchants
            merchant
            (DRegV2.nonBlank req.contactMobileCountryCode <|> DRegV2.nonBlank fleetOwnerInfo.contactMobileCountryCode <|> DRegV2.nonBlank updDriver.mobileCountryCode)
      Nothing -> pure (DRegV2.nonBlank req.contactMobileCountryCode <|> fleetOwnerInfo.contactMobileCountryCode)
    reqStripeIdNumber <- forM req.stripeIdNumber encrypt
    reqBusinessLicenseNumber <- forM req.businessLicenseNumber encrypt
    reqContactMobileNumber <- forM sentContactNumber encrypt
    reqContactEmail <- forM req.contactEmail encrypt
    let newFleetType = fromMaybe fleetOwnerInfo.fleetType (DRegV2.castFleetType <$> req.fleetType)
        updFleetOwnerInfo =
          fleetOwnerInfo
            { DFOI.stripeIdNumber = reqStripeIdNumber <|> fleetOwnerInfo.stripeIdNumber,
              DFOI.stripeAddress = req.stripeAddress <|> fleetOwnerInfo.stripeAddress,
              DFOI.fleetDob = req.fleetDob <|> fleetOwnerInfo.fleetDob,
              DFOI.fleetName = req.fleetName <|> fleetOwnerInfo.fleetName,
              DFOI.fleetType = newFleetType,
              DFOI.businessLicenseNumber = reqBusinessLicenseNumber <|> fleetOwnerInfo.businessLicenseNumber,
              -- The fleet's own contact: a part left out of the request stays as it is.
              DFOI.contactMobileCountryCode = contactCountryCode,
              DFOI.contactMobileNumber = reqContactMobileNumber <|> fleetOwnerInfo.contactMobileNumber,
              DFOI.contactEmail = reqContactEmail <|> fleetOwnerInfo.contactEmail
            }
    FOI.updateFleetOwnerInfo updFleetOwnerInfo
    -- Keep person.role in sync with fleet_type so role-based config lookups don't drift.
    when (newFleetType /= fleetOwnerInfo.fleetType) $ do
      fleetTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
      SGuard.withOnboardingAction fleetTransporterConfig SGuard.None SGuard.Approve (SGuard.TargetFleetOwner personId) $
        QPerson.updatePersonRole personId (DRegV2.castFleetTypeToRole newFleetType)
      fork "resyncFleetDriversToLTS" $ QFDAExtra.resyncFleetDriversToLTS personId

  QPerson.updateFleetOwnerDetails personId updDriver
  when emailChanged $ SSL.unlinkIdentitiesWithOtherEmail personId req.email
  pure Success

---------------------------------------------------------------------
getDriverFleetOperatorInfo ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Flow Common.FleetOwnerInfoRes
getDriverFleetOperatorInfo merchantShortId _opCity mbMobileCountryCode mbMobileNumber mbPersonId mbWalletId = do
  when (length (catMaybes [mbPersonId, mbMobileNumber, mbWalletId]) /= 1) $
    throwError $ InvalidRequest "Exactly one of query parameters \"mobileNumber\", \"personId\", \"walletId\" is required"
  when (isJust mbMobileCountryCode && isNothing mbMobileNumber) $
    throwError $ InvalidRequest "\"mobileCountryCode\" can be used only with \"mobileNumber\""
  merchant <- findMerchantByShortId merchantShortId
  person <- case (mbPersonId, mbMobileNumber, mbWalletId) of
    (Just pid, _, _) -> do
      person <- QPerson.findById (Id pid) >>= fromMaybeM (PersonDoesNotExist pid)
      pure person
    (_, Just mobileNumber, _) -> do
      mobileNumberHash <- getDbHash mobileNumber
      person <-
        QPerson.findByMobileNumberAndMerchantAndRoles
          (fromMaybe "+91" $ DCommon.appendPlusInMobileCountryCode mbMobileCountryCode)
          mobileNumberHash
          merchant.id
          [DP.FLEET_OWNER, DP.FLEET_BUSINESS, DP.OPERATOR]
          >>= fromMaybeM (PersonDoesNotExist mobileNumber)
      pure person
    (Nothing, Nothing, Just walletId) -> do
      account <- QFinanceAccount.findById (Id walletId) >>= fromMaybeM (InvalidRequest $ "Wallet account not found: " <> walletId)
      unless (account.counterpartyType == Just FLEET_OWNER && account.accountType == FinanceAccount.Liability) $
        throwError (InvalidRequest $ "WalletId does not belong to a FLEET_OWNER Liability account: " <> walletId)
      counterpartyId <- fromMaybeM (InvalidRequest $ "Wallet account missing counterpartyId: " <> walletId) account.counterpartyId
      person <- QPerson.findById (Id counterpartyId) >>= fromMaybeM (PersonDoesNotExist counterpartyId)
      pure person
    _ -> throwError $ InvalidRequest "Exactly one of query parameters \"mobileNumber\", \"personId\", \"walletId\" is required"
  getFleetOrOperatorInfo person

getDriverFleetOwnerInfo :: -- Deprecated, use getDriverFleetOperatorInfo
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Flow Common.FleetOwnerInfoRes
getDriverFleetOwnerInfo requestorMerchantShortId requestorCity driverId = do
  let personId = cast @Common.Driver @DP.Person driverId
  person <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  merchantOpCity <-
    CQMOC.findById person.merchantOperatingCityId
      >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
  unless (merchantOpCity.merchantShortId == requestorMerchantShortId && merchantOpCity.city == requestorCity) $ throwError (PersonDoesNotExist personId.getId)
  getFleetOrOperatorInfo person

getFleetOrOperatorInfo :: DP.Person -> Flow Common.FleetOwnerInfoRes
getFleetOrOperatorInfo person = do
  let personId = person.id
  mbFleetOwnerInfo <- B.runInReplica $ FOI.findByPrimaryKey person.id
  case mbFleetOwnerInfo of
    Nothing -> do
      unless (person.role == DP.OPERATOR) $ throwError (InvalidRequest "Person is not a fleet owner or operator")
      referral <- QDR.findById personId
      contact <- mapM decrypt person.mobileNumber
      let name = person.firstName <> maybe "" (" " <>) person.middleName <> maybe "" (" " <>) person.lastName

      -- Populate financial identity fields for OPERATOR
      mbDriverInfo <- QDriverInfo.findById personId
      mbGstin <- QDGExtra.findGSTInByDriverId personId
      mbPanCard <- QPanCard.findByDriverId personId
      mbBankAccount <- QDBA.findByPrimaryKey personId
      mbWalletAccount <- FWallet.getWalletAccountByOwner FLEET_OWNER personId.getId
      linkedDrivers <- FDV.findAllActiveByFleetOwnerId personId.getId

      let panAadhaarLinkedFlag' = (== DPanCard.PAN_AADHAAR_LINKED) <$> (mbPanCard >>= (.panAadhaarLinkage))
          gstinApplicableFlag' = mbGstin <&> \gstin -> gstin.verificationStatus == Documents.VALID
          bankAccountNumber' = mbBankAccount <&> (.accountId)
          bankIfsc' = mbBankAccount >>= (.ifscCode)
          bankVerificationStatus' = mbBankAccount <&> mkBankVerificationStatus
          walletId' = (\acc -> acc.id.getId) <$> mbWalletAccount
          upiId' = mbDriverInfo >>= (.payoutVpa)

      pure
        Common.FleetOwnerInfoRes
          { id = person.id.getId,
            mobileNo = contact,
            mobileCountryCode = person.mobileCountryCode,
            email = person.email,
            contactMobileNo = Nothing,
            contactMobileCountryCode = Nothing,
            contactEmail = Nothing,
            name = Just name,
            firstName = person.firstName,
            middleName = person.middleName,
            lastName = person.lastName,
            fleetType = "",
            referralCode = (.referralCode.getId) <$> referral,
            operatorReferralCode = Nothing,
            blocked = False,
            enabled = True,
            disabledReasonFlag = Nothing,
            verified = True,
            gstNumber = Nothing,
            gstImageId = Nothing,
            panNumber = Nothing,
            aadhaarNumber = Nothing,
            fleetConfig = Nothing,
            operatorName = Nothing,
            operatorContact = Nothing,
            operators = [],
            registeredAt = Nothing,
            businessLicenseNumber = Nothing,
            vatNumber = Nothing,
            approvedBy = Nothing,
            roleName = Just (show person.role),
            referredByOperatorId = Nothing,
            isEligibleForSubscription = Nothing,
            fleetDob = Nothing,
            stripeAddress = Nothing,
            stripeIdNumber = Nothing,
            updatedAt = person.updatedAt,
            panAadhaarLinkedFlag = panAadhaarLinkedFlag',
            gstinApplicableFlag = gstinApplicableFlag',
            tdsApplicableFlag = Nothing,
            walletId = walletId',
            bankAccountNumber = bankAccountNumber',
            bankIfsc = bankIfsc',
            bankVerificationStatus = bankVerificationStatus',
            upiId = upiId',
            linkedDriverIds = map (\assoc -> assoc.driverId.getId) linkedDrivers,
            fleetName = Nothing,
            address = Nothing,
            addressState = Nothing,
            addressDocumentType = Nothing,
            approved = Just True,
            enableCashRide = Nothing,
            companyOwnership = Nothing
          }
    Just fleetOwnerInfo -> do
      fleetConfig <- QFC.findByPrimaryKey personId
      fleetOperatorAssocs <- FOV.findByFleetOwnerId personId.getId True
      operatorsList <-
        if null fleetOperatorAssocs
          then pure []
          else do
            let operatorIds = map (.operatorId) fleetOperatorAssocs
            -- KV read: findAllByPersonIds reads Postgres only, so a just-created operator would be missing until drained.
            operators <- QPersonExtra.getDriversByIdIn (Id <$> operatorIds)
            forM fleetOperatorAssocs $ \fleetOperatorAssoc -> do
              operator <- case find (\op -> op.id.getId == fleetOperatorAssoc.operatorId) operators of
                Just op -> pure op
                Nothing -> throwError (PersonDoesNotExist fleetOperatorAssoc.operatorId)
              contact <- mapM decrypt operator.mobileNumber
              let nameParts = catMaybes [Just operator.firstName, operator.middleName, operator.lastName]
                  operatorName = T.intercalate " " nameParts
              pure (operatorName, contact)
      -- For backward compatibility using latest one in this field, have created new field to support multiple operators
      let (operatorName, operatorContact) = case operatorsList of
            [] -> (Nothing, Nothing)
            ((name, contact) : _) -> (Just name, contact)
      let mbOperatorId = (\foa -> Id foa.operatorId) <$> listToMaybe fleetOperatorAssocs
      referrals <- QDR.findAllByDriverIds (personId : maybeToList mbOperatorId)
      let referralCodeFor pid = (.referralCode.getId) <$> find ((== pid) . (.driverId)) referrals
          ownerReferralCode = referralCodeFor personId
          operatorReferralCode = mbOperatorId >>= referralCodeFor
      makeFleetOwnerInfoRes fleetConfig fleetOwnerInfo person operatorName operatorContact operatorsList ownerReferralCode operatorReferralCode
  where
    makeFleetOwnerInfoRes :: Maybe DFC.FleetConfig -> DFOI.FleetOwnerInformation -> DP.Person -> Maybe Text -> Maybe Text -> [(Text, Maybe Text)] -> Maybe Text -> Maybe Text -> Flow Common.FleetOwnerInfoRes
    makeFleetOwnerInfoRes mbFleetConfig DFOI.FleetOwnerInformation {..} fleetOwner operatorName operatorContact operatorsList ownerReferralCode operatorReferralCode = do
      let fleetConfig =
            mbFleetConfig <&> \fleetConfig' ->
              Common.FleetConfig
                { allowAutomaticRoundTripAssignment = fleetConfig'.allowAutomaticRoundTripAssignment,
                  allowEndingMidRoute = fleetConfig'.allowEndingMidRoute,
                  allowStartRideFromQR = fleetConfig'.allowStartRideFromQR,
                  endRideDistanceThreshold = fleetConfig'.endRideDistanceThreshold,
                  rideEndApproval = fleetConfig'.rideEndApproval,
                  autoAssignDefaultOn = (.defaultOn) <$> fleetConfig'.autoAssign,
                  allowDriverToToggleAutoAssign = (.allowDriverToToggle) <$> fleetConfig'.autoAssign,
                  allowCancellationByDriver = Just fleetConfig'.allowCancellationByDriver,
                  ignoreDriverAreaAndDistancePreference = (.disableDriverAreaAndDistancePreference) <$> fleetConfig'.autoAssign,
                  fleetPoolingPriority = fleetConfig'.fleetPoolingPriority
                }
      gstNumber' <- decryptWithDefault gstNumber gstNumberDec
      panNumber' <- decryptWithDefault panNumber panNumberDec
      aadhaarNumber' <- decryptWithDefault aadhaarNumber aadhaarNumberDec
      businessLicenseNumber' <- decryptWithDefault businessLicenseNumber businessLicenseNumberDec
      stripeIdNumber' <- forM stripeIdNumber decrypt
      let name = fleetOwner.firstName <> maybe "" (" " <>) fleetOwner.middleName <> maybe "" (" " <>) fleetOwner.lastName
      mobileNo' <- mapM decrypt fleetOwner.mobileNumber
      contactMobileNo' <- mapM decrypt contactMobileNumber
      contactEmail' <- mapM decrypt contactEmail

      -- Fetch GSTIN details for gstinApplicableFlag and gstImageId
      mbGstin <- QDGExtra.findGSTInByDriverId fleetOwnerPersonId
      let gstinApplicableFlag = mbGstin <&> \gstin -> gstin.verificationStatus == Documents.VALID
      let gstImageIdVal = mbGstin <&> \gstin -> gstin.documentImageId1.getId

      -- Fetch DriverPanCard for panAadhaarLinkedFlag
      mbPanCard <- QPanCard.findByDriverId fleetOwnerPersonId
      let panAadhaarLinkedFlag =
            (== DPanCard.PAN_AADHAAR_LINKED) <$> (mbPanCard >>= (.panAadhaarLinkage))

      -- tdsApplicableFlag - check from FleetOwnerInfo or config (defaulting to Nothing for now)
      let tdsApplicableFlag = Just $ isJust tdsRate

      -- Fetch bank account details (similar to Driver info)
      mbBankAccount <- QDBA.findByPrimaryKey fleetOwnerPersonId
      let bankAccountNumber' = mbBankAccount <&> (.accountId)
      let bankIfsc' = mbBankAccount >>= (.ifscCode)
      -- wallet_id = Account_id from Finance_account where counterparty_id = fleet_owner_id AND AccountType = Liability
      mbWalletAccount <- FWallet.getWalletAccountByOwner FLEET_OWNER fleetOwnerPersonId.getId
      let walletId' = (\acc -> acc.id.getId) <$> mbWalletAccount
      let bankVerificationStatus' = mbBankAccount <&> mkBankVerificationStatus

      -- upiId from FleetOwnerInformation
      let upiId' = payoutVpa

      -- Fetch linked drivers
      linkedDrivers <- FDV.findAllActiveByFleetOwnerId fleetOwnerPersonId.getId

      return $
        Common.FleetOwnerInfoRes
          { fleetType = show fleetType,
            referralCode = ownerReferralCode,
            operatorReferralCode = operatorReferralCode,
            gstNumber = gstNumber',
            gstImageId = gstImageIdVal,
            panNumber = panNumber',
            aadhaarNumber = aadhaarNumber',
            businessLicenseNumber = businessLicenseNumber',
            stripeIdNumber = stripeIdNumber',
            approvedBy = Nothing,
            id = fleetOwnerPersonId.getId,
            name = Just name,
            firstName = fleetOwner.firstName,
            middleName = fleetOwner.middleName,
            lastName = fleetOwner.lastName,
            mobileNo = mobileNo',
            mobileCountryCode = fleetOwner.mobileCountryCode,
            email = fleetOwner.email,
            contactMobileNo = contactMobileNo',
            contactMobileCountryCode = contactMobileCountryCode,
            contactEmail = contactEmail',
            roleName = Just (show fleetOwner.role),
            isEligibleForSubscription = Just isEligibleForSubscription,
            operatorName = operatorName,
            operatorContact = operatorContact,
            operators = operatorsList,
            bankAccountNumber = bankAccountNumber',
            bankIfsc = bankIfsc',
            bankVerificationStatus = bankVerificationStatus',
            walletId = walletId',
            panAadhaarLinkedFlag = panAadhaarLinkedFlag,
            gstinApplicableFlag = gstinApplicableFlag,
            tdsApplicableFlag = tdsApplicableFlag,
            upiId = upiId',
            linkedDriverIds = map (\assoc -> assoc.driverId.getId) linkedDrivers,
            addressDocumentType = DDriver.castToCommon <$> addressDocumentType,
            disabledReasonFlag = castDisabledReasonFlag <$> disabledReasonFlag,
            enableCashRide = Just (fromMaybe True enableCashRide),
            companyOwnership = Just (DCommon.castDriverCompanyOwnership (DFO.fleetCompanyOwnershipOf (Just fleetType))),
            ..
          }

---------------------------------------------------------------------

postDriverFleetSendJoiningOtp ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Common.AuthReq ->
  Flow Common.AuthRes
postDriverFleetSendJoiningOtp merchantShortId opCity fleetOwnerName mbFleetOwnerId mbRequestorId req = do
  let phoneNumber = req.mobileCountryCode <> req.mobileNumber
  sendOtpRateLimitOptions <- asks (.sendOtpRateLimitOptions)
  checkSlidingWindowLimitWithOptions (makeFleetDriverHitsCountKey phoneNumber) sendOtpRateLimitOptions

  merchant <- findMerchantByShortId merchantShortId
  whenJust mbFleetOwnerId $ \fleetOwnerId -> do
    void $ FleetAccess.checkRequestorAccessToFleet False mbRequestorId fleetOwnerId
    DCommon.checkFleetOwnerVerification fleetOwnerId merchant.fleetOwnerEnabledCheck
  smsCfg <- asks (.smsCfg)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  merchantOpCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  MobileValidation.validateMobileNumber transporterConfig req.mobileNumber req.mobileCountryCode merchantOpCity.country
  mobileNumberHash <- getDbHash req.mobileNumber
  mbPerson <- B.runInReplica $ QP.findByMobileNumberAndMerchantAndRole req.mobileCountryCode mobileNumberHash merchant.id DP.DRIVER
  case mbPerson of
    Nothing -> DRBReg.auth merchantShortId opCity req -------------- to onboard a driver that is not the part of the fleet
    Just person -> do
      withLogTag ("personId_" <> getId person.id) $ do
        SA.checkForDriverAssociationOverwrite merchant person.id
        let useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp

        otpCode <- maybe generateOTPCode return useFakeOtpM
        whenNothing_ useFakeOtpM $ do
          (mbSender, message, templateId, messageType) <-
            MessageBuilder.buildFleetJoiningMessage merchantOpCityId person.language $
              MessageBuilder.BuildFleetJoiningMessageReq
                { otp = otpCode,
                  fleetOwnerName = fleetOwnerName
                }
          let sender = fromMaybe smsCfg.sender mbSender
          Sms.sendSMS person.merchantId merchantOpCityId (Sms.SendSMSReq message phoneNumber sender templateId messageType) >>= Sms.checkSmsResult
        let key = makeFleetDriverOtpKey phoneNumber
        Redis.setExp key otpCode 3600
      pure $ Common.AuthRes {authId = "ALREADY_USING_APPLICATION", attempts = 0}

---------------------------------------------------------------------
postDriverFleetVerifyJoiningOtp ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  Common.VerifyFleetJoiningOtpReq ->
  Flow APISuccess
postDriverFleetVerifyJoiningOtp merchantShortId opCity fleetOwnerId mbAuthId mbRequestorId req = do
  FleetAccess.FleetOwnerInfo {fleetOwner, mbOperator} <- FleetAccess.checkRequestorAccessToFleet False mbRequestorId fleetOwnerId
  merchant <- findMerchantByShortId merchantShortId
  DCommon.checkFleetOwnerVerification fleetOwnerId merchant.fleetOwnerEnabledCheck
  mobileNumberHash <- getDbHash req.mobileNumber
  person <- B.runInReplica $ QP.findByMobileNumberAndMerchantAndRole req.mobileCountryCode mobileNumberHash merchant.id DP.DRIVER >>= fromMaybeM (PersonNotFound req.mobileNumber)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  merchantOpCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  MobileValidation.validateMobileNumber transporterConfig req.mobileNumber req.mobileCountryCode merchantOpCity.country
  case mbAuthId of
    Just authId -> do
      smsCfg <- asks (.smsCfg)
      deviceToken <- fromMaybeM DeviceTokenNotFound $ req.deviceToken
      -- The code is checked before anything changes: only a caller who has the code this driver was sent may end
      -- the driver's current links.
      SOnboardingComms.guardFleetMovesDriver transporterConfig (fleetRequestorActor mbRequestorId fleetOwner mbOperator) person
      verifiedDriverId <- DRBReg.verifyDriverOtp authId True transporterConfig Common.AuthVerifyReq {otp = req.otp, deviceToken = deviceToken, isOnboardingFlow = Nothing}
      unless (verifiedDriverId == person.id) $ throwError (InvalidRequest "This code was not sent to this mobile number")
      SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver (Id fleetOwnerId) person.id) SGuard.LinkToFleet (SGuard.TargetDriver person.id) $ do
        SA.endDriverAssociations merchantOpCityId transporterConfig person
        when (transporterConfig.blockDriverOwnRCForFleetDrivers == Just True || merchant.overwriteAssociation == Just True) $
          DomainRC.endRCAssociationsAndRemoveVehicle transporterConfig DomainRC.All person.id
        -- linkDriverToFleet carries every link step: the individual-driver check, FLEET_DRIVER after the
        -- association, the fleet-subscription notification, the bank-account delete and the analytics.
        void $ DRBReg.linkDriverToFleet person.id fleetOwnerId (mbOperator <&> (.id)) transporterConfig
        whenJust mbOperator $ \referredOperator ->
          DOR.makeDriverReferredByOperator merchantOpCityId person.id referredOperator.id

      let phoneNumber = req.mobileCountryCode <> req.mobileNumber
      withLogTag ("personId_" <> getId person.id) $ do
        let useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
        whenNothing_ useFakeOtpM $
          do
            (mbSender, message, templateId, messageType) <-
              MessageBuilder.buildFleetJoinAndDownloadAppMessage merchantOpCityId person.language $
                MessageBuilder.BuildDownloadAppMessageReq
                  { fleetOwnerName = fleetOwner.firstName
                  }
            let sender = fromMaybe smsCfg.sender mbSender
            Sms.sendSMS person.merchantId merchantOpCityId (Sms.SendSMSReq message phoneNumber sender templateId messageType)
            >>= Sms.checkSmsResult
    Nothing -> do
      let key = makeFleetDriverOtpKey (req.mobileCountryCode <> req.mobileNumber)
      otp <- Redis.get key >>= fromMaybeM OtpNotFound
      when (otp /= req.otp) $ throwError InvalidOtp
      linkExistingDriverToFleet merchant merchantOpCityId transporterConfig (fleetRequestorActor mbRequestorId fleetOwner mbOperator) fleetOwnerId person

  pure Success

-- | Who is making a fleet-dashboard request: the fleet (an operator acts for the fleet it adds to), or None for an admin.
fleetRequestorActor :: Maybe Text -> DP.Person -> Maybe DP.Person -> SGuard.Actor
fleetRequestorActor mbRequestorId fleetOwner mbOperator = case mbOperator of
  Just _ -> SGuard.ActorFleet fleetOwner.id
  Nothing
    | maybe True (== fleetOwner.id.getId) mbRequestorId -> SGuard.ActorFleet fleetOwner.id
    | otherwise -> SGuard.None

linkExistingDriverToFleet :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> DTCConfig.TransporterConfig -> SGuard.Actor -> Text -> DP.Person -> Flow ()
linkExistingDriverToFleet merchant merchantOpCityId transporterConfig requestorActor fleetOwnerId person = do
  checkAssoc <- B.runInReplica $ QFDV.findByDriverIdAndFleetOwnerId person.id fleetOwnerId True
  when (isJust checkAssoc) $ throwError (InvalidRequest "Driver already associated with fleet")
  -- Read before endDriverAssociations below ends any link the driver has to another fleet.
  wasIndividual <- SA.isIndividualDriverForFleetLink transporterConfig person.id

  SOnboardingComms.guardFleetMovesDriver transporterConfig requestorActor person
  SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver (Id fleetOwnerId) person.id) SGuard.LinkToFleet (SGuard.TargetDriver person.id) $ do
    SA.endDriverAssociations merchantOpCityId transporterConfig person
    when (transporterConfig.blockDriverOwnRCForFleetDrivers == Just True || merchant.overwriteAssociation == Just True) $
      DomainRC.endRCAssociationsAndRemoveVehicle transporterConfig DomainRC.All person.id
    QFDV.createFleetDriverAssociationWithLTSSync person.id (Id fleetOwnerId) Nothing (Just person.merchantId) (Just person.merchantOperatingCityId)
    SOnboardingComms.setOnboardingAsWithoutLock transporterConfig person DI.FLEET_DRIVER
    fork "applyFleetSettings" $ FDS.applyFleetSettingsToDriver person.id merchantOpCityId
    when (transporterConfig.deleteDriverBankAccountWhenLinkToFleet == Just True) $
      whenM (isJust <$> QFDV.resolveFinanceFleetOwnerId person.id (Just fleetOwnerId)) $ QDBA.deleteById person.id
    Analytics.handleDriverAnalyticsAndFlowStatus
      transporterConfig
      person.id
      Nothing
      ( \_ -> do
          Analytics.incrementFleetOwnerAnalyticsActiveDriverCount transporterConfig (Just fleetOwnerId) person.id
      )
      ( \driverInfo -> do
          DDriverMode.incrementFleetOperatorStatusKeyForDriver DP.FLEET_OWNER fleetOwnerId driverInfo.driverFlowStatus
      )
  when wasIndividual $
    fork "Fleet subscription activated notification" $
      SA.notifyOnFleetSubscriptionActivated merchantOpCityId person fleetOwnerId

-- | The code in a fleet driver's shared link is their consent, so they are linked as active with no consent SMS.
postDriverFleetOnboardingLinkConsent ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Common.OnboardingLinkConsentReq ->
  Flow APISuccess
postDriverFleetOnboardingLinkConsent merchantShortId opCity fleetOwnerId mbRequestorId req = do
  FleetAccess.FleetOwnerInfo {fleetOwner, mbOperator} <- FleetAccess.checkRequestorAccessToFleet False mbRequestorId fleetOwnerId
  merchant <- findMerchantByShortId merchantShortId
  DCommon.checkFleetOwnerVerification fleetOwnerId merchant.fleetOwnerEnabledCheck
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let driverId = cast @Common.Driver @DP.Person req.driverId
  person <- QP.findById driverId >>= fromMaybeM (PersonDoesNotExist driverId.getId)
  unless (person.merchantId == merchant.id && person.merchantOperatingCityId == merchantOpCityId) $ throwError (PersonDoesNotExist driverId.getId)
  redeemCfg <- DReg.getRedeemTempAppCodeCfg DReg.shareLinkTempAppCodeCfg
  mbCodeOwner <- TempAppCode.redeemTempAppCode redeemCfg req.code
  unless (mbCodeOwner == Just driverId.getId) $ throwError (InvalidRequest "This onboarding link is invalid or code has expired")
  driverInfo <- QDriverInfo.findById driverId >>= fromMaybeM DriverInfoNotFound
  unless (driverInfo.onboardingAs == Just DI.FLEET_DRIVER) $ throwError (InvalidRequest "Driver is no longer onboarding as a fleet driver")
  -- Only a driver with no fleet association can be added.
  existingAssocs <- FDV.findAllByDriverIdWithStatus driverId
  unless (null existingAssocs) $ throwError (InvalidRequest "Driver is already linked to a fleet")
  linkExistingDriverToFleet merchant merchantOpCityId transporterConfig (fleetRequestorActor mbRequestorId fleetOwner mbOperator) fleetOwnerId person
  Redis.del (TempAppCode.mkCodeKey DReg.shareLinkTempAppCodeCfg req.code)
  pure Success

makeFleetDriverOtpKey :: Text -> Text
makeFleetDriverOtpKey phoneNo = "Fleet:Driver:PhoneNo" <> phoneNo

makeFleetDriverHitsCountKey :: Text -> Text
makeFleetDriverHitsCountKey phoneNo = "Fleet:Driver:PhoneNoHits" <> phoneNo <> ":hitsCount"

---------------------------------------------------------------------
postDriverFleetLinkRCWithDriver ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Common.LinkRCWithDriverForFleetReq ->
  Flow APISuccess
postDriverFleetLinkRCWithDriver merchantShortId opCity fleetOwnerId mbRequestorId req = do
  void $ FleetAccess.checkRequestorAccessToFleet False mbRequestorId fleetOwnerId
  merchant <- findMerchantByShortId merchantShortId
  DCommon.checkFleetOwnerVerification fleetOwnerId merchant.fleetOwnerEnabledCheck
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  merchantOpCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  phoneNumberHash <- getDbHash req.driverMobileNumber
  let mobileCountryCode = fromMaybe (P.getCountryMobileCode merchantOpCity.country) (DCommon.appendPlusInMobileCountryCode req.driverMobileCountryCode)
  driver <- QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode phoneNumberHash merchant.id DP.DRIVER >>= fromMaybeM (DriverNotFound req.driverMobileNumber)
  let merchantId = driver.merchantId
  unless (merchant.id == merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist driver.id.getId)
  driverInfo <- QDriverInfo.findById driver.id >>= fromMaybeM (DriverNotFound driver.id.getId)
  unless driverInfo.enabled $ throwError DriverAccountDisabled
  when driverInfo.blocked $ throwError (DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason))
  unless driverInfo.verified $ throwError (InvalidRequest "Driver documents are not verified")
  rc <- RCQuery.findLastVehicleRCWrapper req.vehicleRegistrationNumber >>= fromMaybeM (RCNotFound req.vehicleRegistrationNumber)
  when (isNothing rc.fleetOwnerId || (isJust rc.fleetOwnerId && rc.fleetOwnerId /= Just fleetOwnerId)) $ throwError VehicleNotPartOfFleet
  unless (rc.verificationStatus == Documents.VALID) $ throwError RcNotValid
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  validateFleetDriverAssociation fleetOwnerId driver.id
  isValidAssociation <- checkRCAssociationForDriver driver.id (Just rc) False
  when (not isValidAssociation) $ do
    allLinkedRCs <- DAQuery.findAllLinkedByDriverId driver.id
    rcs <- RCQuery.findAllById (map (.rcId) allLinkedRCs)
    let validLinkedRCs = filter (\rc' -> rc'.verificationStatus /= Documents.INVALID) rcs
    unless (length validLinkedRCs < transporterConfig.rcLimit) $ throwError (RCLimitReached transporterConfig.rcLimit)
    SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver (Id fleetOwnerId) driver.id) SGuard.LinkVehicle (SGuard.TargetVehicleById rc.id) $
      createDriverRCAssociationIfPossible transporterConfig driver.id rc
  return Success

---------------------------------------------------------------------
postDriverDashboardFleetWmbTripEnd ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.TripTransaction ->
  Text ->
  Maybe Common.ActionSource ->
  Flow APISuccess
postDriverDashboardFleetWmbTripEnd _ _ tripTransactionId fleetOwnerId mbTerminationSource = do
  fleetConfig <- QFC.findByPrimaryKey (Id fleetOwnerId) >>= fromMaybeM (FleetConfigNotFound fleetOwnerId)
  tripTransaction <- QTT.findByTransactionId (cast tripTransactionId) >>= fromMaybeM (TripTransactionNotFound tripTransactionId.getId)
  mbCurrentDriverLocation <-
    withTryCatch "driversLocation:postDriverDashboardFleetWmbTripEnd" (LF.driversLocation [tripTransaction.driverId])
      >>= \case
        Left _ -> do
          logError "Driver is not active since 24 hours, please ask driver to go online and then end the trip."
          return Nothing
        Right locations -> do
          let location = listToMaybe locations
          when (isNothing location) $ logError "Driver is not active since 24 hours, please ask driver to go online and then end the trip."
          return location
  void $ WMB.cancelTripTransaction fleetConfig tripTransaction (maybe (LatLong 0.0 0.0) (\currentDriverLocation -> LatLong currentDriverLocation.lat currentDriverLocation.lon) mbCurrentDriverLocation) (castActionSource mbTerminationSource)
  pure Success

castActionSource :: Maybe Common.ActionSource -> DTT.ActionSource
castActionSource actionSource = case actionSource of
  Just Common.DriverDirect -> DTT.DriverDirect
  Just Common.DriverOnApproval -> DTT.DriverOnApproval
  Just Common.AutoDetect -> DTT.AutoDetect
  Just Common.Dashboard -> DTT.Dashboard
  Just Common.ForceDashboard -> DTT.ForceDashboard
  Just Common.CronJob -> DTT.CronJob
  Nothing -> DTT.Dashboard

---------------------------------------------------------------------

getDriverFleetGetAllBadge :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Text -> Maybe DFBT.FleetBadgeType -> Maybe Bool -> Maybe Text -> Flow Common.FleetBadgeResT
getDriverFleetGetAllBadge merchantShortId opCity limit offset mbSearchString mbFleetOwnerId =
  getDriverFleetGetAllBadgeResolving (`getFleetOwnerIds` mbFleetOwnerId) False merchantShortId opCity limit offset mbSearchString

-- | 'getDriverFleetGetAllBadge' with the way the fleets are found passed in: once fleet scope is enforced they
-- come from the caller's scope, which the member association says nothing about. The lists of active and of
-- inactive badges have always covered every fleet; @onlyTheseFleets@ holds them to the fleets found.
getDriverFleetGetAllBadgeResolving :: (Text -> Flow [(Text, Text)]) -> Bool -> ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe DFBT.FleetBadgeType -> Maybe Bool -> Maybe Text -> Flow Common.FleetBadgeResT
getDriverFleetGetAllBadgeResolving resolveFleets onlyTheseFleets merchantShortId opCity limit offset mbSearchString mbBadgeType mbIsActive mbMemberPersonId = do
  memberPersonId <- mbMemberPersonId & fromMaybeM (InvalidRequest "Member Person ID is required")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  fleetOwnerInfo <- resolveFleets memberPersonId
  let fleetOwnerIds = map fst fleetOwnerInfo
      fleetNameMap = Map.fromList fleetOwnerInfo
      mbBadgeFleets = if onlyTheseFleets then Just fleetOwnerIds else Nothing
  case mbIsActive of
    Just True -> do
      activeBadges <- QFBA.findAllActiveFleetBadgeAssociation mbBadgeFleets limit offset mbSearchString mbBadgeType
      fleetBadgeInfos <-
        mapM
          ( \(_, badge) -> do
              pure $
                Common.FleetBadgesAPIEntityT
                  { badgeName = badge.badgeName,
                    isActive = True,
                    badgeType = badge.badgeType,
                    fleetOwnerId = badge.fleetOwnerId.getId,
                    fleetOwnerName = fromMaybe "" (Map.lookup badge.fleetOwnerId.getId fleetNameMap)
                  }
          )
          activeBadges
      return $ Common.FleetBadgeResT {..}
    Just False -> do
      inactiveBadges <- QFBA.findAllInactiveFleetBadgeAssociation mbBadgeFleets limit offset mbSearchString mbBadgeType
      fleetBadgeInfos <-
        mapM
          ( \(_, badge) -> do
              pure $
                Common.FleetBadgesAPIEntityT
                  { badgeName = badge.badgeName,
                    isActive = False,
                    badgeType = badge.badgeType,
                    fleetOwnerId = badge.fleetOwnerId.getId,
                    fleetOwnerName = fromMaybe "" (Map.lookup badge.fleetOwnerId.getId fleetNameMap)
                  }
          )
          inactiveBadges
      return $ Common.FleetBadgeResT {..}
    Nothing -> do
      fleetBadgesByOwner <- QFB.findAllMatchingBadgesMultiFleetOwner mbSearchString (toInteger <$> limit) (toInteger <$> offset) merchantOpCity.id fleetOwnerIds mbBadgeType
      fleetBadgeInfos <-
        mapM
          ( \badge -> do
              driverBadgeAssociation <- QFBA.findActiveFleetBadgeAssociationById badge.id badge.badgeType
              pure $
                Common.FleetBadgesAPIEntityT
                  { badgeName = badge.badgeName,
                    isActive = isJust driverBadgeAssociation,
                    badgeType = badge.badgeType,
                    fleetOwnerId = badge.fleetOwnerId.getId,
                    fleetOwnerName = fromMaybe "" (Map.lookup badge.fleetOwnerId.getId fleetNameMap)
                  }
          )
          fleetBadgesByOwner
      return $ Common.FleetBadgeResT {..}

---------------------------------------------------------------------
getDriverFleetRoutes ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe LatLong ->
  Maybe Text ->
  Int ->
  Int ->
  Flow Common.RouteAPIResp
getDriverFleetRoutes merchantShortId opCity fleetOwnerId mbCurrentLocation mbSearchString limit offset = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let vehicleType = DVC.BUS
  fleetRoutesByOwner <- QFRA.findAllByFleetOwnerIdAndCityId (Id fleetOwnerId) merchantOpCity.id
  let existedRouteCodes = map (.routeCode) fleetRoutesByOwner
  allRoutes <- case mbSearchString of
    Just searchString -> QRoute.findAllMatchingRoutes (Just searchString) (Just $ toInteger limit) (Just $ toInteger offset) merchantOpCity.id vehicleType existedRouteCodes
    Nothing -> QRoute.findAllByMerchantOperatingCityAndVehicleType (Just limit) (Just offset) merchantOpCity.id vehicleType existedRouteCodes
  listItem <- case mbCurrentLocation of
    Nothing -> return $ map (\route -> createRouteRespItem route Nothing) allRoutes
    Just startLocation -> do
      sortedRoutesWithDistance <- getRoutesByLocation merchant.id merchantOpCity.id startLocation allRoutes
      return $ map (\rData -> createRouteRespItem rData.route rData.distance) sortedRoutesWithDistance
  let summary = Common.Summary {totalCount = 10000, count = length listItem}
  pure $ Common.RouteAPIResp {listItem = listItem, summary = summary}

data RouteData = RouteData
  { route :: DRoute.Route,
    distance :: Maybe Meters
  }
  deriving (Generic, Show, ToJSON, FromJSON)

data RouteDetails = RouteDetails
  { lat :: Double,
    lon :: Double,
    route :: DRoute.Route
  }
  deriving (Generic, Show, HasCoordinates, ToJSON, FromJSON)

createRouteRespItem :: DRoute.Route -> Maybe Meters -> Common.RouteRespItem
createRouteRespItem route distance = do
  Common.RouteRespItem
    { code = route.code,
      shortName = route.shortName,
      longName = route.longName,
      startPoint = route.startPoint,
      endPoint = route.endPoint,
      distance = distance,
      totalStops = Nothing,
      waypoints = Nothing,
      timeBounds = Just route.timeBounds
    }

getRoutesByLocation :: () => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> LatLong -> [DRoute.Route] -> Flow [RouteData]
getRoutesByLocation merchantId merchantOpCityId origin routes_ = do
  if null routes_
    then return []
    else do
      let routes = map mkRouteWithLatLon routes_
      let maxBatchSize = 100
          routeBatches = chunksOf maxBatchSize routes
      batchedResults <- fmap concat $
        forM routeBatches $ \batch -> do
          res <-
            withTryCatch "getDistances:getRoutesByLocation" $
              Maps.getDistances merchantId merchantOpCityId Nothing $
                Maps.GetDistancesReq
                  { origins = fromList batch,
                    destinations = fromList [origin],
                    distanceUnit = Meter,
                    sourceDestinationMapping = Nothing,
                    travelMode = Just Maps.CAR
                  }
          case res of
            Left _ -> return $ map (\routeDetails -> RouteData {route = routeDetails.route, distance = Nothing}) batch
            Right routeDistanceResp -> return $ map (\routeWithDistance -> RouteData {route = routeWithDistance.origin.route, distance = Just routeWithDistance.distance}) (toList routeDistanceResp)
      let sortedRoutes = sortOn (.distance) batchedResults
      pure sortedRoutes
  where
    mkRouteWithLatLon route =
      RouteDetails
        { lat = route.startPoint.lat,
          lon = route.startPoint.lon,
          route = route
        }

---------------------------------------------------------------------
getDriverFleetPossibleRoutes ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Text ->
  Flow Common.RouteAPIResp
getDriverFleetPossibleRoutes merchantShortId opCity fleetOwnerId startStopCode = do
  merchant <- findMerchantByShortId merchantShortId
  merchanOperatingCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  now <- getCurrentTime
  let day = dayOfWeek (utctDay now)
  fleetRoutesByOwner <- QFRA.findAllByFleetOwnerIdAndCityId (Id fleetOwnerId) merchanOperatingCity.id
  let existedRouteCodes = map (.routeCode) fleetRoutesByOwner
  possibleRoutes <- QRTSM.findAllByStopCodeAndStopSequenceAndRoutes startStopCode 1 1 day existedRouteCodes
  listItem <-
    mapM
      ( \rtsmData -> do
          route <- CQRoute.findByRouteCode rtsmData.routeCode >>= fromMaybeM (RouteNotFound rtsmData.routeCode)
          pure $ createRouteRespItem route Nothing
      )
      possibleRoutes
  let summary = Common.Summary {totalCount = 10000, count = length listItem}
  pure $ Common.RouteAPIResp {listItem = listItem, summary = summary}

---------------------------------------------------------------------
postDriverFleetTripPlanner ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.TripPlannerReq ->
  Flow APISuccess
postDriverFleetTripPlanner merchantShortId opCity fleetOwnerId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  fleetConfig <- QFC.findByPrimaryKey (Id fleetOwnerId) >>= fromMaybeM (FleetConfigNotFound fleetOwnerId)
  mbDriverBadge <-
    case req.driverBadgeName <|> req.badgeName of
      Just driverBadgeName -> do
        driverBadge <- WMB.validateBadgeAssignment (cast req.driverId) merchant.id merchantOpCity.id fleetConfig.fleetOwnerId.getId driverBadgeName DFBT.DRIVER
        WMB.linkFleetBadge (cast req.driverId) merchant.id merchantOpCity.id fleetOwnerId driverBadge DFBT.DRIVER
        return $ Just driverBadge
      Nothing -> pure Nothing
  mbConductorBadge <-
    case req.conductorBadgeName of
      Just conductorBadgeName -> do
        conductorBadge <- WMB.validateBadgeAssignment (cast req.driverId) merchant.id merchantOpCity.id fleetConfig.fleetOwnerId.getId conductorBadgeName DFBT.CONDUCTOR
        WMB.linkFleetBadge (cast req.driverId) merchant.id merchantOpCity.id fleetOwnerId conductorBadge DFBT.CONDUCTOR
        return $ Just conductorBadge
      Nothing -> pure Nothing
  mbPilotBadge <-
    case req.pilotBadgeName of
      Just pilotBadgeName -> do
        pilotBadge <- WMB.validateBadgeAssignment (cast req.driverId) merchant.id merchantOpCity.id fleetConfig.fleetOwnerId.getId pilotBadgeName DFBT.OFFICER
        WMB.linkFleetBadge (cast req.driverId) merchant.id merchantOpCity.id fleetOwnerId pilotBadge DFBT.OFFICER
        return $ Just pilotBadge
      Nothing -> pure Nothing
  withTryCatch
    "validateVehicleAssignment:postDriverFleetTripPlanner"
    ( do
        vehicleRC <- WMB.validateVehicleAssignment (cast req.driverId) req.vehicleNumber merchant.id merchantOpCity.id fleetConfig.fleetOwnerId.getId
        WMB.linkVehicleToDriver (cast req.driverId) merchant.id merchantOpCity.id fleetConfig fleetOwnerId req.vehicleNumber vehicleRC
        return vehicleRC
    )
    >>= \case
      Left err -> do
        _ <- WMB.unlinkFleetBadgeFromDriver (cast req.driverId)
        throwError (InternalError $ "Something went wrong while linking vehicle to driver. Error: " <> (T.pack $ displayException err))
      Right vehicleRC -> do
        createTripTransactions merchant.id merchantOpCity.id fleetOwnerId req.driverId vehicleRC (mbDriverBadge <|> mbPilotBadge) mbConductorBadge req.trips
        pure Success

createTripTransactions :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Text -> Id Common.Driver -> DVRC.VehicleRegistrationCertificate -> Maybe DFB.FleetBadge -> Maybe DFB.FleetBadge -> [Common.TripDetails] -> Flow ()
createTripTransactions merchantId merchantOpCityId fleetOwnerId driverId vehicleRC mbDriverBadge mbConductorBadge trips = do
  initialActiveTrip <- WMB.findNextActiveTripTransaction fleetOwnerId (cast driverId)
  let (isActive, mbScheduledTripTime) = case initialActiveTrip of
        Just tripTransaction -> (True, if tripTransaction.status == DTT.TRIP_ASSIGNED then tripTransaction.scheduledTripTime else Nothing)
        Nothing -> (False, Nothing)
  (allTransactions, _, mbLeastScheduledTripTime) <-
    foldM
      ( \(accTransactions, updatedIsActive, mbScheduledTripTime') trip -> do
          ( if updatedIsActive
              then do
                case trip.tripType of
                  Just Common.PILOT -> do
                    if fromMaybe False ((>) <$> mbScheduledTripTime' <*> trip.scheduledTripTime)
                      then do
                        tripTransactions <- makeTripTransactions trip DTT.TRIP_ASSIGNED
                        return (accTransactions <> tripTransactions, updatedIsActive, trip.scheduledTripTime)
                      else do
                        tripTransactions <- makeTripTransactions trip DTT.UPCOMING
                        return (accTransactions <> tripTransactions, updatedIsActive, mbScheduledTripTime')
                  _ -> do
                    tripTransactions <- makeTripTransactions trip DTT.UPCOMING
                    return (accTransactions <> tripTransactions, updatedIsActive, mbScheduledTripTime')
              else do
                tripTransactions <- makeTripTransactions trip DTT.TRIP_ASSIGNED
                return (accTransactions <> tripTransactions, True, mbScheduledTripTime')
            )
      )
      ([], isActive, mbScheduledTripTime)
      (sortOn (.scheduledTripTime) trips)
  WMB.findNextActiveTripTransaction fleetOwnerId (cast driverId)
    >>= \case
      Just tTran -> do
        when (fromMaybe False ((<) <$> mbLeastScheduledTripTime <*> tTran.scheduledTripTime)) $ QTT.updateStatus DTT.UPCOMING tTran.id
        QTT.createMany allTransactions
      Nothing -> do
        QTT.createMany allTransactions
        whenJust (listToMaybe allTransactions) $ \tripTransaction -> do
          case tripTransaction.tripType of
            Just DTT.PILOT -> do
              psource <- maybe (throwError (InternalError "Pilot source not found")) pure tripTransaction.pilotSource
              pdestination <- maybe (throwError (InternalError "Pilot destination not found")) pure tripTransaction.pilotDestination
              WMB.postAssignTripTransaction tripTransaction Nothing True psource psource pdestination True
            _ -> do
              route <- CQRoute.findByRouteCode tripTransaction.routeCode >>= fromMaybeM (RouteNotFound tripTransaction.routeCode)
              (routeSourceStopInfo, routeDestinationStopInfo) <- WMB.getSourceAndDestinationStopInfo route route.code
              WMB.postAssignTripTransaction tripTransaction (Just route) True routeSourceStopInfo.point routeSourceStopInfo.point routeDestinationStopInfo.point True
  where
    pilotCode :: Text
    pilotCode = "PILOT"

    makeTripTransactions :: Common.TripDetails -> DTT.TripStatus -> Flow [DTT.TripTransaction]
    makeTripTransactions trip tripStatus = do
      let tripType' = fromMaybe Common.WIMB trip.tripType
      case tripType' of
        Common.WIMB -> do
          route <- CQRoute.findByRouteCode trip.routeCode >>= fromMaybeM (RouteNotFound trip.routeCode)
          (_, routeDestinationStopInfo) <- WMB.getSourceAndDestinationStopInfo route route.code
          case (trip.roundTrip, route.roundRouteCode) of
            (Just _, Nothing) -> throwError (RoundTripNotAllowedForRoute route.code)
            (Just roundTrip, Just roundRouteCode) -> do
              when (roundTrip.frequency == 0) $ throwError RoundTripFrequencyShouldBeGreaterThanZero
              roundRoute <- CQRoute.findByRouteCode roundRouteCode >>= fromMaybeM (RouteNotFound trip.routeCode)
              (_, roundRouteDestinationStopInfo) <- WMB.getSourceAndDestinationStopInfo roundRoute roundRouteCode
              foldM
                ( \accTransactions freqIdx -> do
                    let (routeCode, roundRouteCode_, endStopCode) = bool (roundRouteCode, route.code, roundRouteDestinationStopInfo.code) (route.code, roundRouteCode, routeDestinationStopInfo.code) (freqIdx `mod` 2 == 0)
                    tripTransaction <- mkTransaction routeCode (Just roundRouteCode_) endStopCode tripStatus trip
                    pure $ accTransactions <> [tripTransaction]
                )
                []
                [0 .. (2 * roundTrip.frequency) -1]
            (_, _) -> do
              tripTransaction <- mkTransaction route.code route.roundRouteCode routeDestinationStopInfo.code tripStatus trip
              pure [tripTransaction]
        Common.PILOT -> do
          tripTransaction <- mkTransaction pilotCode Nothing pilotCode tripStatus trip
          pure [tripTransaction]

    mkTransaction :: Text -> Maybe Text -> Text -> DTT.TripStatus -> Common.TripDetails -> Flow DTT.TripTransaction
    mkTransaction routeCode roundRouteCode endStopCode tripStatus trip = do
      transactionId <- generateGUID
      now <- getCurrentTime
      vehicleNumber <- decrypt vehicleRC.certificateNumber
      return $
        DTT.TripTransaction
          { allowEndingMidRoute = False,
            deviationCount = 0,
            driverId = cast driverId,
            endLocation = Nothing,
            endStopCode = endStopCode,
            fleetOwnerId = Id fleetOwnerId,
            id = transactionId,
            isCurrentlyDeviated = False,
            startLocation = Nothing,
            startedNearStopCode = Nothing,
            status = tripStatus,
            routeCode = routeCode,
            roundRouteCode = roundRouteCode,
            tripCode = Nothing,
            vehicleNumber = vehicleNumber,
            vehicleServiceTierType = maybe DrInfo.BUS_NON_AC DV.castVariantToServiceTier vehicleRC.vehicleVariant,
            merchantId = merchantId,
            merchantOperatingCityId = merchantOpCityId,
            tripStartTime = Nothing,
            tripEndTime = Nothing,
            tripStartSource = Nothing,
            tripTerminationSource = Nothing,
            endRideApprovalRequestId = Nothing,
            createdAt = now,
            updatedAt = now,
            driverName = mbDriverBadge <&> (.badgeName),
            driverFleetBadgeId = mbDriverBadge <&> (.id),
            conductorName = mbConductorBadge <&> (.badgeName),
            conductorFleetBadgeId = mbConductorBadge <&> (.id),
            dutyType = trip.dutyType,
            vipName = trip.vipName,
            startAddress = trip.startAddress >>= (.address),
            endAddress = trip.endAddress >>= (.address),
            scheduledTripTime = trip.scheduledTripTime,
            pilotSource = trip.startAddress <&> (.point),
            pilotDestination = trip.endAddress <&> (.point),
            tripType = castTripType <$> trip.tripType,
            tripEstimatedRouteDetails = trip.estimatedRouteDetails >>= (\estimatedRoute -> Just (DTT.EstimatedRouteDetails {distance = estimatedRoute.distance, duration = estimatedRoute.duration, polyline = estimatedRoute.polyline})),
            ..
          }

    castTripType = \case
      Common.WIMB -> DTT.WIMB
      Common.PILOT -> DTT.PILOT

---------------------------------------------------------------------
getDriverFleetTripTransactions :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe UTCTime -> Maybe UTCTime -> Maybe Text -> Maybe Text -> Maybe Text -> Int -> Int -> Flow Common.TripTransactionRespT
getDriverFleetTripTransactions merchantShortId opCity driverId mbFrom mbTo mbVehicleNumber mbFleetOwnerId =
  getDriverFleetTripTransactionsResolving (`getFleetOwnerIds` mbFleetOwnerId) merchantShortId opCity driverId mbFrom mbTo mbVehicleNumber

-- | 'getDriverFleetTripTransactions' with the way the fleets are found passed in, as for
-- 'getDriverFleetGetAllBadgeResolving'.
getDriverFleetTripTransactionsResolving :: (Text -> Flow [(Text, Text)]) -> ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe UTCTime -> Maybe UTCTime -> Maybe Text -> Maybe Text -> Int -> Int -> Flow Common.TripTransactionRespT
getDriverFleetTripTransactionsResolving resolveFleets merchantShortId opCity driverId mbFrom mbTo mbVehicleNumber mbMemberPersonId limit offset = do
  memberPersonId <- mbMemberPersonId & fromMaybeM (InvalidRequest "Member Person ID is required")
  merchant <- findMerchantByShortId merchantShortId
  _ <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  fleetOwnerInfo <- resolveFleets memberPersonId
  let fleetNameMap = Map.fromList fleetOwnerInfo
      fleetOwnerIds = map fst fleetOwnerInfo
  tripTransactions <- QTT.findAllTripTransactionByDriverIdWithinCreationRangeMultiFleetOwner fleetOwnerIds (Just limit) (Just offset) (cast driverId) mbFrom mbTo mbVehicleNumber
  let trips = map (buildTripTransactionDetailsT fleetNameMap) tripTransactions
      summary = Common.Summary {totalCount = 10000, count = length trips}
  pure $ Common.TripTransactionRespT {trips = trips, totalTrips = length tripTransactions, summary = summary}
  where
    buildTripTransactionDetailsT fleetNameMap tripTransaction =
      Common.TripTransactionDetailT
        { tripTransactionId = cast tripTransaction.id,
          routeCode = tripTransaction.routeCode,
          tripStartTime = tripTransaction.tripStartTime,
          tripEndTime = tripTransaction.tripEndTime,
          tripStatus = castTripStatus tripTransaction.status,
          fleetOwnerId = tripTransaction.fleetOwnerId.getId,
          fleetOwnerName = fromMaybe "" (Map.lookup (tripTransaction.fleetOwnerId.getId) fleetNameMap),
          tripType = castTripType <$> tripTransaction.tripType,
          scheduledTripTime = tripTransaction.scheduledTripTime,
          dutyType = tripTransaction.dutyType,
          vipName = tripTransaction.vipName,
          startAddress = tripTransaction.pilotSource >>= (\point -> Just (Common.Address {point = point, address = tripTransaction.startAddress})),
          endAddress = tripTransaction.pilotDestination >>= (\point -> Just (Common.Address {point = point, address = tripTransaction.endAddress})),
          estimatedRouteDetails = tripTransaction.tripEstimatedRouteDetails >>= (\estimatedRoute -> Just (Common.EstimatedRouteDetails {distance = estimatedRoute.distance, duration = estimatedRoute.duration, polyline = estimatedRoute.polyline}))
        }
    castTripType = \case
      DTT.PILOT -> Common.PILOT
      DTT.WIMB -> Common.WIMB
    castTripStatus = \case
      TRIP_ASSIGNED -> Common.TRIP_ASSIGNED
      IN_PROGRESS -> Common.IN_PROGRESS
      PAUSED -> Common.PAUSED
      COMPLETED -> Common.COMPLETED
      CANCELLED -> Common.CANCELLED
      UPCOMING -> Common.UPCOMING

---------------------------------------------------------------------
data CreateDriverBusRouteMappingCSVRow = CreateDriverBusRouteMappingCSVRow
  { driverId :: Text,
    vehicleNumber :: Text,
    routeCode :: Text,
    roundTripFreq :: Text,
    driverBadgeName :: Maybe Text,
    conductorBadgeName :: Maybe Text,
    driverPhoneCountryCode :: Maybe Text
  }

data DriverBusRouteDetails = DriverBusRouteDetails
  { driverPhoneNo :: Text,
    vehicleNumber :: Text,
    routeCode :: Text,
    roundTripFreq :: Maybe Int,
    driverBadgeName :: Maybe Text,
    conductorBadgeName :: Maybe Text,
    driverPhoneCountryCode :: Maybe Text
  }

instance FromNamedRecord CreateDriverBusRouteMappingCSVRow where
  parseNamedRecord r =
    CreateDriverBusRouteMappingCSVRow
      <$> r .: "driver_phone_number"
      <*> r .: "vehicle_number"
      <*> r .: "route_code"
      <*> r .: "round_trip_freq"
      <*> (Just <$> r .: "driver_badge_name" <|> pure Nothing)
      <*> (Just <$> r .: "conductor_badge_name" <|> pure Nothing)
      <*> (Just <$> r .: "driver_phone_country_code" <|> pure Nothing)

-- <*> r .: "force_assign"

postDriverFleetAddDriverBusRouteMapping ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.CreateDriverBusRouteMappingReq ->
  Flow Common.APISuccessWithUnprocessedEntities
postDriverFleetAddDriverBusRouteMapping merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  fleetOwnerId <- case req.fleetOwnerId of
    Nothing -> throwError FleetOwnerIdRequired
    Just id -> pure id
  fleetConfig <- QFC.findByPrimaryKey (Id fleetOwnerId) >>= fromMaybeM (FleetConfigNotFound fleetOwnerId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  driverBusRouteDetails <- Csv.readCsv @CreateDriverBusRouteMappingCSVRow @DriverBusRouteDetails req.file parseMappingInfo

  let maxDriverBusRouteMappingRows = fromMaybe 100 (transporterConfig.limitsConfig >>= (.maxDriverBusRouteMappingRows))
  when (length driverBusRouteDetails > maxDriverBusRouteMappingRows) $ throwError $ MaxDriversLimitExceeded maxDriverBusRouteMappingRows
  let groupedDetails = groupBy (\a b -> a.driverPhoneNo == b.driverPhoneNo) $ sortOn (.driverPhoneNo) driverBusRouteDetails

  driverTripPlanner <-
    mapM
      ( \case
          [] -> throwError (InternalError "Something Went Wrong while grouping Drivers")
          (driverGroup : driverGroups) -> do
            mobileNumberHash <- getDbHash driverGroup.driverPhoneNo
            let mobileCountryCode = fromMaybe (P.getCountryMobileCode merchantOpCity.country) driverGroup.driverPhoneCountryCode
            person <- B.runInReplica $ QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode mobileNumberHash merchant.id DP.DRIVER
            case person of
              Nothing -> throwError (InvalidRequest $ "Driver with Mobile Number (" <> driverGroup.driverPhoneNo <> ") Not Found, Please Add the Driver to the fleet and Try Again!")
              Just driver -> do
                let vehicleNumber = driverGroup.vehicleNumber
                    tripPlannerRequests = map makeTripPlannerReq ([driverGroup] <> driverGroups)
                return (driver, driverGroup.driverPhoneNo, driverGroup.driverBadgeName, driverGroup.conductorBadgeName, vehicleNumber, tripPlannerRequests)
      )
      groupedDetails

  unprocessedEntities <-
    foldlM
      ( \unprocessedEntities (driver, driverMobileNumber, mbDriverBadgeName, mbConductorBadgeName, vehicleNumber, tripPlannerRequests) -> do
          withTryCatch
            "validateVehicleAssignment:postDriverFleetAddDriverBusRouteMapping"
            ( do
                vehicleRC <- WMB.validateVehicleAssignment (cast driver.id) vehicleNumber merchant.id merchantOpCity.id fleetConfig.fleetOwnerId.getId
                driverBadge <-
                  case mbDriverBadgeName of
                    Just driverBadgeName -> do
                      badge <- WMB.validateBadgeAssignment (cast driver.id) merchant.id merchantOpCity.id fleetConfig.fleetOwnerId.getId driverBadgeName DFBT.DRIVER
                      return $ Just badge
                    Nothing -> return Nothing
                conductorBadge <-
                  case mbConductorBadgeName of
                    Just conductorBadgeName -> do
                      badge <- WMB.validateBadgeAssignment (cast driver.id) merchant.id merchantOpCity.id fleetConfig.fleetOwnerId.getId conductorBadgeName DFBT.CONDUCTOR
                      return $ Just badge
                    Nothing -> return Nothing
                return (vehicleRC, driverBadge, conductorBadge)
            )
            >>= \case
              Left err -> return $ unprocessedEntities <> ["Unable to link vehicle to the Driver (" <> driverMobileNumber <> "): " <> (T.pack $ displayException err)]
              Right (vehicleRC, mbDriverBadge, mbConductorBadge) -> do
                withTryCatch
                  "linkVehicleToDriver:postDriverFleetAddDriverBusRouteMapping"
                  ( do
                      WMB.linkVehicleToDriver (cast driver.id) merchant.id merchantOpCity.id fleetConfig fleetConfig.fleetOwnerId.getId vehicleNumber vehicleRC
                      whenJust mbDriverBadge $ \driverBadge -> WMB.linkFleetBadge (cast driver.id) merchant.id merchantOpCity.id fleetConfig.fleetOwnerId.getId driverBadge DFBT.DRIVER
                      whenJust mbConductorBadge $ \conductorBadge -> WMB.linkFleetBadge (cast driver.id) merchant.id merchantOpCity.id fleetConfig.fleetOwnerId.getId conductorBadge DFBT.CONDUCTOR
                      createTripTransactions merchant.id merchantOpCity.id fleetConfig.fleetOwnerId.getId (cast driver.id) vehicleRC mbDriverBadge mbConductorBadge tripPlannerRequests
                  )
                  >>= \case
                    Left err -> do
                      void $ WMB.unlinkVehicleToDriver (cast driver.id) merchant.id merchantOpCity.id vehicleNumber
                      void $ WMB.unlinkFleetBadgeFromDriver (cast driver.id)
                      return $ unprocessedEntities <> ["Unable to create Trip Transactions for Driver (" <> driverMobileNumber <> "): " <> (T.pack $ displayException err)]
                    Right _ -> return unprocessedEntities
      )
      []
      driverTripPlanner
  pure $ Common.APISuccessWithUnprocessedEntities unprocessedEntities
  where
    parseMappingInfo :: Int -> CreateDriverBusRouteMappingCSVRow -> Flow DriverBusRouteDetails
    parseMappingInfo idx row = do
      driverPhoneNo <- Csv.cleanCSVField idx row.driverId "Driver Phone number"
      vehicleNumber <- Csv.cleanCSVField idx row.vehicleNumber "Vehicle number"
      routeCode <- Csv.cleanCSVField idx row.routeCode "Route code"
      let roundTripFreq = Csv.readMaybeCSVField idx row.roundTripFreq "Round trip freq"
      driverBadgeName <-
        case row.driverBadgeName of
          Just driverBadgeName -> Just <$> Csv.cleanCSVField idx driverBadgeName "Driver Badge name"
          Nothing -> pure Nothing
      conductorBadgeName <-
        case row.conductorBadgeName of
          Just conductorBadgeName -> Just <$> Csv.cleanCSVField idx conductorBadgeName "Conductor Badge name"
          Nothing -> pure Nothing
      let driverPhoneCountryCode = DCommon.appendPlusInMobileCountryCode $ Csv.cleanMaybeCSVField idx (fromMaybe "" row.driverPhoneCountryCode) "Driver phone country code"
      pure $ DriverBusRouteDetails driverPhoneNo vehicleNumber routeCode roundTripFreq driverBadgeName conductorBadgeName driverPhoneCountryCode

    makeTripPlannerReq driverGroup =
      Common.TripDetails
        { routeCode = driverGroup.routeCode,
          roundTrip = fmap (\freq -> Common.RoundTripDetail {frequency = freq}) driverGroup.roundTripFreq,
          scheduledTripTime = Nothing,
          vipName = Nothing,
          dutyType = Nothing,
          startAddress = Nothing,
          endAddress = Nothing,
          tripType = Nothing,
          estimatedRouteDetails = Nothing
        }

---------------------------------------------------------------------
postDriverFleetAddDrivers ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Common.CreateDriversReq ->
  Flow Common.AddDriversResp
postDriverFleetAddDrivers merchantShortId opCity mbRequestorId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  driverDetails <- readDriversCsv transporterConfig req.file
  let process =
        processDriverRows "process:postDriverFleetAddDrivers" driverDetails $ \phoneNo err ->
          "Unable to add Driver (" <> phoneNo <> ") to the Fleet: " <> err

  (processedDrivers, unprocessedEntities) <- case mbRequestorId of
    Nothing -> do
      -- old flow
      fleetOwnerId <- case req.fleetOwnerId of
        Nothing -> throwError FleetOwnerIdRequired
        Just id -> pure id
      DCommon.checkFleetOwnerVerification fleetOwnerId merchant.fleetOwnerEnabledCheck
      fleetOwner <- B.runInReplica $ QP.findById (Id fleetOwnerId :: Id DP.Person) >>= fromMaybeM (FleetOwnerNotFound fleetOwnerId)
      unless (DCommon.checkFleetOwnerRole fleetOwner.role) $
        throwError (InvalidRequest "Invalid fleet owner")
      process (processDriverByFleetOwner merchant merchantOpCity transporterConfig fleetOwner)
    Just requestorId -> do
      mbRequestor <- B.runInReplica $ QP.findById (Id requestorId :: Id DP.Person)
      case mbRequestor of
        Nothing ->
          process (processDriverByAdmin merchant merchantOpCity transporterConfig)
        Just requestor ->
          case requestor.role of
            role | DCommon.checkFleetOwnerRole role -> do
              -- fleetOwner is in req, should be the same as requestor
              whenJust req.fleetOwnerId \id -> do
                unless (id == requestorId) $ throwError AccessDenied
                DCommon.checkFleetOwnerVerification id merchant.fleetOwnerEnabledCheck
              process (processDriverByFleetOwner merchant merchantOpCity transporterConfig requestor)
            DP.OPERATOR ->
              -- fleetOwner is in csv row
              process (processDriverByOperator merchant merchantOpCity transporterConfig requestor)
            _ -> throwError AccessDenied

  pure $ Common.AddDriversResp {processedDrivers, unprocessedEntities}
  where
    processDriverByFleetOwner :: DM.Merchant -> DMOC.MerchantOperatingCity -> DTCConfig.TransporterConfig -> DP.Person -> DriverDetails -> Flow (Id DP.Person, Maybe Common.DriverFleetLinkOutcome) -- TODO: create single query to update all later
    processDriverByFleetOwner merchant moc transporterConfig fleetOwner req_ = do
      validateDriverName req_.driverName transporterConfig.isDriverNameMandatoryInBulkUpload transporterConfig.isStrongNameCheckRequired
      let driverCountryCode = fromMaybe (P.getCountryMobileCode moc.country) req_.driverPhoneCountryCode
          fleetCountryCode = fromMaybe (P.getCountryMobileCode moc.country) req_.fleetPhoneCountryCode
      MobileValidation.validateMobileNumber transporterConfig req_.driverPhoneNumber driverCountryCode moc.country
      whenJust req_.fleetPhoneNo $ \fleetPhoneNo -> MobileValidation.validateMobileNumber transporterConfig fleetPhoneNo fleetCountryCode moc.country
      whenJust req_.fleetPhoneNo \fleetPhoneNo -> do
        mobileNumberHash <- getDbHash fleetPhoneNo
        fleetOwnerCsv <-
          B.runInReplica $
            QP.findByMobileNumberAndMerchantAndRoles fleetCountryCode mobileNumberHash merchant.id [DP.FLEET_OWNER, DP.FLEET_BUSINESS]
              >>= fromMaybeM (FleetOwnerNotFound fleetPhoneNo)
        unless (fleetOwnerCsv.id == fleetOwner.id) $
          throwError AccessDenied
      linkDriverToFleetOwner merchant moc transporterConfig (SGuard.ActorFleet fleetOwner.id) fleetOwner Nothing req_

    processDriverByOperator :: DM.Merchant -> DMOC.MerchantOperatingCity -> DTCConfig.TransporterConfig -> DP.Person -> DriverDetails -> Flow (Id DP.Person, Maybe Common.DriverFleetLinkOutcome) -- TODO: create single query to update all later
    processDriverByOperator merchant moc transporterConfig operator req_ = do
      validateDriverName req_.driverName transporterConfig.isDriverNameMandatoryInBulkUpload transporterConfig.isStrongNameCheckRequired
      let driverCountryCode = fromMaybe (P.getCountryMobileCode moc.country) req_.driverPhoneCountryCode
          fleetCountryCode = fromMaybe (P.getCountryMobileCode moc.country) req_.fleetPhoneCountryCode
      MobileValidation.validateMobileNumber transporterConfig req_.driverPhoneNumber driverCountryCode moc.country
      whenJust req_.fleetPhoneNo $ \fleetPhoneNo -> MobileValidation.validateMobileNumber transporterConfig fleetPhoneNo fleetCountryCode moc.country
      case req_.fleetPhoneNo of
        Nothing -> do
          linkDriverToOperator merchant moc operator req_
        Just fleetPhoneNo -> do
          mobileNumberHash <- getDbHash fleetPhoneNo
          fleetOwner <-
            B.runInReplica $
              QP.findByMobileNumberAndMerchantAndRoles fleetCountryCode mobileNumberHash merchant.id [DP.FLEET_OWNER, DP.FLEET_BUSINESS]
                >>= fromMaybeM (FleetOwnerNotFound fleetPhoneNo)
          DCommon.checkFleetOwnerVerification fleetOwner.id.getId merchant.fleetOwnerEnabledCheck
          association <-
            QFleetOperatorAssociation.findByFleetIdAndOperatorId fleetOwner.id.getId operator.id.getId True
              >>= fromMaybeM (InvalidRequest "FleetOperatorAssociation does not exist") -- TODO add error codes
          whenJust association.associatedTill $ \associatedTill -> do
            now <- getCurrentTime
            when (now > associatedTill) $
              throwError (InvalidRequest "FleetOperatorAssociation expired")
          linkDriverToFleetOwner merchant moc transporterConfig (SGuard.ActorFleet fleetOwner.id) fleetOwner (Just operator.id) req_

    processDriverByAdmin :: DM.Merchant -> DMOC.MerchantOperatingCity -> DTCConfig.TransporterConfig -> DriverDetails -> Flow (Id DP.Person, Maybe Common.DriverFleetLinkOutcome)
    processDriverByAdmin merchant moc transporterConfig req_ = do
      validateDriverName req_.driverName transporterConfig.isDriverNameMandatoryInBulkUpload transporterConfig.isStrongNameCheckRequired
      let driverCountryCode = fromMaybe (P.getCountryMobileCode moc.country) req_.driverPhoneCountryCode
          fleetCountryCode = fromMaybe (P.getCountryMobileCode moc.country) req_.fleetPhoneCountryCode
      MobileValidation.validateMobileNumber transporterConfig req_.driverPhoneNumber driverCountryCode moc.country
      whenJust req_.fleetPhoneNo $ \fleetPhoneNo -> MobileValidation.validateMobileNumber transporterConfig fleetPhoneNo fleetCountryCode moc.country
      case req_.fleetPhoneNo of
        Nothing -> case req.fleetOwnerId of
          -- A row without a fleet phone number goes under the fleet the request names.
          Just fleetOwnerId -> do
            FleetAccess.FleetOwnerInfo {fleetOwner} <- FleetAccess.checkRequestorAccessToFleet False Nothing fleetOwnerId
            unless (fleetOwner.merchantId == merchant.id && fleetOwner.merchantOperatingCityId == moc.id) $
              throwError (FleetOwnerNotFound fleetOwnerId)
            DCommon.checkFleetOwnerVerification fleetOwner.id.getId merchant.fleetOwnerEnabledCheck
            linkDriverToFleetOwner merchant moc transporterConfig SGuard.None fleetOwner Nothing req_
          Nothing ->
            throwError $ InvalidRequest "Fleet phone number is required for admin bulk driver addition"
        Just fleetPhoneNo -> do
          mobileNumberHash <- getDbHash fleetPhoneNo
          fleetOwner <-
            B.runInReplica $
              QP.findByMobileNumberAndMerchantAndRoles fleetCountryCode mobileNumberHash merchant.id [DP.FLEET_OWNER, DP.FLEET_BUSINESS]
                >>= fromMaybeM (FleetOwnerNotFound fleetPhoneNo)
          DCommon.checkFleetOwnerVerification fleetOwner.id.getId merchant.fleetOwnerEnabledCheck
          linkDriverToFleetOwner merchant moc transporterConfig SGuard.None fleetOwner Nothing req_

    linkDriverToFleetOwner :: DM.Merchant -> DMOC.MerchantOperatingCity -> DTCConfig.TransporterConfig -> SGuard.Actor -> DP.Person -> Maybe (Id DP.Person) -> DriverDetails -> Flow (Id DP.Person, Maybe Common.DriverFleetLinkOutcome) -- TODO: create single query to update all later
    linkDriverToFleetOwner merchant moc transporterConfig requestorActor fleetOwner mbOperatorId req_ = do
      (person, isNew) <- fetchOrCreatePerson moc req_
      mbLink <- if isNew then pure Nothing else QFDV.findByDriverIdAndFleetOwnerIdWithStatus person.id fleetOwner.id.getId
      checkAndUpdateAddDriverLimit moc.id transporterConfig person.id
      -- The driver asked to join this fleet and is still waiting: adding them accepts that request.
      let isPendingDriverRequest :: DFDA.FleetDriverAssociation -> Bool
          isPendingDriverRequest fda = not fda.isActive && QFDV.fleetLinkRequestedBy fda == DFDA.Driver && isNothing fda.consentGiven
      case mbLink of
        Just fda
          | isPendingDriverRequest fda ->
            acceptDriverRequest merchant moc.id transporterConfig person fda Nothing
        _ -> unless (maybe False (.isActive) mbLink) $ do
          SOnboardingComms.guardFleetMovesDriver transporterConfig requestorActor person
          SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver fleetOwner.id person.id) SGuard.InviteToFleet (SGuard.TargetDriver person.id) $ do
            let onboardedOperatorId = if isNew then mbOperatorId else Nothing
            FDV.createFleetDriverAssociationIfNotExists person.id fleetOwner.id onboardedOperatorId (fromMaybe DVC.CAR req_.driverOnboardingVehicleCategory) False DFDA.Fleet Nothing (Just merchant.id) (Just moc.id) (pure ()) -- created inactive: not part of ACTIVE_DRIVER_COUNT
            when isNew $ SOnboardingComms.setOnboardingAsWithoutLock transporterConfig person DI.FLEET_DRIVER
            whenJust req_.badgeType $ createOrUpdateFleetBadge merchant moc person req_ fleetOwner
            fork "Sending onboarding link SMS to Driver" $
              SOnbCommon.sendOnboardingLinkSms moc transporterConfig person (Just fleetOwner)
      -- What adding the row did to the driver's link with this fleet. A fleet's own invite still waiting for
      -- the driver is sent again above, as resending consent relies on.
      let fleetLink = case mbLink of
            Just fda
              | fda.isActive -> Common.ALREADY_IN_FLEET
              | isPendingDriverRequest fda -> Common.REQUEST_ACCEPTED
              | QFDV.fleetLinkRequestedBy fda == DFDA.Fleet && isNothing fda.consentGiven -> Common.INVITE_RESENT
            _ -> Common.INVITED
      pure (person.id, Just fleetLink)

    linkDriverToOperator :: DM.Merchant -> DMOC.MerchantOperatingCity -> DP.Person -> DriverDetails -> Flow (Id DP.Person, Maybe Common.DriverFleetLinkOutcome) -- TODO: create single query to update all later
    linkDriverToOperator merchant moc operator req_ = do
      (person, isNew) <- fetchOrCreatePerson moc req_
      transporterConfigForOperator <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = moc.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound moc.id.getId)
      checkAndUpdateAddDriverLimit moc.id transporterConfigForOperator person.id
      (if isNew then pure False else DDriver.checkDriverOperatorAssociation person.id operator.id)
        >>= \isAssociated ->
          unless isAssociated $ do
            SOnboardingComms.setOnboardingAs transporterConfigForOperator SGuard.None person DI.INDIVIDUAL
            SGuard.withOnboardingAction transporterConfigForOperator (SGuard.ActorFleetAndDriver operator.id person.id) SGuard.LinkToOperator (SGuard.TargetDriver person.id) $
              SA.associateDriverWithOperator merchant moc person operator isNew req_.driverPhoneNumber req_.driverOnboardingVehicleCategory
      pure (person.id, Nothing)

---------------------------------------------------------------------
postDriverDashboardFleetTrackDriver :: ShortId DM.Merchant -> Context.City -> Text -> Common.TrackDriverLocationsReq -> Flow Common.TrackDriverLocationsRes
postDriverDashboardFleetTrackDriver _ _ fleetOwnerId req = do
  void $
    mapM
      ( \driverId ->
          WMB.checkOnboardingCategoryForFleetDriverAssociation (Id fleetOwnerId) (cast driverId) >>= \isAssociated -> unless isAssociated (throwError $ DriverNotLinkedToFleet driverId.getId)
      )
      req.driverIds
  driverLocations <- LF.driversLocation (map (cast @Common.Driver @DP.Person) req.driverIds)
  return $ Common.TrackDriverLocationsRes $ map buildDriverLocationsRes driverLocations
  where
    buildDriverLocationsRes DDL.DriverLocation {..} =
      Common.TrackDriverLocation
        { driverId = cast driverId,
          point = LatLong {..},
          lastUpdatedAt = coordinatesCalculatedAt
        }

getDriverFleetWmbRouteDetails :: ShortId DM.Merchant -> Context.City -> Text -> Text -> Flow Common.RouteDetails
getDriverFleetWmbRouteDetails _ _ _ routeCode = WMB.getRouteDetails routeCode

postDriverFleetGetNearbyDrivers :: ShortId DM.Merchant -> Context.City -> Text -> Common.NearbyDriverReq -> Flow Common.NearbyDriverResp
postDriverFleetGetNearbyDrivers merchantShortId _ fleetOwnerId req = do
  merchant <- findMerchantByShortId merchantShortId
  let vehicleVariantList = Just $ maybe [DV.BUS_NON_AC, DV.BUS_AC] (map DCommon.castDashboardVehicleVariantToDomain) (req.vehicleVariantList)
  nearbyDriverLocations <- LF.nearBy req.point.lat req.point.lon Nothing vehicleVariantList req.radius merchant.id (Just fleetOwnerId) Nothing Nothing
  return $
    Common.NearbyDriverResp $
      catMaybes $
        map
          ( \driverLocation ->
              case (driverLocation.rideDetails >>= (.rideInfo), driverLocation.rideDetails <&> (.rideStatus)) of
                (Just (LT.Bus LT.BusRideInfo {..}), Just rideStatus) ->
                  case driverName of
                    Just driverName' ->
                      Just $
                        Common.DriverInfo
                          { driverId = cast driverLocation.driverId,
                            driverName = driverName',
                            vehicleNumber = busNumber,
                            rideStatus = mkRideStatus rideStatus,
                            point = LatLong {lat = driverLocation.lat, lon = driverLocation.lon},
                            ..
                          }
                    _ -> Nothing
                _ -> Nothing
          )
          nearbyDriverLocations
  where
    mkRideStatus = \case
      TR.INPROGRESS -> Common.ON_RIDE
      _ -> Common.ON_PICKUP

getDriverFleetAccessList :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Flow Common.FleetOwnerListRes
getDriverFleetAccessList merchantShortId _ mbFleetMemberId = do
  fleetMemberId <- mbFleetMemberId & fromMaybeM (InvalidRequest "Fleet member ID is required")
  fleetOwners <- B.runInMasterDbAndRedis $ FMA.findAllByfleetMemberId fleetMemberId
  allFleetGroups <- B.runInMasterDbAndRedis $ FMA.findAllWithOwnerIds ((.fleetOwnerId) <$> fleetOwners)
  -- A fleet the person holds through a role assignment, with no member association, is listed too.
  assignedFleetIds <- filter (`notElem` map (.fleetOwnerId) fleetOwners) <$> fleetsHeldByAssignment merchantShortId fleetMemberId
  -- The fleet persons and fleet information rows are read once for every fleet listed, not once per fleet.
  let listedFleetIds = nub (map (.fleetOwnerId) fleetOwners <> assignedFleetIds)
  persons <- HM.fromList . map (\p -> (p.id.getId, p)) <$> QP.getDriversByIdIn (map Id listedFleetIds)
  fleetInfos <- HM.fromList . map (\f -> (f.fleetOwnerPersonId.getId, f)) <$> FOI.findAllByFleetOwnerPersonIds listedFleetIds
  let personOf fleetId = HM.lookup fleetId persons & fromMaybeM (PersonNotFound fleetId)
      fleetInfoOf fleetId = HM.lookup fleetId fleetInfos
      -- The owner's own association row of each fleet, from the rows already read above, in place of a read per fleet.
      ownerRows = HM.fromListWith (\_ earlier -> earlier) [(fma.fleetOwnerId, fma) | fma <- allFleetGroups, fma.isFleetOwner]
  memberOwnersList <-
    mapM
      ( \fleetMemberAssociation -> do
          fleetMemberAssociation' <- HM.lookup fleetMemberAssociation.fleetOwnerId ownerRows & fromMaybeM (PersonNotFound fleetMemberAssociation.fleetOwnerId)
          person <- personOf fleetMemberAssociation'.fleetOwnerId
          let fleetName = fleetInfoOf person.id.getId >>= (.fleetName)
          let groups = map (\fma -> Common.FleetGroup {Common.groupCode = fromMaybe mempty fma.groupCode, Common.level = fromMaybe (-1) fma.level, parentGroupCode = Nothing}) $ filter (\fma -> fma.fleetOwnerId == fleetMemberAssociation.fleetOwnerId) allFleetGroups
          return $
            Common.FleetOwnerListAPIEntity
              { fleetOwnerId = fleetMemberAssociation.fleetOwnerId,
                fleetOwnerName = person.firstName <> maybe "" (" " <>) person.lastName,
                fleetGroup =
                  ((,) <$> fleetMemberAssociation.level <*> fleetMemberAssociation.groupCode)
                    <&> \case
                      (level, groupCode) ->
                        Common.FleetGroup {level, parentGroupCode = fleetMemberAssociation.parentGroupCode, groupCode},
                order = fleetMemberAssociation.order,
                enabled = fleetMemberAssociation.enabled,
                ..
              }
      )
      fleetOwners
  assignedOwnersList <- forM assignedFleetIds $ \fleetId -> do
    person <- personOf fleetId
    let mbFleet = fleetInfoOf fleetId
    pure
      Common.FleetOwnerListAPIEntity
        { fleetOwnerId = fleetId,
          fleetOwnerName = person.firstName <> maybe "" (" " <>) person.lastName,
          fleetName = mbFleet >>= (.fleetName),
          fleetGroup = Nothing,
          groups = [],
          order = Nothing,
          enabled = maybe False (.enabled) mbFleet
        }
  let ownersList = memberOwnersList <> assignedOwnersList
  return $ Common.FleetOwnerListRes {..}

-- | The fleets a dashboard person holds an active role assignment on, in this merchant. None unless the
-- merchant is in ENFORCE, so that until then the list comes from the member associations alone.
fleetsHeldByAssignment :: ShortId DM.Merchant -> Text -> Flow [Text]
fleetsHeldByAssignment merchantShortId personId = runInDashboardDb $ do
  QDashMerchant.findByShortId (ShortId merchantShortId.getShortId) >>= \case
    Just dashboardMerchant | dashboardMerchant.fleetScopeMode == DFSM.ENFORCE -> do
      held <- QDashAssignment.findAllActiveByPersonIdAndMerchantId (Id personId) dashboardMerchant.id
      pure $ nub [a.scopeId | a <- held, a.scopeType == DPRA.FLEET]
    _ -> pure []

getDriverFleetOwnerList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Common.ApprovalStatusFilter ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe RegV2.FleetType ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Text ->
  Maybe Int ->
  Maybe Bool ->
  Maybe UTCTime ->
  Maybe Bool ->
  Flow [Common.FleetOwnerListItem]
getDriverFleetOwnerList merchantShortId opCity mbApprovalStatus mbBlocked mbEnabled mbFleetTypeReg mbFromDate mbLimit mbSearchString mbOffset mbOnlyEnabled mbToDate mbVerified = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mbFleetType = DRegV2.castFleetType <$> mbFleetTypeReg
  fleetOwnerListItems <- FleetOwnerList.getFleetOwnerList (Nothing, merchant.id, merchantOpCity.id) mbApprovalStatus mbBlocked mbEnabled mbFleetType mbFromDate mbLimit mbSearchString mbOffset mbOnlyEnabled mbToDate mbVerified
  pure $ map fleetOwnerListItemToCommon fleetOwnerListItems
  where
    fleetOwnerListItemToCommon :: FleetOwnerListAPI.FleetOwnerListItem -> Common.FleetOwnerListItem
    fleetOwnerListItemToCommon FleetOwnerListAPI.FleetOwnerListItem {..} =
      Common.FleetOwnerListItem
        { fleetOwnerId = cast @DP.Person @DC.Person fleetOwnerId,
          fleetOwnerName = fleetOwnerName,
          merchantId = cast @DM.Merchant @DC.Merchant merchantId,
          merchantOperatingCityId = cast @DMOC.MerchantOperatingCity @DC.MerchantOperatingCity merchantOperatingCityId,
          fleetType = DRegV2.castFleetTypeToDomain fleetType,
          enabled = enabled,
          verified = verified,
          approved = approved,
          blocked = blocked,
          isEligibleForSubscription = isEligibleForSubscription,
          address = address,
          fleetName = fleetName,
          email = email,
          mobileNumber = mobileNumber,
          mobileCountryCode = mobileCountryCode,
          createdAt = createdAt,
          docsVerificationStatusUpdatedAt = docsVerificationStatusUpdatedAt
        }

postDriverFleetAccessSelect :: ShortId DM.Merchant -> Context.City -> Text -> Maybe Text -> Maybe Bool -> Bool -> Flow APISuccess
postDriverFleetAccessSelect _ _ fleetOwnerId mbFleetMemberId mbOnlySingle enable = do
  fleetMemberId <- mbFleetMemberId & fromMaybeM (InvalidRequest "Fleet member ID is required")
  let onlySingle = fromMaybe False mbOnlySingle
  when (onlySingle && enable) $ do
    fleetOwnerIds <- getFleetOwnerIds fleetMemberId Nothing
    FMA.updateFleetMembersActiveStatus False fleetMemberId (map fst fleetOwnerIds)
    clearFleetMemberCacheMultiple fleetMemberId (map fst fleetOwnerIds)
  FMA.updateFleetMemberActiveStatus enable fleetMemberId fleetOwnerId
  clearFleetMemberCache fleetMemberId (Just fleetOwnerId)
  return Success

postDriverFleetV2AccessSelect :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Bool -> Bool -> Flow APISuccess
postDriverFleetV2AccessSelect _ _ mbFleetMemberId mbFleetOwnerId mbGroupCode mbOnlyCurrent enable = do
  fleetMemberId <- mbFleetMemberId & fromMaybeM (InvalidRequest "Fleet member ID is required")
  let onlyCurrent = fromMaybe False mbOnlyCurrent
  when (onlyCurrent && enable) $ do
    fleetOwnerIds <- getFleetOwnerIds fleetMemberId Nothing
    FMA.updateFleetMembersActiveStatus False fleetMemberId (map fst fleetOwnerIds)
    clearFleetMemberCacheMultiple fleetMemberId (map fst fleetOwnerIds)
  case (mbFleetOwnerId, mbGroupCode) of
    (Just fleetOwnerId, _) -> do
      FMA.updateFleetMemberActiveStatus enable fleetMemberId fleetOwnerId
      clearFleetMemberCache fleetMemberId (Just fleetOwnerId)
    (Nothing, Just groupCode) -> do
      -- TODO: add group code support
      FMA.updateFleetMembersActiveStatusByGroupCode enable fleetMemberId (Just groupCode)
      clearFleetMemberCache fleetMemberId Nothing
    _ -> return ()
  return Success

postDriverFleetV2AccessMultiOwnerIdSelect :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Maybe Bool -> Bool -> Common.MultiOwnerSelect -> Flow APISuccess
postDriverFleetV2AccessMultiOwnerIdSelect _ _ mbFleetMemberId mbOnlyCurrent enable req = do
  fleetMemberId <- mbFleetMemberId & fromMaybeM (InvalidRequest "Fleet member ID is required")
  let onlyCurrent = fromMaybe False mbOnlyCurrent
  when (onlyCurrent && enable) $ do
    fleetOwnerIds <- getFleetOwnerIds fleetMemberId Nothing
    FMA.updateFleetMembersActiveStatus False fleetMemberId (map fst fleetOwnerIds)
    clearFleetMemberCacheMultiple fleetMemberId (map fst fleetOwnerIds)
  FMA.updateFleetMembersActiveStatus enable fleetMemberId req.fleetOwnerIds
  clearFleetMemberCacheMultiple fleetMemberId req.fleetOwnerIds
  return Success

clearFleetMemberCache :: Text -> Maybe Text -> Flow ()
clearFleetMemberCache fleetMemberId mbFleetOwnerId = mapM_ Redis.del [key1, key2]
  where
    key1 = "CachedFleetOwnerId:memberPersonId-" <> fleetMemberId <> "-fleetOwnerId-" <> fromMaybe "None" mbFleetOwnerId
    key2 = "CachedFleetOwnerIds:memberPersonId-" <> fleetMemberId <> "-fleetOwnerId-" <> fromMaybe "None" mbFleetOwnerId

clearFleetMemberCacheMultiple :: Text -> [Text] -> Flow ()
clearFleetMemberCacheMultiple fleetMemberId fleetOwnerIds = mapM_ (clearFleetMemberCache fleetMemberId . Just) fleetOwnerIds

getDriverDashboardInternalHelperGetFleetOwnerId :: (ShortId DM.Merchant -> Context.City -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Text -> Environment.Flow Text)
getDriverDashboardInternalHelperGetFleetOwnerId _ _ mbFleetOwnerId memberPersonId = getFleetOwnerId memberPersonId mbFleetOwnerId

getDriverDashboardInternalHelperGetFleetOwnerIds :: (ShortId DM.Merchant -> Context.City -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Text -> Environment.Flow [(Text, Text)])
getDriverDashboardInternalHelperGetFleetOwnerIds _ _ mbFleetOwnerId memberPersonId = getFleetOwnerIds memberPersonId mbFleetOwnerId

-------------------------------------- multiple fleet queries ------------------------------------------------------

-- | The cities a request names, as operating cities of the merchant; empty when it names none. A city the
-- merchant does not operate in is refused.
resolveNamedCities :: DM.Merchant -> Maybe Text -> Flow [Id DMOC.MerchantOperatingCity]
resolveNamedCities merchant mbNames =
  forM (LibFleetScope.requestedCities mbNames) $ \city -> do
    opCity <- CQMOC.findByMerchantIdAndCity merchant.id city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> merchant.id.getId <> " ,city: " <> show city)
    pure opCity.id

-- | The cities a list covers: the ones the request names, else the city in the URL. A fleet-bound caller's
-- request always names cities (see 'SharedLogic.FleetScope.reachableCities').
resolveListCities :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe Text -> Flow [Id DMOC.MerchantOperatingCity]
resolveListCities merchant urlCityId mbNames =
  -- Without repeats, so a city named twice is read (and counted) once.
  resolveNamedCities merchant mbNames >>= \case
    [] -> pure [urlCityId]
    cityIds -> pure (nub cityIds)

-- | The city id and name for a row.
cityFields :: Maybe Text -> Flow (Maybe Text, Maybe Text)
cityFields Nothing = pure (Nothing, Nothing)
cityFields (Just cityId) = do
  mbCity <- CQMOC.findById (Id cityId)
  pure (Just cityId, show . (.city) <$> mbCity)

getListOfVehiclesMultiFleet :: Maybe Text -> [Text] -> Maybe Int -> Maybe Int -> Maybe Common.FleetVehicleStatus -> Id DM.Merchant -> [Id DMOC.MerchantOperatingCity] -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe UTCTime -> Maybe UTCTime -> Flow [DVRC.VehicleRegistrationCertificate]
getListOfVehiclesMultiFleet mbVehicleNo fleetOwnerIds mbLimit mbOffset mbStatus merchantId merchantOperatingCityIds mbSearchString statusAwareVehicleNo mbApproved mbFrom mbTo = do
  let limit = fromIntegral $ min 10 $ fromMaybe 5 mbLimit
      offset = fromIntegral $ fromMaybe 0 mbOffset
  case mbVehicleNo of
    Just vehicleNo -> do
      let mbVerificationStatus =
            if mbStatus `elem` map Just [Common.Valid, Common.Invalid, Common.Pending]
              then Just (castFleetVehicleStatus mbStatus)
              else Nothing
      RCQuery.partialFindLastVehicleRCFleetMF vehicleNo merchantId (getId <$> merchantOperatingCityIds) fleetOwnerIds limit offset mbVerificationStatus mbApproved
    Nothing -> do
      case mbStatus of
        -- This Status is Associated with Driver and
        Just Common.Active -> RCQuery.findAllActiveRCForFleetByLimitOffsetMF fleetOwnerIds merchantId (getId <$> merchantOperatingCityIds) limit offset mbSearchString statusAwareVehicleNo mbApproved
        Just Common.InActive -> RCQuery.findAllInactiveRCForFleetMF fleetOwnerIds limit offset merchantId (getId <$> merchantOperatingCityIds) statusAwareVehicleNo mbApproved
        -- This Status is only Associated purely with RCs and Not Associated with any Driver

        -- make changes here for onride and tripassigned
        Just Common.OnRide -> RCQuery.findAllVehicleByStatusForFleetByLimitOffsetMF fleetOwnerIds merchantId (getId <$> merchantOperatingCityIds) limit offset mbSearchString statusAwareVehicleNo DTT.IN_PROGRESS mbApproved
        Just Common.TripAssigned -> RCQuery.findAllVehicleByStatusForFleetByLimitOffsetMF fleetOwnerIds merchantId (getId <$> merchantOperatingCityIds) limit offset mbSearchString statusAwareVehicleNo DTT.TRIP_ASSIGNED mbApproved
        Just Common.Valid -> RCQuery.findAllRCByStatusForFleetMF fleetOwnerIds (Just $ castFleetVehicleStatus mbStatus) limit offset merchantId (getId <$> merchantOperatingCityIds) statusAwareVehicleNo mbApproved mbFrom mbTo
        Just Common.Invalid -> RCQuery.findAllRCByStatusForFleetMF fleetOwnerIds (Just $ castFleetVehicleStatus mbStatus) limit offset merchantId (getId <$> merchantOperatingCityIds) statusAwareVehicleNo mbApproved mbFrom mbTo
        Just Common.Pending -> RCQuery.findAllRCByStatusForFleetMF fleetOwnerIds (Just $ castFleetVehicleStatus mbStatus) limit offset merchantId (getId <$> merchantOperatingCityIds) statusAwareVehicleNo mbApproved mbFrom mbTo
        Nothing -> RCQuery.findAllRCByStatusForFleetMF fleetOwnerIds Nothing limit offset merchantId (getId <$> merchantOperatingCityIds) statusAwareVehicleNo mbApproved mbFrom mbTo

getListOfDriversMultiFleet :: Maybe Text -> Maybe Text -> [Text] -> Id DM.Merchant -> [Id DMOC.MerchantOperatingCity] -> Maybe Text -> Maybe Bool -> Maybe Int -> Maybe Int -> Maybe Common.DriverMode -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe Bool -> Maybe UTCTime -> Maybe UTCTime -> Maybe Bool -> Flow ([FleetDriverAssociation], [DP.Person], [DI.DriverInformation])
getListOfDriversMultiFleet _ mbDriverPhNo fleetOwnerIds merchantId merchantOperatingCityIds mbDriverId mbIsActive mbLimit mbOffset mbMode mbName mbSearchString mbHasRequestReason mbEnabled mbFrom mbTo mbApproved = do
  let limit = min 10 $ fromMaybe 5 mbLimit -- can we increase this limit later?
      offset = fromMaybe 0 mbOffset

  mobileNumberHash <- case mbSearchString of
    Just _ -> pure Nothing
    Nothing -> case mbDriverPhNo of
      Just phNo -> Just <$> getDbHash phNo
      Nothing -> pure Nothing

  let mode = castDashboardDriverStatus <$> mbMode
  driverAssociationAndInfo <- FDV.findAllActiveDriverByFleetOwnerIdWithDriverInfoMF fleetOwnerIds merchantId.getId (getId <$> merchantOperatingCityIds) limit offset mobileNumberHash mbName mbSearchString mbDriverId mbIsActive mode mbHasRequestReason mbEnabled mbFrom mbTo mbApproved
  let (fleetDriverAssociation, person, driverInformation) = unzip3 driverAssociationAndInfo
  return (fleetDriverAssociation, person, driverInformation)

---------------------------------------------------------------------
getDriverFleetBookings ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Bool ->
  Flow Common.FleetBookingsInformationResponse
getDriverFleetBookings _ _ memberPersonId mbLimit mbOffset mbFrom mbTo mbStatus vehicleNo mbSearchByFleetOwnerId mbSearchByTicketPlaceId = do
  fleetOwnerInfo <- getFleetOwnerIds memberPersonId Nothing
  getDriverFleetBookingsForFleets False mbLimit mbOffset mbFrom mbTo mbStatus vehicleNo mbSearchByFleetOwnerId mbSearchByTicketPlaceId fleetOwnerInfo

-- | As 'getDriverFleetBookings', for fleets (id, name) the caller has already resolved. With @scoped@ (a caller held
-- to those fleets) the bookings stay limited to them whatever @searchByFleetOwnerId@ says, unless the ticket place of
-- one of those fleets filters them instead: without either filter the query would read every booking.
getDriverFleetBookingsForFleets :: Bool -> Maybe Int -> Maybe Int -> Maybe UTCTime -> Maybe UTCTime -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe Bool -> [(Text, Text)] -> Flow Common.FleetBookingsInformationResponse
getDriverFleetBookingsForFleets scoped mbLimit mbOffset mbFrom mbTo mbStatus vehicleNo mbSearchByFleetOwnerId mbSearchByTicketPlaceId fleetOwnerInfo = do
  let fleetOwnerIds = map fst fleetOwnerInfo
      fleetNameMap = Map.fromList fleetOwnerInfo
  mbFleetOwnerInfo <-
    if fromMaybe False mbSearchByTicketPlaceId
      then join <$> traverse (FOI.findByPrimaryKey . Id) (headMay fleetOwnerIds)
      else pure Nothing
  let mbTicketPlaceId = mbFleetOwnerInfo >>= FOI.ticketPlaceId
      searchByFleetOwnerId = fromMaybe True mbSearchByFleetOwnerId || (scoped && isNothing mbTicketPlaceId)

  ticketBookings <- QFBI.findFleetBookingInformationByFleetOwnerIdsAndFilters fleetOwnerIds mbFrom mbTo mbLimit mbOffset searchByFleetOwnerId mbTicketPlaceId vehicleNo mbStatus

  ticketBookingsList <- forM ticketBookings $ \booking -> do
    let fleetOwnerId = fromMaybe "" (fmap (.getId) booking.fleetOwnerId)
        fleetOwnerName = fromMaybe "" (Map.lookup fleetOwnerId fleetNameMap)
    decryptMobileNumber <- mapM decrypt booking.customerMobileNumber
    pure $
      Common.FleetBookingItem
        { bookingId = booking.bookingId,
          serviceId = fromMaybe "" booking.serviceId,
          serviceName = fromMaybe "" booking.serviceName,
          ticketBookingShortId = booking.ticketBookingShortId,
          ticketBookingServiceShortId = booking.ticketBookingServiceShortId,
          placeName = fromMaybe "" booking.placeName,
          vehicleNo = fromMaybe "" booking.vehicleNo,
          amount = fromMaybe 0.0 (fmap realToFrac booking.amount),
          bookedSeats = fromMaybe 0 booking.bookedSeats,
          status = fromMaybe "" booking.status,
          paymentMethod = booking.paymentMethod,
          visitDate = booking.visitDate,
          createdAt = booking.createdAt,
          updatedAt = booking.updatedAt,
          fleetOwnerId = fleetOwnerId,
          fleetOwnerName = fleetOwnerName,
          customerMobileNumber = decryptMobileNumber,
          customerName = booking.customerName
        }

  let summary = Common.Summary {totalCount = 10000, count = length ticketBookingsList}
  pure $
    Common.FleetBookingsInformationResponse
      { bookings = ticketBookingsList,
        summary = summary
      }

---------------------------------------------------------------------
getDriverFleetAssignments ::
  ( ShortId DM.Merchant ->
    Context.City ->
    Text ->
    Maybe Int ->
    Maybe Int ->
    Maybe UTCTime ->
    Maybe UTCTime ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    Environment.Flow Common.FleetBookingAssignmentsResponse
  )
getDriverFleetAssignments _ _ memberPersonId mbLimit mbOffset mbFrom mbTo mbVehicleNo mbMainAssignmentId mbBookingId = do
  fleetOwnerInfo <- getFleetOwnerIds memberPersonId Nothing
  getDriverFleetAssignmentsForFleets mbLimit mbOffset mbFrom mbTo mbVehicleNo mbMainAssignmentId mbBookingId fleetOwnerInfo

-- | As 'getDriverFleetAssignments', for fleets (id, name) the caller has already resolved.
getDriverFleetAssignmentsForFleets :: Maybe Int -> Maybe Int -> Maybe UTCTime -> Maybe UTCTime -> Maybe Text -> Maybe Text -> Maybe Text -> [(Text, Text)] -> Flow Common.FleetBookingAssignmentsResponse
getDriverFleetAssignmentsForFleets mbLimit mbOffset mbFrom mbTo mbVehicleNo mbMainAssignmentId mbBookingId fleetOwnerInfo = do
  let fleetOwnerIds = map fst fleetOwnerInfo
      fleetNameMap = Map.fromList fleetOwnerInfo
  ticketAssignments <- QFBA.findFleetBookingAssignmentsByFleetOwnerIdsAndFilters fleetOwnerIds mbMainAssignmentId mbFrom mbTo mbLimit mbOffset mbVehicleNo mbBookingId

  ticketAssignmentsList <- forM ticketAssignments $ \assignment -> do
    let fleetOwnerId = assignment.fleetOwnerId
        fleetOwnerName = fromMaybe "" (Map.lookup fleetOwnerId fleetNameMap)

    pure $
      Common.FleetBookingAssignmentItem
        { bookingId = assignment.bookingId,
          serviceId = fromMaybe "" assignment.serviceId,
          serviceName = fromMaybe "" assignment.serviceName,
          placeName = fromMaybe "" assignment.placeName,
          vehicleNo = assignment.vehicleNo,
          amount = fromMaybe 0.0 (fmap realToFrac assignment.amount),
          visitDate = assignment.visitDate,
          createdAt = assignment.createdAt,
          fleetOwnerId = fleetOwnerId,
          fleetOwnerName = fleetOwnerName,
          paymentMethod = assignment.paymentMethod
        }

  let summary = Common.Summary {totalCount = 10000, count = length ticketAssignmentsList}
  pure $ Common.FleetBookingAssignmentsResponse {bookings = ticketAssignmentsList, summary = summary}

---------------------------------------------------------------------
postDriverFleetLocationList ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.DriverLocationListReq ->
  Environment.Flow Common.DriverLocationListResp
postDriverFleetLocationList _ _ memberPersonId req = do
  if null req.driverIds
    then throwError $ InvalidRequest "Driver IDs are required"
    else do
      rateLimitOptions <- asks (.driverFleetLocationListAPIRateLimitOptions)
      checkSlidingWindowLimitWithOptions postDriverFleetLocationListHitsCountKey rateLimitOptions
      currentTime <- getCurrentTime
      let firstDate = fromMaybe (negate 86400 `addUTCTime` currentTime) req.firstDate
          lastDate = fromMaybe currentTime req.lastDate
      allLocations <- fmap concat $
        forM req.driverIds $ \driverId -> do
          let personId = cast driverId
          driverEdaKafkaList <- CHDriverEda.findAllTupleByTimestamp firstDate lastDate personId $ min 10000 $ fromMaybe 1000 req.limit
          pure $
            map
              ( \(mbLat, mbLon, timestamp, mbAccuracy, _mbRideStatus) ->
                  Common.DriverLocation
                    { driverId = driverId,
                      lat = mbLat,
                      lon = mbLon,
                      timeStamp = timestamp,
                      accuracy = mbAccuracy
                    }
              )
              driverEdaKafkaList
      pure $ Common.DriverLocationListResp allLocations
  where
    postDriverFleetLocationListHitsCountKey = "BPP:API:ACTION:DriverFleetLocationList:PersonId:" <> memberPersonId <> ":hitsCount"

createOrUpdateFleetBadge :: DM.Merchant -> DMOC.MerchantOperatingCity -> DP.Person -> DriverDetails -> DP.Person -> DFBT.FleetBadgeType -> Flow ()
createOrUpdateFleetBadge merchant merchantOpCity person driverDetails fleetOwner badgeType = do
  now <- getCurrentTime
  let badgeName = fromMaybe "" (driverDetails.badgeName <|> driverDetails.driverName)
  mbBadgeAssociation <- CFBA.findOneFleetBadgeAssociationByFleetOwnerIdAndDriverIdAndBadgeTypeAndIsActive fleetOwner.id.getId person.id badgeType True
  case mbBadgeAssociation of
    Just badgeAssociation -> do
      QFB.updateBadgeNameAndRankById badgeName driverDetails.badgeRank badgeAssociation.badgeId
    Nothing -> do
      fleetBadgeId <- generateGUID
      let newBadge = buildNewBadge fleetBadgeId now
      QFB.create newBadge
      WMB.linkFleetBadge (cast person.id) merchant.id merchantOpCity.id (fleetOwner.id.getId) newBadge badgeType
  where
    buildNewBadge badgeId now =
      DFB.FleetBadge
        { badgeName = fromMaybe "" (driverDetails.badgeName <|> driverDetails.driverName),
          badgeType = badgeType,
          createdAt = now,
          personId = Just person.id,
          fleetOwnerId = fleetOwner.id,
          id = Id badgeId,
          merchantId = merchant.id,
          merchantOperatingCityId = merchantOpCity.id,
          updatedAt = now,
          badgeRank = driverDetails.badgeRank
        }

---------------------------------------------------------------------
postDriverFleetGetDriverDetails ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.DriverDetailsReq ->
  Environment.Flow Common.DriverDetailsResp
postDriverFleetGetDriverDetails _ _ _fleetOwnerId req = do
  respArray <-
    for req.driverIds $ \driverId -> do
      let personId = cast @Common.Driver @DP.Person driverId
      person <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
      mbVehicle <- B.runInReplica $ QVehicle.findById person.id
      decryptedMobileNumber <- mapM decrypt person.mobileNumber
      pure $
        Common.DriverDetails
          { driverId = cast person.id,
            firstName = person.firstName,
            middleName = person.middleName,
            lastName = person.lastName,
            gender = Just $ show person.gender,
            mobileCountryCode = person.mobileCountryCode,
            mobileNumber = decryptedMobileNumber,
            email = person.email,
            vehicleNumber = mbVehicle <&> (.registrationNo),
            vehicleVariant = DCommon.castVehicleVariantDashboard $ mbVehicle <&> (.variant)
          }
  pure $ Common.DriverDetailsResp respArray

---------------------------------------------------------------------
postDriverFleetGetNearbyDriversV2 ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.NearbyDriversReqV2 ->
  Environment.Flow Common.NearbyDriversRespV2
postDriverFleetGetNearbyDriversV2 merchantShortId _ fleetOwnerId req = do
  merchant <- findMerchantByShortId merchantShortId
  nearbyDriverLocations <- LF.nearBy req.point.lat req.point.lon Nothing (Just $ map DCommon.castDashboardVehicleVariantToDomain req.vehicleVariantList) req.radius merchant.id (Just fleetOwnerId) Nothing Nothing
  return $
    Common.NearbyDriversRespV2 $
      mapMaybe (filterByVehicleType req.vehicleVariantList) nearbyDriverLocations
  where
    filterByVehicleType vlist driverLocation
      | isBusRequest = handleBusDriver driverLocation
      | isVipRequest = handleVipDriver driverLocation
      | otherwise = Nothing
      where
        isBusRequest = all (`elem` Set.fromList [DV.BUS_AC, DV.BUS_NON_AC]) vlist
        isVipRequest = all (`elem` Set.fromList [DV.VIP_OFFICER, DV.VIP_ESCORT]) vlist

    handleBusDriver driverLocation =
      case (driverLocation.rideDetails >>= (.rideInfo), driverLocation.rideDetails <&> (.rideStatus)) of
        (Just (LT.Bus LT.BusRideInfo {..}), Just rideStatus) ->
          Just $
            Common.NearbyDriverDetails
              { driverId = cast driverLocation.driverId,
                rideInfo = Just $ Common.Bus Common.BusRideInfo {..},
                rideStatus = Just $ mkRideStatus rideStatus,
                rideId = driverLocation.rideDetails <&> (.rideId),
                point = LatLong {lat = driverLocation.lat, lon = driverLocation.lon}
              }
        _ -> Nothing

    handleVipDriver driverLocation =
      case (driverLocation.rideDetails >>= (.rideInfo), driverLocation.rideDetails <&> (.rideStatus)) of
        (Just (LT.Pilot LT.PilotRideInfo {..}), Just rideStatus) ->
          Just $
            Common.NearbyDriverDetails
              { driverId = cast driverLocation.driverId,
                rideInfo = Just $ Common.Pilot Common.PilotRideInfo {..},
                rideStatus = Just $ mkRideStatus rideStatus,
                rideId = driverLocation.rideDetails <&> (.rideId),
                point = LatLong {lat = driverLocation.lat, lon = driverLocation.lon}
              }
        _ ->
          Just $
            Common.NearbyDriverDetails
              { driverId = cast driverLocation.driverId,
                rideInfo = Nothing,
                rideStatus = Nothing,
                rideId = Nothing,
                point = LatLong {lat = driverLocation.lat, lon = driverLocation.lon}
              }

    mkRideStatus = \case
      TR.INPROGRESS -> Common.ON_RIDE
      _ -> Common.ON_PICKUP

---------------------------------------------------------------------

getDriverFleetDashboardAnalyticsAllTime :: ShortId DM.Merchant -> Context.City -> Text -> Maybe Text -> Flow Common.AllTimeFleetAnalyticsRes
getDriverFleetDashboardAnalyticsAllTime merchantShortId opCity fleetOwnerId mbRequestorId = do
  -- Ensure requestor has access to this fleet owner (similar to VerifyJoiningOtp flow)
  void $ FleetAccess.checkRequestorAccessToFleet False mbRequestorId fleetOwnerId
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  when (not transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics) $ throwError (InvalidRequest "Analytics is not allowed for this merchant")
  -- Redis keys for fleet aggregates
  let allTimeKeysData = AnalyticsExtra.fleetAllTimeKeys fleetOwnerId
  logTagInfo "fleetAllTimeKeysData" (show allTimeKeysData)
  -- try redis first
  mbAllTimeKeysRes <- mapM (Redis.get @Int) allTimeKeysData
  logTagInfo "fleetMbAllTimeKeysRes" (show mbAllTimeKeysRes)

  onlineDriverCount <- DDF.getOnlineKeyValue fleetOwnerId
  logTagInfo "onlineDriverCount" (show onlineDriverCount)
  -- fallback to ClickHouse and populate cache when missing
  (activeDriverCount, activeVehicleCount, currentOnlineDriverCount) <- do
    if all isJust mbAllTimeKeysRes && isJust onlineDriverCount
      then do
        let res = AnalyticsExtra.convertToFleetAllTimeFallbackRes (AnalyticsExtra.zipJusts AnalyticsExtra.fleetAllTimeMetrics mbAllTimeKeysRes) onlineDriverCount
        logTagInfo "FleetAllTimeFallbackRes" (show res)
        Analytics.extractFleetAnalyticsData res
      else do
        res <- AnalyticsExtra.handleCacheMissForAnalyticsAllTimeCommon transporterConfig DP.FLEET_OWNER fleetOwnerId allTimeKeysData
        logTagInfo "FleetAllTimeFallbackRes" (show res)
        Analytics.extractFleetAnalyticsData res
  -- compute remaining metrics from DB
  mfos <- QFleetOperatorStats.findByPrimaryKey fleetOwnerId
  let completedRides = mfos >>= (.totalCompletedRides)
      ratingSum = mfos >>= (.totalRatingScore)
      ratingCount = mfos >>= (.totalRatingCount)
      averageDriverRatings =
        ratingSum >>= \rs ->
          ratingCount >>= \rc ->
            if rc > 0 then Just (realToFrac rs / realToFrac rc) else Nothing
  pure $
    Common.AllTimeFleetAnalyticsRes
      { activeVehicle = activeVehicleCount,
        completedRides = completedRides,
        totalActiveDrivers = activeDriverCount,
        currentOnlineDrivers = currentOnlineDriverCount,
        averageDriverRatings = averageDriverRatings
      }

getDriverFleetDashboardAnalytics :: ShortId DM.Merchant -> Context.City -> Text -> Maybe Text -> Maybe Common.FleetAnalyticsResponseType -> Data.Time.Day -> Data.Time.Day -> Flow Common.FleetAnalyticsRes
getDriverFleetDashboardAnalytics merchantShortId opCity fleetOwnerId mbRequestorId mbResponseType fromDay toDay = do
  -- Ensure requestor has access to this fleet owner (similar to VerifyJoiningOtp flow)
  void $ FleetAccess.checkRequestorAccessToFleet False mbRequestorId fleetOwnerId
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  when (not transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics) $ throwError (InvalidRequest "Analytics is not allowed for this merchant")
  let useDBForAnalytics = transporterConfig.analyticsConfig.useDbForEarningAndMetrics
  case mbResponseType of
    Just Common.EARNINGS -> do
      earningsAgg <-
        if useDBForAnalytics
          then QFODSExtra.sumFleetEarningsByFleetOwnerIdAndDateRangeDB fleetOwnerId fromDay toDay
          else CFODS.sumFleetEarningsByFleetOwnerIdAndDateRange fleetOwnerId fromDay toDay
      let grossEarningsAmount = earningsAgg.totalEarningSum
          cashPlatformFeesAmount = earningsAgg.cashPlatformFeesSum
          onlinePlatformFeesAmount = earningsAgg.onlinePlatformFeesSum
          totalPlatformFeesAmount = liftA2 (+) cashPlatformFeesAmount onlinePlatformFeesAmount
          onlineDurationInHours :: Maybe Rational
          onlineDurationInHours =
            earningsAgg.onlineDurationSum >>= \(Seconds sec) ->
              let hours = fromIntegral sec / 3600
               in if hours > 0 then Just hours else Nothing
          netEarningsAmount = liftA2 (-) grossEarningsAmount totalPlatformFeesAmount
          grossEarningsPerHourAmount =
            grossEarningsAmount >>= \gross ->
              onlineDurationInHours <&> \hours -> gross / HighPrecMoney hours
          netEarningsPerHourAmount =
            netEarningsAmount >>= \net ->
              onlineDurationInHours <&> \hours -> net / HighPrecMoney hours

      pure $
        Common.Earnings $
          Common.EarningFleetAnalyticsRes
            { grossEarnings = fmap (`PriceAPIEntity` transporterConfig.currency) grossEarningsAmount,
              platformFees = fmap (`PriceAPIEntity` transporterConfig.currency) totalPlatformFeesAmount,
              netEarnings = fmap (`PriceAPIEntity` transporterConfig.currency) netEarningsAmount,
              grossEarningsPerHour = fmap (`PriceAPIEntity` transporterConfig.currency) grossEarningsPerHourAmount,
              netEarningsPerHour = fmap (`PriceAPIEntity` transporterConfig.currency) netEarningsPerHourAmount
            }
    _ -> do
      agg <-
        if useDBForAnalytics
          then QFODSExtra.sumFleetMetricsByFleetOwnerIdAndDateRangeDB fleetOwnerId fromDay toDay
          else CFODS.sumFleetMetricsByFleetOwnerIdAndDateRange fleetOwnerId fromDay toDay
      let totalEarnings = fmap (`PriceAPIEntity` transporterConfig.currency) agg.totalEarningSum
          totalDistance = agg.totalDistanceSum
          completedRides = agg.totalCompletedRidesSum
          totalRideRequest = agg.totalRequestCountSum
          acceptedRequest = agg.acceptationRequestCountSum
          rejectedRequest = agg.rejectedRequestCountSum
          pulledRequest = agg.pulledRequestCountSum
          driverCancelled = agg.driverCancellationCountSum
          customerCancelled = agg.customerCancellationCountSum
      pure $
        Common.Filtered $
          Common.FilteredFleetAnalyticsRes {..}

getDriverDashboardFleetTripWaypoints ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.TripTransaction ->
  Text ->
  Maybe Bool ->
  Maybe Text ->
  Flow Common.TripTransactionWaypointsRes
getDriverDashboardFleetTripWaypoints _ _ tripTransactionId fleetOwnerId mbliteMode memberPersonId = do
  let liteMode = fromMaybe True mbliteMode
  case liteMode of
    True -> do
      tripTransaction <- QTT.findByTransactionId (cast tripTransactionId) >>= fromMaybeM (TripTransactionNotFound tripTransactionId.getId)
      pure $ Common.TripTransactionWaypointsRes {waypoints = [], estimatedRouteDetails = tripTransaction.tripEstimatedRouteDetails >>= (\estimatedRoute -> Just (Common.EstimatedRouteDetails {distance = estimatedRoute.distance, duration = estimatedRoute.duration, polyline = estimatedRoute.polyline}))}
    False -> do
      rateLimitOptions <- asks (.driverFleetLocationListAPIRateLimitOptions)
      checkSlidingWindowLimitWithOptions (driverFleetTripWaypointsHitsCountKey fleetOwnerId memberPersonId) rateLimitOptions
      tripTransaction <- QTT.findByTransactionId (cast tripTransactionId) >>= fromMaybeM (TripTransactionNotFound tripTransactionId.getId)
      unless (tripTransaction.status == COMPLETED) $ throwError (InvalidRequest "Trip transaction is not completed")
      startTime <- maybe (throwError (InvalidRequest "Trip transaction start time not found")) pure tripTransaction.tripStartTime
      endTime <- maybe (throwError (InvalidRequest "Trip transaction end time not found")) pure tripTransaction.tripEndTime
      driverEdaKafkaList <- CHDriverEda.findAllTuple startTime endTime tripTransaction.driverId (Just $ cast tripTransaction.id)
      actualRoute <- mapM getActualRouteFromTuple driverEdaKafkaList
      pure $ Common.TripTransactionWaypointsRes {waypoints = actualRoute, estimatedRouteDetails = tripTransaction.tripEstimatedRouteDetails >>= (\estimatedRoute -> Just (Common.EstimatedRouteDetails {distance = estimatedRoute.distance, duration = estimatedRoute.duration, polyline = estimatedRoute.polyline}))}
  where
    getActualRouteFromTuple :: (Maybe Double, Maybe Double, UTCTime, Maybe Double, Maybe CHDriverEda.Status) -> Flow Common.ActualRoute
    getActualRouteFromTuple (mbLat, mbLon, timestamp, mbAccuracy, _) =
      case (mbLat, mbLon) of
        (Just lat', Just lon') -> pure Common.ActualRoute {lat = lat', lon = lon', timestamp = timestamp, accuracy = mbAccuracy}
        _ -> throwError $ InvalidRequest "Couldn't find driver's location."

driverFleetTripWaypointsHitsCountKey :: Text -> Maybe Text -> Text
driverFleetTripWaypointsHitsCountKey fleetOwnerId memberPersonId = "driverFleetTripWaypointsHitsCount:" <> fleetOwnerId <> ":" <> fromMaybe "" memberPersonId

postDriverFleetDashboardAnalyticsCache ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.FleetDashboardAnalyticsCacheReq ->
  Flow APISuccess
postDriverFleetDashboardAnalyticsCache merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  when (not transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics) $ throwError (InvalidRequest "Analytics is not allowed for this merchant")
  -- validate fleet owner exists
  _ <- QPerson.findById (Id req.fleetOwnerId) >>= fromMaybeM (PersonNotFound req.fleetOwnerId)

  Analytics.updateFleetOwnerAnalyticsKeys req.fleetOwnerId req.activeDriverCount req.activeVehicleCount req.currentOnlineDriver
  pure Success

postDriverDashboardFleetEstimateRoute ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.EstimateRouteReq ->
  Environment.Flow Maps.GetRoutesResp
postDriverDashboardFleetEstimateRoute merchantShortId opCity _fleetOwnerId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let getRoutesReq = Maps.GetRoutesReq {waypoints = NE.fromList [req.start, req.end], mode = Just Maps.CAR, calcPoints = True}
  Maps.getDashboardRoutes merchant.id merchantOpCityId Nothing getRoutesReq

postDriverFleetTripTransactionsV2 ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Common.TripStatus ->
  Maybe Text ->
  Maybe Text ->
  Int ->
  Int ->
  Flow Common.TripTransactionRespT
postDriverFleetTripTransactionsV2 merchantShortId opCity mbFrom mbTo mbVehicleNumber mbFleetOwnerId =
  postDriverFleetTripTransactionsV2Resolving (`getFleetOwnerIds` mbFleetOwnerId) merchantShortId opCity mbFrom mbTo mbVehicleNumber

-- | 'postDriverFleetTripTransactionsV2' with the way the fleets are found passed in, as for
-- 'getDriverFleetGetAllBadgeResolving'.
postDriverFleetTripTransactionsV2Resolving ::
  (Text -> Flow [(Text, Text)]) ->
  ShortId DM.Merchant ->
  Context.City ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe Common.TripStatus ->
  Maybe Text ->
  Maybe Text ->
  Int ->
  Int ->
  Flow Common.TripTransactionRespT
postDriverFleetTripTransactionsV2Resolving resolveFleets merchantShortId opCity mbFrom mbTo mbVehicleNumber mbMemberPersonId mbStatus mbDriverId mbDutyType limit offset = do
  memberPersonId <- mbMemberPersonId & fromMaybeM (InvalidRequest "Member Person ID is required")
  merchant <- findMerchantByShortId merchantShortId
  _ <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  fleetOwnerInfo <- resolveFleets memberPersonId
  let fleetNameMap = Map.fromList fleetOwnerInfo
      fleetOwnerIds = map fst fleetOwnerInfo
  tripTransactions <- QTT.findAllTripTransactionByFleetOwnerIdAndTripType fleetOwnerIds DTT.PILOT (Just limit) (Just offset) (Id <$> mbDriverId) mbFrom mbTo (castTripStatus' <$> mbStatus) mbVehicleNumber mbDutyType
  let trips = map (buildTripTransactionDetailsT fleetNameMap) tripTransactions
      summary = Common.Summary {totalCount = 10000000, count = length trips}
  pure $ Common.TripTransactionRespT {trips = trips, totalTrips = length tripTransactions, summary = summary}
  where
    buildTripTransactionDetailsT fleetNameMap tripTransaction =
      Common.TripTransactionDetailT
        { tripTransactionId = cast tripTransaction.id,
          routeCode = tripTransaction.routeCode,
          tripStartTime = tripTransaction.tripStartTime,
          tripEndTime = tripTransaction.tripEndTime,
          tripStatus = castTripStatus tripTransaction.status,
          fleetOwnerId = tripTransaction.fleetOwnerId.getId,
          fleetOwnerName = fromMaybe "" (Map.lookup (tripTransaction.fleetOwnerId.getId) fleetNameMap),
          tripType = castTripType <$> tripTransaction.tripType,
          scheduledTripTime = tripTransaction.scheduledTripTime,
          dutyType = tripTransaction.dutyType,
          vipName = tripTransaction.vipName,
          startAddress = tripTransaction.pilotSource >>= (\point -> Just (Common.Address {point = point, address = tripTransaction.startAddress})),
          endAddress = tripTransaction.pilotDestination >>= (\point -> Just (Common.Address {point = point, address = tripTransaction.endAddress})),
          estimatedRouteDetails = tripTransaction.tripEstimatedRouteDetails >>= (\estimatedRoute -> Just (Common.EstimatedRouteDetails {distance = estimatedRoute.distance, duration = estimatedRoute.duration, polyline = estimatedRoute.polyline}))
        }
    castTripType = \case
      DTT.PILOT -> Common.PILOT
      DTT.WIMB -> Common.WIMB
    castTripStatus = \case
      TRIP_ASSIGNED -> Common.TRIP_ASSIGNED
      IN_PROGRESS -> Common.IN_PROGRESS
      PAUSED -> Common.PAUSED
      COMPLETED -> Common.COMPLETED
      CANCELLED -> Common.CANCELLED
      UPCOMING -> Common.UPCOMING
    castTripStatus' = \case
      Common.TRIP_ASSIGNED -> TRIP_ASSIGNED
      Common.IN_PROGRESS -> IN_PROGRESS
      Common.PAUSED -> PAUSED
      Common.COMPLETED -> COMPLETED
      Common.CANCELLED -> CANCELLED
      Common.UPCOMING -> UPCOMING

postDriverFleetApproveDriver ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.ApproveDriverReq ->
  Flow APISuccess
postDriverFleetApproveDriver merchantShortId opCity fleetOwnerId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let driverId = cast req.driverId
  driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)

  fleetDriverAssociation <- QFDV.findByDriverIdAndFleetOwnerId driverId fleetOwnerId False >>= fromMaybeM (InvalidRequest "No pending fleet association found")
  when (QFDV.fleetLinkRequestedBy fleetDriverAssociation == DFDA.Fleet) $ throwError $ InvalidRequest "Cannot approve or reject fleet-initiated request. Driver must consent first."

  case req.approve of
    Just True -> acceptDriverRequest merchant merchantOpCityId transporterConfig driver fleetDriverAssociation req.reason
    _ -> do
      SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver (Id fleetOwnerId) driverId) SGuard.UnlinkFromFleet (SGuard.TargetDriver driverId) $
        QFDV.rejectFleetDriverAssociation fleetDriverAssociation.id driverId (Id fleetOwnerId) req.reason
      SOnboardingComms.resetOnboardingAsIfNoFleet transporterConfig driverId
      mbMerchantPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId DriverPush_Driver_FleetRequestRejected Nothing Nothing driver.language Nothing
      whenJust mbMerchantPN $ \merchantPN -> do
        let notification = Notification.mkNotifReq driverId.getId (Notification.prebuiltPushContent merchantPN.title (merchantPN.body <> maybe "" (" " <>) req.reason))
        Notification.notifyDriverOnEvents merchantOpCityId driverId driver.deviceToken notification merchantPN.fcmNotificationType
  pure Success

acceptDriverRequest :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> DTCConfig.TransporterConfig -> DP.Person -> DFDA.FleetDriverAssociation -> Maybe Text -> Flow ()
acceptDriverRequest merchant merchantOpCityId transporterConfig driver fleetDriverAssociation reason = do
  let driverId = driver.id
      fleetOwnerId = fleetDriverAssociation.fleetOwnerId
  -- Read before endDriverAssociationsKeepingInviteFrom below ends any link to another fleet.
  wasIndividual <- SA.isIndividualDriverForFleetLink transporterConfig driverId
  SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver (Id fleetOwnerId) driverId) SGuard.ActivateToFleet (SGuard.TargetDriver driverId) $ do
    void $ QFDV.findPendingById fleetDriverAssociation.id >>= fromMaybeM (InvalidRequest "No pending fleet association found")
    SA.endDriverAssociationsKeepingInviteFrom merchantOpCityId transporterConfig driver (Just (Id fleetOwnerId))
    QFDV.approveFleetDriverAssociation fleetDriverAssociation.id driverId (Id fleetOwnerId) reason
    SOnboardingComms.setOnboardingAsWithoutLock transporterConfig driver DI.FLEET_DRIVER
    when (transporterConfig.blockDriverOwnRCForFleetDrivers == Just True || merchant.overwriteAssociation == Just True) $ do
      DomainRC.endRCAssociationsAndRemoveVehicle transporterConfig DomainRC.All driverId
    fork "applyFleetSettings" $ FDS.applyFleetSettingsToDriver driverId merchantOpCityId
    when (transporterConfig.deleteDriverBankAccountWhenLinkToFleet == Just True) $
      whenM (isJust <$> QFDV.resolveFinanceFleetOwnerId driverId (Just fleetOwnerId)) $ QDBA.deleteById driverId
    Analytics.handleDriverAnalyticsAndFlowStatus
      transporterConfig
      driverId
      Nothing
      ( \_ -> do
          Analytics.incrementFleetOwnerAnalyticsActiveDriverCount transporterConfig (Just fleetOwnerId) driverId
      )
      ( \driverInfo ->
          DDriverMode.incrementFleetOperatorStatusKeyForDriver DP.FLEET_OWNER fleetOwnerId driverInfo.driverFlowStatus
      )
  when wasIndividual $
    fork "Fleet subscription activated notification" $
      SA.notifyOnFleetSubscriptionActivated merchantOpCityId driver fleetOwnerId
  mbMerchantPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId DriverPush_Driver_FleetRequestApproved Nothing Nothing driver.language Nothing
  whenJust mbMerchantPN $ \merchantPN -> do
    let notification = Notification.mkNotifReq driverId.getId (Notification.pushContentOfRow merchantPN [])
    Notification.notifyDriverOnEvents merchantOpCityId driverId driver.deviceToken notification merchantPN.fcmNotificationType

postDriverFleetDriverChangeFleetOwner ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Common.ChangeFleetOwnerReq ->
  Flow APISuccess
postDriverFleetDriverChangeFleetOwner merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  moc <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> merchant.id.getId <> " ,city: " <> show opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = moc.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound moc.id.getId)
  let personId = cast @Common.Driver @DP.Person driverId
  person <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  driverInfo <- QDriverInfo.findById (cast personId) >>= fromMaybeM (PersonNotFound personId.getId)
  newFleetOwner <- validateNewFleetOwner req.newFleetOwnerId
  mbActiveAssociation <- QFDAExtra.findByDriverId personId True
  mbExistingAssociation <- maybe (QFDAExtra.findByDriverId personId False) (pure . Just) mbActiveAssociation
  mbOldFleetOwner <- maybe (pure Nothing) (QPerson.findById . Id . (.fleetOwnerId)) mbExistingAssociation
  let linkAsActive = isJust mbActiveAssociation
  SGuard.withOnboardingAction transporterConfig (SGuard.ActorFleetAndDriver newFleetOwner.id personId) SGuard.ChangeFleetOwner (SGuard.TargetDriver personId) $ do
    SA.endDriverAssociations moc.id transporterConfig person
    -- endDriverAssociations decrements the OLD fleet owner; the create side does no analytics
    -- of its own, so without this the NEW owner never counts the driver it just gained and the
    -- system total drifts down on every reassignment. Guarded on linkAsActive because an
    -- inactive row is not part of ACTIVE_DRIVER_COUNT, and hung off onCreated so a pre-existing
    -- link cannot double-count.
    FDV.createFleetDriverAssociationIfNotExists personId newFleetOwner.id Nothing (fromMaybe DVC.CAR driverInfo.onboardingVehicleCategory) linkAsActive (maybe DFDA.Fleet (const DFDA.Driver) req.reason) req.reason (Just merchant.id) (Just moc.id) $
      when (linkAsActive && transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics) $
        Analytics.incrementFleetOwnerAnalyticsActiveDriverCount transporterConfig (Just newFleetOwner.id.getId) personId
    when linkAsActive $ fork "applyFleetSettings" $ FDS.applyFleetSettingsToDriver personId moc.id
    when (linkAsActive && transporterConfig.deleteDriverBankAccountWhenLinkToFleet == Just True) $
      whenM (isJust <$> QFDV.resolveFinanceFleetOwnerId personId (Just newFleetOwner.id.getId)) $ QDBA.deleteById personId
  fork "Fleet owner change notification" $
    SOnboardingComms.notifyOnFleetOwnerChange moc.id person newFleetOwner mbOldFleetOwner
  pure Success

postDriverFleetVehicleChangeFleetOwner ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.ChangeFleetOwnerReq ->
  Flow APISuccess
postDriverFleetVehicleChangeFleetOwner merchantShortId opCity rcNo req = do
  merchant <- findMerchantByShortId merchantShortId
  moc <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> merchant.id.getId <> " ,city: " <> show opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = moc.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound moc.id.getId)
  newFleetOwner <- validateNewFleetOwner req.newFleetOwnerId
  rc <- RCQuery.findLastVehicleRCWrapper rcNo >>= fromMaybeM (RCNotFound rcNo)
  currentFleetOwnerId <- rc.fleetOwnerId & fromMaybeM VehicleNotPartOfFleet
  SGuard.guardOnboardingAction transporterConfig (SGuard.ActorFleet newFleetOwner.id) SGuard.ChangeFleetOwner (SGuard.TargetVehicle rcNo)
  -- Resolve the linked driver BEFORE the removal unlinks it; used only for the diagnostic
  -- log inside the analytics helpers (the counters themselves key off the fleet owner id).
  mbLinkedDriverId <- fmap (.driverId) . listToMaybe <$> DRCAE.findAllActiveAssociationByRCId rc.id
  void $ postDriverFleetRemoveVehicle merchantShortId opCity currentFleetOwnerId rcNo Nothing
  linkRCToFleet transporterConfig newFleetOwner.id rc
  -- Neither postDriverFleetRemoveVehicle nor linkRCToFleet touches analytics, so without this
  -- the old owner keeps counting a vehicle it no longer has and the new owner never counts it.
  when transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics $ do
    let logDriverId = fromMaybe newFleetOwner.id mbLinkedDriverId
    Analytics.decrementFleetOwnerAnalyticsActiveVehicleCount transporterConfig (Just currentFleetOwnerId) logDriverId
    Analytics.incrementFleetOwnerAnalyticsActiveVehicleCount transporterConfig (Just newFleetOwner.id.getId) logDriverId
  pure Success

validateNewFleetOwner :: Text -> Flow DP.Person
validateNewFleetOwner newFleetOwnerId = do
  newFleetOwner <- QPerson.findById (Id newFleetOwnerId) >>= fromMaybeM (PersonDoesNotExist newFleetOwnerId)
  unless (DCommon.checkFleetOwnerRole newFleetOwner.role) $
    throwError $ InvalidRequest "Target is not a fleet owner"
  pure newFleetOwner

-- Server-side validation for the dashboard driver/fleet-owner profile update. Previously these
-- free-text fields were persisted verbatim, so markup submitted here was stored and rendered back.
validateUpdateDriverReq :: Validate Common.UpdateDriverReq
validateUpdateDriverReq Common.UpdateDriverReq {..} =
  sequenceA_
    [ validateField "firstName" firstName $ InMaybe $ MinLength 3 `And` P.name,
      validateField "lastName" lastName $ InMaybe $ NotEmpty `And` P.name,
      validateField "nomineeName" nomineeName $ InMaybe $ NotEmpty `And` P.name,
      validateField "fatherName" fatherName $ InMaybe $ NotEmpty `And` P.name,
      validateField "addressCity" addressCity $ InMaybe $ NotEmpty `And` P.nameWithSymbols,
      validateField "addressPincode" addressPincode $ InMaybe $ ExactLength 6 `And` star P.digit,
      validateField "email" email $ InMaybe P.email
    ]

validateUpdateDriverReqWithLooseCheck :: Validate Common.UpdateDriverReq
validateUpdateDriverReqWithLooseCheck Common.UpdateDriverReq {..} =
  sequenceA_
    [ validateField "firstName" firstName $ InMaybe $ MinLength 3 `And` P.nameWithSymbols,
      validateField "lastName" lastName $ InMaybe $ NotEmpty `And` P.nameWithSymbols,
      validateField "nomineeName" nomineeName $ InMaybe $ NotEmpty `And` P.nameWithSymbols,
      validateField "fatherName" fatherName $ InMaybe $ NotEmpty `And` P.nameWithSymbols,
      validateField "addressCity" addressCity $ InMaybe $ NotEmpty `And` P.nameWithSymbols,
      validateField "addressPincode" addressPincode $ InMaybe $ ExactLength 6 `And` star P.digit,
      validateField "email" email $ InMaybe P.email
    ]

postDriverFleetDriverUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Text ->
  Common.UpdateDriverReq ->
  Flow APISuccess
postDriverFleetDriverUpdate merchantShortId opCity driverId requestorId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  merchantOpCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let validateFn = if transporterConfig.isStrongNameCheckRequired then validateUpdateDriverReq else validateUpdateDriverReqWithLooseCheck
  runRequestValidation validateFn req
  let restrictMobileUpdateToDashboard = fromMaybe True transporterConfig.restrictMobileUpdateToDashboard
  let personId = cast driverId
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  mbRequestor <- QPerson.findById (Id requestorId)

  -- Only admin (no requestor at BPP) may update mobile number/country code when restrictMobileUpdateToDashboard is enabled
  when (restrictMobileUpdateToDashboard && isJust mbRequestor && (isJust req.mobileNo || isJust req.mobileCountryCode)) $
    throwError AccessDenied

  -- If requestor is not found at BPP (e.g. Admin), allow; only fleet/operator exist at BPP
  whenJust mbRequestor $ \requestor -> do
    isValid <- DDriver.isAssociationBetweenTwoPerson requestor driver
    unless isValid $ throwError AccessDenied

  mbGender <- forM req.gender $ \genderText ->
    readMaybe (T.unpack genderText) & fromMaybeM (InvalidRequest $ "Invalid gender: " <> genderText)

  -- Update basic profile fields (name, email, mobile) in one go
  when (isJust req.firstName || isJust req.lastName || isJust req.gender || isJust req.email || isJust req.mobileNo || isJust req.mobileCountryCode) $ do
    -- Email uniqueness
    whenJust req.email $ \reqEmail -> do
      existingPerson <- QPerson.findByEmailAndMerchantIdAndRole (Just reqEmail) merchant.id driver.role
      whenJust existingPerson $ \existing ->
        when (existing.id /= personId) $ throwError (EmailAlreadyLinked reqEmail)

    -- Mobile uniqueness + encryption (if provided)
    (newMobileCountryCode, newMobileNumber) <-
      case req.mobileNo of
        Nothing -> pure (DCommon.appendPlusInMobileCountryCode req.mobileCountryCode <|> driver.mobileCountryCode, driver.mobileNumber)
        Just reqMobileNo -> do
          mobileNumberHash <- getDbHash reqMobileNo
          let countryCode =
                fromMaybe (P.getCountryMobileCode merchantOpCity.country) $
                  DCommon.appendPlusInMobileCountryCode req.mobileCountryCode <|> driver.mobileCountryCode
          existingByMobile <- QPerson.findByMobileNumberAndMerchantAndRole countryCode mobileNumberHash merchant.id driver.role
          whenJust existingByMobile $ \existing ->
            when (existing.id /= personId) $ throwError (MobileNumberAlreadyLinked reqMobileNo)
          encNewPhoneNumber <- encrypt reqMobileNo
          pure (Just countryCode, Just encNewPhoneNumber)

    let emailChanged = isJust req.email && (SSL.normalizeEmail <$> req.email) /= (SSL.normalizeEmail <$> driver.email)
        updDriver =
          driver
            { DP.firstName = fromMaybe driver.firstName req.firstName,
              DP.lastName = req.lastName <|> driver.lastName,
              DP.gender = fromMaybe driver.gender mbGender,
              DP.email = req.email <|> driver.email,
              DP.emailVerified = if emailChanged then Just False else driver.emailVerified,
              DP.emailSource = if emailChanged then Nothing else driver.emailSource,
              DP.mobileCountryCode = newMobileCountryCode,
              DP.mobileNumber = newMobileNumber
            }
    QPerson.updatePersonDetails updDriver
    when emailChanged $ SSL.unlinkIdentitiesWithOtherEmail personId req.email

  -- Driver can update driver-info fields; fleet owner can update fleet-info fields.
  -- Run this block if ANY relevant field (driver or fleet) is present.
  when
    ( isJust req.dob
        || isJust req.address
        || isJust req.addressDocumentType
        || isJust req.fleetDob
        || isJust req.stripeAddress
        || isJust req.stripeIdNumber
        || isJust req.fleetName
        || isJust req.fleetType
        || isJust req.nomineeDob
        || isJust req.nomineeName
        || isJust req.nomineeRel
        || isJust req.addressState
        || isJust req.addressCity
        || isJust req.addressPincode
        || isJust req.fatherName
    )
    $ do
      case driver.role of
        DP.DRIVER -> do
          driverInfo <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound
          Redis.withWaitAndLockRedis (DIInfo.driverIdentityInfoLockKey personId) 10 50000 $ do
            mbExisting <- QDII.findByDriverId personId
            void $ DIInfo.upsertDriverIdentityInfo mbExisting personId driver.merchantId driver.merchantOperatingCityId driverInfo req.nomineeName req.nomineeRel req.nomineeDob req.address (DDriver.castFromCommon <$> req.addressDocumentType) req.addressState req.addressCity req.addressPincode req.fatherName
          QDriverInfo.updateDriverAddress Nothing Nothing personId
          whenJust req.dob $ \reqDob ->
            withDocumentOperationLock "DL" personId.getId $ do
              let dob = Just $ UTCTime reqDob 0
              QDriverInfo.updateDriverDob dob personId
              QDriverLicense.updateDriverDobByDriverId dob personId
        role | DCommon.checkFleetOwnerRole role -> do
          fleetOwnerInfo <- B.runInReplica (FOI.findByPrimaryKey personId) >>= fromMaybeM (InvalidRequest "Fleet owner information does not exist")
          reqStripeIdNumber <- forM req.stripeIdNumber encrypt
          let newFleetType = fromMaybe fleetOwnerInfo.fleetType (DRegV2.castFleetType <$> req.fleetType)
              updFleetOwnerInfo =
                fleetOwnerInfo
                  { DFOI.fleetDob = req.fleetDob <|> fleetOwnerInfo.fleetDob,
                    DFOI.stripeAddress = req.stripeAddress <|> fleetOwnerInfo.stripeAddress,
                    DFOI.stripeIdNumber = reqStripeIdNumber <|> fleetOwnerInfo.stripeIdNumber,
                    DFOI.fleetName = req.fleetName <|> fleetOwnerInfo.fleetName,
                    DFOI.fleetType = newFleetType,
                    DFOI.address = req.address <|> fleetOwnerInfo.address,
                    DFOI.addressState = req.addressState <|> fleetOwnerInfo.addressState,
                    DFOI.addressDocumentType = (DDriver.castFromCommon <$> req.addressDocumentType) <|> fleetOwnerInfo.addressDocumentType
                  }
          FOI.updateFleetOwnerInfo updFleetOwnerInfo
          -- Keep person.role in sync with fleet_type so role-based config lookups don't drift.
          when (newFleetType /= fleetOwnerInfo.fleetType) $ do
            QPerson.updatePersonRole personId (DRegV2.castFleetTypeToRole newFleetType)
            fork "resyncFleetDriversToLTS" $ QFDAExtra.resyncFleetDriversToLTS personId
        _ -> pure ()

  -- ADR: onboardingAs write from dashboard. Direct DI write, then sync-with-FDA which
  -- overrides to FLEET_DRIVER whenever an active FDA exists. Fleet membership stays the
  -- source of truth; dashboard write is authoritative only when driver has no active FDA.
  whenJust req.onboardingAs $ \reqOnboardingAs ->
    SOnboardingComms.chooseOnboardingAs transporterConfig SGuard.None driver (castCommonOnboardingAsToDomain reqOnboardingAs)
  whenJust req.onboardingType $ \reqOnboardingType -> do
    newOnboardingType <- fromMaybeM (InvalidRequest "Invalid onboardingType") (DFO.onboardingTypeFromText (T.unpack reqOnboardingType))
    when (DFO.isFleetOnboardingType newOnboardingType) $ throwError $ InvalidRequest "onboardingType must be an individual type"
    driverInfo <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound
    when (isNothing req.onboardingAs && driverInfo.onboardingAs /= Just DI.INDIVIDUAL) $
      SOnboardingComms.setOnboardingAs transporterConfig SGuard.None driver DI.INDIVIDUAL
    QDriverInfo.updateOnboardingType (Just newOnboardingType) (cast personId)

  pure Success

getDriverFleetVehicleListStats :: ShortId DM.Merchant -> Context.City -> Text -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Int -> Day -> Day -> Flow Common.FleetVehicleStatsRes
getDriverFleetVehicleListStats merchantShortId opCity fleetOwnerId mbRequestorId mbVehicleNo mbLimit mbOffset fromDay toDay = do
  -- Ensure requestor has access to this fleet owner (similar to VerifyJoiningOtp flow)
  when (isNothing mbVehicleNo) $ void $ FleetAccess.checkRequestorAccessToFleet False mbRequestorId fleetOwnerId
  whenJust mbVehicleNo $ \vehicleNo ->
    whenJust mbRequestorId $ \requestorId -> do
      mbRc <- VRCQuery.findLastVehicleRCWrapper vehicleNo
      case mbRc of
        Just rc -> case rc.fleetOwnerId of
          Just rcFleetOwnerId -> validateOperatorToFleetAssoc requestorId rcFleetOwnerId
          Nothing -> throwError (InvalidRequest "Vehicle is not associated with any fleet")
        Nothing -> throwError (InvalidRequest "Vehicle not found")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  when (not transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics) $ throwError (InvalidRequest "Analytics is not allowed for this merchant")
  let limit = min maxLimit . fromMaybe defaultLimit $ mbLimit
      offset = fromMaybe 0 mbOffset
  mbRcId <- case mbVehicleNo of
    Just vehicleNo -> do
      mbRc <- VRCQuery.findLastVehicleRCWrapper vehicleNo
      pure $ (.id.getId) <$> mbRc
    Nothing -> pure Nothing
  let mbMerchantId = Just merchant.id.getId
  agg <-
    case mbVehicleNo of
      Just _ ->
        if isNothing mbRcId
          then pure []
          else case transporterConfig.analyticsConfig.useDbForEarningAndMetrics of
            True -> QFRDSExtra.sumVehicleStatsByFleetOwnerIdAndDateRange Nothing mbRcId limit offset fromDay toDay mbMerchantId
            _ -> CFRDSExtra.aggerateVehicleStatsByFleetOwnerIdAndDateRange Nothing mbRcId limit offset fromDay toDay mbMerchantId
      Nothing ->
        case transporterConfig.analyticsConfig.useDbForEarningAndMetrics of
          True -> QFRDSExtra.sumVehicleStatsByFleetOwnerIdAndDateRange (Just fleetOwnerId) Nothing limit offset fromDay toDay mbMerchantId
          _ -> CFRDSExtra.aggerateVehicleStatsByFleetOwnerIdAndDateRange (Just fleetOwnerId) Nothing limit offset fromDay toDay mbMerchantId
  let rcIds = map (\vehicleStat -> Id vehicleStat.rcId) agg
  vehicleRegistrationCertificates <- VRCQuery.findAllById rcIds
  let vehicleMap = Map.fromList $ map (\rc -> (rc.id.getId, rc)) vehicleRegistrationCertificates
  let agg' = convertToFleetVehicleStatsItem transporterConfig agg vehicleMap

  pure $ Common.FleetVehicleStatsRes {fleetOwnerId = fleetOwnerId, listItem = agg', summary = Common.Summary {totalCount = 10000, count = length agg}}
  where
    maxLimit = 10
    defaultLimit = 5

convertToFleetVehicleStatsItem :: DTCConfig.TransporterConfig -> [FleetRcDailyStatsAggregated] -> Map.Map Text DVRC.VehicleRegistrationCertificate -> [Common.FleetVehicleStatsItem]
convertToFleetVehicleStatsItem transporterConfig agg vehicleMap =
  map mkItem agg
  where
    calculateEarningsPerKm :: Meters -> HighPrecMoney -> Maybe HighPrecMoney
    calculateEarningsPerKm distance earnings =
      let meters = distance.getMeters
          km = toRational meters / 1000
       in if km == 0
            then Nothing
            else Just (HighPrecMoney (earnings.getHighPrecMoney / km))

    mkItem :: FleetRcDailyStatsAggregated -> Common.FleetVehicleStatsItem
    mkItem stats =
      let rcIdKey = stats.rcId
          mRc = Map.lookup rcIdKey vehicleMap
          mbEarningsPerKm = calculateEarningsPerKm stats.totalDistance stats.totalEarnings
       in Common.FleetVehicleStatsItem
            { Common.vehicleNo = mRc >>= DVRC.unencryptedCertificateNumber,
              Common.vehicleModel = mRc >>= DVRC.vehicleModel,
              Common.vehicleManufacturer = mRc >>= DVRC.vehicleManufacturer,
              rcId = Just rcIdKey,
              totalEarnings = stats.totalEarnings,
              currency = Just transporterConfig.currency,
              completedRides = stats.totalCompletedRides,
              rideDistance = stats.totalDistance,
              rideDuration = stats.totalDuration,
              earningPerKm = mbEarningsPerKm
            }

getDriverFleetDriverOnboardedDriversAndUnlinkedVehicles :: ShortId DM.Merchant -> Context.City -> Text -> Maybe Int -> Maybe Int -> Flow Common.OnboardedDriversAndUnlinkedVehiclesRes
getDriverFleetDriverOnboardedDriversAndUnlinkedVehicles merchantShortId opCity fleetOwnerId mbLimit mbOffset = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  listOfAllVehicle <- RCQuery.findAllRCByStatusForFleetMF [fleetOwnerId] Nothing (fromIntegral $ fromMaybe 100000 mbLimit) (fromIntegral $ fromMaybe 0 mbOffset) merchant.id [merchantOpCity.id.getId] Nothing Nothing Nothing Nothing
  activeDriverIds <- QFDAExtra.getActiveDriverIdsByFleetOwnerId fleetOwnerId
  (unLinkedVehicles, linkedDriverIds) <- getDriverVehicleCombination listOfAllVehicle
  let unlinkedDriverIds = filter (\driverId -> driverId `notElem` linkedDriverIds) activeDriverIds
  unlinkedDrivers <- catMaybes <$> mapM QPerson.findById unlinkedDriverIds

  finalUnlinkedDrivers <- forM unlinkedDrivers $ \driver -> do
    mobileNumber <- mapM decrypt driver.mobileNumber
    pure $
      Common.OnboardedDriver
        { driverId = cast @DP.Person @Common.Driver driver.id,
          mobileNumber = mobileNumber
        }
  let finalUnlinkedVehicles =
        map
          ( \vrc ->
              Common.UnlinkedVehicle
                { vehicleNo = Just vrc,
                  rcId = Nothing
                }
          )
          unLinkedVehicles
  pure $
    Common.OnboardedDriversAndUnlinkedVehiclesRes
      { onboardedDrivers = finalUnlinkedDrivers,
        unlinkedVehicles = finalUnlinkedVehicles
      }
  where
    getDriverVehicleCombination :: [DVRC.VehicleRegistrationCertificate] -> Flow ([Text], [Id DP.Person])
    getDriverVehicleCombination vrcList = do
      vehicleDriverCombination <- forM vrcList $ \vrc -> do
        decryptedVehicleRC <- decrypt vrc.certificateNumber
        rcActiveAssociation <- QRCAssociation.findActiveAssociationByRC vrc.id True
        pure (decryptedVehicleRC, rcActiveAssociation >>= (\assoc -> Just assoc.driverId))
      let unLinkedVehicles = map fst $ filter (\(_, driverId) -> isNothing driverId) vehicleDriverCombination
      let linkedDriverIds = snd $ second catMaybes (unzip vehicleDriverCombination)
      pure $ (unLinkedVehicles, linkedDriverIds)

getDriverFleetDriverDetails :: ShortId DM.Merchant -> Context.City -> Text -> Id Common.Driver -> Flow Common.DriverDetailsRes
getDriverFleetDriverDetails merchantShortId opCity fleetOwnerId driverId = do
  validateFleetDriverAssociation fleetOwnerId (cast driverId)
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  person <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == person.merchantId && merchantOpCityId == person.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  driverInfo <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound
  mbDriverLicense <- QDriverLicense.findByDriverId personId
  dob <- case mbDriverLicense of
    Just driverLicense -> pure $ utctDay <$> driverLicense.driverDob
    Nothing -> pure $ utctDay <$> driverInfo.driverDob
  pure $
    Common.DriverDetailsRes
      { driverId = cast person.id,
        firstName = person.firstName,
        lastName = person.lastName,
        email = person.email,
        ..
      }

----------------------------------------------------------------------
getDriverFleetScheduledBookingList ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Day ->
  Maybe Day ->
  Maybe DTC.TripCategory ->
  Maybe LatLong ->
  Flow Common.FleetScheduledBookingListRes
getDriverFleetScheduledBookingList merchantShortId opCity _ mbLimit mbOffset mbFromDay mbToDay mbTripCategory _mbCurrentLocation = do
  -- check if fleet owner or stop sending fleetOwnerId
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  if transporterConfig.disableListScheduledBookingAPI
    then pure $ Common.FleetScheduledBookingListRes {bookings = []}
    else do
      case (mbFromDay, mbToDay) of -- added to support more days with same API later
        (Just from, Just to) -> do
          when (from > to) $ throwError (InvalidRequest "From date should be less than to date")

          let scheduledBookingListLimit = 10
              limit = min scheduledBookingListLimit $ fromMaybe scheduledBookingListLimit mbLimit
              offset = fromMaybe 0 mbOffset
              possibleScheduledTripCategories = [DTC.Rental DTC.OnDemandStaticOffer, DTC.IntercityRental DTC.OnDemandStaticOffer Nothing, DTC.InterCity DTC.OneWayOnDemandStaticOffer Nothing, DTC.OneWay DTC.OneWayOnDemandStaticOffer]
              tripCategory = maybe possibleScheduledTripCategories (: []) mbTripCategory
          cityServiceTiers <- CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing
          let allServiceTiers = nub $ (.serviceTierType) <$> cityServiceTiers
              safelimit = toInteger transporterConfig.recentScheduledBookingsSafeLimit
          -- Fleet sees all scheduled bookings; no location/reachability filter (unlike driver app listScheduledBookings)
          scheduledBookings <- UIDriver.getScheduledBookings from merchantOpCityId allServiceTiers Nothing transporterConfig Nothing tripCategory (toInteger limit) (toInteger offset) safelimit
          bookings <- mapM (UIDriver.buildBookingAPIEntityFromBooking Nothing Nothing) (catMaybes scheduledBookings)
          fleetBookings <- mapM convertToFleetScheduledBooking (catMaybes bookings)

          pure $ Common.FleetScheduledBookingListRes {bookings = fleetBookings}
        _ -> pure $ Common.FleetScheduledBookingListRes {bookings = []}
  where
    convertToFleetScheduledBooking :: UIDriver.ScheduleBooking -> Flow Common.FleetScheduledBooking
    convertToFleetScheduledBooking UIDriver.ScheduleBooking {..} = do
      fleetBookingDetails <- convertBookingAPIEntity bookingDetails
      fleetFareDetails <- mapM convertRateCardItem fareDetails
      pure $
        Common.FleetScheduledBooking
          { bookingDetails = fleetBookingDetails,
            fareDetails = fleetFareDetails
          }

    castPaymentInstrumentToCommon :: DMPM.PaymentInstrument -> BecknPI.PaymentInstrument
    castPaymentInstrumentToCommon (DMPM.Card DMPM.DefaultCardType) = BecknPI.Card BecknPI.DefaultCardType
    castPaymentInstrumentToCommon (DMPM.Wallet DMPM.DefaultWalletType) = BecknPI.Wallet BecknPI.DefaultWalletType
    castPaymentInstrumentToCommon DMPM.UPI = BecknPI.UPI
    castPaymentInstrumentToCommon DMPM.NetBanking = BecknPI.NetBanking
    castPaymentInstrumentToCommon DMPM.Cash = BecknPI.Cash
    castPaymentInstrumentToCommon DMPM.BoothOnline = BecknPI.BoothOnline
    castPaymentInstrumentToCommon DMPM.Online = BecknPI.Online

    convertBookingAPIEntity :: UIDriver.BookingAPIEntity -> Flow Common.FleetBookingAPIEntity
    convertBookingAPIEntity UIDriver.BookingAPIEntity {..} = do
      fromLoc <- convertLocation fromLocation
      toLoc <- mapM convertLocation toLocation
      pure $
        Common.FleetBookingAPIEntity
          { id = id.getId,
            fromLocation = fromLoc,
            toLocation = toLoc,
            estimatedFare = estimatedFare,
            currency = currency,
            estimatedDistance = estimatedDistance,
            estimatedDuration = estimatedDuration,
            startTime = startTime,
            vehicleServiceTier = vehicleServiceTier,
            vehicleServiceTierName = translatedTextToText vehicleServiceTierName,
            tripCategory = tripCategory,
            distanceToPickup = distanceToPickup,
            isScheduled = isScheduled,
            paymentInstrument = castPaymentInstrumentToCommon <$> paymentInstrument
          }

    convertLocation :: DLoc.Location -> Flow Common.LocationAPIEntity
    convertLocation DLoc.Location {..} = do
      let DLoc.LocationAddress {..} = address
      pure $
        Common.LocationAPIEntity
          { id = id.getId,
            lat = lat,
            lon = lon,
            street = street,
            door = door,
            city = city,
            state = state,
            country = country,
            building = building,
            areaCode = areaCode,
            area = area,
            instructions = instructions,
            extras = extras
          }

    convertRateCardItem :: DOVT.RateCardItem -> Flow Common.RateCardItem
    convertRateCardItem DOVT.RateCardItem {..} = do
      pure $
        Common.RateCardItem
          { title = title,
            price = price,
            priceWithCurrency = priceWithCurrency
          }

----------------------------------------------------------------------
postDriverFleetScheduledBookingAssign ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.AssignScheduledBookingReq ->
  Flow APISuccess
postDriverFleetScheduledBookingAssign merchantShortId opCity fleetOwnerId Common.AssignScheduledBookingReq {..} = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  booking <- QRB.findById (Id bookingId) >>= fromMaybeM (BookingNotFound bookingId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  when transporterConfig.disableListScheduledBookingAPI $ throwError (InvalidRequest "Fleet scheduled booking assignment is disabled for this operating city")
  let driverPersonId = cast @Common.Driver @DP.Person driverId
  fleetDriverAssociation <- QFDAExtra.findByDriverId driverPersonId True >>= fromMaybeM (InvalidRequest "Driver not associated with fleet")
  unless (fleetDriverAssociation.fleetOwnerId == fleetOwnerId) $ throwError (InvalidRequest "Driver does not belong to this fleet owner")
  -- Driver's selected service tiers must include booking's service tier (drivers can downgrade variant)
  vehicle <- QVehicle.findById driverPersonId >>= fromMaybeM (VehicleNotFound driverPersonId.getId)
  servesTier <- DPLocks.hasTierSelected Nothing Nothing vehicle booking.vehicleServiceTier
  unless servesTier $ throwError (InvalidRequest "Booking's service tier is not in driver's selected service tiers")
  void $ UIDriver.acceptScheduledBooking (driverPersonId, merchant.id, merchantOpCityId) clientId (Id bookingId) (Just DRide.AssignedByFleetOwner)
  pure Success

----------------------------------------------------------------------
postDriverFleetScheduledBookingCancel ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.CancelScheduledBookingReq ->
  Flow APISuccess
postDriverFleetScheduledBookingCancel _merchantShortId _opCity fleetOwnerId Common.CancelScheduledBookingReq {..} = do
  -- Convert cancellation reason code
  let cancelRideReq =
        RideCancel.CancelRideReq
          { reasonCode = coerce @CancellationReasonCode @DCReason.CancellationReasonCode reasonCode,
            additionalInfo,
            doCancellationRateBasedBlocking = Nothing
          }

  -- Call driverCancelRideHandler
  void $ RideCancel.driverCancelRideHandler RideCancel.cancelRideHandle (Id fleetOwnerId) (Id rideId) cancelRideReq
  pure Success

----------------------------------------------------------------------
postDriverFleetScheduledBookingReassign ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Common.ReassignScheduledBookingReq ->
  Flow APISuccess
postDriverFleetScheduledBookingReassign merchantShortId _opCity fleetOwnerId Common.ReassignScheduledBookingReq {..} = do
  merchant <- findMerchantByShortId merchantShortId

  -- 1. Get old ride and validate old driver belongs to fleet
  oldRide <- QRide.findById (Id rideId) >>= fromMaybeM (RideDoesNotExist rideId)
  oldBooking <- QRB.findById oldRide.bookingId >>= fromMaybeM (BookingNotFound oldRide.bookingId.getId)
  let oldDriverPersonId = oldRide.driverId
  oldDriver <- QPerson.findById oldDriverPersonId >>= fromMaybeM (PersonNotFound oldDriverPersonId.getId)
  oldFleetAssociation <- QFDAExtra.findByDriverId oldDriverPersonId True >>= fromMaybeM (InvalidRequest "Old driver not associated with fleet")
  unless (oldFleetAssociation.fleetOwnerId == fleetOwnerId) $ throwError (InvalidRequest "Old driver does not belong to this fleet owner")

  -- 2. Validate new driver belongs to fleet
  let newDriverPersonId = cast @Common.Driver @DP.Person newDriverId
  newFleetAssociation <- QFDAExtra.findByDriverId newDriverPersonId True >>= fromMaybeM (InvalidRequest "New driver not associated with fleet")
  unless (newFleetAssociation.fleetOwnerId == fleetOwnerId) $ throwError (InvalidRequest "New driver does not belong to this fleet owner")

  -- 2b. New driver's selected service tiers must include booking's service tier (drivers can downgrade variant)
  newDriverVehicle <- QVehicle.findById newDriverPersonId >>= fromMaybeM (VehicleNotFound newDriverPersonId.getId)
  newDriver <- QPerson.findById newDriverPersonId >>= fromMaybeM (PersonNotFound newDriverPersonId.getId)
  servesTier <- DPLocks.hasTierSelected (Just newDriver) Nothing newDriverVehicle oldBooking.vehicleServiceTier
  unless servesTier $ throwError (InvalidRequest "Booking's service tier is not in driver's selected service tiers")

  -- 3. Validate ride status
  unless (oldRide.status `elem` [DRide.NEW, DRide.UPCOMING]) $ throwError (RideInvalidStatus "Ride must be in NEW or UPCOMING status to reassign")

  -- 4. Get quote and search request for creating new booking
  quote <- QQuote.findById (Id oldBooking.quoteId) >>= fromMaybeM (InvalidRequest $ "Quote not found: " <> oldBooking.quoteId)
  searchReq <- QSRLite.findByIdLite quote.searchRequestId >>= fromMaybeM (InvalidRequest $ "Search request not found: " <> quote.searchRequestId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = oldBooking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound oldBooking.merchantOperatingCityId.getId)

  -- 5. Cancel old ride using cancelRideTransaction
  now <- getCurrentTime
  let bookingCReason =
        SBCR.BookingCancellationReason
          { driverId = Just oldRide.driverId,
            bookingId = oldBooking.id,
            rideId = Just oldRide.id,
            merchantId = Just merchant.id,
            source = SBCR.ByFleetOwner,
            reasonCode = Nothing,
            additionalInfo = Nothing,
            driverCancellationLocation = Nothing,
            driverDistToPickup = Nothing,
            ondcCancellationReasonId = Nothing,
            distanceUnit = oldBooking.distanceUnit,
            merchantOperatingCityId = Just oldBooking.merchantOperatingCityId,
            createdAt = Just now,
            updatedAt = Just now
          }
  RideCancelInternal.cancelRideTransaction oldBooking oldRide bookingCReason merchant DRide.FleetOwner transporterConfig oldDriver

  -- 6. Create new booking and quote (similar to performStaticOfferReallocation)
  -- An AC fee was agreed with the old driver: the new driver's car may have no AC.
  bookingToReassign <- SAcUpgrade.dropAcUpgradeForReallocation oldBooking
  newBookingId <- generateGUID
  newQuoteId <- generateGUID
  newFareParamsId <- generateGUID
  searchRequestExpirationSeconds <- asks (.searchRequestExpirationSeconds)
  let newIsScheduled = oldBooking.isScheduled && transporterConfig.scheduleRideBufferTime `addUTCTime` now < searchReq.startTime
      newFareParams = quote.fareParams{DFareParams.id = newFareParamsId, DFareParams.updatedAt = now}
      newQuote = quote{DQuote.id = Id newQuoteId, DQuote.fareParams = newFareParams, DQuote.validTill = searchRequestExpirationSeconds `addUTCTime` now, DQuote.isScheduled = newIsScheduled}
      newBooking = bookingToReassign{SRB.id = newBookingId, SRB.quoteId = newQuoteId, SRB.status = SRB.NEW, SRB.isScheduled = newIsScheduled, SRB.startTime = max now oldBooking.startTime, SRB.createdAt = now, SRB.updatedAt = now}

  -- 7. Save new booking and quote
  QQuote.create newQuote
  QRB.createBooking newBooking
  when newBooking.isScheduled $ void $ SBooking.addScheduledBookingInRedis newBooking

  -- 8. Assign to new driver immediately (reuse merchant, transporterConfig, newBooking to avoid duplicate queries)
  void $ UIDriver.acceptScheduledBookingWithPreFetched merchant transporterConfig newBooking newDriver clientId (Just newBooking) (Just DRide.AssignedByFleetOwner)

  pure Success

-- | Legacy (non-unified) status counts: the mirrored verified / approved flags, bucketed with the
--   same rule as the Redis onboarding counters (`OF.bucketsOfFlags`), so both branches agree.
mkStatusSummaryResponse :: [(Maybe Bool, Maybe Bool, Int)] -> Common.StatusSummaryResponse
mkStatusSummaryResponse flagCounts =
  let countWhere bucket = sum [n | (verified, approved, n) <- flagCounts, bucket (OF.bucketsOfFlags (fromMaybe False verified) approved False)]
      verifiedCount = countWhere OF.obVerified
      approvedCount = countWhere OF.obApproved
      rejectedCount = countWhere OF.obRejected
   in Common.StatusSummaryResponse
        { total = sum [n | (_, _, n) <- flagCounts],
          verified = verifiedCount,
          approved = approvedCount,
          pending = verifiedCount,
          rejected = rejectedCount
        }

getDriverFleetStatusSummary ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.EntityOperationType ->
  Maybe Text ->
  Maybe Text ->
  Flow Common.StatusSummaryResponse
getDriverFleetStatusSummary merchantShortId opCity entityOperationType mbRequestorId mbCities = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  -- The cities the request names, else the city in the URL.
  cityIds <- resolveListCities merchant merchantOpCity.id mbCities
  mbRequestor <- case mbRequestorId of
    Just requestorId -> B.runInReplica $ QP.findById (Id requestorId :: Id DP.Person)
    Nothing -> pure Nothing
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  if transporterConfig.unifiedOnboardingFlagsRecompute == Just True
    then do
      let requestorFleetOwnerId = case mbRequestor of
            Just person | DCommon.checkFleetOwnerRole person.role -> Just person.id.getId
            _ -> Nothing
          counterEntity = case entityOperationType of
            Common.DRIVER_STATUS -> OF.CounterDriver
            Common.VEHICLE_STATUS -> OF.CounterVehicle
            Common.FLEET_OWNER_STATUS -> OF.CounterFleetOwner
          mbFleetOwnerId = case entityOperationType of
            Common.FLEET_OWNER_STATUS -> Nothing
            _ -> requestorFleetOwnerId
      counts <- mapM (\cityId -> OF.readOnboardingCounts counterEntity cityId mbFleetOwnerId) cityIds
      pure
        Common.StatusSummaryResponse
          { total = sum (map (.ocTotal) counts),
            verified = sum (map (.ocVerified) counts),
            approved = sum (map (.ocApproved) counts),
            pending = sum (map (.ocVerified) counts),
            rejected = sum (map (.ocRejected) counts)
          }
    else legacyStatusSummary (getId <$> cityIds) mbRequestor
  where
    legacyStatusSummary cityIdTexts mbRequestor = case entityOperationType of
      Common.DRIVER_STATUS -> do
        driverIds <- case mbRequestor of
          Just person
            | DCommon.checkFleetOwnerRole person.role ->
              fromMaybe [] <$> CFDA.getDriverIdsByFleetOwnerId person.id.getId
          _ -> do
            fleetOwnerIds <- map getId <$> CHFOI.getFleetOwnerIdsByCityIds cityIdTexts
            CFDA.getDriverIdsByFleetOwnerIds fleetOwnerIds
        statusCounts <- CHDriverInfo.getStatusCountsByDriverIds driverIds
        pure $ mkStatusSummaryResponse statusCounts
      Common.VEHICLE_STATUS -> do
        fleetOwnerIds <- case mbRequestor of
          Just person | DCommon.checkFleetOwnerRole person.role -> pure [person.id.getId]
          _ -> map getId <$> CHFOI.getFleetOwnerIdsByCityIds cityIdTexts
        statusCounts <- CHVRC.getStatusCountsByFleetOwnerIds fleetOwnerIds
        pure $ mkStatusSummaryResponse statusCounts
      Common.FLEET_OWNER_STATUS -> do
        statusCounts <- CHFOI.getStatusCountsByCityIds cityIdTexts
        pure $ mkStatusSummaryResponse statusCounts

-- | The status counts for the fleets a scoped caller holds, added together, so the tabs of a list that spans
-- several fleets and cities agree with its rows. The cities are the ones the request names, else the city in
-- the URL. The cities narrow only the
-- counters kept under unifiedOnboardingFlagsRecompute: the ClickHouse counts of the other path have no city
-- to filter on and follow the fleets alone (a named city is still checked there).
getDriverFleetStatusSummaryForFleets ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Common.EntityOperationType ->
  [Text] ->
  Flow Common.StatusSummaryResponse
getDriverFleetStatusSummaryForFleets merchantShortId opCity mbCities entityOperationType fleetOwnerIds = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  -- A city the merchant does not operate in is refused on either path, as on the list.
  cityIds <- resolveListCities merchant merchantOpCity.id mbCities
  if transporterConfig.unifiedOnboardingFlagsRecompute == Just True
    then do
      let counterEntity = case entityOperationType of
            Common.DRIVER_STATUS -> OF.CounterDriver
            Common.VEHICLE_STATUS -> OF.CounterVehicle
            Common.FLEET_OWNER_STATUS -> OF.CounterFleetOwner
      counts <- sequence [OF.readOnboardingCounts counterEntity cityId (Just fleetOwnerId) | cityId <- cityIds, fleetOwnerId <- fleetOwnerIds]
      pure
        Common.StatusSummaryResponse
          { total = sum (map (.ocTotal) counts),
            verified = sum (map (.ocVerified) counts),
            approved = sum (map (.ocApproved) counts),
            pending = sum (map (.ocVerified) counts),
            rejected = sum (map (.ocRejected) counts)
          }
    else do
      statusCounts <- case entityOperationType of
        Common.DRIVER_STATUS -> do
          driverIds <- CFDA.getDriverIdsByFleetOwnerIds fleetOwnerIds
          CHDriverInfo.getStatusCountsByDriverIds driverIds
        Common.VEHICLE_STATUS -> CHVRC.getStatusCountsByFleetOwnerIds fleetOwnerIds
        Common.FLEET_OWNER_STATUS -> CHFOI.getStatusCountsByCityIds (getId <$> cityIds)
      pure $ mkStatusSummaryResponse statusCounts

getDriverVehicleInfo :: ShortId DM.Merchant -> Context.City -> Maybe Language -> Maybe Text -> Maybe Text -> Flow Common.VehicleInfo
getDriverVehicleInfo = getDriverVehicleInfoInCity False

-- With @anyCity@ the vehicle is found in whichever city it sits in, for a caller whose access is by fleet scope
-- (already checked) rather than by city.
getDriverVehicleInfoInCity :: Bool -> ShortId DM.Merchant -> Context.City -> Maybe Language -> Maybe Text -> Maybe Text -> Flow Common.VehicleInfo
getDriverVehicleInfoInCity anyCity merchantShortId opCity mbDashboardLanguage mbVehicleNo mbRcId = do
  when (isNothing mbVehicleNo && isNothing mbRcId) $ throwError (InvalidRequest "either vehicleNo or rcId is required")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  -- Registration numbers are stored exactly as supplied, so match on the raw value as every
  -- other lookup here does. Normalizing first strips dashes and never finds plates like "KXP-430".
  mbVrc <- VRCQuery.findVehicleInfoByRcIdOrVehicleNo mbRcId mbVehicleNo
  vrc <- maybe (throwError $ VehicleNotFound (fromMaybe "" mbVehicleNo <> fromMaybe "" mbRcId)) pure mbVrc
  when (vrc.merchantId /= Just merchant.id || (not anyCity && vrc.merchantOperatingCityId /= Just merchantOpCityId)) $ do
    throwError (VehicleNotFound (fromMaybe "" mbVehicleNo <> fromMaybe "" mbRcId))
  mbActiveAssoc <- QRCAssociation.findActiveAssociationByRC vrc.id True
  (mbDriverId, mbDriverName, mbDriverMobile) <- case mbActiveAssoc of
    Nothing -> pure (Nothing, Nothing, Nothing)
    Just assoc -> do
      mbPerson <- B.runInReplica $ QPerson.findById assoc.driverId
      case mbPerson of
        Nothing -> pure (Just assoc.driverId.getId, Nothing, Nothing)
        Just p -> do
          let fullName = T.strip (p.firstName <> maybe "" (" " <>) p.middleName <> maybe "" (" " <>) p.lastName)
          dMob <- mapM decrypt p.mobileNumber
          pure (Just assoc.driverId.getId, Just fullName, dMob)

  (mbFleetOwnerName, mbFleetOwnerMobile) <- case vrc.fleetOwnerId of
    Nothing -> pure (Nothing, Nothing)
    Just fIdText -> do
      mbPerson <- B.runInReplica $ QPerson.findById (Id fIdText)
      case mbPerson of
        Nothing -> pure (Nothing, Nothing)
        Just p -> do
          let fullName = T.strip (p.firstName <> maybe "" (" " <>) p.middleName <> maybe "" (" " <>) p.lastName)
          fMob <- mapM decrypt p.mobileNumber
          pure (Just fullName, fMob)

  mbFleetAssoc <- B.runInReplica $ listToMaybe <$> QFRCAE.findAllActiveByRcIds [vrc.id]
  linkedDriverAssocs <- B.runInReplica $ DRCAE.findAllActiveByRcIds [vrc.id]
  recentFleetInfo <- case mbFleetAssoc of
    Nothing -> pure Nothing
    Just fra -> do
      mbPerson <- B.runInReplica $ QPerson.findById fra.fleetOwnerId
      mbFoi <- B.runInReplica $ FOI.findByPrimaryKey fra.fleetOwnerId
      DVehicle.mkAssociationInfo mbPerson mbFoi fra.associatedTill True
  linkedDrivers <- fmap catMaybes $
    forM linkedDriverAssocs $ \dra -> do
      mbPerson <- B.runInReplica $ QPerson.findById dra.driverId
      DVehicle.mkAssociationInfo mbPerson Nothing dra.associatedTill dra.isRcActive
  let linkedDriverInfo = listToMaybe $ filter (.isActive) linkedDrivers <> linkedDrivers
  rejectReason <- SVehicleDocs.translateRejectReason merchantOpCityId (fromMaybe ENGLISH mbDashboardLanguage) (SVehicleDocs.storedRejectReason vrc.rejectReasonKey vrc.rejectReason)

  pure $
    Common.VehicleInfo
      { Common.vehicleNo = fromMaybe "" vrc.unencryptedCertificateNumber,
        Common.rcId = vrc.id.getId,
        Common.vehicleVariant = show <$> vrc.vehicleVariant,
        Common.manufacturerModel = vrc.manufacturerModel,
        Common.manufacturer = vrc.vehicleManufacturer,
        Common.fitnessExpiry = Just vrc.fitnessExpiry,
        Common.pucExpiry = vrc.pucExpiry,
        Common.insuranceValidity = vrc.insuranceValidity,
        Common.vehicleClass = vrc.vehicleClass,
        Common.vehicleModel = vrc.vehicleModel,
        Common.vehicleColor = vrc.vehicleColor,
        Common.vehicleManufacturer = vrc.vehicleManufacturer,
        Common.vehicleCapacity = vrc.vehicleCapacity,
        Common.vehicleEnergyType = vrc.vehicleEnergyType,
        Common.vehicleDoors = vrc.vehicleDoors,
        Common.vehicleSeatBelts = vrc.vehicleSeatBelts,
        Common.verificationStatus = Just (show vrc.verificationStatus),
        Common.airConditioned = vrc.airConditioned,
        Common.oxygen = vrc.oxygen,
        Common.ventilator = vrc.ventilator,
        Common.luggageCapacity = vrc.luggageCapacity,
        Common.mYManufacturing = vrc.mYManufacturing,
        Common.vehicleRating = vrc.vehicleRating,
        Common.vehicleRatingRemark = vrc.vehicleRatingRemark,
        Common.vehicleModelYear = vrc.vehicleModelYear,
        Common.dateOfRegistration = vrc.dateOfRegistration,
        Common.rejectReason = rejectReason,
        Common.approved = vrc.approved,
        Common.verified = vrc.verified,
        Common.reviewRequired = vrc.reviewRequired,
        Common.reviewedAt = vrc.reviewedAt,
        Common.failedRules = vrc.failedRules,
        Common.permitExpiry = vrc.permitExpiry,
        Common.vehicleCategory = vrc.userPassedVehicleCategory,
        Common.createdAt = vrc.createdAt,
        Common.updatedAt = vrc.updatedAt,
        Common.recentFleetInfo = recentFleetInfo,
        Common.linkedDriverInfo = linkedDriverInfo,
        Common.linkedDrivers = Just linkedDrivers,
        Common.association =
          if isNothing mbDriverId && isNothing vrc.fleetOwnerId
            then Nothing
            else
              Just $
                Common.AssociationDetail
                  { Common.driverName = mbDriverName,
                    Common.driverMobileNumber = mbDriverMobile,
                    Common.driverId = mbDriverId,
                    Common.fleetOwnerId = vrc.fleetOwnerId,
                    Common.fleetOwnerName = mbFleetOwnerName,
                    Common.fleetOwnerMobileNumber = mbFleetOwnerMobile
                  }
      }

defaultAutoAssignConfig :: DFC.AutoAssignConfig
defaultAutoAssignConfig = DFC.AutoAssignConfig {defaultOn = False, allowDriverToToggle = True, disableDriverAreaAndDistancePreference = False}

getFleetConfigOwner :: ShortId DM.Merchant -> Context.City -> Text -> Maybe Text -> Flow (DM.Merchant, Id DMOC.MerchantOperatingCity, DP.Person)
getFleetConfigOwner merchantShortId opCity requestorId mbFleetOwnerId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let fleetOwnerId = fromMaybe requestorId mbFleetOwnerId
  FleetAccess.FleetOwnerInfo {fleetOwner} <- FleetAccess.checkRequestorAccessToFleet False (Just requestorId) fleetOwnerId
  unless (fleetOwner.merchantId == merchant.id && fleetOwner.merchantOperatingCityId == merchantOpCityId) $
    throwError (FleetOwnerNotFound fleetOwnerId)
  pure (merchant, merchantOpCityId, fleetOwner)

getDriverFleetConfig ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Flow Common.FleetDriverControlsConfigRes
getDriverFleetConfig merchantShortId opCity requestorId mbFleetOwnerId = do
  (_, _, fleetOwner) <- getFleetConfigOwner merchantShortId opCity requestorId mbFleetOwnerId
  mbFleetConfig <- QFC.findByPrimaryKey fleetOwner.id
  mbLockRow <- QDPL.findByLockerTypeAndLockerId DPL.Fleet fleetOwner.id.getId
  let autoAssign = fromMaybe defaultAutoAssignConfig (mbFleetConfig >>= (.autoAssign))
  pure $
    Common.FleetDriverControlsConfigRes
      { autoAssignDefaultOn = autoAssign.defaultOn,
        allowDriverToToggleAutoAssign = autoAssign.allowDriverToToggle,
        allowCancellationByDriver = maybe True (.allowCancellationByDriver) mbFleetConfig,
        ignoreDriverAreaAndDistancePreference = autoAssign.disableDriverAreaAndDistancePreference,
        fleetPoolingPriority = mbFleetConfig >>= (.fleetPoolingPriority),
        preferencePolicy = Just (DPLocks.fleetDriverPolicy mbLockRow)
      }

postDriverFleetConfigUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Common.UpdateFleetDriverControlsConfigReq ->
  Flow APISuccess
postDriverFleetConfigUpdate merchantShortId opCity requestorId mbFleetOwnerId req = do
  (merchant, merchantOpCityId, fleetOwner) <- getFleetConfigOwner merchantShortId opCity requestorId mbFleetOwnerId
  whenJust req.fleetPoolingPriority $ validatePoolingPrioritySpecialLocations merchantOpCityId
  whenJust req.preferencePolicy DPP.validatePreferencePolicy
  mbExisting <- QFC.findByPrimaryKey fleetOwner.id
  let current = fromMaybe defaultAutoAssignConfig (mbExisting >>= (.autoAssign))
      autoAssign =
        DFC.AutoAssignConfig
          { defaultOn = fromMaybe current.defaultOn req.autoAssignDefaultOn,
            allowDriverToToggle = fromMaybe current.allowDriverToToggle req.allowDriverToToggleAutoAssign,
            disableDriverAreaAndDistancePreference = fromMaybe current.disableDriverAreaAndDistancePreference req.ignoreDriverAreaAndDistancePreference
          }
      nonEmptyPriority (FleetPoolingPriority priorities) = if Map.null priorities then Nothing else Just (FleetPoolingPriority priorities)
      poolingPriority stored = maybe stored nonEmptyPriority req.fleetPoolingPriority
  case mbExisting of
    Just existing ->
      QFC.updateDriverControls
        (Just autoAssign)
        (fromMaybe existing.allowCancellationByDriver req.allowCancellationByDriver)
        (poolingPriority existing.fleetPoolingPriority)
        (existing.merchantId <|> Just merchant.id)
        (existing.merchantOperatingCityId <|> Just merchantOpCityId)
        fleetOwner.id
    Nothing -> do
      now <- getCurrentTime
      QFC.create
        DFC.FleetConfig
          { allowAutomaticRoundTripAssignment = False,
            allowEndingMidRoute = False,
            allowStartRideFromQR = False,
            blacklistCoinEvents = Nothing,
            directlyStartFirstTripAssignment = True,
            endRideDistanceThreshold = 100,
            fleetOwnerId = fleetOwner.id,
            rideEndApproval = False,
            unlinkDriverAndVehicleOnTripTermination = True,
            autoAssign = Just autoAssign,
            allowCancellationByDriver = fromMaybe True req.allowCancellationByDriver,
            fleetPoolingPriority = poolingPriority Nothing,
            merchantId = Just merchant.id,
            merchantOperatingCityId = Just merchantOpCityId,
            createdAt = now,
            updatedAt = now
          }
  invalidateConfigInMem LYT.FleetConfig
  -- The fleet's preference lock lives in driver_preference_lock (priority below any campaign's). Like the other fields
  -- here, a request without a policy keeps the stored one; a fleet clears its locks by sending an empty policy.
  whenJust req.preferencePolicy $ \policy ->
    DPP.saveDriverPrefLock merchant.id merchantOpCityId DPL.Fleet fleetOwner.id.getId fleetLockPriority (Just policy)
  pure Success
  where
    fleetLockPriority = 10

validatePoolingPrioritySpecialLocations :: Id DMOC.MerchantOperatingCity -> FleetPoolingPriority -> Flow ()
validatePoolingPrioritySpecialLocations merchantOpCityId priority = do
  let unsupportedKeys = map show $ filter (not . isSupportedPoolingPriorityArea) (Map.keys priority.getFleetPoolingPriority)
  unless (null unsupportedKeys) $
    throwError $ InvalidRequest $ "Unsupported fleetPoolingPriority keys " <> T.intercalate ", " unsupportedKeys <> ": expected \"Default\", \"Pickup_<specialLocationId>\" or \"Drop_<specialLocationId>\""
  let specialLocationIds = nub $ mapMaybe areaSpecialLocationId (Map.keys priority.getFleetPoolingPriority)
  unknownIds <- filterM (fmap (not . inCity) . QSpecialLocation.findById . Id) specialLocationIds
  unless (null unknownIds) $
    throwError $ InvalidRequest $ "fleetPoolingPriority names special locations not found in this city: " <> T.intercalate ", " unknownIds
  where
    areaSpecialLocationId area = SL.pickupSpecialZoneIdFromArea area <|> SL.dropSpecialZoneIdFromArea area
    inCity = maybe False (\loc -> ((.getId) <$> loc.merchantOperatingCityId) == Just merchantOpCityId.getId)

getFleetAutoAssignDriver :: ShortId DM.Merchant -> Context.City -> Text -> Id Common.Driver -> Maybe Text -> Flow (Id DMOC.MerchantOperatingCity, DP.Person, DP.Person, [DVST.VehicleServiceTier])
getFleetAutoAssignDriver merchantShortId opCity requestorId driverId mbFleetOwnerId = do
  (merchant, merchantOpCityId, fleetOwner) <- getFleetConfigOwner merchantShortId opCity requestorId mbFleetOwnerId
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (driver.merchantId == merchant.id && driver.merchantOperatingCityId == merchantOpCityId) $
    throwError (PersonDoesNotExist personId.getId)
  validateFleetDriverAssociation fleetOwner.id.getId personId
  cityTiers <- CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing
  pure (merchantOpCityId, fleetOwner, driver, cityTiers)

getDriverFleetDriverAutoAssign ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Id Common.Driver ->
  Maybe Text ->
  Flow Common.DriverAutoAssignStatusRes
getDriverFleetDriverAutoAssign merchantShortId opCity requestorId driverId mbFleetOwnerId = do
  (merchantOpCityId, fleetOwner, driver, cityTiers) <- getFleetAutoAssignDriver merchantShortId opCity requestorId driverId mbFleetOwnerId
  locked <- DPLocks.findWithPreferenceLocks driver.id >>= fromMaybeM (VehicleNotFound driver.id.getId)
  mbAutoAssign <- QFDAExtra.getFleetAutoAssignConfig fleetOwner.id.getId merchantOpCityId
  now <- getCurrentTime
  let tags = Yudhishthira.filterExpiredTags' now (fromMaybe [] locked.driverTag)
      eligibleTiers = FDS.vehicleAutoAcceptTiers cityTiers locked.records.vehicle
      enabledTiers = [tier | tier <- eligibleTiers, tier `elem` locked.selectedAutoAcceptTiers, show tier `elem` FDS.autoAssignedTiers tags]
  pure $
    Common.DriverAutoAssignStatusRes
      { enabled = not (null enabledTiers),
        enabledTiers,
        eligibleTiers,
        autoAcceptOnlyTiers = [tier.serviceTierType | tier <- cityTiers, tier.serviceTierType `elem` eligibleTiers, maybe False ((== DC.AutoAcceptOnly) . (.mode)) tier.autoAcceptanceConfig],
        hasAutoAssignTag = not (null (FDS.autoAssignedTiers tags)),
        allowDriverToToggle = maybe True (.allowDriverToToggle) mbAutoAssign
      }

postDriverFleetDriverAutoAssign ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Id Common.Driver ->
  Maybe Text ->
  Common.FleetDriverAutoAssignReq ->
  Flow APISuccess
postDriverFleetDriverAutoAssign merchantShortId opCity requestorId driverId mbFleetOwnerId req = do
  (_, _, validatedDriver, cityTiers) <- getFleetAutoAssignDriver merchantShortId opCity requestorId driverId mbFleetOwnerId
  let personId = validatedDriver.id
  Redis.withWaitAndLockRedisWithTimeout (SVST.selectedServiceTiersLockKey personId) 5 10 50000 $ do
    driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
    vehicle <- QVehicle.findById personId >>= fromMaybeM (VehicleNotFound personId.getId)
    let tiers = FDS.vehicleAutoAcceptTiers cityTiers vehicle
    if req.enable
      then do
        when (null tiers) $ throwError NoAutoAcceptTierForVehicle
        FDS.applyFleetSettings True cityTiers driver vehicle
      else FDS.removeAutoAssign tiers driver vehicle
  pure Success
