{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Management.Driver
  ( getDriverDocumentsInfo,
    getDriverLoginLimit,
    postDriverLoginLimitReset,
    getDriverAadhaarInfo,
    getDriverAadhaarInfobyMobileNumber,
    getDriverLoginOtp,
    getDriverList,
    getDriverActivity,
    postDriverDisable,
    postDriverPersonNumbers,
    postDriverPersonId,
    postDriverAcRestrictionUpdate,
    postDriverBlockWithReason,
    postDriverBlock,
    getDriverBlockReasonList,
    postDriverUnblock,
    getDriverLocation,
    deleteDriverPermanentlyDelete,
    postDriverUnlinkDL,
    postDriverUnlinkAadhaar,
    postDriverUpdatePhoneNumber,
    postDriverUpdateByPhoneNumber,
    postDriverUpdateName,
    postDriverDeleteRC,
    getDriverClearStuckOnRide,
    postDriverSendDummyNotification,
    postDriverChangeOperatingCity,
    getDriverGetOperatingCity,
    postDriverPauseOrResumeServiceCharges,
    postDriverUpdateRCInvalidStatus,
    postDriverUpdateVehicleVariant,
    postDriverBulkReviewRCVariant,
    postDriverUpdateDriverTag,
    postDriverUpdateSpecialLocWarrior,
    postDriverClearFee,
    getDriverPanAadharSelfieDetails,
    postDriverSyncDocAadharPan,
    postDriverUpdateVehicleManufacturing,
    postDriverRefundByPayout,
    getDriverSecurityDepositStatus,
    postDriverDriverDataDecryption,
    getDriverPanAadharSelfieDetailsList,
    postDriverBulkSubscriptionServiceUpdate,
    getDriverPlanDrivers,
    postDriverPlanMigrate,
    getDriverStats,
    checkDriverOperatorAssociation,
    checkFleetOperatorAssociation,
    checkFleetDriverAssociation,
    getDriverEarnings,
    getDriverFyEarnings,
    isAssociationBetweenTwoPerson,
    postDriverUpdateTagBulk,
    postDriverUpdateMerchant,
    postDriverTdsRateUpdate,
    postDriverVehicleAppendSelectedServiceTiers,
    postDriverVehicleRemoveSelectedServiceTiers,
    postDriverVehicleUpsertSelectedServiceTiers,
    postDriverUpdateRCInvalidStatusByRCNumber,
    postDriverBlockRC,
    getDriverLinkedRcDrivers,
    getDriverAirportPreference,
    postDriverAirportPreference,
    getDriverSearchRequestStats,
    getDriverIdentityInfo,
    getDriverCourtRecordReport,
    postDriverIdentityInfoUpdate,
    postDriverAssociationChange,
    postDriverBulkBlock,
    postDriverBulkAirportBlock,
    postDriverMembershipFeeCreate,
    postDriverGovtSchemeUpsert,
    castToCommon,
    castFromCommon,
  )
where

import qualified "this" API.Types.ProviderPlatform.Management.Driver as Common
import qualified API.Types.UI.StclMembership as MembershipAPI
import Control.Applicative ((<|>))
import qualified "lib-dashboard" Dashboard.Common
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Coerce
import Data.Csv
import Data.Either (lefts)
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet as HS
import Data.List (nub, partition, sortOn)
import Data.List.NonEmpty (nonEmpty)
import Data.List.Split (chunksOf)
import Data.Ord (Down (..))
import qualified Data.Text as T
import Data.Time hiding (getCurrentTime, secondsToNominalDiffTime)
import qualified Data.Vector as V
import qualified Domain.Action.Dashboard.Common as DCommon
import Domain.Action.Dashboard.Common.AddressDocumentType (castFromCommon, castToCommon)
import qualified Domain.Action.Dashboard.Driver.Notification as DDN
import qualified Domain.Action.Internal.DriverMode as DDriverMode
import qualified Domain.Action.UI.Driver as DDriver
import qualified Domain.Action.UI.DriverOnboarding.AadhaarVerification as AVD
import qualified Domain.Action.UI.DriverOnboarding.CourtRecordCheck as CourtRecordCheck
import qualified Domain.Action.UI.DriverOnboarding.Referral as DOR
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as DomainRC
import qualified Domain.Action.UI.Plan as DTPlan
import qualified Domain.Action.UI.Registration as DReg
import qualified Domain.Action.UI.StclMembership as DMembership
import qualified Domain.Types.AadhaarCard as Fields
import qualified Domain.Types.Common as DI
import qualified Domain.Types.DocumentVerificationConfig as DomainDVC
import qualified Domain.Types.DriverBlockReason as DBR
import qualified Domain.Types.DriverBlockTransactions as DTDBT
import Domain.Types.DriverFee as DDF
import qualified Domain.Types.DriverFyEarnings as Fields
import qualified Domain.Types.DriverGovtScheme as DGS
import qualified Domain.Types.DriverIdentityInfo as Fields
import qualified Domain.Types.DriverInformation as DrInfo
import Domain.Types.DriverLicense
import qualified Domain.Types.DriverLocation as Fields
import qualified Domain.Types.DriverPanCard as Fields
import qualified Domain.Types.DriverPlan as DDPlan
import Domain.Types.DriverRCAssociation
import qualified Domain.Types.FleetDriverAssociation as FDA
import qualified Domain.Types.FleetOwnerInformation as DFOI
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.HyperVergeSdkLogs as DomainHVSdkLogs
import qualified Domain.Types.IdfyVerification as IV
import qualified Domain.Types.Image as DImage
import Domain.Types.Lockable (ownValue)
import qualified Domain.Types.Merchant as DM
import Domain.Types.MerchantMessage (MediaChannel (..), MessageKey (..))
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Domain.Types.Plan
import qualified Domain.Types.RegistrationToken as Fields
import qualified Domain.Types.Ride as SRide
import Domain.Types.TranslationKey (textAsReceived, translatedTextWithFallback)
import Domain.Types.TranslationKeys (TranslationKey (..))
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as DVeh
import qualified Domain.Types.Vehicle as DVehicle (Vehicle (..))
import qualified Domain.Types.VehicleCategory as DVC
import Domain.Types.VehicleRegistrationCertificate
import qualified Domain.Types.VehicleServiceTier as Fields
import qualified Domain.Types.VehicleVariant as DV
import Environment
import Kernel.Beam.Functions as B
import Kernel.External.Encryption
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.Payment.Interface.Types as PaymentTypes
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import qualified Kernel.Types.SlidingWindowCounters as SWT
import Kernel.Utils.Common
import Kernel.Utils.Validation (runRequestValidation)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Queries.SpecialLocation as Fields
import Lib.Scheduler.JobStorageType.SchedulerType as JC
import qualified Lib.Yudhishthira.Flow.Dashboard as Yudhishthira
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified Lib.Yudhishthira.Types.NammaTagV2 as Fields
import qualified LoginLimit.Counters as LoginLimit
import SharedLogic.Allocator
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.DeleteDriver as DeleteDriver
import SharedLogic.DriverFleetOperatorAssociation (checkDriverOperatorAssociation, checkFleetDriverAssociation, checkFleetOperatorAssociation, isAssociationBetweenTwoPerson)
import qualified SharedLogic.DriverFleetOperatorAssociation as SA
import qualified SharedLogic.DriverFyEarnings as SDFE
import qualified SharedLogic.DriverGovtScheme as SGovtScheme
import qualified SharedLogic.DriverIdentityInfo as DIInfo
import SharedLogic.DriverOnboarding
import qualified SharedLogic.DriverOnboarding as SDO
import SharedLogic.DriverOnboarding.DocumentProtection (dropImagesProcessingAccess)
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Flow as SFlags
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import SharedLogic.DriverOnboarding.Status (ResponseStatus (..))
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import SharedLogic.DriverOnboardingDocumentVersion (saveRCVersionMetadata)
import qualified SharedLogic.DriverPreferenceLocks as DPLocks
import qualified SharedLogic.EventTracking as SEVT
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified SharedLogic.Finance.TdsRate as STds
import SharedLogic.Merchant (findMerchantByShortId)
import SharedLogic.Ride
import SharedLogic.VehicleServiceTier
import Storage.Beam.SystemConfigs ()
import Storage.Beam.Yudhishthira ()
import Storage.CachedQueries.DriverBlockReason as DBR
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.PlanExtra as CQP
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import qualified Storage.Clickhouse.DriverPlan as CHDriverPlan
import qualified Storage.Clickhouse.SearchRequestForDriver as CHSearchRequestForDriver
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.AadhaarCard as QAadhaarCard
import qualified Storage.Queries.AadhaarCardExtra as QAadhaarCardExtra
import qualified Storage.Queries.DailyStats as QDailyStats
import qualified Storage.Queries.DriverBlockTransactions as QDBT
import qualified Storage.Queries.DriverGovtScheme as QDriverGovtScheme
import qualified Storage.Queries.DriverIdentityInfo as QDII
import qualified Storage.Queries.DriverInformation as QDriverInfo
import qualified Storage.Queries.DriverInformationExtra as QDIE
import qualified Storage.Queries.DriverLicense as QDriverLicense
import qualified Storage.Queries.DriverPanCard as QPanCard
import qualified Storage.Queries.DriverPlan as QDP
import qualified Storage.Queries.DriverProfileQuestions as QDriverProfileQuestions
import qualified Storage.Queries.DriverRCAssociation as QDriverRCAssociation
import qualified Storage.Queries.DriverRCAssociationExtra as QDRCA
import qualified Storage.Queries.DriverReferral as QDriverReferral
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.HyperVergeSdkLogs as QHyperVergeSdkLogs
import qualified Storage.Queries.HyperVergeVerification as QHyperVergeVerification
import qualified Storage.Queries.IdfyVerification as QIdfyVerification
import qualified Storage.Queries.Image as QImage
import qualified Storage.Queries.OnboardingList.DriverList as QDriverList
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Plan as QPlan
import Storage.Queries.RegistrationToken as QReg
import qualified Storage.Queries.RegistrationToken as QR
import Storage.Queries.Ride as QRide
import qualified Storage.Queries.Status as QDocStatus
import qualified Storage.Queries.Transformers.DriverInformation as TDI
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleRegistrationCertificate as RCQuery
import qualified Storage.Queries.VehicleRegistrationCertificateExtra as RCQueryExtra
import qualified Tools.Auth as Auth
import qualified Tools.Auth.DashboardUser as DashboardUser
import Tools.Error
import qualified Tools.Fields as Fields

getDriverDocumentsInfo :: ShortId DM.Merchant -> Context.City -> Flow Common.DriverDocumentsInfoRes
getDriverDocumentsInfo merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  now <- getCurrentTime
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
  let onboardingTryLimit = transporterConfig.onboardingTryLimit
  drivers <- B.runInReplica $ QDocStatus.fetchDriverDocsInfo merchant merchantOpCity Nothing
  pure $ foldl' (func onboardingTryLimit now) Common.emptyInfo drivers
  where
    oneMonth :: NominalDiffTime
    oneMonth = 60 * 60 * 24 * 30
    func :: Int -> UTCTime -> Common.DriverDocumentsInfoRes -> QDocStatus.DriverDocsInfo -> Common.DriverDocumentsInfoRes
    func onboardingTryLimit now acc fd = do
      let mbLic = fd.license
          mbRegCert = fd.assocReg
          mbLicReq = fd.licenseVerificationReq
          mbVehRegReq = fd.regVerificationReq

          dlStatus = getLicenseStatus onboardingTryLimit fd.numLicenseImages mbLic mbLicReq
          rcStatus = getRegCertStatus onboardingTryLimit fd.numVehRegImages mbRegCert mbVehRegReq

          mbDlExpiration = (.licenseExpiry) <$> mbLic
          mbRcExpiration = getRcExpiration . snd <$> mbRegCert
          dlExpiresInMonth = expiresInMonth mbDlExpiration
          rcExpiresInMonth = expiresInMonth mbRcExpiration
          expiresInMonth mbExp = fromMaybe False $
            flip fmap mbExp $
              \exp_ -> let dif = diffUTCTime exp_ now in dif < oneMonth && dif > 0

      acc{Common.registered = acc.registered + 1,
          Common.verified = incrIf fd.driverInfo.verified acc.verified,
          Common.enabled = incrIf fd.driverInfo.enabled acc.enabled,
          Common.blocked = incrIf (not fd.driverInfo.blocked) acc.blocked,
          Common.validDocuments = incrDocs (dlStatus == VALID) (rcStatus == VALID) acc.validDocuments,
          Common.subscribed = incrIf fd.driverInfo.subscribed acc.subscribed,
          Common.invalidDocuments = incrDocs (dlStatus == INVALID) (rcStatus == INVALID) acc.invalidDocuments,
          Common.verificationPending = incrDocs (dlStatus == PENDING) (rcStatus == PENDING) acc.verificationPending,
          Common.verificationFailed = incrDocs (dlStatus == FAILED) (rcStatus == FAILED) acc.verificationFailed,
          Common.verificationLimitExceeded = incrDocs (dlStatus == LIMIT_EXCEED) (rcStatus == LIMIT_EXCEED) acc.verificationLimitExceeded,
          Common.docsExpiringInMonth = incrDocs dlExpiresInMonth rcExpiresInMonth acc.docsExpiringInMonth
         }

incrIf :: Num a => Bool -> a -> a
incrIf b = if b then (+ 1) else identity

incrDocs :: Bool -> Bool -> Common.DocumentsByStateInfo -> Common.DocumentsByStateInfo
incrDocs lic vehReg old =
  old{Common.driverLicense = incrIf lic old.driverLicense,
      Common.vehicleRegistrationCertificate = incrIf vehReg old.vehicleRegistrationCertificate
     }

getRcExpiration :: VehicleRegistrationCertificate -> UTCTime
getRcExpiration = (.fitnessExpiry)

getLicenseStatus :: Int -> Int -> Maybe DriverLicense -> Maybe IV.IdfyVerification -> SStatus.ResponseStatus
getLicenseStatus onboardingTryLimit currentTries mbLicense mbLicReq =
  case mbLicense of
    Just driverLicense -> SStatus.mapStatus driverLicense.verificationStatus
    Nothing -> verificationState onboardingTryLimit currentTries mbLicReq

getRegCertStatus :: Int -> Int -> Maybe (DriverRCAssociation, VehicleRegistrationCertificate) -> Maybe IV.IdfyVerification -> SStatus.ResponseStatus
getRegCertStatus onboardingTryLimit currentTries mbRegCert mbVehRegReq =
  case mbRegCert of
    Just (_assoc, vehicleRC) -> SStatus.mapStatus vehicleRC.verificationStatus
    Nothing -> verificationState onboardingTryLimit currentTries mbVehRegReq

verificationState :: Int -> Int -> Maybe IV.IdfyVerification -> SStatus.ResponseStatus
verificationState onboardingTryLimit imagesNum verificationReq =
  case verificationReq of
    Just req -> do
      if req.status == "pending"
        then PENDING
        else FAILED
    Nothing -> do
      if imagesNum > onboardingTryLimit
        then LIMIT_EXCEED
        else NO_DOC_AVAILABLE

---------------------------------------------------------------------
getDriverAadhaarInfo :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow Common.DriverAadhaarInfoRes
getDriverAadhaarInfo merchantShortId opCity driverId = do
  merchant <- findMerchantByShortId merchantShortId
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && driver.merchantOperatingCityId == merchantOpCity.id) $ throwError (PersonDoesNotExist personId.getId)
  driverInf <- QDriverInfo.findById (cast driverId) >>= fromMaybeM DriverInfoNotFound
  unless (driverInf.aadhaarVerified) $ throwError $ InvalidRequest "Person aadhaar verification is pending"
  res <- QAadhaarCard.findByPrimaryKey personId
  case res of
    Just aadhaarData -> do
      pure
        Common.DriverAadhaarInfoRes
          { driverName = fromMaybe "Data Not available" aadhaarData.nameOnCard,
            driverGender = fromMaybe "Data Not available" aadhaarData.driverGender,
            driverDob = fromMaybe "Data Not available" aadhaarData.dateOfBirth,
            driverImage = aadhaarData.driverImage
          }
    Nothing -> throwError $ InvalidRequest "no aadhaar data is found"

---------------------------------------------------------------------
getDriverAadhaarInfobyMobileNumber :: ShortId DM.Merchant -> Context.City -> Text -> Flow Common.DriverAadhaarInfoByPhoneReq
getDriverAadhaarInfobyMobileNumber merchantShortId _ phoneNumber = do
  merchant <- findMerchantByShortId merchantShortId
  mobileNumberHash <- getDbHash phoneNumber
  driver <- QPerson.findByMobileNumberAndMerchantAndRole "+91" mobileNumberHash merchant.id DP.DRIVER >>= fromMaybeM (InvalidRequest "Person not found")
  res <- QAadhaarCard.findByPrimaryKey driver.id
  case res of
    Just aadhaarData -> do
      pure
        Common.DriverAadhaarInfoRes
          { driverName = fromMaybe "Data Not Available" aadhaarData.nameOnCard,
            driverGender = fromMaybe "Data Not Available" aadhaarData.driverGender,
            driverDob = fromMaybe "Data Not Available" aadhaarData.dateOfBirth,
            driverImage = aadhaarData.driverImage
          }
    Nothing -> throwError $ InvalidRequest "no aadhaar data is found"

---------------------------------------------------------------------
getDriverLoginOtp :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Maybe Text -> Maybe Text -> Flow Common.DriverLoginOtpRes
getDriverLoginOtp merchantShortId _ mbMobileNumber mbCountryCode mbDriverId = do
  merchant <- findMerchantByShortId merchantShortId
  driver <- case mbDriverId of
    Just driverId -> do
      person <- QPerson.findById (Id driverId) >>= fromMaybeM (PersonDoesNotExist driverId)
      unless (person.merchantId == merchant.id && person.role == DP.DRIVER) $ throwError (PersonDoesNotExist driverId)
      pure person
    Nothing -> do
      mobileNumber <- fromMaybeM (InvalidRequest "Provide driverId or mobileNumber") mbMobileNumber
      let countryCode = fromMaybe "+91" mbCountryCode
      mobileNumberHash <- getDbHash mobileNumber
      QPerson.findByMobileNumberAndMerchantAndRole countryCode mobileNumberHash merchant.id DP.DRIVER >>= fromMaybeM (InvalidRequest "Driver not found")
  tokens <- QR.findUnverifiedOtpByPersonId driver.id.getId
  now <- getCurrentTime
  let notExpired t = addUTCTime (fromIntegral (t.authExpiry * 60)) t.updatedAt > now
      mbToken = listToMaybe . sortOn (Down . (.updatedAt)) $ filter notExpired tokens
  token <- fromMaybeM (InvalidRequest "No active login OTP for this driver") mbToken
  pure
    Common.DriverLoginOtpRes
      { driverId = cast driver.id,
        otp = token.authValueHash,
        attemptsLeft = token.attempts,
        generatedAt = token.updatedAt,
        authExpiryMinutes = token.authExpiry
      }

---------------------------------------------------------------------
castCommonOnboardingAsToDomain :: Common.OnboardingAs -> DrInfo.OnboardingAs
castCommonOnboardingAsToDomain Common.FLEET_DRIVER = DrInfo.FLEET_DRIVER
castCommonOnboardingAsToDomain Common.INDIVIDUAL = DrInfo.INDIVIDUAL

approvalStatusToFilter :: Common.ApprovalStatusFilter -> Maybe Bool
approvalStatusToFilter Common.ApprovedOnly = Just True
approvalStatusToFilter Common.RejectedOnly = Just False
approvalStatusToFilter Common.PendingOnly = Nothing

getDriverList :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Maybe Bool -> Maybe Bool -> Maybe Bool -> Maybe Bool -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Common.ApprovalStatusFilter -> Maybe Common.OnboardingAs -> Maybe Text -> Maybe UTCTime -> Maybe UTCTime -> Maybe Bool -> Maybe Bool -> Flow Common.DriverListRes
getDriverList merchantShortId opCity mbLimit mbOffset mbVerified mbEnabled mbBlocked mbSubscribed mbSearchPhone mbVehicleNumberSearchString mbNameSearchString mbEmailSearchString mbApprovalStatus mbOnboardingAs mbFleetOwnerId mbFrom mbTo mbFleetSeeker mbConsentPending = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  let limit = min maxLimit . fromMaybe defaultLimit $ mbLimit
      offset = fromMaybe 0 mbOffset
  mbSearchPhoneDBHash <- getDbHash `traverse` mbSearchPhone
  let mbOnboardingAsDom = castCommonOnboardingAsToDomain <$> mbOnboardingAs
      mbApprovalFilter = approvalStatusToFilter <$> mbApprovalStatus
      driverListFilters =
        QDriverList.emptyDriverListFilters
          { QDriverList.dlfVerified = mbVerified,
            QDriverList.dlfEnabled = mbEnabled,
            QDriverList.dlfBlocked = mbBlocked,
            QDriverList.dlfSubscribed = mbSubscribed,
            QDriverList.dlfPhoneHash = mbSearchPhoneDBHash,
            QDriverList.dlfVehicleNumber = mbVehicleNumberSearchString,
            QDriverList.dlfNameSearch = mbNameSearchString,
            QDriverList.dlfEmailSearch = mbEmailSearchString,
            QDriverList.dlfApproval = mbApprovalFilter,
            QDriverList.dlfOnboardingAs = mbOnboardingAsDom,
            QDriverList.dlfFleetOwnerId = mbFleetOwnerId,
            QDriverList.dlfFleetSeeker = mbFleetSeeker,
            QDriverList.dlfConsentPending = mbConsentPending,
            QDriverList.dlfFrom = mbFrom,
            QDriverList.dlfTo = mbTo
          }
  driversWithInfo <- B.runInReplica $ QDriverList.findDrivers merchant merchantOpCity limit offset driverListFilters
  now <- getCurrentTime
  let pageDriverIds = map (\(person, _, _) -> person.id) driversWithInfo
  fleetAssocs <- B.runInReplica $ QFDA.findActiveOrMostRecentByDriverIds pageDriverIds
  activeRcAssocs <- B.runInReplica $ QDRCA.findAllActiveByDriverIds pageDriverIds
  linkedRcAssocs <- B.runInReplica $ QDRCA.findAllLinkedByDriverIds pageDriverIds
  linkedRcs <- B.runInReplica $ RCQueryExtra.findAllById (nub $ map (.rcId) linkedRcAssocs)
  let fleetAssocByDriver = HM.fromList $ map (\fda -> (fda.driverId, fda)) fleetAssocs
      driversWithActiveRc = HS.fromList $ map (.driverId) activeRcAssocs
      rcById = HM.fromList $ map (\rc -> (rc.id, rc)) linkedRcs
      linkedAssocsByDriver = HM.fromListWith (<>) $ map (\dra -> (dra.driverId, [dra])) linkedRcAssocs
      fleetOwnerIds = nub $ map (.fleetOwnerId) fleetAssocs
  fleetOwners <- B.runInReplica $ QPerson.findAllByPersonIds fleetOwnerIds
  fleetOwnerInfos <- B.runInReplica $ QFOI.findAllByPrimaryKeys (Id <$> nub (fleetOwnerIds <> mapMaybe (.fleetOwnerId) linkedRcs))
  let fleetOwnerById = HM.fromList $ map (\p -> (p.id.getId, p)) fleetOwners
      fleetOwnerInfoById = HM.fromList $ map (\foi -> (foi.fleetOwnerPersonId.getId, foi)) fleetOwnerInfos
  items <- mapM (buildDriverListItem fleetAssocByDriver driversWithActiveRc linkedAssocsByDriver rcById fleetOwnerById fleetOwnerInfoById now) driversWithInfo
  let count = length items
  let summary = Common.Summary {totalCount = 10000, count}
  pure Common.DriverListRes {totalItems = count, summary, drivers = items}
  where
    maxLimit = 20
    defaultLimit = 10

buildDriverListItem ::
  (EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  HM.HashMap (Id DP.Person) FDA.FleetDriverAssociation ->
  HS.HashSet (Id DP.Person) ->
  HM.HashMap (Id DP.Person) [DriverRCAssociation] ->
  HM.HashMap (Id VehicleRegistrationCertificate) VehicleRegistrationCertificate ->
  HM.HashMap Text DP.Person ->
  HM.HashMap Text DFOI.FleetOwnerInformation ->
  UTCTime ->
  (DP.Person, DrInfo.DriverInformation, Maybe DVeh.Vehicle) ->
  m Common.DriverListItem
buildDriverListItem fleetAssocByDriver driversWithActiveRc linkedAssocsByDriver rcById fleetOwnerById fleetOwnerInfoById now (person, driverInformation, mbVehicle) = do
  phoneNo <- mapM decrypt person.mobileNumber
  let mbFda = HM.lookup person.id fleetAssocByDriver
  mbLockedFda <- DPLocks.lockCashRide driverInformation mbFda
  -- A driver with no fleet has their cash ride locked on their own flag: by their city.
  cashRideFlag <- DPLocks.lockCashRideFlag driverInformation person.merchantOperatingCityId (ownValue driverInformation.enableCashRide)
  let mbActiveFda = mfilter (QFDA.isActiveFleetAssociation now) mbFda
      mbFleetOwnerCashRide = mbFda >>= \fda -> HM.lookup fda.fleetOwnerId fleetOwnerInfoById >>= (.enableCashRide)
      mbOnboardingFda
        | driverInformation.onboardingAs == Just DrInfo.INDIVIDUAL = Nothing
        | otherwise = mbActiveFda <|> (guard (driverInformation.onboardingAs == Just DrInfo.FLEET_DRIVER) *> mfilter (maybe False (> now) . (.associatedTill)) mbFda)
      mbFleetType = mbOnboardingFda >>= \fda -> (.fleetType) <$> HM.lookup fda.fleetOwnerId fleetOwnerInfoById
  linkedVehicleInfo <- mapM (mkLinkedVehicleInfo rcById fleetOwnerInfoById (fromMaybe DFO.individualBaseOnboardingType driverInformation.onboardingType)) (HM.lookupDefault [] person.id linkedAssocsByDriver)
  mbRecentFleetInfo <- case mbFda of
    Nothing -> pure Nothing
    Just fda -> case HM.lookup fda.fleetOwnerId fleetOwnerById of
      Nothing -> pure Nothing
      Just fleetOwner -> do
        let mbFoi = HM.lookup fda.fleetOwnerId fleetOwnerInfoById
            mbContactMobile = mbFoi >>= (.contactMobileNumber)
        -- The fleet is reached on its own contact (see SharedLogic.FleetContact); the owner's own phone is the fallback.
        -- The fleet rows are already in hand here, so this does not ask for them again for every driver.
        fleetOwnerMobile <- case mbContactMobile of
          Just contactMobile -> Just <$> decrypt contactMobile
          Nothing -> mapM decrypt fleetOwner.mobileNumber
        let fleetOwnerMobileCountryCode = case (mbContactMobile, mbFoi >>= (.contactMobileCountryCode)) of
              (Just _, Just contactCountryCode) -> Just contactCountryCode
              _ -> fleetOwner.mobileCountryCode
        pure $
          Just
            Common.DriverAssociationInfo
              { personId = cast @DP.Person @Common.Person fleetOwner.id,
                name = Just $ fleetOwner.firstName <> maybe "" (" " <>) fleetOwner.lastName,
                mobileCountryCode = fleetOwnerMobileCountryCode,
                mobileNumber = fleetOwnerMobile,
                fleetName = mbFoi >>= (.fleetName),
                verified = (.verified) <$> mbFoi,
                enabled = (.enabled) <$> mbFoi,
                isActive = fda.isActive,
                isAssociated = maybe False (> now) fda.associatedTill,
                associatedTill = fda.associatedTill,
                requestReason = fda.requestReason,
                responseReason = fda.responseReason,
                requestedBy = Just (DCommon.castRequestedBy (QFDA.fleetLinkRequestedBy fda)),
                consentGiven = QFDA.fleetConsentGiven fda
              }
  pure $
    Common.DriverListItem
      { driverId = cast @DP.Person @Common.Driver person.id,
        firstName = person.firstName,
        middleName = person.middleName,
        lastName = person.lastName,
        vehicleNo = mbVehicle <&> (.registrationNo),
        phoneNo,
        mobileCountryCode = person.mobileCountryCode,
        enabled = driverInformation.enabled,
        blocked = driverInformation.blocked,
        verified = driverInformation.verified,
        subscribed = driverInformation.subscribed,
        onRide = driverInformation.onRide,
        active = driverInformation.active,
        onboardingDate = driverInformation.lastEnabledOn,
        createdAt = person.createdAt,
        updatedAt = person.updatedAt,
        docsVerificationStatusUpdatedAt = fromMaybe driverInformation.createdAt driverInformation.docsVerificationStatusUpdatedAt,
        approved = driverInformation.approved,
        onboardingAs = castOnboardingAs <$> driverInformation.onboardingAs,
        onboardingType = Just (show (QFDA.driverOnboardingType driverInformation mbFleetType)),
        companyOwnership = DCommon.castDriverCompanyOwnership <$> QFDA.companyOwnershipWith driverInformation mbActiveFda (mbActiveFda >>= \fda -> HM.lookup fda.fleetOwnerId fleetOwnerInfoById),
        recentFleetInfo = mbRecentFleetInfo,
        hasActiveRc = HS.member person.id driversWithActiveRc,
        disabledReasonFlag = castDisabledReasonFlag <$> driverInformation.disabledReasonFlag,
        enableCashRide = Just $ QFDA.effectiveEnableCashRide now cashRideFlag mbLockedFda mbFleetOwnerCashRide,
        linkedVehicleInfo
      }
  where
    castOnboardingAs DrInfo.FLEET_DRIVER = Common.FLEET_DRIVER
    castOnboardingAs DrInfo.INDIVIDUAL = Common.INDIVIDUAL
    castDisabledReasonFlag DrInfo.FleetDisabled = Common.FleetDisabled
    castDisabledReasonFlag DrInfo.AdminDisabled = Common.AdminDisabled
    castDisabledReasonFlag DrInfo.DriverDisabled = Common.DriverDisabled

mkLinkedVehicleInfo :: EncFlow m r => HM.HashMap (Id VehicleRegistrationCertificate) VehicleRegistrationCertificate -> HM.HashMap Text DFOI.FleetOwnerInformation -> DFO.OnboardingType -> DriverRCAssociation -> m Common.LinkedVehicleInfo
mkLinkedVehicleInfo rcById fleetOwnerInfoById driverOwnOnboardingType dra = do
  let mbRc = HM.lookup dra.rcId rcById
      rcOnboardingType = maybe driverOwnOnboardingType (\fleetOwnerId -> DFO.FleetOnboarding $ maybe DFO.AnyFleet (DFO.Fleet . (.fleetType)) (HM.lookup fleetOwnerId fleetOwnerInfoById)) (mbRc >>= (.fleetOwnerId))
      (vehicleOwnership, vehicleType) = SDO.onboardingVehicleDims rcOnboardingType
  vehicleNumber <- maybe (pure Nothing) (fmap Just . decrypt . (.certificateNumber)) mbRc
  pure
    Common.LinkedVehicleInfo
      { rcId = dra.rcId.getId,
        vehicleNumber,
        vehicleMake = mbRc >>= (.vehicleManufacturer),
        vehicleModel = mbRc >>= (.vehicleModel),
        vehicleColor = mbRc >>= (.vehicleColor),
        vehicleClass = mbRc >>= (.vehicleClass),
        verified = mbRc >>= (.verified),
        approved = mbRc >>= (.approved),
        isActive = dra.isRcActive,
        associatedTill = dra.associatedTill,
        vehicleOwnership,
        vehicleType = DCommon.castDriverVehicleType <$> vehicleType
      }

---------------------------------------------------------------------
getDriverActivity :: ShortId DM.Merchant -> Context.City -> Flow Common.DriverActivityRes
getDriverActivity _merchantShortId _ = do
  return $ Common.mkDriverActivityRes (0, 0) -- TODO: Remove this API usage from UI

---------------------------------------------------------------------
postDriverDisable :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow APISuccess
postDriverDisable merchantShortId opCity reqDriverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <-
    QPerson.findById personId
      >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  driverPerson <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  tcForDisable <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = driverPerson.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound driverPerson.merchantOperatingCityId.getId)
  let isFleetOwnerPerson = SDO.isFleetRole driverPerson.role
      disableTarget = if isFleetOwnerPerson then SGuard.TargetFleetOwner personId else SGuard.TargetDriver personId
      disabledReason = if isFleetOwnerPerson then DrInfo.AdminDisabled else DrInfo.DriverDisabled
  SGuard.withOnboardingAction tcForDisable SGuard.None SGuard.Disable disableTarget $
    SFlags.markEnableDisableReasonFlags (tcForDisable.unifiedOnboardingFlagsRecompute == Just True) driverPerson (SFlags.AdminDisable disabledReason)
  logTagInfo "dashboard -> disableDriver : " (show personId)
  pure Success

---------------------------------------------------------------------
postDriverAcRestrictionUpdate :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdateACUsageRestrictionReq -> Flow APISuccess
postDriverAcRestrictionUpdate merchantShortId opCity reqDriverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <-
    QPerson.findById personId
      >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  cityVehicleServiceTiers <- CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing
  checkAndUpdateAirConditioned True req.isWorking personId merchantOpCityId cityVehicleServiceTiers req.downgradeReason True
  logTagInfo "dashboard -> updateACUsageRestriction : " (show personId)
  pure Success

---------------------------------------------------------------------
postDriverBlockWithReason :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Text -> Maybe Bool -> Common.BlockDriverWithReasonReq -> Flow APISuccess
postDriverBlockWithReason merchantShortId opCity reqDriverId dashboardUserName mbBlockRC req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  blockDriverWithReason merchant merchantOpCityId reqDriverId dashboardUserName (mbBlockRC == Just True) req
  pure Success

maxBulkBlockDriverIds :: Int
maxBulkBlockDriverIds = 500

postDriverBulkBlock :: ShortId DM.Merchant -> Context.City -> Maybe Bool -> Text -> Text -> Common.BulkBlockReq -> Flow Common.BulkBlockRes
postDriverBulkBlock merchantShortId opCity mbBlockRC _requestorId dashboardUserName req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  when (null req.driverIds) $ throwError (InvalidRequest "driverIds cannot be empty")
  when (length req.driverIds > maxBulkBlockDriverIds) $ throwError (InvalidRequest $ "driver ids limit exceeded, max allowed: " <> show maxBulkBlockDriverIds)
  let blockReq =
        Common.BlockDriverWithReasonReq
          { reasonCode = req.reasonCode,
            blockReason = req.blockReason,
            blockTimeInHours = req.blockTimeInHours
          }
  results <- forM req.driverIds $ \reqDriverId -> do
    res <- withTryCatch "bulkBlockDriver" (blockDriverWithReason merchant merchantOpCityId reqDriverId dashboardUserName (mbBlockRC == Just True) blockReq)
    case res of
      Left err -> do
        logInfo $ "bulkBlock: failed for driver " <> reqDriverId.getId <> ": " <> T.pack (show err)
        pure $ Left Common.BulkBlockFailedItem {driverId = reqDriverId, errorMessage = T.pack (show err)}
      Right _ -> pure $ Right ()
  let failedItems = [failedItem | Left failedItem <- results]
  pure $
    Common.BulkBlockRes
      { success = length results - length failedItems,
        failed = length failedItems,
        failedItems = failedItems
      }

blockDriverWithReason :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id Common.Driver -> Text -> Bool -> Common.BlockDriverWithReasonReq -> Flow ()
blockDriverWithReason merchant merchantOpCityId reqDriverId dashboardUserName shouldBlockRC req = do
  let driverId = cast @Common.Driver @DP.Driver reqDriverId
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <-
    B.runInReplica (QPerson.findById personId)
      >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- merchant access checking
  let merchantId = driver.merchantId
  unless (merchant.id == merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  let isFleetOwner = SDO.isFleetRole driver.role
  alreadyBlocked <-
    if isFleetOwner
      then (.blocked) <$> (QFOI.findByPrimaryKey personId >>= fromMaybeM (PersonDoesNotExist personId.getId))
      else (.blocked) <$> (QDriverInfo.findById driverId >>= fromMaybeM DriverInfoNotFound)
  when alreadyBlocked $ throwError DriverAccountAlreadyBlocked
  tcForBlock <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let blockTarget = if isFleetOwner then SGuard.TargetFleetOwner personId else SGuard.TargetDriver personId
  SGuard.withOnboardingAction tcForBlock SGuard.None SGuard.Block blockTarget $ do
    blockResult <-
      SFlags.markBlockFlags personId $
        SFlags.Block
          SFlags.BlockPayload
            { SFlags.bpReason = req.blockReason,
              SFlags.bpExpiryHours = req.blockTimeInHours,
              SFlags.bpDashboardUserName = dashboardUserName,
              SFlags.bpMerchantId = merchantId,
              SFlags.bpReasonCode = req.reasonCode,
              SFlags.bpMerchantOperatingCityId = driver.merchantOperatingCityId,
              SFlags.bpBlockedBy = DTDBT.Dashboard,
              SFlags.bpActive = Nothing,
              SFlags.bpMode = Nothing,
              SFlags.bpFlag = ByDashboard
            }
    -- Unblock job only for an applied timed block, at its end time. A dropped block (already
    -- blocked at least as long; the check above makes this rare) schedules nothing.
    case blockResult of
      QDriverInfo.Applied (Just endTime) -> do
        now <- getCurrentTime
        JC.createJobIn @_ @'UnblockDriver (Just merchantId) (Just merchantOpCityId) (diffUTCTime endTime now) $
          UnblockDriverRequestJobData
            { driverId = driverId
            }
      _ -> return ()
  when (shouldBlockRC && not isFleetOwner) $ setDriverRCsBlockedStatus tcForBlock personId True
  when isFleetOwner $ DashboardUser.revokeDashboardSessions (Id personId.getId)
  logTagInfo "dashboard -> blockDriver : " (show personId)

---------------------------------------------------------------------
--TODO : To Be Deprecated

postDriverBlock :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow APISuccess
postDriverBlock merchantShortId opCity reqDriverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let driverId = cast @Common.Driver @DP.Driver reqDriverId
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- merchant access checking
  let merchantId = driver.merchantId
  unless (merchant.id == merchantId && driver.merchantOperatingCityId == merchantOpCityId) $ throwError (PersonDoesNotExist personId.getId)
  let isFleetOwner = SDO.isFleetRole driver.role
  alreadyBlocked <-
    if isFleetOwner
      then (.blocked) <$> (QFOI.findByPrimaryKey personId >>= fromMaybeM (PersonDoesNotExist personId.getId))
      else (.blocked) <$> (QDriverInfo.findById driverId >>= fromMaybeM DriverInfoNotFound)
  tcForSimpleBlock <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let blockTarget = if isFleetOwner then SGuard.TargetFleetOwner personId else SGuard.TargetDriver personId
  SGuard.withOnboardingAction tcForSimpleBlock SGuard.None SGuard.Block blockTarget $
    unless alreadyBlocked $
      void $
        SFlags.markBlockFlags personId $
          SFlags.SimpleBlock
            SFlags.SimplePayload
              { SFlags.spModifier = Nothing,
                SFlags.spMerchantId = merchantId,
                SFlags.spMerchantOperatingCityId = driver.merchantOperatingCityId,
                SFlags.spBlockedBy = DTDBT.Dashboard
              }
  logTagInfo "dashboard -> blockDriver : " (show personId)
  pure Success

---------------------------------------------------------------------
getDriverBlockReasonList :: ShortId DM.Merchant -> Context.City -> Flow [Common.BlockReason]
getDriverBlockReasonList _ _ = do
  DBR.findAll >>= mapM convertToCommon

-- | Block reasons are ops-configured rows: their text is looked up by the row's reasonCode
--   as an untyped key ('Untyped_Key'), with the stored text as the fallback.
convertToCommon :: DBR.DriverBlockReason -> Flow Common.BlockReason
convertToCommon res = do
  blockReason <- traverse (\fallback -> translatedTextWithFallback fallback <$> CQTranslations.findTextByKey Nothing ENGLISH (Untyped_Key res.reasonCode.getId)) res.blockReason
  pure
    Common.BlockReason
      { reasonCode = cast res.reasonCode,
        blockReason,
        blockTimeInHours = res.blockTimeInHours
      }

---------------------------------------------------------------------
postDriverUnblock :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Text -> Maybe UTCTime -> Maybe UTCTime -> Maybe Bool -> Flow APISuccess
postDriverUnblock merchantShortId opCity reqDriverId dashboardUserName preventWeeklyCancellationRateBlockingTill preventDailyCancellationRateBlockingTill mbUnblockRC = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  let driverId = cast @Common.Driver @DP.Driver reqDriverId
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- merchant access checking
  let merchantId = driver.merchantId
  unless (merchant.id == merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  tcForUnblock <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let unblockPayload =
        SFlags.SimplePayload
          { SFlags.spModifier = Just dashboardUserName,
            SFlags.spMerchantId = merchantId,
            SFlags.spMerchantOperatingCityId = driver.merchantOperatingCityId,
            SFlags.spBlockedBy = DTDBT.Dashboard
          }
  if SDO.isFleetRole driver.role
    then do
      fleetOwnerInfo <- QFOI.findByPrimaryKey personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
      SGuard.withOnboardingAction tcForUnblock SGuard.None SGuard.Unblock (SGuard.TargetFleetOwner personId) $
        when fleetOwnerInfo.blocked $
          void $ SFlags.markBlockFlags personId (SFlags.Unblock unblockPayload)
    else do
      driverInf <- QDriverInfo.findById driverId >>= fromMaybeM DriverInfoNotFound
      SGuard.withOnboardingAction tcForUnblock SGuard.None SGuard.Unblock (SGuard.TargetDriver personId) $ do
        when driverInf.blocked $ do
          void $ SFlags.markBlockFlags personId (SFlags.Unblock unblockPayload)
          now <- getCurrentTime
          void $ LF.blockDriverLocationsTill (driver.merchantId) (driver.id) now -- this will eventually unblock driver locations as block till is set to now
          case (preventDailyCancellationRateBlockingTill, preventWeeklyCancellationRateBlockingTill) of
            (Just _, Just _) -> do
              QDriverInfo.updateDailyAndWeeklyCancellationRateBlockingCooldown preventDailyCancellationRateBlockingTill preventWeeklyCancellationRateBlockingTill driver.id
            (Just _, Nothing) -> do
              QDriverInfo.updateDailyCancellationRateBlockingCooldown preventDailyCancellationRateBlockingTill driver.id
            (Nothing, Just _) -> do
              QDriverInfo.updateWeeklyCancellationRateBlockingCooldown preventWeeklyCancellationRateBlockingTill driver.id
            _ -> pure ()
        when (isJust driverInf.softBlockStiers) $ do
          QDriverInfo.clearSoftBlock (cast driverId)
      when (mbUnblockRC == Just True) $ setDriverRCsBlockedStatus tcForUnblock personId False
  logTagInfo "dashboard -> unblockDriver : " (show personId)
  pure Success

---------------------------------------------------------------------
getDriverLocation :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Common.DriverIds -> Flow Common.DriverLocationRes
getDriverLocation merchantShortId _ mbLimit mbOffset req = do
  merchant <- findMerchantByShortId merchantShortId
  let driverIds = coerce req.driverIds
  allDrivers <- QPerson.findAllDriversByIdsFirstNameAsc merchant.id driverIds
  let driversNotFound =
        filter (not . (`elem` map ((.id) . (.person)) allDrivers)) driverIds
      limitedDrivers = limitOffset mbLimit mbOffset allDrivers
  resultList <- mapM buildDriverLocationListItem limitedDrivers
  pure $ Common.DriverLocationRes (nonEmpty $ coerce driversNotFound) resultList

buildDriverLocationListItem :: EncFlow m r => QPerson.FullDriver -> m Common.DriverLocationItem
buildDriverLocationListItem f = do
  let p = f.person
      v = f.vehicle
  phoneNo <- maybe (pure "") decrypt p.mobileNumber
  pure
    Common.DriverLocationItem
      { driverId = cast p.id,
        firstName = p.firstName,
        middleName = p.middleName,
        lastName = p.lastName,
        vehicleNo = v.registrationNo,
        phoneNo,
        active = f.info.active,
        onRide = f.info.onRide,
        location = LatLong f.location.lat f.location.lon,
        lastLocationTimestamp = f.location.coordinatesCalculatedAt
      }

-- FIXME remove this, all entities should be limited on db level
limitOffset :: Maybe Int -> Maybe Int -> [a] -> [a]
limitOffset mbLimit mbOffset =
  maybe identity take mbLimit . maybe identity drop mbOffset

---------------------------------------------------------------------
deleteDriverPermanentlyDelete :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow APISuccess
deleteDriverPermanentlyDelete merchantShortId _opCity reqDriverId =
  DeleteDriver.deleteDriver merchantShortId (cast reqDriverId)

---------------------------------------------------------------------
postDriverUnlinkDL :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow APISuccess
postDriverUnlinkDL merchantShortId opCity driverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let personId = cast @Common.Driver @DP.Person driverId

  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  let driverId_ = cast @Common.Driver @DP.Driver driverId
  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.UnlinkDocument (SGuard.TargetDriver personId) $ do
    QDriverLicense.deleteByDriverId personId
    -- Its photos go too, so no version of the unlinked licence is left behind.
    QImage.deleteByPersonIdAndImageType personId DomainDVC.DriverLicense
    unless (transporterConfig.unifiedOnboardingFlagsRecompute == Just True) $
      Analytics.updateEnabledVerifiedStateWithAnalytics Nothing transporterConfig driverId_ False (Just False)
  logTagInfo "dashboard -> unlinkDL : " (show personId)
  pure Success

---------------------------------------------------------------------
postDriverUnlinkAadhaar :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow APISuccess
postDriverUnlinkAadhaar merchantShortId opCity driverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let driverId_ = cast @Common.Driver @DP.Driver driverId
  let personId = cast @Common.Driver @DP.Person driverId

  _ <- B.runInReplica $ QAadhaarCard.findByPrimaryKey personId >>= fromMaybeM (InvalidRequest "can't unlink Aadhaar")

  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.UnlinkDocument (SGuard.TargetDriver personId) $ do
    QAadhaarCard.deleteByPersonId personId
    QDriverInfo.updateAadhaarVerifiedState False driverId_
    unless (transporterConfig.aadhaarVerificationRequired) $
      unless (transporterConfig.unifiedOnboardingFlagsRecompute == Just True) $
        Analytics.updateEnabledVerifiedStateWithAnalytics Nothing transporterConfig driverId_ False (Just False)
  logTagInfo "dashboard -> unlinkAadhaar : " (show personId)
  pure Success

---------------------------------------------------------------------
postDriverUpdatePhoneNumber :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdatePhoneNumberReq -> Flow APISuccess
postDriverUpdatePhoneNumber merchantShortId opCity reqDriverId req = do
  runRequestValidation Common.validateUpdatePhoneNumberReq req
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <-
    QPerson.findById personId
      >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  phoneNumberHash <- getDbHash req.newPhoneNumber
  mbLinkedPerson <- QPerson.findByMobileNumberAndMerchantAndRole req.newCountryCode phoneNumberHash merchant.id DP.DRIVER
  whenJust mbLinkedPerson $ \linkedPerson -> do
    if linkedPerson.id == driver.id
      then throwError $ InvalidRequest "Person already have the same mobile number"
      else throwError $ InvalidRequest "Person with this mobile number already exists"

  encNewPhoneNumber <- encrypt req.newPhoneNumber
  let updDriver =
        driver
          { DP.mobileCountryCode = Just req.newCountryCode,
            DP.mobileNumber = Just encNewPhoneNumber
          }
  -- this function uses tokens from db, so should be called before transaction
  Auth.clearDriverSession personId
  QPerson.updatePersonDetails updDriver
  QR.deleteByPersonId personId.getId
  logTagInfo "dashboard -> updatePhoneNumber : " (show personId)
  pure Success

postDriverUpdateTagBulk :: ShortId DM.Merchant -> Context.City -> Common.UpdateTagBulkReq -> Flow [Dashboard.Common.UpdateTagBulkRes]
postDriverUpdateTagBulk merchantShortId opCity req = do
  csvData <- liftIO $ BS.readFile req.file
  case decodeByName (LBS.fromStrict csvData) :: Either String (V.Vector BS.ByteString, V.Vector Dashboard.Common.DriverTagBulkCSVRow) of
    Left err -> do
      logInfo $ "CSV parse error: " <> show err
      return [Dashboard.Common.UpdateTagBulkRes "parse-error" False (Just $ T.pack err)]
    Right (_, v) -> do
      merchant <- findMerchantByShortId merchantShortId
      merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
      results <- forM (V.toList v) $ \row -> do
        res <- withTryCatch "processDriverTagUpdate" (processDriverTagUpdate merchant merchantOpCityId row)
        case res of
          Left err -> do
            let errorMsg = show err
            logInfo $ "Error processing driver " <> row.driverId <> ": " <> T.pack errorMsg
            return $ Dashboard.Common.UpdateTagBulkRes row.driverId False (Just $ T.pack errorMsg)
          Right _ -> do
            logInfo $ "Successfully processed driver " <> row.driverId
            return $ Dashboard.Common.UpdateTagBulkRes row.driverId True Nothing
      return results
  where
    processDriverTagUpdate :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Dashboard.Common.DriverTagBulkCSVRow -> Flow ()
    processDriverTagUpdate merchant merchantOpCityId row = do
      -- Convert driverId to Person ID
      let personId = Id row.driverId
      driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)

      -- Check if driver has a valid merchant ID
      when (driver.merchantId == Id "") $
        throwError (InvalidRequest $ "Driver " <> row.driverId <> " has no merchant ID")

      -- Merchant access checking
      unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $
        throwError (PersonDoesNotExist personId.getId)

      -- Create tag name value using the same pattern as postDriverUpdateDriverTag
      -- Use mkTagNameValue to ensure proper tag creation
      let tagName = LYT.TagName row.tagName
      let tagValue = LYT.TextValue row.tagValue
      let tagNameValue = Yudhishthira.mkTagNameValue tagName tagValue

      now <- getCurrentTime
      tag <-
        case row.operation of
          Dashboard.Common.ADD -> do
            when (maybe False (Yudhishthira.elemTagName tagNameValue) driver.driverTag) $
              throwError $ InvalidRequest ("Tag name " <> row.tagName <> " already exists for driver " <> row.driverId)
            mbNammTag <- Yudhishthira.verifyTag (cast merchantOpCityId) tagNameValue
            let reqDriverTagWithExpiry = Yudhishthira.addTagExpiry tagNameValue (mbNammTag >>= (.validity)) now
            pure $ Yudhishthira.replaceTagNameValue driver.driverTag reqDriverTagWithExpiry
          Dashboard.Common.UPDATE -> do
            mbNammTag <- Yudhishthira.verifyTag (cast merchantOpCityId) tagNameValue
            let reqDriverTagWithExpiry = Yudhishthira.addTagExpiry tagNameValue (mbNammTag >>= (.validity)) now
            pure $ Yudhishthira.replaceTagNameValue driver.driverTag reqDriverTagWithExpiry
          Dashboard.Common.REMOVE ->
            pure $ Yudhishthira.removeTagName driver.driverTag tagNameValue

      -- Update database if tag changed
      unless (Just (Yudhishthira.showRawTags tag) == (Yudhishthira.showRawTags <$> driver.driverTag)) $ do
        QPerson.updateDriverTag (Just tag) personId
        logInfo $ "Updated tag for driver " <> row.driverId <> " with operation " <> show row.operation <> ": " <> show tagNameValue

---------------------------------------------------------------------
postDriverUpdateByPhoneNumber :: ShortId DM.Merchant -> Context.City -> Text -> Common.UpdateDriverDataReq -> Flow APISuccess
postDriverUpdateByPhoneNumber merchantShortId _ phoneNumber req = do
  mobileNumberHash <- getDbHash phoneNumber
  aadhaarNumberHash <- getDbHash req.driverAadhaarNumber
  aadhaarInfo <- QAadhaarCardExtra.findByAadhaarNumberHash (Just aadhaarNumberHash)
  when (isJust aadhaarInfo) $ throwError AadhaarAlreadyLinked
  merchant <- findMerchantByShortId merchantShortId
  driver <- QPerson.findByMobileNumberAndMerchantAndRole "+91" mobileNumberHash merchant.id DP.DRIVER >>= fromMaybeM (InvalidRequest "Person not found")
  res <- QAadhaarCard.findByPrimaryKey driver.id
  case res of
    Just existingAadhaar -> do
      QAadhaarCard.findByPhoneNumberAndUpdate (Just req.driverName) (Just req.driverGender) (Just req.driverDob) (Just aadhaarNumberHash) (bool Documents.INVALID Documents.VALID req.isVerified) driver.id
      void $ withTryCatch "postDriverUpdateByPhoneNumber:dropImagesProcessingAccess" $ dropImagesProcessingAccess (catMaybes [existingAadhaar.aadhaarFrontImageId, existingAadhaar.aadhaarBackImageId])
    Nothing -> do
      aadhaarEntity <- AVD.mkAadhaar merchant.id driver.merchantOperatingCityId driver.id req.driverName req.driverGender req.driverDob (Just req.driverAadhaarNumber) Nothing True Nothing
      QAadhaarCard.create aadhaarEntity
  QDriverInfo.updateAadhaarVerifiedState True (cast driver.id)
  pure Success

---------------------------------------------------------------------
postDriverUpdateName :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdateDriverNameReq -> Flow APISuccess
postDriverUpdateName merchantShortId opCity reqDriverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let validateFn = if transporterConfig.isStrongNameCheckRequired then Common.validateUpdateDriverNameReq else Common.validateUpdateDriverNameReqWithLooseCheck
  runRequestValidation validateFn req
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)

  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  -- empty string in request condsidered as Nothing in db, Nothing in request is not affect db value
  let updDriver =
        driver{DP.firstName = req.firstName,
               DP.middleName = if req.middleName == Just "" then Nothing else req.middleName <|> driver.middleName,
               DP.lastName = if req.lastName == Just "" then Nothing else req.lastName <|> driver.lastName
              }

  QPerson.updatePersonRec personId updDriver

  logTagInfo "dashboard -> updateDriverName : " (show personId)
  pure Success

---------------------------------------------------------------------
postDriverDeleteRC :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.DeleteRCReq -> Flow APISuccess
postDriverDeleteRC merchantShortId opCity reqDriverId Common.DeleteRCReq {..} = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)

  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.UnlinkVehicle (SGuard.TargetDriver personId) $
    DomainRC.deleteRC (personId, merchant.id, merchantOpCityId) (DomainRC.DeleteRCReq {..}) False

---------------------------------------------------------------------
getDriverClearStuckOnRide :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Flow Common.ClearOnRideStuckDriversRes
getDriverClearStuckOnRide merchantShortId _ dbSyncTime = do
  merchant <- findMerchantByShortId merchantShortId
  now <- getCurrentTime
  let dbSyncInterVal = addUTCTime (fromIntegral (- fromMaybe 1 dbSyncTime) * 60) now
  driverInfosAndRideDetails <- B.runInReplica $ QPerson.getOnRideStuckDriverIds dbSyncInterVal
  driverIds <-
    mapM
      ( \dI -> do
          updateOnRideStatusWithAdvancedRideCheck (cast dI.driverInfo.driverId) (Just dI.ride)
          void $ LF.rideDetails dI.ride.id SRide.CANCELLED merchant.id dI.ride.driverId dI.ride.fromLocation.lat dI.ride.fromLocation.lon Nothing (Just (LT.Car $ LT.CarRideInfo {pickupLocation = LatLong (dI.ride.fromLocation.lat) (dI.ride.fromLocation.lon), minDistanceBetweenTwoPoints = Nothing, rideStops = Just $ map (\stop -> LatLong stop.lat stop.lon) dI.ride.stops, dropLocation = Nothing, isManualArrival = Nothing}))
          return (cast dI.driverInfo.driverId)
      )
      driverInfosAndRideDetails

  return Common.ClearOnRideStuckDriversRes {driverIds = driverIds}

---------------------------------------------------------------------
postDriverSendDummyNotification :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow Common.DummyRideRequestRes
postDriverSendDummyNotification = DDN.sendDummyRideRequestToDriver

---------------------------------------------------------------------
postDriverChangeOperatingCity :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.ChangeOperatingCityReq -> Flow APISuccess
postDriverChangeOperatingCity merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  merchantOpCityId' <- CQMOC.getMerchantOpCityId Nothing merchant (Just $ req.operatingCity)
  QPerson.updateMerchantOperatingCityId personId merchantOpCityId'
  -- The driver's information carries the city too: a city's rules are looked up by it, and their locks are worked out again.
  QDIE.updateMerchantOperatingCityId merchantOpCityId' personId
  QReg.updateMerchantOperatingCityId merchantOpCityId'.getId personId.getId merchant.id.getId
  DReg.cleanCachedTokens personId
  pure Success

---------------------------------------------------------------------
getDriverGetOperatingCity :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Maybe Text -> Maybe (Id Common.Ride) -> Flow Common.GetOperatingCityResp
getDriverGetOperatingCity merchantShortId _ mbMobileCountryCode mbMobileNumber mbRideId = do
  merchant <- findMerchantByShortId merchantShortId
  case (mbRideId, mbMobileNumber) of
    (Just rideId, _) -> do
      let rId = cast @Common.Ride @SRide.Ride rideId
      ride <- QRide.findById rId >>= fromMaybeM (RideNotFound rId.getId)
      city <- CQMOC.findById ride.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId)
      return $ Common.GetOperatingCityResp {operatingCity = city.city}
    (_, Just mobileNumber) -> do
      mobileNumberHash <- getDbHash mobileNumber
      driver <- QPerson.findByMobileNumberAndMerchantAndRole (fromMaybe "+91" (DCommon.appendPlusInMobileCountryCode mbMobileCountryCode)) mobileNumberHash merchant.id DP.DRIVER >>= fromMaybeM (InvalidRequest "Person not found")
      let operatingCityId = driver.merchantOperatingCityId
      city <- CQMOC.findById operatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId)
      return $ Common.GetOperatingCityResp {operatingCity = city.city}
    _ -> throwError $ InvalidRequest "Either rideId or mobileNumber is required"

---------------------------------------------------------------------
postDriverPauseOrResumeServiceCharges :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.PauseOrResumeServiceChargesReq -> Flow APISuccess
postDriverPauseOrResumeServiceCharges merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  let serviceName = DCommon.mapServiceName req.serviceName
  driverPlan <- QDP.findByDriverIdWithServiceName personId serviceName
  mVehicle <- QVehicle.findById personId
  let vehicleCategory = mVehicle >>= (.category)
  case (driverPlan, req.planId) of
    (Just dp, Just planId) -> do
      if dp.planId == Id planId
        then do
          void $ toggleDriverSubscriptionByService (driver.id, driver.merchantId, driver.merchantOperatingCityId) serviceName (Id <$> req.planId) req.serviceChargeEligibility req.vehicleId vehicleCategory
        else do
          void $ DTPlan.planSwitch serviceName (Id planId) (driver.id, driver.merchantId, driver.merchantOperatingCityId)
          void $ toggleDriverSubscriptionByService (driver.id, driver.merchantId, driver.merchantOperatingCityId) serviceName (Id <$> req.planId) req.serviceChargeEligibility req.vehicleId vehicleCategory
    (Nothing, Just _) -> do
      void $ toggleDriverSubscriptionByService (driver.id, driver.merchantId, driver.merchantOperatingCityId) serviceName (Id <$> req.planId) req.serviceChargeEligibility req.vehicleId vehicleCategory
    (Just dp, Nothing) -> do
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
      let enableServiceUsageCharge = dp.enableServiceUsageCharge
      when (enableServiceUsageCharge /= req.serviceChargeEligibility) $ do
        QDP.updateEnableServiceUsageChargeByDriverIdAndServiceName req.serviceChargeEligibility personId serviceName
        fork "track service toggle" $ do
          SEVT.trackServiceUsageChargeToggle dp (show <$> req.reason)
        when (serviceName == YATRI_RENTAL) $ do
          fork "notify rental event" $ do
            DCommon.notifyYatriRentalEventsToDriver req.vehicleId (getMkeyForEvent req.serviceChargeEligibility) personId transporterConfig (show <$> req.reason) WHATSAPP
    (Nothing, Nothing) -> throwError $ InvalidRequest "pls provide a plan Id to enable subscription"
  pure Success
  where
    getMkeyForEvent serviceChargeEligiblity = if serviceChargeEligiblity then YATRI_RENTAL_RESUME else YATRI_RENTAL_PAUSE

toggleDriverSubscriptionByService ::
  (Id DP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  ServiceNames ->
  Maybe (Id Plan) ->
  Bool ->
  Maybe Text ->
  Maybe DVC.VehicleCategory ->
  Flow ()
toggleDriverSubscriptionByService (driverId, mId, mOpCityId) serviceName mbPlanToAssign toToggle mbVehicleNo mbVehicleCategory = do
  (autoPayStatus, driverPlan) <- DTPlan.getSubcriptionStatusWithPlan serviceName driverId
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mOpCityId.getId)
  if toToggle
    then do
      planToAssign <- getPlanId mbPlanToAssign
      case autoPayStatus of
        Just DrInfo.ACTIVE -> pure ()
        _ -> callSubscribeFlowForDriver planToAssign
      whenJust mbVehicleNo $ \vehicleNo -> do
        QDP.updatesubscriptionServiceRelatedDataInDriverPlan driverId (DDPlan.RentedVehicleNumber vehicleNo) serviceName
      QDP.updateEnableServiceUsageChargeByDriverIdAndServiceName toToggle driverId serviceName
      fork "notify rental event" $ do
        DCommon.notifyYatriRentalEventsToDriver mbVehicleNo WHATSAPP_VEHICLE_LINKED_MESSAGE driverId transporterConfig Nothing WHATSAPP
    else do
      when (isJust driverPlan) $ do
        QDP.updateEnableServiceUsageChargeByDriverIdAndServiceName toToggle driverId serviceName
        fork "track service toggle" $ do
          case driverPlan of
            Just dp -> SEVT.trackServiceUsageChargeToggle dp Nothing
            Nothing -> pure ()
        fork "notify rental event" $ do
          DCommon.notifyYatriRentalEventsToDriver mbVehicleNo WHATSAPP_VEHICLE_UNLINKED_MESSAGE driverId transporterConfig Nothing WHATSAPP
  where
    getPlanId :: Maybe (Id Plan) -> Flow (Id Plan)
    getPlanId mbPlanId = do
      case mbPlanId of
        Nothing -> do
          plans <- maybe (pure []) (\vc -> CQP.findByMerchantOpCityIdAndTypeWithServiceName mOpCityId DEFAULT serviceName vc False) mbVehicleCategory
          case plans of
            [] -> throwError $ InternalError "No default plans found"
            [pl] -> pure pl.id
            _ -> throwError $ InternalError "Multiple default plans found"
        Just planId -> pure planId
    callSubscribeFlowForDriver :: Id Plan -> Flow ()
    callSubscribeFlowForDriver planId = do
      let serviceSpecificData = maybe DDPlan.NoData DDPlan.RentedVehicleNumber mbVehicleNo
      void $ DTPlan.planSubscribe serviceName planId (True, Just WHATSAPP) (cast driverId, mId, mOpCityId) serviceSpecificData
      pure ()

---------------------------------------------------------------------
postDriverUpdateRCInvalidStatus :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdateRCInvalidStatusReq -> Flow APISuccess
postDriverUpdateRCInvalidStatus _merchantShortId _opCity _ req = do
  vehicleRC <- RCQuery.findById (Id req.rcId) >>= fromMaybeM (VehicleNotFound req.rcId)
  RCQuery.updateVehicleVariant vehicleRC.id (Just req.vehicleVariant) Nothing (Just True)
  RCQuery.findById vehicleRC.id >>= flip whenJust saveRCVersionMetadata
  pure Success

postDriverUpdateRCInvalidStatusByRCNumber :: ShortId DM.Merchant -> Context.City -> Common.UpdateRCInvalidStatusByRCNumberReq -> Flow APISuccess
postDriverUpdateRCInvalidStatusByRCNumber _merchantShortId _opCity req = do
  vehicleRC <- RCQuery.findLastVehicleRCWrapper req.rcNumber >>= fromMaybeM (VehicleNotFound req.rcNumber)
  RCQuery.updateVehicleVariant vehicleRC.id (Just req.vehicleVariant) Nothing (Just True)
  RCQuery.findById vehicleRC.id >>= flip whenJust saveRCVersionMetadata
  pure Success

---------------------------------------------------------------------
postDriverBlockRC :: ShortId DM.Merchant -> Context.City -> Common.BlockRCReq -> Flow APISuccess
postDriverBlockRC merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  vehicleRC <- RCQuery.findLastVehicleRCWrapper req.rcNumber >>= fromMaybeM (VehicleNotFound req.rcNumber)
  logInfo $ "postDriverBlockRC: rcId=" <> vehicleRC.id.getId <> ", isBlocked=" <> show req.isBlocked <> ", reason=" <> show req.reason
  setRCBlockedStatus transporterConfig vehicleRC req.isBlocked
  pure Success

setRCBlockedStatus :: DTC.TransporterConfig -> VehicleRegistrationCertificate -> Bool -> Flow ()
setRCBlockedStatus transporterConfig vehicleRC isBlocked = do
  RCQuery.updateIsBlocked (Just isBlocked) vehicleRC.id
  when isBlocked $ do
    mbActiveAssociation <- QDriverRCAssociation.findActiveAssociationByRC vehicleRC.id True
    notDeactivated <- case mbActiveAssociation of
      Nothing -> pure []
      Just activeAssociation -> do
        res <- withTryCatch "setRCBlockedStatus:deactivateRC" (DomainRC.deactivateRC False transporterConfig vehicleRC activeAssociation.driverId)
        case res of
          Left err -> do
            logError $ "setRCBlockedStatus: could not deactivate RC for driver " <> activeAssociation.driverId.getId <> ", left linked: " <> show err
            pure [activeAssociation.driverId]
          Right _ -> pure []
    linkedAssociations <- QDRCA.findAllActiveAssociationByRCId vehicleRC.id
    forM_ (filter (\association -> association.driverId `notElem` notDeactivated) linkedAssociations) $ \association ->
      QDRCA.endAssociationForRC association.driverId vehicleRC.id
  RCQuery.findById vehicleRC.id >>= flip whenJust saveRCVersionMetadata

setDriverRCsBlockedStatus :: DTC.TransporterConfig -> Id DP.Person -> Bool -> Flow ()
setDriverRCsBlockedStatus transporterConfig personId isBlocked = do
  linkedRCs <- map snd <$> QDRCA.findAllByDriverId personId
  forM_ (HM.elems $ HM.fromList [(linkedRC.id.getId, linkedRC) | linkedRC <- linkedRCs]) $ \linkedRC -> do
    res <- withTryCatch "setDriverRCsBlockedStatus" (setRCBlockedStatus transporterConfig linkedRC isBlocked)
    case res of
      Left err -> logError $ "setDriverRCsBlockedStatus: could not update RC " <> linkedRC.id.getId <> " of driver " <> personId.getId <> ": " <> show err
      Right _ -> pure ()

---------------------------------------------------------------------
postDriverUpdateVehicleVariant :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdateVehicleVariantReq -> Flow APISuccess
postDriverUpdateVehicleVariant merchantShortId opCity _ req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  vehicleRC <- RCQuery.findById (Id req.rcId) >>= fromMaybeM (VehicleNotFound req.rcId)
  rcNumber <- decrypt vehicleRC.certificateNumber
  mVehicle <- QVehicle.findByRegistrationNo rcNumber
  SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.Approve (SGuard.TargetVehicle rcNumber) $
    if transporterConfig.unifiedOnboardingFlagsRecompute == Just True
      then RCQueryExtra.updateVehicleVariantWithoutVerificationStatus vehicleRC.id (Just req.vehicleVariant) Nothing Nothing
      else RCQuery.updateVehicleVariant vehicleRC.id (Just req.vehicleVariant) Nothing Nothing
  RCQuery.findById vehicleRC.id >>= flip whenJust saveRCVersionMetadata
  whenJust mVehicle $ \vehicle -> updateVehicleVariantAndServiceTier transporterConfig req.vehicleVariant vehicle $ DV.castVehicleVariantToVehicleCategory req.vehicleVariant
  pure Success

updateVehicleVariantAndServiceTier :: DTC.TransporterConfig -> DV.VehicleVariant -> DVeh.Vehicle -> DVC.VehicleCategory -> Flow ()
updateVehicleVariantAndServiceTier transporterConfig variant vehicle vehicleCategory = do
  -- Compute service tiers against the NEW variant: callers pass the vehicle read before the
  -- variant change is persisted, so override it in-memory before fetching eligible tiers.
  let updatedVehicle = vehicle {DVehicle.variant = variant} :: DVeh.Vehicle
  driver <- B.runInReplica $ QPerson.findById vehicle.driverId >>= fromMaybeM (PersonDoesNotExist vehicle.driverId.getId)
  vehicleServiceTiers <- CQVST.findAllByMerchantOpCityId driver.merchantOperatingCityId Nothing
  serviceTiers <- fetchVehicleTierForDriverWithUsageRestriction AutoSelectedVariants Nothing (Just updatedVehicle) Nothing (Just vehicleServiceTiers) vehicle.driverId driver.merchantOperatingCityId
  -- Rating-gated tiers are eligibility-driven: a variant review rebuilds the selection
  -- from auto-selected tiers, which must not drop a rating-gated tier the vehicle (under
  -- its new variant) still qualifies for.
  allowedTierResults <- fetchVehicleTierForDriverWithUsageRestriction AllowedVariants Nothing (Just updatedVehicle) Nothing (Just vehicleServiceTiers) vehicle.driverId driver.merchantOperatingCityId
  let ratingGatedTiers = [vst.serviceTierType | (vst, restricted) <- allowedTierResults, not restricted, isJust vst.vehicleRating]
      availableServiceTiersForDriver = nub $ ((.serviceTierType) . fst <$> serviceTiers) <> ratingGatedTiers
  when (vehicle.category /= Just vehicleCategory) $ do
    driverInfo <- QDriverInfo.findById (cast vehicle.driverId) >>= fromMaybeM DriverInfoNotFound
    DDriverMode.forceDriverOfflineOnVehicleChange vehicle.driverId transporterConfig driverInfo
  QVehicle.updateVariantAndServiceTiers variant availableServiceTiersForDriver (Just vehicleCategory) vehicle.driverId

---------------------------------------------------------------------
postDriverBulkReviewRCVariant :: ShortId DM.Merchant -> Context.City -> [Common.ReviewRCVariantReq] -> Flow [Common.ReviewRCVariantRes]
postDriverBulkReviewRCVariant merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  mapM
    ( \rcReq -> do
        res <- withTryCatch "processRCReq" (processRCReq transporterConfig rcReq)
        case res of
          Left err -> pure $ Common.ReviewRCVariantRes rcReq.rcId (show err)
          Right _ -> pure $ Common.ReviewRCVariantRes rcReq.rcId "Success"
    )
    req
  where
    processRCReq transporterConfig rcReq = do
      vehicleRC <- RCQuery.findById (Id rcReq.rcId) >>= fromMaybeM (VehicleNotFound rcReq.rcId)
      rcNumber <- decrypt vehicleRC.certificateNumber
      mVehicle <- QVehicle.findByRegistrationNo rcNumber
      if transporterConfig.unifiedOnboardingFlagsRecompute == Just True
        then do
          RCQueryExtra.updateVehicleVariantWithoutVerificationStatus vehicleRC.id rcReq.vehicleVariant rcReq.markReviewed (not <$> rcReq.markReviewed)
          void $ SStatus.runRefreshOnboardingFlagsVehicle (Just transporterConfig) vehicleRC.id
        else RCQuery.updateVehicleVariant vehicleRC.id rcReq.vehicleVariant rcReq.markReviewed (not <$> rcReq.markReviewed)
      RCQuery.findById vehicleRC.id >>= flip whenJust saveRCVersionMetadata
      whenJust mVehicle $ \vehicle -> do
        whenJust rcReq.vehicleVariant $ \variant -> updateVehicleVariantAndServiceTier transporterConfig variant vehicle $ DV.castVehicleVariantToVehicleCategory variant

---------------------------------------------------------------------
postDriverUpdateDriverTag :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdateDriverTagReq -> Flow APISuccess
postDriverUpdateDriverTag merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  when (req.isAddingTag && maybe False (Yudhishthira.elemTagNameValue req.driverTag) driver.driverTag) $
    logInfo "Tag already exists, update expiry"
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  mbNammTag <- Yudhishthira.verifyTag (cast merchantOpCityId) req.driverTag
  now <- getCurrentTime
  let tag =
        if req.isAddingTag
          then do
            let reqDriverTagWithExpiry = Yudhishthira.addTagExpiry req.driverTag (mbNammTag >>= (.validity)) now
            Yudhishthira.replaceTagNameValue driver.driverTag reqDriverTagWithExpiry
          else Yudhishthira.removeTagNameValue driver.driverTag req.driverTag
  unless (Just (Yudhishthira.showRawTags tag) == (Yudhishthira.showRawTags <$> driver.driverTag)) $ do
    QPerson.updateDriverTag (Just tag) personId
  pure Success

---------------------------------------------------------------------
postDriverUpdateSpecialLocWarrior :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdateDriverSpecialLocWarriorReq -> Flow APISuccess
postDriverUpdateSpecialLocWarrior merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  driverInfo <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound

  let preferredPrimarySpecialLocationId =
        if req.isSpecialLocWarrior
          then req.preferredPrimarySpecialLocId <|> driverInfo.preferredPrimarySpecialLocId
          else Nothing
      preferredSecondarySpecialLocIds =
        if req.isSpecialLocWarrior
          then req.preferredSecondarySpecialLocIds
          else []
      validatePreferredSpecialLocId specialLocId = do
        mbSpecialLoc <- TDI.getPreferredPrimarySpecialLoc (Just specialLocId.getId)
        unless (maybe False (\specialLoc -> specialLoc.merchantOperatingCityId == Just merchantOpCityId.getId) mbSpecialLoc) $
          throwError (InvalidRequest $ "Invalid preferredSpecialLocId: " <> specialLocId.getId)
  when (req.isSpecialLocWarrior && isNothing preferredPrimarySpecialLocationId) $
    throwError (InvalidRequest "preferredPrimarySpecialLoc is required when isSpecialLocWarrior is true")
  whenJust preferredPrimarySpecialLocationId validatePreferredSpecialLocId
  mapM_ validatePreferredSpecialLocId preferredSecondarySpecialLocIds

  metroWarriorTagValidity <- Yudhishthira.fetchNammaTagValidity (cast merchantOpCityId) $ LYT.TagName "MetroWarrior"
  now <- getCurrentTime
  let enabledAt = if req.isSpecialLocWarrior then Just now else Nothing
  QDriverInfo.updateSpecialLocWarriorInfo req.isSpecialLocWarrior preferredPrimarySpecialLocationId preferredSecondarySpecialLocIds enabledAt personId

  let mbOlderDriverTag = mkDriverTag <$> driverInfo.preferredPrimarySpecialLocId <*> pure driverInfo.preferredSecondarySpecialLocIds <*> pure metroWarriorTagValidity <*> pure now
      mbDriverTag = mkDriverTag <$> preferredPrimarySpecialLocationId <*> pure preferredSecondarySpecialLocIds <*> pure metroWarriorTagValidity <*> pure now
      updatedTags =
        case (req.isSpecialLocWarrior, mbDriverTag) of
          (True, Just driverTag) -> Just $ Yudhishthira.replaceTagNameValue driver.driverTag driverTag
          (False, _) -> maybe driver.driverTag (Just . Yudhishthira.removeTagName driver.driverTag) mbOlderDriverTag
          _ -> driver.driverTag
  unless ((Yudhishthira.showRawTags <$> updatedTags) == (Yudhishthira.showRawTags <$> driver.driverTag)) $
    QPerson.updateDriverTag updatedTags personId
  pure Success
  where
    mkDriverTag prefPrimarySpecialLocationId prefSecondarySpecialLocIds metroWarriorTagValidity now =
      let tagNameValue =
            if null prefSecondarySpecialLocIds
              then LYT.TagNameValue $ "MetroWarrior#" <> prefPrimarySpecialLocationId.getId
              else LYT.TagNameValue $ "MetroWarrior#" <> prefPrimarySpecialLocationId.getId <> "&" <> T.intercalate "&" (map (.getId) prefSecondarySpecialLocIds)
       in Yudhishthira.addTagExpiry tagNameValue metroWarriorTagValidity now

---------------------------------------------------------------------
postDriverClearFee :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Id Common.Driver -> Common.ClearDriverFeeReq -> Flow APISuccess
postDriverClearFee _merchantShortId _opCity _mbRequestorId driverId req = do
  merchant <- findMerchantByShortId _merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  let serviceName = DCommon.mapServiceName req.serviceName
  feeType <- castCommonFeeTypeToDomainFeeType req.feeType
  let currency = fromMaybe INR req.currency
      gstPercentages = (,) <$> req.sgstPercentage <*> req.cgstPercentage
  void $ DDriver.clearDriverFeeWithCreate (personId, driver.merchantId, merchantOpCityId) serviceName (gstBreakup gstPercentages req.platformFee) feeType currency Nothing req.sendManualLink
  return Kernel.Types.APISuccess.Success
  where
    castCommonFeeTypeToDomainFeeType feeTypeCommon = case feeTypeCommon of
      -- Payout registration moved to the app flow (Lib.Payment.Payout.Registration),
      -- which creates only a payment_order — no driver_fee/invoice. The dashboard
      -- never used this arm; reports source app-flow registrations from
      -- payment_order directly.
      Common.PAYOUT_REGISTRATION -> throwError $ InvalidRequest "PAYOUT_REGISTRATION collection via dashboard clearFee is discontinued; payout registration is app-driven"
      Common.ONE_TIME_SECURITY_DEPOSIT -> pure ONE_TIME_SECURITY_DEPOSIT
    gstBreakup gstPercentages fee = case gstPercentages of
      Just (sgstPer, cgstPer) -> (fee * (1.0 - ((cgstPer + sgstPer) / 100.0)), Just $ (cgstPer * fee) / 100.0, Just $ (sgstPer * fee) / 100.0)
      _ -> (fee, Nothing, Nothing)

---------------------------------------------------------------------
postDriverPersonNumbers :: ShortId DM.Merchant -> Context.City -> Common.PersonIdsReq -> Flow [Common.PersonRes]
postDriverPersonNumbers merchantShortId _ req = do
  merchant <- findMerchantByShortId merchantShortId
  csvData <- readCsvAndGetPersonIds req.file
  let chunks = chunksOf 100 csvData
  decryptedNumbers <- forM chunks (processChunk merchant.id)
  return $ concat decryptedNumbers
  where
    readCsvAndGetPersonIds :: FilePath -> Flow [Text]
    readCsvAndGetPersonIds csvFile = do
      csvData <- liftIO $ BS.readFile csvFile
      case decodeByName (LBS.fromStrict csvData) :: Either String (V.Vector BS.ByteString, V.Vector Common.PersonIdsCsvRow) of
        Left err -> throwError (InvalidRequest $ show err)
        Right (_, v) -> pure $ map (.personId) $ V.toList v

    processChunk :: Id DM.Merchant -> [Text] -> Flow [Common.PersonRes]
    processChunk merchantId chunk = do
      persons <- QPerson.findAllByPersonIdsAndMerchantId merchantId chunk
      forM persons $ \p -> do
        decPerson <- decrypt p
        pure $ Common.PersonRes decPerson.id.getId decPerson.mobileNumber decPerson.alternateMobileNumber decPerson.merchantOperatingCityId.getId

---------------------------------------------------------------------
postDriverPersonId :: ShortId DM.Merchant -> Context.City -> Common.PersonMobileNoReq -> Flow [Common.PersonRes]
postDriverPersonId merchantShortId _ req = do
  merchant <- findMerchantByShortId merchantShortId
  csvData <- readCsvAndGetPersonIds req.file
  let chunks = chunksOf 100 csvData
  decryptedNumbers <- forM chunks (processChunk merchant.id)
  return $ concat decryptedNumbers
  where
    readCsvAndGetPersonIds :: FilePath -> Flow [Text]
    readCsvAndGetPersonIds csvFile = do
      csvData <- liftIO $ BS.readFile csvFile
      case decodeByName (LBS.fromStrict csvData) :: Either String (V.Vector BS.ByteString, V.Vector Common.PersonMobileNumberIdsCsvRow) of
        Left err -> throwError (InvalidRequest $ show err)
        Right (_, v) -> pure $ mapMaybe (.mobileNumber) $ V.toList v

    processChunk :: Id DM.Merchant -> [Text] -> Flow [Common.PersonRes]
    processChunk merchantId chunk = do
      mobile <- QPerson.findPersonIdsByPhoneNumberAndMerchantId merchantId chunk
      forM mobile $ \p -> do
        decMobile <- decrypt p
        pure $ Common.PersonRes decMobile.id.getId decMobile.mobileNumber decMobile.alternateMobileNumber decMobile.merchantOperatingCityId.getId

---------------------------------------------------------------------
getDriverPanAadharSelfieDetails :: ShortId DM.Merchant -> Context.City -> Text -> Text -> Flow Common.PanAadharSelfieDetailsResp
getDriverPanAadharSelfieDetails merchantShortId _opCity countryCode mobileNumber = do
  merchant <- findMerchantByShortId merchantShortId
  hashedMobileNumber <- getDbHash mobileNumber
  let formattedCountryCode = "+" <> countryCode
  person <- QPerson.findByMobileNumberAndMerchantAndRole formattedCountryCode hashedMobileNumber merchant.id DP.DRIVER >>= fromMaybeM (PersonNotFound ("Person with number :" <> show mobileNumber <> " not found"))
  images <- QImage.findByPersonIdAndImageTypes person.id [DomainDVC.AadhaarCard, DomainDVC.PanCard, DomainDVC.ProfilePhoto]
  let sortedImages = sortOn (Down . (.updatedAt)) images
  let (profileImage, (aadhaarImage, panImage)) = sortedImages & (find ((== DomainDVC.ProfilePhoto) . (.imageType)) &&& find ((== DomainDVC.AadhaarCard) . (.imageType)) &&& find ((== DomainDVC.PanCard) . (.imageType)))
  return $ makePanAadharSelfieDetailsResp person profileImage aadhaarImage panImage
  where
    makePanAadharSelfieDetailsResp person profileImage aadhaarImage panImage =
      Common.PanAadharSelfieDetailsResp
        { aadhaarDetails = makeAadhaarDetails <$> aadhaarImage,
          panDetails = makePanDetails <$> panImage,
          personId = getId person.id,
          personName = person.firstName <> " " <> fromMaybe "" person.middleName <> " " <> fromMaybe "" person.lastName,
          selfieDetails = makeSelfieDetails <$> profileImage
        }

    makeAadhaarDetails DImage.Image {..} =
      Common.AadhaarDetails
        { aadhaarStatus = T.pack . show <$> verificationStatus,
          aadhaarStatusTime = updatedAt,
          aadhaarTransactionId = workflowTransactionId
        }

    makePanDetails DImage.Image {..} =
      Common.PanDetails
        { panStatus = T.pack . show <$> verificationStatus,
          panStatusTime = updatedAt,
          panTransactionId = workflowTransactionId
        }

    makeSelfieDetails DImage.Image {..} =
      Common.SelfieDetails
        { latestStatus = T.pack . show <$> verificationStatus,
          latestStatusTime = updatedAt,
          latestTransactionId = workflowTransactionId
        }

---------------------------------------------------------------------
postDriverSyncDocAadharPan :: ShortId DM.Merchant -> Context.City -> Common.AadharPanSyncReq -> Flow APISuccess
postDriverSyncDocAadharPan merchantShortId _opCity Common.AadharPanSyncReq {..} = do
  merchant <- findMerchantByShortId merchantShortId
  hashedMobileNumber <- getDbHash phoneNo
  person <- QPerson.findByMobileNumberAndMerchantAndRole ("+" <> countryCode) hashedMobileNumber merchant.id DP.DRIVER >>= fromMaybeM (PersonNotFound ("Person with number :" <> show phoneNo <> " not found"))
  images <- QImage.findRecentLatestByPersonIdAndImagesType person.id (convertDocTypeToDVCDocType documentType)
  case documentType of
    Common.Aadhaar -> do
      imgs <- extract2 images
      aadhaarDetails <- B.runInReplica $ QAadhaarCard.findByPrimaryKey person.id
      case aadhaarDetails of
        Nothing -> void $ mapM (maybe (return ()) (QImage.deleteById . (.id))) imgs
        Just aadhaar -> do
          if uncurry (&&) $ ((aadhaar.aadhaarFrontImageId `elem`) &&& (aadhaar.aadhaarBackImageId `elem`)) [img <&> (.id) | img <- imgs]
            then throwError DocumentAlreadyInSync
            else void $ mapM (maybe (return ()) (QImage.deleteById . (.id))) imgs
    Common.Pan -> do
      image <- fromMaybeM UnsyncedImageNotFound (listToMaybe images)
      when (isNothing image.workflowTransactionId) $ throwError NotValidatedUisngFrontendSDK
      when (length images > 1) $ throwError (InternalError "More than one Image found for document type PAN which is not possible using frontend sdk flow!!!!!!!!!")

      panDetails <- B.runInReplica $ QPanCard.findByDriverId person.id
      case panDetails of
        Nothing -> QImage.deleteById image.id
        Just pan -> do
          if pan.documentImageId1 /= image.id
            then do
              QImage.deleteById image.id
            else throwError DocumentAlreadyInSync
  return Success
  where
    convertDocTypeToDVCDocType Common.Aadhaar = DomainDVC.AadhaarCard
    convertDocTypeToDVCDocType Common.Pan = DomainDVC.PanCard

    extract2 (x : y : []) = return [Just x, Just y]
    extract2 (x : []) = return [Just x, Nothing]
    extract2 _ = throwError (InternalError "No Image found for document type Aadhaar!!!!!!!!!")

---------------------------------------------------------------------
postDriverUpdateVehicleManufacturing :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdateVehicleManufacturingReq -> Flow APISuccess
postDriverUpdateVehicleManufacturing merchantShortId opCity reqDriverId Common.UpdateVehicleManufacturingReq {..} = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let driverId = cast @Common.Driver @DP.Driver reqDriverId
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <-
    QPerson.findById personId
      >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- merchant access checking
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  QVehicle.updateManufacturing (Just manufacturing) driverId
  RCQuery.updateManufacturing (Just manufacturing) (Id rcId)
  -- Manufacturing date feeds the vehicle-age restriction; refresh tier membership.
  recomputeSelectedServiceTiers Nothing Nothing Nothing Nothing personId merchantOpCityId
  pure Success

---------------------------------------------------------------------
postDriverRefundByPayout :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe Text -> Common.RefundByPayoutReq -> Flow APISuccess
postDriverRefundByPayout merchantShortId _opCity driverId _mbRequestorId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  let refundByPayoutReq =
        DDriver.RefundByPayoutReq
          { serviceName = DCommon.mapServiceName req.serviceName,
            refundAmountDeduction = req.refundAmountDeduction,
            payerVpa = req.payerVpa,
            driverFeeType = mapFeeType req.driverFeeType,
            refundAmountSegregation = req.refundAmountSegregation
          }
  void $ DDriver.refundByPayoutDriverFee (personId, driver.merchantId, merchantOpCityId) refundByPayoutReq
  return Success

mapFeeType :: Common.DriverFeeType -> DDF.FeeType
mapFeeType Common.PAYOUT_REGISTRATION = DDF.PAYOUT_REGISTRATION
mapFeeType Common.ONE_TIME_SECURITY_DEPOSIT = DDF.ONE_TIME_SECURITY_DEPOSIT

---------------------------------------------------------------------
getDriverSecurityDepositStatus :: (ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe Common.ServiceNames -> Flow [Common.SecurityDepositDfStatusRes])
getDriverSecurityDepositStatus merchantShortId _opCity driverId serviceName' = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  let serviceName = maybe YATRI_RENTAL DCommon.mapServiceName serviceName'
  response <- DDriver.getSecurityDepositDfStatus (personId, driver.merchantId, merchantOpCityId) serviceName
  return $ mapSecurityDepositDfStatusResToDashboardType response
  where
    mapSecurityDepositDfStatusResToDashboardType =
      map
        ( \(DDriver.SecurityDepositDfStatusRes {..}) ->
            Common.SecurityDepositDfStatusRes
              { securityDepositStatus = DCommon.castStatus securityDepositStatus,
                ..
              }
        )

---------------------------------------------------------------------
postDriverDriverDataDecryption :: ShortId DM.Merchant -> Context.City -> [Common.DriverEncDataReq] -> Flow [Common.DriverDecDataResp]
postDriverDriverDataDecryption _ _ = mapM decryptDriverData
  where
    toEncryptedHash :: Text -> Flow (EncryptedHashed Text)
    toEncryptedHash a = do
      let encrypted = Encrypted a
      hash <- getDbHash a
      pure $ EncryptedHashed {..}

    decryptDriverData :: Common.DriverEncDataReq -> Flow Common.DriverDecDataResp
    decryptDriverData encDriver = do
      let driverId = Common.driverIdReq encDriver
      encDriverData <- toEncryptedHash $ Common.driverDataReq encDriver
      decryptedDriverData <- decrypt encDriverData
      pure (Common.DriverDecDataResp driverId (Just decryptedDriverData))

---------------------------------------------------------------------
getDriverPanAadharSelfieDetailsList :: ShortId DM.Merchant -> Context.City -> Text -> Id Common.Driver -> Flow [Common.PanAadharSelfieDetailsListResp]
getDriverPanAadharSelfieDetailsList merchantShortId _opCity docType' driverID = do
  let personId = cast @Common.Driver @DP.Person driverID
  merchant <- findMerchantByShortId merchantShortId
  documentType <- convertToDomainType docType'
  hvSdkLogs <- QHyperVergeSdkLogs.findAllByDriverIdAndDocType Nothing Nothing personId $ Just documentType
  imageDetails <- filter (isJust . (.workflowTransactionId)) <$> QImage.findImagesByPersonAndType Nothing Nothing merchant.id personId documentType
  let txnIdsInLogs = HS.fromList $ map (Just . (.txnId)) hvSdkLogs
      (imagesAvaialbleInLogs, imagesNotAvailableInLogs) = partition ((`HS.member` txnIdsInLogs) . (.workflowTransactionId)) imageDetails
  partialResp <- mapM (buildRespFromHVSdkLogs imagesAvaialbleInLogs) hvSdkLogs
  let uniqueTxnIdsNotInLogs = HS.toList . HS.fromList $ map (.workflowTransactionId) imagesNotAvailableInLogs
  remResp <- mapM (\txnId -> buildRemResp (filter ((== txnId) . (.workflowTransactionId)) imagesNotAvailableInLogs)) uniqueTxnIdsNotInLogs
  return $ partialResp <> remResp
  where
    buildRespFromHVSdkLogs :: (MonadThrow m, Log m) => [DImage.Image] -> DomainHVSdkLogs.HyperVergeSdkLogs -> m Common.PanAadharSelfieDetailsListResp
    buildRespFromHVSdkLogs imagesAvaialbleInLogs DomainHVSdkLogs.HyperVergeSdkLogs {..} = do
      (image1, image2) <- extractImages $ filter ((== Just txnId) . (.workflowTransactionId)) imagesAvaialbleInLogs
      return $
        Common.PanAadharSelfieDetailsListResp
          { transactionId = txnId,
            verificationStatus = convertToVerificationStatus <$> status,
            failureReason = textAsReceived <$> failureReason,
            imageId1 = image1 <&> getId . (.id),
            imageId2 = image2 <&> getId . (.id),
            ..
          }
    buildRemResp :: (MonadThrow m, Log m) => [DImage.Image] -> m Common.PanAadharSelfieDetailsListResp
    buildRemResp imageList = do
      (image1, image2) <- extractImages imageList -- Here logically atleast one image should always come.
      createdAt <- fromMaybeM (InternalError "could not find created_at as Image does not exist !!!!!!") $ image1 <&> (.createdAt) -- these errors will never happen.
      updatedAt <- fromMaybeM (InternalError "could not find updated_at as Image does not exist !!!!!!") $ image1 <&> (.updatedAt) -- these errors will never happen.
      transactionId <- fromMaybeM (InternalError "could not find transactionId as Image does not exist !!!!!!") . join $ image1 <&> (.workflowTransactionId) -- these errors will never happen as all hyperverge workflow captured images have transactionId.
      return $
        Common.PanAadharSelfieDetailsListResp
          { verificationStatus = image1 >>= (show <$>) . (.verificationStatus),
            imageId1 = image1 <&> getId . (.id),
            imageId2 = image2 <&> getId . (.id),
            failureReason = Nothing,
            ..
          }

    extractImages :: (MonadThrow m, Log m) => [DImage.Image] -> m (Maybe DImage.Image, Maybe DImage.Image)
    extractImages [img1, img2] = return (Just img1, Just img2)
    extractImages [img1] = return (Just img1, Nothing)
    extractImages [] = return (Nothing, Nothing)
    extractImages _ = throwError $ InternalError "Document like Pan, aadhaar and selfie cannot have more than 2 images for single transactionId !!!!!!"

    convertToVerificationStatus :: Text -> Text
    convertToVerificationStatus = \case
      "auto_approved" -> "VALID"
      "auto_declined" -> "INVALID"
      "needs_review" -> "MANUAL_VERIFICATION_REQUIRED"
      "user_cancelled" -> "USER_CANCELLED"
      "error" -> "ERROR"
      _ -> "UNKNOWN"

    convertToDomainType :: (MonadThrow m, Log m) => Text -> m DomainDVC.DocumentType
    convertToDomainType docType = case docType of
      "PanCard" -> return DomainDVC.PanCard
      "AadhaarCard" -> return DomainDVC.AadhaarCard
      "ProfilePhoto" -> return DomainDVC.ProfilePhoto
      _ -> throwError $ InvalidDocumentType docType

postDriverBulkSubscriptionServiceUpdate :: ShortId DM.Merchant -> Context.City -> Common.BulkServiceUpdateReq -> Flow APISuccess
postDriverBulkSubscriptionServiceUpdate merchantShortId _opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just _opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let maxBulkSubscriptionDriverIds = fromMaybe 200 (transporterConfig.limitsConfig >>= (.maxBulkSubscriptionDriverIds))
  when (length req.driverIds > maxBulkSubscriptionDriverIds) $ throwError (InvalidRequest "driver ids limit exceeded")
  let services = nub $ map DCommon.mapServiceName (req.serviceNames <> [Common.YATRI_SUBSCRIPTION])
  QDriverInfo.updateServicesEnabled req.driverIds services
  return Success

getDriverPlanDrivers :: ShortId DM.Merchant -> Context.City -> Id Common.Plan -> Flow Common.GetDriversOnPlanRes
getDriverPlanDrivers merchantShortId opCity planId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let planId' = cast @Common.Plan @Plan planId
  plan <- QPlan.findByPrimaryKey planId' >>= fromMaybeM (PlanNotFound planId'.getId)
  unless (plan.merchantOpCityId == merchantOpCityId) $
    throwError (PlanCityMismatch planId'.getId)
  driverIds <- CHDriverPlan.findDriverIdsByPlanId planId' merchantOpCityId
  return $ Common.GetDriversOnPlanRes {driverIds = map (cast @DP.Person @Common.Driver) driverIds}

postDriverPlanMigrate :: ShortId DM.Merchant -> Context.City -> Common.MigratePlanReq -> Flow Common.MigratePlanRes
postDriverPlanMigrate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let currentPlanId = cast @Common.Plan @Plan req.currentPlanId
      newPlanId = cast @Common.Plan @Plan req.newPlanId
  when (null req.driverIds) $
    throwError EmptyDriverIdList
  when (length req.driverIds > 500) $
    throwError DriverIdListExceeded
  currentPlan <- QPlan.findByPrimaryKey currentPlanId >>= fromMaybeM (PlanNotFound currentPlanId.getId)
  newPlan <- QPlan.findByPrimaryKey newPlanId >>= fromMaybeM (PlanNotFound newPlanId.getId)
  when (currentPlanId == newPlanId) $
    throwError SamePlanMigration
  unless (currentPlan.merchantOpCityId == merchantOpCityId) $
    throwError (PlanCityMismatch currentPlanId.getId)
  unless (newPlan.merchantOpCityId == merchantOpCityId) $
    throwError (PlanCityMismatch newPlanId.getId)
  unless (currentPlan.serviceName == newPlan.serviceName) $
    throwError PlanServiceMismatch
  unless (currentPlan.vehicleCategory == newPlan.vehicleCategory) $
    throwError PlanVehicleCategoryMismatch
  when newPlan.isDeprecated $
    throwError (DeprecatedPlanMigration newPlanId.getId)
  let driverIds = nub $ map (cast @Common.Driver @DP.Person) req.driverIds
  results <-
    forM driverIds $ \driverId -> do
      mbDriverPlan <- QDP.findByDriverIdAndServiceName driverId newPlan.serviceName
      case mbDriverPlan of
        Nothing -> return $ Left (cast @DP.Person @Common.Driver driverId, "NOT_ON_PLAN")
        Just dp
          | dp.planId == newPlanId -> return $ Right () -- already migrated (idempotent)
          | dp.planId /= currentPlanId -> return $ Left (cast @DP.Person @Common.Driver driverId, "NOT_ON_CURRENT_PLAN")
          | otherwise -> do
            res <-
              withTryCatch "planMigrate" $
                DTPlan.planSwitchGeneric newPlan.serviceName newPlanId (driverId, merchant.id, merchantOpCityId)
            case res of
              Right _ -> return $ Right ()
              Left err -> do
                logError $ "Plan migrate failed for driverId: " <> driverId.getId <> " error: " <> show err
                return $ Left (cast @DP.Person @Common.Driver driverId, "SWITCH_FAILED")
  let failures = lefts results
      notOnPlanCount = length [() | Left (_, reason) <- results, reason == "NOT_ON_PLAN" || reason == "NOT_ON_CURRENT_PLAN"]
      failCount = length failures - notOnPlanCount
      successCount = length [() | Right _ <- results]
  logInfo $ "Plan migrate completed: " <> show successCount <> " success, " <> show failCount <> " failed, " <> show notOnPlanCount <> " not on current plan"
  return $
    Common.MigratePlanRes
      { success = successCount,
        failed = failCount,
        notOnCurrentPlan = notOnPlanCount,
        failures = map (\(dId, errMsg) -> Common.MigratePlanFailure {driverId = dId, reason = T.pack errMsg}) failures
      }

getDriverStats :: ShortId DM.Merchant -> Context.City -> Maybe (Id Common.Driver) -> Maybe Day -> Maybe Day -> Text -> Flow Common.DriverStatsRes
getDriverStats merchantShortId opCity mbEntityId mbFromDate mbToDate requestorId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  whenJust mbEntityId $ \e_Id -> do
    let entityId = cast @Common.Driver @DP.Person e_Id
    when (entityId.getId /= requestorId) $ do
      entities <- QPerson.findAllByPersonIdsAndMerchantOpsCityId [Id requestorId, entityId] merchantOpCityId
      entity <- find (\e -> e.id == entityId) entities & fromMaybeM (PersonDoesNotExist entityId.getId)
      -- If requestor is not found at BPP (e.g. Admin), allow; only fleet/operator exist at BPP
      whenJust (find (\e -> e.id == Id requestorId) entities) $ \requestor -> do
        isValid <- isAssociationBetweenTwoPerson requestor entity
        unless isValid $ throwError AccessDenied

  let personId = cast @Common.Driver @DP.Person $ fromMaybe (Id requestorId) mbEntityId
  DDriver.findOnboardedDriversOrFleets personId merchantOpCityId mbFromDate mbToDate

-- | FY / quarter earnings for a driver or fleet owner, read from the
-- driver_fy_earnings accumulator.
--
--   netEarnings = Total Ride Fare - GST - TDS      (what the driver takes home)
--
-- The TDS base (Total Ride Fare - GST) is not returned; it is netEarnings +
-- tdsDeducted if a caller needs it.
--
-- Omit @quarter@ for the whole financial year; pass 1..4 for a single quarter.
getDriverFyEarnings :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Int -> Id Common.Driver -> Text -> Flow Common.FyEarningsRes
getDriverFyEarnings merchantShortId opCity mbQuarter financialYear entityId requestorId = do
  SDFE.validateQuarter mbQuarter
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  -- entityId is a person id: a driver, or a fleet owner. The accumulator is
  -- keyed on personId, so both resolve the same way.
  let personId = cast @Common.Driver @DP.Person entityId
  entities <- QPerson.findAllByPersonIdsAndMerchantOpsCityId [Id requestorId, personId] merchantOpCityId
  person <- find (\e -> e.id == personId) entities & fromMaybeM (PersonDoesNotExist personId.getId)
  -- If requestor is not found at BPP (e.g. Admin), allow; only fleet/operator exist at BPP
  whenJust (find (\e -> e.id == Id requestorId) entities) $ \requestor -> do
    isValid <- canReadFyEarnings requestor person
    unless isValid $ throwError AccessDenied
  rows <- SDFE.getFyEarningsRows personId financialYear mbQuarter
  let quarters =
        map
          ( \r ->
              Common.FyQuarterEarnings
                { quarter = r.quarter,
                  netEarnings = r.netEarningsTotal,
                  tdsDeducted = r.tdsAmountTotal
                }
          )
          rows
  pure
    Common.FyEarningsRes
      { financialYear = financialYear,
        quarters = quarters,
        totalNetEarnings = sum (map (.netEarnings) quarters),
        totalTdsDeducted = sum (map (.tdsDeducted) quarters)
      }

canReadFyEarnings :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => DP.Person -> DP.Person -> m Bool
canReadFyEarnings requestor target
  | requestor.id == target.id = pure True
  | otherwise = case (requestor.role, target.role) of
    (DP.OPERATOR, DP.DRIVER) -> checkDriverOperatorAssociation target.id requestor.id
    _ -> pure (requestor.role == DP.ADMIN)

isAssociationWithDriver :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => DP.Person -> DP.Person -> m Bool
isAssociationWithDriver requestedPersonDetails driverDetails =
  case (requestedPersonDetails.role, driverDetails.role) of
    (DP.OPERATOR, DP.DRIVER) -> checkDriverOperatorAssociation driverDetails.id requestedPersonDetails.id
    (DP.FLEET_OWNER, DP.DRIVER) -> checkFleetDriverAssociation requestedPersonDetails.id driverDetails.id
    (DP.FLEET_BUSINESS, DP.DRIVER) -> checkFleetDriverAssociation requestedPersonDetails.id driverDetails.id
    (requestorRole, _)
      | requestorRole `elem` [DP.FLEET_OWNER, DP.FLEET_BUSINESS] -> pure $ requestedPersonDetails.id == driverDetails.id
    _ -> return False

getDriverEarnings :: ShortId DM.Merchant -> Context.City -> Day -> Day -> Common.EarningType -> Id Common.Driver -> Text -> Flow Common.EarningPeriodStatsRes
getDriverEarnings merchantShortId opCity from to earningType dId requestorId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let driverId = cast @Common.Driver @DP.Person dId
  entities <- QPerson.findAllByPersonIdsAndMerchantOpsCityId [Id requestorId, driverId] merchantOpCityId
  driver <- find (\e -> e.id == driverId) entities & fromMaybeM (PersonDoesNotExist driverId.getId)
  -- If requestor is not found at BPP (e.g. Admin), allow; only fleet/operator exist at BPP
  whenJust (find (\e -> e.id == Id requestorId) entities) $ \requestor -> do
    isValid <- isAssociationWithDriver requestor driver
    unless isValid $ throwError AccessDenied
  DDriver.getEarnings (driverId, merchant.id, merchantOpCityId) from to earningType

---------------------------------------------------------------------
postDriverTdsRateUpdate :: ShortId DM.Merchant -> Context.City -> Common.UpdateTdsRateReq -> Flow APISuccess
postDriverTdsRateUpdate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let Common.UpdateTdsRateReq {ownerType, ownerId, tdsRate} = req
  let personId = cast @Dashboard.Common.Person @DP.Person ownerId
  person <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)

  unless (merchant.id == person.merchantId && merchantOpCityId == person.merchantOperatingCityId) $
    throwError (PersonDoesNotExist personId.getId)

  case (ownerType :: Common.TdsOwnerType) of
    Common.DRIVER -> do
      _ <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound
      STds.setTdsRateValidatedFor merchantOpCityId personId False tdsRate
    Common.FLEET_OWNER -> do
      _ <- QFOI.findByPrimaryKey personId >>= fromMaybeM (FleetOwnerNotFound personId.getId)
      STds.setTdsRateValidatedFor merchantOpCityId personId True tdsRate
  pure Success

---------------------------------------------------------------------
-- Update merchant for a driver (handles duplicate driver migration)
postDriverUpdateMerchant :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdateDriverMerchantReq -> Flow APISuccess
postDriverUpdateMerchant merchantShortId _opCity reqDriverId req = do
  _ <- findMerchantByShortId merchantShortId
  let personId = cast @Common.Driver @DP.Person reqDriverId
  let newMerchantId = cast @Dashboard.Common.Merchant @DM.Merchant req.newMerchantId
  let newMerchantOperatingCityId = cast @Dashboard.Common.MerchantOperatingCity @DMOC.MerchantOperatingCity req.newMerchantOperatingCityId

  -- Find the person to migrate (ny-bt entry)
  person <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  let mobileNumberHash = person.mobileNumber <&> (.hash)

  -- Check if person already has the new merchantId (nothing to do)
  when (person.merchantId == newMerchantId) $
    throwError $ InvalidRequest "Driver already belongs to the target merchant"

  -- Find driver information for the ny-bt entry
  nyDriverInfo <- QDriverInfo.findById (cast personId) >>= fromMaybeM DriverInfoNotFound
  let nyEnabled = nyDriverInfo.enabled

  -- Find duplicate entry with same mobile number and new merchantId (bt-bt entry)
  mbDuplicatePerson <- case mobileNumberHash of
    Nothing -> pure Nothing
    Just hash -> QPerson.findByMobileNumberAndMerchant hash newMerchantId

  case mbDuplicatePerson of
    Nothing ->
      -- Case 5: ny-bt enabled, no bt-bt entry -> migrate
      if nyEnabled
        then do
          logTagInfo "postDriverUpdateMerchant" $ "Case 5: Migrating driver " <> show personId <> " to new merchant (no duplicate found)"
          updateMerchantInAllTables personId newMerchantId newMerchantOperatingCityId
          pure Success
        else throwError $ InvalidRequest "Cannot migrate: Driver is not enabled and no duplicate entry exists"
    Just duplicatePerson -> do
      -- Get driver info for bt-bt entry
      btDriverInfo <- QDriverInfo.findById (cast duplicatePerson.id) >>= fromMaybeM DriverInfoNotFound
      let btEnabled = btDriverInfo.enabled

      case (nyEnabled, btEnabled) of
        (True, True) ->
          -- Case 1: Both enabled -> do nothing, return error
          throwError $ InvalidRequest "Cannot migrate: Both old and new merchant entries are enabled. We won't migrate it as the driver has already migrated to the new merchant."
        (False, False) ->
          -- Case 2: Both disabled -> do nothing, return error
          throwError $ InvalidRequest "Cannot migrate: Both old and new merchant entries are disabled. When driver logs in he will be using the Bharat Taxi merchant automatically."
        (True, False) -> do
          -- Case 3: ny-bt enabled, bt-bt disabled -> delete bt-bt first, then migrate ny-bt to bt
          -- IMPORTANT: Delete duplicate FIRST to avoid unique constraint violation on Person table
          -- (unique constraint on role, mobile_number_hash, mobile_country_code, merchant_id)
          logTagInfo "postDriverUpdateMerchant" $ "Case 3: Deleting duplicate " <> show duplicatePerson.id <> " and migrating driver " <> show personId <> " to new merchant"
          void $ DeleteDriver.deleteDriver merchantShortId duplicatePerson.id
          updateMerchantInAllTables personId newMerchantId newMerchantOperatingCityId
          pure Success
        (False, True) ->
          -- Case 4: ny-bt disabled, bt-bt enabled -> do nothing, return error
          throwError $ InvalidRequest "Cannot migrate: Old merchant entry is disabled but new merchant entry is enabled. The new entry should be used."

-- Helper function to update merchant in all affected tables
-- NOTE: Person table is updated LAST to allow for retry on failure
-- (if Person is updated first and child tables fail, retry would be blocked by the merchantId check)
updateMerchantInAllTables :: Id DP.Person -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
updateMerchantInAllTables personId merchantId merchantOperatingCityId = do
  -- Update DriverInformation table
  QDriverInfo.updateMerchantIdAndCityIdByDriverId personId merchantId merchantOperatingCityId

  -- Update Vehicle table
  QVehicle.updateMerchantIdAndCityIdByDriverId personId merchantId (Just $ getId merchantOperatingCityId)

  -- Update DailyStats table
  QDailyStats.updateMerchantIdAndCityIdByDriverId (Just merchantId) (Just merchantOperatingCityId) personId

  -- Update AadhaarCard table
  QAadhaarCard.updateMerchantIdAndCityIdByDriverId merchantId merchantOperatingCityId personId

  -- Update IdfyVerification table
  QIdfyVerification.updateMerchantIdAndCityIdByDriverId (Just merchantId) (Just merchantOperatingCityId) personId

  -- Update Image table
  QImage.updateMerchantIdAndCityIdByPersonId merchantId (Just merchantOperatingCityId) personId

  -- Update DriverReferral table
  QDriverReferral.updateMerchantIdAndCityIdByDriverId (Just merchantId) (Just merchantOperatingCityId) personId

  -- Update DriverLicense table (only has merchantId)
  QDriverLicense.updateMerchantIdByDriverId (Just merchantId) personId

  -- Update DriverPanCard table
  QPanCard.updateMerchantIdAndCityIdByDriverId (Just merchantId) (Just merchantOperatingCityId) personId

  -- Update DriverPlan table
  QDP.updateMerchantIdAndCityIdByDriverId merchantId merchantOperatingCityId personId

  -- Update DriverProfileQuestions table (only has merchantOperatingCityId in Beam type)
  QDriverProfileQuestions.updateMerchantOperatingCityIdByDriverId merchantOperatingCityId personId

  -- Update HyperVergeSdkLogs table
  QHyperVergeSdkLogs.updateMerchantIdAndCityIdByDriverId merchantId merchantOperatingCityId personId

  -- Update HyperVergeVerification table
  QHyperVergeVerification.updateMerchantIdAndCityIdByDriverId (Just merchantId) (Just merchantOperatingCityId) personId

  -- Update VehicleRegistrationCertificate table (child table, update before association)
  rcAssociations <- QDriverRCAssociation.findAllByDriverId personId
  logTagInfo "updateMerchantInAllTables" $ "VRC update: driverId=" <> getId personId <> ", rcCount=" <> show (length rcAssociations) <> ", rcIds=" <> show (map (getId . (.rcId) . fst) rcAssociations)
  forM_ rcAssociations $ \(assoc, _) -> do
    logTagInfo "updateMerchantInAllTables" $ "Updating VRC: driverId=" <> getId personId <> ", rcId=" <> getId assoc.rcId
    RCQuery.updateMerchantIdAndCityIdById (Just merchantId) (Just merchantOperatingCityId) assoc.rcId

  -- Update DriverRCAssociation table (after VRC since VRC is child table)
  QDriverRCAssociation.updateMerchantIdAndCityIdByDriverId (Just merchantId) (Just merchantOperatingCityId) personId

  -- Update Person table LAST (allows retry if earlier updates fail)
  QPerson.updateMerchantIdAndCityId personId merchantId merchantOperatingCityId

  logTagInfo "updateMerchantInAllTables" $ "Updated merchant for driver " <> show personId <> " in all tables"

---------------------------------------------------------------------
postDriverVehicleAppendSelectedServiceTiers :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.AppendSelectedServiceTiersReq -> Flow APISuccess
postDriverVehicleAppendSelectedServiceTiers merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  forM_ req.selected_service_tiers $ \serviceTier ->
    CQVST.findByServiceTierTypeAndCityId serviceTier merchantOpCityId Nothing >>= fromMaybeM (VehicleServiceTierNotFound $ show serviceTier)
  vehicle <- QVehicle.findById personId >>= fromMaybeM (VehicleDoesNotExist personId.getId)
  let currentTiers = ownValue vehicle.selectedServiceTiers
      newTiers = nub $ currentTiers ++ req.selected_service_tiers
  QVehicle.updateSelectedServiceTiers newTiers personId
  logTagInfo "dashboard -> appendSelectedServiceTiers : " (show personId <> " added tiers: " <> show req.selected_service_tiers)
  pure Success

---------------------------------------------------------------------
postDriverVehicleRemoveSelectedServiceTiers :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.RemoveSelectedServiceTiersReq -> Flow APISuccess
postDriverVehicleRemoveSelectedServiceTiers merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  vehicle <- QVehicle.findById personId >>= fromMaybeM (VehicleDoesNotExist personId.getId)
  let newTiers = filter (`notElem` req.selected_service_tiers) (ownValue vehicle.selectedServiceTiers)
  QVehicle.updateSelectedServiceTiers newTiers personId
  logTagInfo "dashboard -> removeSelectedServiceTiers : " (show personId <> " removed tiers: " <> show req.selected_service_tiers)
  pure Success

---------------------------------------------------------------------
postDriverVehicleUpsertSelectedServiceTiers :: ShortId DM.Merchant -> Context.City -> Maybe Bool -> Common.UpsertDriverServiceTiersCsvReq -> Flow APISuccess
postDriverVehicleUpsertSelectedServiceTiers merchantShortId opCity mbRemove req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  csvData <- readCsvAndGetDriverServiceTiers req.file

  results <- forM csvData $ \row -> do
    withTryCatch "processDriverServiceTierRow" (processRow merchant merchantOpCityId row)

  let successCount = length [() | Right _ <- results]
      failureCount = length [() | Left _ <- results]

  logTagInfo
    "dashboard -> upsertSelectedServiceTiers : "
    ("Processed " <> show (length csvData) <> " rows. Success: " <> show successCount <> ", Failures: " <> show failureCount)

  pure Success
  where
    readCsvAndGetDriverServiceTiers :: FilePath -> Flow [Dashboard.Common.DriverServiceTiersCsvRow]
    readCsvAndGetDriverServiceTiers csvFile = do
      csvData <- liftIO $ BS.readFile csvFile
      case decodeByName (LBS.fromStrict csvData) :: Either String (V.Vector BS.ByteString, V.Vector Dashboard.Common.DriverServiceTiersCsvRow) of
        Left err -> throwError (InvalidRequest $ "CSV parsing error: " <> show err)
        Right (_, v) -> pure $ V.toList v

    processRow :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Dashboard.Common.DriverServiceTiersCsvRow -> Flow ()
    processRow merchant merchantOpCityId (Dashboard.Common.DriverServiceTiersCsvRow driverIdText serviceTiersText) = do
      serviceTiers <- case parseServiceTiers serviceTiersText of
        Left err -> throwError (InvalidRequest $ "Failed to parse service tiers for driver " <> driverIdText <> ": " <> err)
        Right tiers -> pure tiers

      let driverId = Id driverIdText :: Id Common.Driver
          personId = cast @Common.Driver @DP.Person driverId

      driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
      unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $
        throwError (PersonDoesNotExist personId.getId)

      if mbRemove == Just True
        then do
          let removeReq = Common.RemoveSelectedServiceTiersReq {selected_service_tiers = serviceTiers}
          void $ postDriverVehicleRemoveSelectedServiceTiers merchant.shortId opCity driverId removeReq
          logTagInfo
            "dashboard -> upsertSelectedServiceTiers : "
            ("Removed tiers from driver " <> driverIdText <> " : " <> show serviceTiers)
        else do
          let appendReq = Common.AppendSelectedServiceTiersReq {selected_service_tiers = serviceTiers}
          void $ postDriverVehicleAppendSelectedServiceTiers merchant.shortId opCity driverId appendReq

          logTagInfo
            "dashboard -> upsertSelectedServiceTiers : "
            ("Updated driver " <> driverIdText <> " with tiers: " <> show serviceTiers)

    parseServiceTiers :: Text -> Either Text [Dashboard.Common.ServiceTierType]
    parseServiceTiers tiersText = do
      let tiersList = map T.strip $ T.splitOn "," tiersText
      mapM parseServiceTier tiersList

    parseServiceTier :: Text -> Either Text Dashboard.Common.ServiceTierType
    parseServiceTier tierText =
      case readMaybe (T.unpack tierText) of
        Just tier -> Right tier
        Nothing -> Left $ "Invalid service tier: " <> tierText

getDriverAirportPreference :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Maybe Text -> Maybe Text -> Flow Common.AirportPreferenceRes
getDriverAirportPreference merchantShortId _opCity mbPhoneNumber mbVehicleNumber mbSpecialZoneId = do
  merchant <- findMerchantByShortId merchantShortId
  driver <- case (mbPhoneNumber, mbVehicleNumber) of
    (Just phoneNumber, _) -> do
      mobileNumberHash <- getDbHash phoneNumber
      QPerson.findByMobileNumberAndMerchantAndRole "+91" mobileNumberHash merchant.id DP.DRIVER >>= fromMaybeM (InvalidRequest "Person not found")
    (_, Just vehicleNumber) -> do
      vehicle <- QVehicle.findByRegistrationNo vehicleNumber >>= fromMaybeM (VehicleDoesNotExist vehicleNumber)
      unless (vehicle.merchantId == merchant.id) $ throwError (VehicleDoesNotExist vehicleNumber)
      QPerson.findById vehicle.driverId >>= fromMaybeM (PersonDoesNotExist vehicle.driverId.getId)
    _ -> throwError $ InvalidRequest "Either phoneNumber or vehicleNumber must be provided"
  driverInfo <- B.runInReplica $ QDriverInfo.findById driver.id >>= fromMaybeM DriverInfoNotFound
  now <- getCurrentTime
  effectiveRestriction <- QDriverInfo.resolveAirportRestriction now driverInfo
  let effBlockExpiry = if effectiveRestriction == DrInfo.BLOCKED then driverInfo.airportBlockExpiryTime else Nothing
  blockHistory <- forM mbSpecialZoneId $ \specialZoneId -> do
    history <- QDBT.findByDriverIdAndSpecialZoneId (cast driver.id) (Just specialZoneId)
    pure $ map toHistoryItem $ sortOn (Down . (\h -> h.reportedAt)) history
  pure
    Common.AirportPreferenceRes
      { driverId = cast driver.id,
        driverName = driver.firstName <> maybe "" (" " <>) driver.lastName,
        enableForAirport = castAirportRestrictionToCommon effectiveRestriction,
        blockExpiryTime = effBlockExpiry,
        blockHistory = blockHistory
      }
  where
    castAirportRestrictionToCommon :: DrInfo.AirportRestrictionType -> Common.AirportRestrictionType
    castAirportRestrictionToCommon DrInfo.ENABLED = Common.ENABLED
    castAirportRestrictionToCommon DrInfo.DISABLED = Common.DISABLED
    castAirportRestrictionToCommon DrInfo.BLOCKED = Common.BLOCKED
    toHistoryItem :: DTDBT.DriverBlockTransactions -> Common.AirportBlockHistoryItem
    toHistoryItem h =
      Common.AirportBlockHistoryItem
        { blockReason = textAsReceived <$> h.blockReason,
          blockLiftTime = h.blockLiftTime,
          blockedBy = h.requestorId,
          actionType = show <$> h.actionType,
          reportedAt = h.reportedAt
        }

postDriverAirportPreference :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.AirportPreferenceReq -> Flow APISuccess
postDriverAirportPreference merchantShortId opCity driverId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  setAirportPreference merchant merchantOpCityId driverId req
  pure Success

postDriverBulkAirportBlock :: ShortId DM.Merchant -> Context.City -> Text -> Text -> Common.BulkAirportBlockReq -> Flow Common.BulkBlockRes
postDriverBulkAirportBlock merchantShortId opCity requestorId _requestorName req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  csvData <- liftIO $ BS.readFile req.file
  rows <- case decodeByName (LBS.fromStrict csvData) :: Either String (Header, V.Vector Common.BulkAirportBlockCsvRow) of
    Left err -> throwError (InvalidRequest $ "Invalid CSV: " <> T.pack err)
    Right (_, v) -> pure (V.toList v)
  when (null rows) $ throwError (InvalidRequest "CSV has no driver rows")
  when (length rows > maxBulkBlockDriverIds) $ throwError (InvalidRequest $ "driver ids limit exceeded, max allowed: " <> show maxBulkBlockDriverIds)
  now <- getCurrentTime
  results <- forM rows $ \row -> do
    let reqDriverId = Id row.driverId
    let isBlock = row.enableForAirport == Common.BLOCKED
    let blockedDays = if isBlock then row.blockedDays else Nothing
    let airportReq =
          Common.AirportPreferenceReq
            { enableForAirport = row.enableForAirport,
              blockReason = if isBlock then row.blockReason else Nothing,
              blockExpiryTime = blockedDays <&> \days -> addUTCTime (fromIntegral days * 24 * 3600) now,
              specialZoneId = req.specialZoneId,
              requestorId = Just requestorId
            }
    res <- withTryCatch "bulkAirportBlockDriver" $ do
      when (maybe False (<= 0) blockedDays) $
        throwError (InvalidRequest "blockedDays must be greater than 0, or blank for a permanent block")
      setAirportPreference merchant merchantOpCityId reqDriverId airportReq
    case res of
      Left err -> do
        logInfo $ "bulkAirportBlock: failed for driver " <> reqDriverId.getId <> ": " <> T.pack (show err)
        pure $ Left Common.BulkBlockFailedItem {driverId = reqDriverId, errorMessage = T.pack (show err)}
      Right _ -> pure $ Right ()
  let failedItems = [failedItem | Left failedItem <- results]
  pure $
    Common.BulkBlockRes
      { success = length results - length failedItems,
        failed = length failedItems,
        failedItems = failedItems
      }

setAirportPreference :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id Common.Driver -> Common.AirportPreferenceReq -> Flow ()
setAirportPreference merchant merchantOpCityId driverId req = do
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  now <- getCurrentTime
  when (req.enableForAirport == Common.BLOCKED) $ do
    driverInfo <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound
    effective <- QDriverInfo.resolveAirportRestriction now driverInfo
    when (effective == DrInfo.BLOCKED) $ throwError DriverAirportAlreadyBlocked
  let airportLogInfo =
        QDriverInfo.AirportBlockLogInfo
          { blockedBy = DTDBT.Dashboard,
            reason = if req.enableForAirport == Common.BLOCKED then req.blockReason else Just "MANUAL_UNBLOCK",
            specialZoneId = req.specialZoneId,
            requestorId = req.requestorId,
            merchantId = merchant.id,
            merchantOperatingCityId = merchantOpCityId
          }
  QDriverInfo.updateAirportSwitch (castAirportRestrictionToDomain req.enableForAirport) req.blockExpiryTime (Just airportLogInfo) personId
  when (req.enableForAirport == Common.BLOCKED) $
    whenJust req.blockExpiryTime $ \expiry ->
      JC.createJobIn @_ @'UnblockAirportDriver (Just merchant.id) (Just merchantOpCityId) (diffUTCTime expiry now) $
        UnblockAirportDriverRequestJobData {driverId = cast personId, specialZoneId = req.specialZoneId}
  let mbAirportBlockValidityHours = req.blockExpiryTime <&> \expiry -> Hours (floor (diffUTCTime expiry now / 3600))
  let airportDisabledTag = Yudhishthira.addTagExpiry (Yudhishthira.mkTagNameValue (LYT.TagName "AirportRides") (LYT.TextValue "Disabled")) mbAirportBlockValidityHours now
  let withoutTag = Yudhishthira.removeTagNameValue driver.driverTag airportDisabledTag
  let updatedTags = if req.enableForAirport == Common.ENABLED then withoutTag else withoutTag <> [airportDisabledTag]
  unless (Just (Yudhishthira.showRawTags updatedTags) == (Yudhishthira.showRawTags <$> driver.driverTag)) $
    QPerson.updateDriverTag (Just updatedTags) personId
  logTagInfo "dashboard -> updateAirportPreference : " (show personId)
  where
    castAirportRestrictionToDomain :: Common.AirportRestrictionType -> DrInfo.AirportRestrictionType
    castAirportRestrictionToDomain Common.ENABLED = DrInfo.ENABLED
    castAirportRestrictionToDomain Common.DISABLED = DrInfo.DISABLED
    castAirportRestrictionToDomain Common.BLOCKED = DrInfo.BLOCKED

---------------------------------------------------------------------
getDriverSearchRequestStats :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Maybe Day -> Maybe Day -> Flow Common.DriverSearchRequestStatsRes
getDriverSearchRequestStats merchantShortId opCity driverId mbFromDate mbToDate = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person driverId
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $
    throwError (PersonDoesNotExist personId.getId)
  now <- getCurrentTime
  let today = utctDay now
      maxWindowDays = 30
      defaultFromDay = addDays (negate maxWindowDays) today
      fromDay = fromMaybe defaultFromDay mbFromDate
      toDay = fromMaybe today mbToDate
  when (toDay < fromDay) $
    throwError $ InvalidRequest "toDate must be >= fromDate"
  when (diffDays toDay fromDay > maxWindowDays) $
    throwError $ InvalidRequest ("Date range cannot exceed " <> show maxWindowDays <> " days")
  let from = UTCTime fromDay 0
      to = UTCTime (addDays 1 toDay) 0
  rows <- CHSearchRequestForDriver.findSearchRequestStatsByDay personId from to
  pure $ Common.DriverSearchRequestStatsRes {stats = map toStats rows}
  where
    toStats (day, mbResp, cnt) =
      Common.DriverSearchRequestDailyStats
        { day = day,
          response = castResponse <$> mbResp,
          count = cnt
        }
    castResponse :: DI.SearchRequestForDriverResponse -> Common.SearchRequestForDriverResponse
    castResponse DI.Accept = Common.Accept
    castResponse DI.Reject = Common.Reject
    castResponse DI.Pulled = Common.Pulled

getDriverIdentityInfo ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Dashboard.Common.Driver ->
  Text ->
  Flow Common.DriverIdentityInfoRes
getDriverIdentityInfo merchantShortId _opCity driverId requestorId = do
  _ <- findMerchantByShortId merchantShortId
  let personId = cast driverId
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  mbRequestor <- QPerson.findById (Id requestorId)
  whenJust mbRequestor $ \requestor -> do
    isValid <- isAssociationBetweenTwoPerson requestor driver
    unless isValid $ throwError AccessDenied
  driverInfo <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound
  mbIdentityInfo <- QDII.findByDriverId personId
  let info = DIInfo.getIdentityInfo mbIdentityInfo driverInfo
  pure
    Common.DriverIdentityInfoRes
      { driverId = driverId,
        nomineeName = info.nomineeName,
        nomineeRelationship = info.nomineeRelationship,
        nomineeDob = info.nomineeDob,
        address = info.address,
        addressDocumentType = castToCommon <$> info.addressDocumentType,
        addressState = info.addressState
      }

getDriverCourtRecordReport ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Dashboard.Common.Driver ->
  Text ->
  Flow Common.CourtRecordReportRes
getDriverCourtRecordReport merchantShortId opCity driverId requestorId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast driverId
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  mbRequestor <- QPerson.findById (Id requestorId)
  whenJust mbRequestor $ \requestor -> do
    isValid <- isAssociationBetweenTwoPerson requestor driver
    unless isValid $ throwError AccessDenied
  mbCourtRecord <- (>>= (.courtRecord)) <$> QDII.findByDriverId personId
  reportLink <- maybe (pure Nothing) CourtRecordCheck.reportUrl mbCourtRecord >>= fromMaybeM (InvalidRequest "No court record report for this driver")
  pure Common.CourtRecordReportRes {url = reportLink}

postDriverIdentityInfoUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Dashboard.Common.Driver ->
  Text ->
  Common.UpdateDriverIdentityInfoReq ->
  Flow APISuccess
postDriverIdentityInfoUpdate merchantShortId opCity driverId requestorId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast driverId
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  mbRequestor <- QPerson.findById (Id requestorId)
  whenJust mbRequestor $ \requestor -> do
    isValid <- isAssociationBetweenTwoPerson requestor driver
    unless isValid $ throwError AccessDenied
  driverInfo <- QDriverInfo.findById personId >>= fromMaybeM DriverInfoNotFound
  Redis.withWaitAndLockRedis (DIInfo.driverIdentityInfoLockKey personId) 10 50000 $ do
    mbExisting <- QDII.findByDriverId personId
    void $
      DIInfo.upsertDriverIdentityInfo
        mbExisting
        personId
        merchant.id
        merchantOpCityId
        driverInfo
        req.nomineeName
        req.nomineeRelationship
        req.nomineeDob
        req.address
        (castFromCommon <$> req.addressDocumentType)
        req.addressState
        Nothing
        Nothing
        Nothing
  pure Success

postDriverGovtSchemeUpsert :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Common.UpdateDriverGovtSchemeReq -> Flow APISuccess
postDriverGovtSchemeUpsert merchantShortId opCity reqDriverId req = do
  runRequestValidation Common.validateUpdateDriverGovtSchemeReq req
  let hasNpsNumbers = isJust req.pranNumber || isJust req.panNumber
  when (hasNpsNumbers == isJust req.uanNumber) $
    throwError (InvalidRequest "Send either pranNumber and panNumber, or uanNumber")
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  mbPranNumber <- traverse encrypt req.pranNumber
  mbPanNumber <- traverse encrypt req.panNumber
  mbUanNumber <- traverse encrypt req.uanNumber
  let personId = cast @Common.Driver @DP.Person reqDriverId
  SGovtScheme.withLockedDriver personId $ \driver -> do
    unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
    when hasNpsNumbers $ do
      mbNpsScheme <- QDriverGovtScheme.findByDriverIdAndScheme personId DGS.NPS
      case mbNpsScheme of
        Just npsScheme -> do
          when (npsScheme.consentStatus == Just DGS.DECLINED) $ throwError (InvalidRequest "Driver has rejected NPS consent")
          QDriverGovtScheme.updateByPrimaryKey
            npsScheme
              { DGS.consentStatus = Just DGS.GIVEN,
                DGS.pranNumber = mbPranNumber <|> npsScheme.pranNumber,
                DGS.panNumber = mbPanNumber <|> npsScheme.panNumber
              }
        Nothing -> createGovtScheme driver DGS.NPS (Just DGS.GIVEN) mbPranNumber mbPanNumber Nothing
    when (isJust mbUanNumber) $ do
      mbEshramScheme <- QDriverGovtScheme.findByDriverIdAndScheme personId DGS.ESHRAM
      case mbEshramScheme of
        Just eshramScheme -> QDriverGovtScheme.updateByPrimaryKey eshramScheme {DGS.uanNumber = mbUanNumber}
        Nothing -> createGovtScheme driver DGS.ESHRAM Nothing Nothing Nothing mbUanNumber
  pure Success
  where
    createGovtScheme :: DP.Person -> DGS.GovtScheme -> Maybe DGS.SchemeConsentStatus -> Maybe (EncryptedHashed Text) -> Maybe (EncryptedHashed Text) -> Maybe (EncryptedHashed Text) -> Flow ()
    createGovtScheme driver scheme consentStatus pranNumber panNumber uanNumber = do
      now <- getCurrentTime
      schemeId <- generateGUID
      QDriverGovtScheme.create
        DGS.DriverGovtScheme
          { id = schemeId,
            driverId = driver.id,
            scheme = scheme,
            consentStatus = consentStatus,
            pranNumber = pranNumber,
            uanNumber = uanNumber,
            panNumber = panNumber,
            merchantId = driver.merchantId,
            merchantOperatingCityId = driver.merchantOperatingCityId,
            createdAt = now,
            updatedAt = now
          }

postDriverAssociationChange :: ShortId DM.Merchant -> Context.City -> Text -> Text -> Common.ChangeAssociationReq -> Flow APISuccess
postDriverAssociationChange merchantShortId opCity requestorId subjectId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  case req.changeType of
    Common.ChangeFleetDriver -> throwError (InvalidRequest "ChangeFleetDriver is not supported via this API; use the fleet driver removal API instead")
    _ -> do
      operatorCode <- fromMaybeM (InvalidRequest "newOperatorCode is required") req.newOperatorCode
      let changeType = case req.changeType of
            Common.ChangeFleetOperator -> SA.ChangeFleetOperator
            _ -> SA.ChangeDriverOperator
      mbLinkedOperator <- SA.performAssociationChange merchant merchantOpCity requestorId subjectId operatorCode changeType
      whenJust mbLinkedOperator $ \operator ->
        DOR.reassignDriverReferredByOperator merchantOpCity.id (Id subjectId) operator.id
  pure Success

postDriverMembershipFeeCreate :: ShortId DM.Merchant -> Context.City -> Common.MembershipFeeCreateReq -> Flow PaymentTypes.CreateOrderResp
postDriverMembershipFeeCreate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let Common.MembershipFeeCreateReq {..} = req
      applicationReq = MembershipAPI.MembershipApplicationReq {..}
  DMembership.submitMembershipApplication (Id driverId) merchant.id merchantOpCityId applicationReq (Just amount)

maxLinkedDriversPerRc :: Int
maxLinkedDriversPerRc = 50

getDriverLinkedRcDrivers :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Maybe Text -> Flow Common.LinkedRcDriversRes
getDriverLinkedRcDrivers merchantShortId opCity mbRcNumber mbDriverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  certificates <- case (mbRcNumber, mbDriverId) of
    (Just rcNumber, _) -> do
      certificate <- RCQuery.findLastVehicleRCWrapper rcNumber >>= fromMaybeM (VehicleNotFound rcNumber)
      pure [certificate]
    (Nothing, Just driverIdText) -> do
      let personId = Id driverIdText :: Id DP.Person
      driver <- B.runInReplica (QPerson.findById personId) >>= fromMaybeM (PersonDoesNotExist driverIdText)
      unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist driverIdText)
      driverCertificates <- map snd <$> QDRCA.findAllByDriverId personId
      pure $ HM.elems $ HM.fromList [(certificate.id.getId, certificate) | certificate <- driverCertificates]
    (Nothing, Nothing) -> throwError $ InvalidRequest "rcNumber or driverId is required"
  items <- mapM (buildLinkedRcItem merchant.id) certificates
  pure Common.LinkedRcDriversRes {rcs = items}

buildLinkedRcItem :: Id DM.Merchant -> VehicleRegistrationCertificate -> Flow Common.LinkedRcItem
buildLinkedRcItem merchantId certificate = do
  now <- getCurrentTime
  certificateNumber <- decrypt certificate.certificateNumber
  associations <- QDRCA.findAllByRCIdWithLimit certificate.id (maxLinkedDriversPerRc + 1)
  let linkedDriverIds = take maxLinkedDriversPerRc $ nub (map (.driverId) associations)
  linkedPersons <- QPerson.findAllByPersonIdsAndMerchantId merchantId (map (.getId) linkedDriverIds)
  linkedDriverInfos <- QDriverInfo.findAllByDriverIds (map (.getId) linkedDriverIds)
  let personById = HM.fromList [(person.id.getId, person) | person <- linkedPersons]
      blockedById = HM.fromList [(info.driverId.getId, info.blocked) | info <- linkedDriverInfos]
      buildLinkedDriver linkedDriverId = do
        association <- listToMaybe (filter (\candidate -> candidate.driverId == linkedDriverId) associations)
        person <- HM.lookup linkedDriverId.getId personById
        pure
          Common.LinkedRcDriver
            { driverId = cast linkedDriverId,
              name = Just $ T.strip (person.firstName <> maybe "" (" " <>) person.lastName),
              isRcActive = association.isRcActive && maybe True (> now) association.associatedTill,
              associatedOn = association.associatedOn,
              associatedTill = association.associatedTill,
              isDriverBlocked = fromMaybe False (HM.lookup linkedDriverId.getId blockedById)
            }
  pure
    Common.LinkedRcItem
      { rcNumber = certificateNumber,
        isBlocked = certificate.isBlocked == Just True,
        hasMoreDrivers = length associations > maxLinkedDriversPerRc,
        drivers = mapMaybe buildLinkedDriver linkedDriverIds
      }

findDriverForLoginLimit :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow (DP.Person, [(Common.LoginLimitKind, Text, SWT.SlidingWindowOptions, Int)])
findDriverForLoginLimit merchantShortId opCity reqDriverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let personId = cast @Common.Driver @DP.Person reqDriverId
  driver <- B.runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  unless (merchant.id == driver.merchantId && merchantOpCityId == driver.merchantOperatingCityId) $ throwError (PersonDoesNotExist personId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let phoneLimits = case (.hash) <$> driver.mobileNumber >>= LoginLimit.phoneHashText of
        Nothing -> []
        Just phoneHash ->
          [ (kind, DReg.mkPhoneAuthCounterKey merchantOpCityId.getId windowTag phoneHash, window, threshold)
            | (kind, windowTag, Just window, Just threshold) <-
                [ (Common.PHONE_LIMIT_1, "W1", transporterConfig.authPhoneNumberCountWindow1, transporterConfig.authPhoneNumberCountThreshold1),
                  (Common.PHONE_LIMIT_2, "W2", transporterConfig.authPhoneNumberCountWindow2, transporterConfig.authPhoneNumberCountThreshold2)
                ]
          ]
  pure (driver, phoneLimits)

getDriverLoginLimit :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow Common.LoginLimitStatusRes
getDriverLoginLimit merchantShortId opCity reqDriverId = do
  (driver, phoneLimits) <- findDriverForLoginLimit merchantShortId opCity reqDriverId
  options <- asks (.apiRateLimitOptions)
  phoneUsage <- forM phoneLimits $ \(kind, key, window, threshold) ->
    mkLoginLimitInfo kind <$> LoginLimit.readPhoneLimit key window threshold
  requestUsage <- LoginLimit.readOtpLimit (DReg.authHitsCountKey driver) options
  verifyUsage <- LoginLimit.readOtpLimit (DReg.verifyHitsCountKey driver.id) options
  pure $
    Common.LoginLimitStatusRes
      { limits = phoneUsage <> [mkLoginLimitInfo Common.OTP_REQUEST_LIMIT requestUsage, mkLoginLimitInfo Common.OTP_VERIFY_LIMIT verifyUsage]
      }

postDriverLoginLimitReset :: ShortId DM.Merchant -> Context.City -> Id Common.Driver -> Flow APISuccess
postDriverLoginLimitReset merchantShortId opCity reqDriverId = do
  (driver, phoneLimits) <- findDriverForLoginLimit merchantShortId opCity reqDriverId
  forM_ phoneLimits $ \(_, key, window, _) -> LoginLimit.resetPhoneLimit key window
  LoginLimit.resetOtpLimit (DReg.authHitsCountKey driver)
  LoginLimit.resetOtpLimit (DReg.verifyHitsCountKey driver.id)
  logTagInfo "dashboard -> resetDriverLoginLimit : " driver.id.getId
  pure Success

mkLoginLimitInfo :: Common.LoginLimitKind -> LoginLimit.LimitUsage -> Common.LoginLimitInfo
mkLoginLimitInfo kind usage =
  Common.LoginLimitInfo
    { kind = kind,
      used = usage.used,
      maxAllowed = usage.maxAllowed,
      blocked = usage.blocked,
      resetsAt = usage.resetsAt,
      periodType = maybe Common.PER_SECOND castLoginLimitPeriod usage.periodType,
      periodValue = usage.periodValue
    }

castLoginLimitPeriod :: SWT.PeriodType -> Common.LoginLimitPeriod
castLoginLimitPeriod = \case
  SWT.Minutes -> Common.PER_MINUTE
  SWT.Hours -> Common.PER_HOUR
  SWT.Days -> Common.PER_DAY
  SWT.Months -> Common.PER_MONTH
  SWT.Years -> Common.PER_YEAR
