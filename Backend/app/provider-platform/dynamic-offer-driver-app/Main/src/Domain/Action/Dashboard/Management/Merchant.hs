{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wwarn=x-partial #-}

module Domain.Action.Dashboard.Management.Merchant
  ( postMerchantServiceConfigMapsUpdate,
    getMerchantConfigDriverWallet,
    postMerchantConfigDriverWalletMigratePendingDues,
    postMerchantServiceUsageConfigMapsUpdate,
    postMerchantUpdate,
    postMerchantCloudUpdate,
    postMerchantCloudCityUpdate,
    getMerchantConfigFareBreakup,
    postMerchantConfigFareBreakupUpdate,
    getMerchantConfigWalletItemGroups,
    postMerchantConfigWalletItemGroupsUpdate,
    postMerchantConfigDriverWalletAccountClassUpdate,
    getMerchantServiceUsageConfig,
    postMerchantServiceConfigSmsUpdate,
    postMerchantServiceUsageConfigSmsUpdate,
    postMerchantServiceConfigVerificationUpdate,
    postMerchantConfigFarePolicyUpsert,
    getMerchantConfigFarePolicyExport,
    getMerchantConfigFarePolicyDetails,
    getMerchantConfigFareProductList,
    postMerchantConfigFareProductSetEnabled,
    postMerchantConfigOperatingCityCreate,
    postMerchantUpdateOnboardingVehicleVariantMapping,
    postMerchantConfigSpecialLocationUpsert,
    postMerchantSpecialLocationUpsert,
    deleteMerchantSpecialLocationDelete,
    postMerchantSpecialLocationGatesUpsert,
    deleteMerchantSpecialLocationGatesDelete,
    postMerchantConfigTollUpsert,
    getMerchantConfigTollList,
    postMerchantTollUpsert,
    deleteMerchantTollDelete,
    getMerchantToll,
    getMerchantConfigCommon,
    postMerchantConfigCommonUpdate,
    getMerchantConfigCalling,
    postMerchantConfigCallingUpdate,
    getMerchantConfigDriverPreferencePolicy,
    postMerchantConfigDriverPreferencePolicyUpdate,
    getMerchantConfigDriverPool,
    postMerchantConfigDriverPoolUpdate,
    postMerchantConfigDriverPoolCreate,
    postMerchantConfigDriverPoolUpsert,
    getMerchantConfigDriverPoolList,
    getMerchantConfigDriverIntelligentPool,
    postMerchantConfigDriverIntelligentPoolUpdate,
    getMerchantConfigOnboardingDocument,
    postMerchantConfigOnboardingDocumentUpdate,
    postMerchantConfigOnboardingDocumentCreate,
    postMerchantConfigFarePolicyDriverExtraFeeBoundsCreate,
    postMerchantConfigFarePolicyDriverExtraFeeBoundsUpdate,
    postMerchantConfigFarePolicyPerExtraKmRateUpdate,
    postMerchantConfigFarePolicyUpdate,
    postMerchantSchedulerTrigger,
    postMerchantSchedulerRevive,
    postMerchantConfigClearCacheSubscription,
    postMerchantConfigFailover,
    postMerchantPayoutConfigUpdate,
    postMerchantConfigUpsertPlanAndConfigSubscription,
    getMerchantConfigVendorSplitDetailsList,
    getMerchantConfigSubscriptionConfigList,
    postMerchantConfigOperatingCityWhiteList,
    getMerchantConfigOperatingCityWhiteListList,
    postMerchantConfigAllowedDestinationStates,
    getMerchantConfigAllowedDestinationStates,
    postMerchantConfigMerchantCreate,
    getMerchantConfigVehicleServiceTier,
    getMerchantConfigVehicleServiceTierList,
    postMerchantConfigVehicleServiceTierUpdate,
    postMerchantConfigVehicleServiceTierCreate,
    getMerchantConfigSpecialLocationList,
    getMerchantConfigGeometryList,
    putMerchantConfigGeometryUpdate,
    postMerchantConfigDebugLogUpdate,
    getMerchantMerchantDocument,
    getMerchantMerchantDocumentList,
    postMerchantMerchantDocumentCreate,
    postMerchantMerchantDocumentUpdate,
    postMerchantMerchantDocumentDelete,
    getMerchantMerchantMessageCatalog,
    postMerchantMerchantMessageUpsert,
    deleteMerchantMerchantMessage,
    filterUnboundedFareProducts,
    filterBoundedFareProductsFromSnapshot,
    getMerchantCityList,
    getMerchantCityListByMerchant,
  )
where

import qualified API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding
import qualified "this" API.Types.ProviderPlatform.Management.Merchant as Common
-- Aliased HMS, not HM: this module already binds HM to Data.Aeson.KeyMap (line above the
-- ByteString imports), and cassava's NamedRecord is a Data.HashMap.Strict map.

import qualified BecknV2.OnDemand.FareBreakup.SubItems as SubItems
import Control.Applicative
import qualified "lib-dashboard" Dashboard.Common.Merchant as DCM
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as HM
import qualified Data.Aeson.Types as DAT
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Csv
import Data.Default.Class (def)
import qualified Data.HashMap.Strict as HMS
import qualified Data.List as DL
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8With)
import qualified Data.Text.Encoding as TEnc
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time (DayOfWeek (..))
import qualified Data.Vector as V
import qualified Domain.Action.UI.MerchantServiceConfig as DMSC
import qualified Domain.Action.UI.Ride as DRideUI
import Domain.Action.UI.Ride.EndRide.Internal (setDriverFeeCalcJobCache)
import qualified Domain.Action.UI.Ride.EndRide.RecomputeDecision as RD
import Domain.Types
import qualified Domain.Types.Alert.AlertRequestData as DAlertData
import qualified Domain.Types.BecknConfig as DBC
import Domain.Types.CancellationFarePolicy as DTCFP
import qualified Domain.Types.ConditionalCharges as DAC
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DriverIntelligentPoolConfig as DDIPC
import qualified Domain.Types.DriverPoolConfig as DDPC
import qualified Domain.Types.DriverPreferenceLock as DPL
import qualified Domain.Types.Exophone as DExophone
import qualified Domain.Types.Extra.TransporterConfig as DTCExtra
import qualified Domain.Types.FarePolicy as DFarePolicy (FarePolicyD (..))
import qualified Domain.Types.FarePolicy as FarePolicy
import qualified Domain.Types.FarePolicy.Common as FarePolicy
import qualified Domain.Types.FarePolicy.DriverExtraFeeBounds as DFPEFB
import qualified Domain.Types.FarePolicy.FarePolicyInterCityDetailsPricingSlabs as FPIDPS
import qualified Domain.Types.FarePolicy.FarePolicyRentalDetails.FarePolicyRentalDetailsDistanceBuffer as FPRDDB
import qualified Domain.Types.FarePolicy.FarePolicyRentalDetails.FarePolicyRentalDetailsPricingSlabs as FPRDPS
import qualified Domain.Types.FareProduct as DFareProduct
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.Geometry as DGEO
import qualified Domain.Types.GoHomeConfig as DGoHomeConfig
import qualified Domain.Types.LeaderBoardConfigs as DLC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Merchant as DMerchant (MerchantD (..))
import qualified Domain.Types.MerchantMessage as DMM
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.MerchantPushNotification as DMPN
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified Domain.Types.MerchantServiceUsageConfig as DMSUC
import qualified Domain.Types.MerchantState as DMerchantState
import qualified Domain.Types.Overlay as DMO
import qualified Domain.Types.PayoutConfig as DPC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Plan as Plan
import qualified Domain.Types.PlanTranslation as PlanTrans
import qualified Domain.Types.RegistryMapFallback as RMF
import qualified Domain.Types.SubscriptionConfig as DSC
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.ValueAddNP as VNP
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleCategory as Enums
import qualified Domain.Types.VehicleServiceTier as DVST
import qualified Domain.Types.VehicleVariant as DVeh
import qualified Domain.Types.VendorSplitDetails as DVSD
import qualified Domain.Types.WhiteListOrg as WLO
import Environment
import qualified EulerHS.Language as L
import qualified "shared-services" IssueManagement.Common as ICommon
import qualified "shared-services" IssueManagement.Domain.Types.Issue.IssueConfig as DIConfig
import qualified "shared-services" IssueManagement.Storage.CachedQueries.Issue.IssueConfig as CQIssueConfig
import qualified "shared-services" IssueManagement.Storage.Queries.Issue.IssueConfig as QIssueConfig
import qualified Kernel.External.Maps as Maps
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.SMS as SMS
import Kernel.External.Types (Language (..))
import Kernel.Prelude
import Kernel.Storage.Esqueleto (runTransaction)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.APISuccess (APISuccess (..))
import qualified Kernel.Types.Beckn.City as City
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Geofencing
import Kernel.Types.Id
import Kernel.Types.Registry (SimpleLookupRequest (..), lookupRequestToRedisKey)
import qualified Kernel.Types.Registry.Subscriber as BecknSub
import Kernel.Types.TimeBound as TB
import Kernel.Types.Value (MandatoryValue (..), OptionalValue (..))
import Kernel.Utils.Common
import Kernel.Utils.Geometry
import qualified Kernel.Utils.Registry as Registry
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimit)
import Kernel.Utils.Validation
import Lib.ConfigPilot.Interface.Getter (invalidateConfigInMem)
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.AccountConfig as FinanceAccountConfig
import qualified Lib.Finance.Domain.Types.Account as FAccount
import Lib.Finance.Domain.Types.Extra.FinanceAccountConfig (CutoffSpec (..))
import qualified Lib.Finance.Domain.Types.FinanceAccountConfig as DFAC
import qualified Lib.Finance.Reconciliation.Job
import qualified Lib.Finance.Reconciliation.Types as Fields
import qualified Lib.Finance.Storage.Queries.FinanceAccountConfig as QFAC
import qualified Lib.GateInfo.Geometry as GGeom
import qualified Lib.Queries.GateInfo as QGI
import qualified Lib.Queries.SpecialLocation as QSL
import qualified Lib.Queries.SpecialLocationGeom as QSLG
import qualified Lib.Scheduler.JobStorageType.DB.Queries as QDBJ
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import Lib.Scheduler.Types (AnyJob (..))
import qualified Lib.Scheduler.Types as Fields
import qualified Lib.Types.GateInfo as D
import qualified Lib.Types.SpecialLocation as DSL
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Tools.DebugLog as DebugLog
import qualified Lib.Yudhishthira.Types as LYT
import qualified MerchantDocuments.Domain.Action.UI.MerchantDocument as SMD
import qualified MerchantDocuments.Domain.Types.MerchantDocument as DMD
import qualified Registry.Beckn.Interface as RegistryIF
import qualified Registry.Beckn.Interface.Types as RegistryT
import SharedLogic.Allocator (AggregatedCommissionInvoiceCreationJobData, AllocatorJobType (..), BadDebtCalculationJobData, CalculateDriverFeesJobData, CongestionChargeCalculationRequestJobData, DriverReferralPayoutJobData, IffcoTokioInsuranceJobData, MigratePendingDuesToWalletJobData (..), RetryAutopayCollectionJobData, ScheduledBatchPayoutJobData, SendLegalPolicyNotificationJobData (..), SupplyDemandRequestJobData)
import qualified SharedLogic.Allocator as Fields
import SharedLogic.Allocator.Jobs.FarePolicy.DeleteUnreferencedFarePolicies (scheduleDeleteUnreferencedFarePolicies)
import qualified SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers.Handle.Internal.DriverPool.Config as DriverPool
import qualified SharedLogic.Allocator.Jobs.Wallet.MigratePendingDues as WalletDuesMigration
import qualified SharedLogic.DashboardAlert as SDA
import qualified SharedLogic.DriverFee as SDF
import qualified SharedLogic.DriverOnboarding as SDO
import qualified SharedLogic.DriverPreferencePolicy as DPP
import SharedLogic.Finance.Prepaid (counterpartyDriver)
import qualified SharedLogic.Finance.Wallet as Wallet
import SharedLogic.Finance.WalletAccount (isDriverWalletSubscriptionCity, isMinBalanceEnforced)
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.Merchant as SMerchant
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.ScheduledRideVisibility as SRV
import qualified SharedLogic.SpecialLocationUpsert as SLU
import qualified SharedLogic.SpecialZoneDriverDemand as SpecialZoneDriverDemand
import SharedLogic.TollDashboard
import qualified SharedLogic.TollUpsert as TU
import qualified SharedLogic.VehicleServiceTierAreaRestriction as VSTAR
import Storage.Beam.IssueManagement ()
import Storage.Beam.MerchantDocument ()
import Storage.Beam.SpecialZone ()
import qualified Storage.CachedQueries.DocumentVerificationConfig as CQDVC
import qualified Storage.CachedQueries.Exophone as CQExophone
import qualified Storage.CachedQueries.FarePolicy as CQFP
import qualified Storage.CachedQueries.FareProduct as CQFProduct
import qualified Storage.CachedQueries.GoHomeConfig as CGHC
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.DriverIntelligentPoolConfig as CDIPC
import qualified Storage.CachedQueries.Merchant.DriverIntelligentPoolConfig as CQDIPC
import qualified Storage.CachedQueries.Merchant.DriverPoolConfig as CQDPC
import qualified Storage.CachedQueries.Merchant.LeaderBoardConfig as CQLBC
import qualified Storage.CachedQueries.Merchant.MerchantMessage as CQMM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CQMPN
import qualified Storage.CachedQueries.Merchant.MerchantServiceConfig as CQMSC
import qualified Storage.CachedQueries.Merchant.MerchantServiceUsageConfig as CQMSUC
import qualified Storage.CachedQueries.Merchant.MerchantState as CQMerchantState
import qualified Storage.CachedQueries.Merchant.Overlay as CQMO
import qualified Storage.CachedQueries.Merchant.PayoutConfig as CPC
import qualified Storage.CachedQueries.Merchant.TransporterConfig as CQTC
import qualified Storage.CachedQueries.Plan as CQPlan
import qualified Storage.CachedQueries.PlanTranslation as SCQPT
import qualified Storage.CachedQueries.SubscriptionConfig as CQSC
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import qualified Storage.CachedQueries.VendorSplitDetails as CQVSD
import qualified Storage.CachedQueries.WhiteListOrg as CQWLO
import Storage.ConfigPilot.Config.DocumentVerificationConfig (DocumentVerificationConfigDimensions (..))
import Storage.ConfigPilot.Config.DriverPoolConfig (DriverPoolConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.BecknConfig as SQBC
import qualified Storage.Queries.CancellationFarePolicy as QCFP
import qualified Storage.Queries.ConditionalCharges as QCC
import qualified Storage.Queries.DocumentVerificationConfig as QDVC
import qualified Storage.Queries.DriverIntelligentPoolConfig as QDIPC
import qualified Storage.Queries.DriverPoolConfig as QDPC
import qualified Storage.Queries.DriverPreferenceLock as QDPL
import qualified Storage.Queries.Exophone as QExophone
import qualified Storage.Queries.FarePolicy.DriverExtraFeeBounds as QFPEFB
import qualified Storage.Queries.FarePolicy.FarePolicyAmbulanceDetailsSlab as QueriesFPAD
import qualified Storage.Queries.FarePolicy.FarePolicyProgressiveDetails as QFPPD
import qualified Storage.Queries.FarePolicy.FarePolicyProgressiveDetails.FarePolicyProgressiveDetailsPerExtraKmRateSection as QFPPDEKM
import qualified Storage.Queries.FareProduct as SQF
import qualified Storage.Queries.Geometry as QGeo
import qualified Storage.Queries.GeometryGeom as QGEO
import qualified Storage.Queries.GoHomeConfig as QGHC
import qualified Storage.Queries.LeaderBoardConfigs as QLBC
import qualified Storage.Queries.Merchant as QM
import qualified Storage.Queries.MerchantMessage as QMM
import qualified Storage.Queries.MerchantOperatingCity as QMOC
import qualified Storage.Queries.MerchantPaymentMethod as QMPM
import qualified Storage.Queries.MerchantPushNotification as QMPN
import qualified Storage.Queries.MerchantServiceConfig as QMSC
import qualified Storage.Queries.MerchantServiceUsageConfig as QMSUC
import qualified Storage.Queries.MerchantState as QMerchantState
import qualified Storage.Queries.Overlay as QMO
import qualified Storage.Queries.PayoutConfig as QPC
import qualified Storage.Queries.Plan as QPlan
import qualified Storage.Queries.PlanExtra as QPlanE
import qualified Storage.Queries.PlanTranslation as SQPT
import qualified Storage.Queries.RegistryMapFallback as QRMF
import qualified Storage.Queries.SubscriptionConfig as QSC
import qualified Storage.Queries.TransporterConfig as QTC
import qualified Storage.Queries.ValueAddNP as SQVNP
import qualified Storage.Queries.VehicleServiceTier as QVST
import qualified Storage.Queries.VendorSplitDetails as QVSD
import qualified Storage.Queries.WhiteListOrg as QWLO
import qualified Toll.Domain.Types.Toll as Toll
import qualified Toll.Storage.CachedQueries.Toll as CQToll
import qualified Toll.Storage.Queries.Toll as QToll
import qualified Toll.Storage.Queries.TollExtra as QTollExtra
import Tools.Csv (desanitizeCsvField, sanitizeCsvField)
import Tools.Error

---------------------------------------------------------------------
postMerchantUpdate :: ShortId DM.Merchant -> Context.City -> Common.MerchantUpdateReq -> Flow Common.MerchantUpdateRes
postMerchantUpdate merchantShortId opCity req = do
  runRequestValidation Common.validateMerchantUpdateReq req
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let updMerchant =
        merchant{DMerchant.name = fromMaybe merchant.name req.name,
                 DMerchant.description = req.description <|> merchant.description,
                 DMerchant.enabled = fromMaybe merchant.enabled req.enabled
                }
  now <- getCurrentTime

  mbAllExophones <- forM req.exoPhones $ const CQExophone.findAllExophones

  _ <- CQM.update updMerchant
  mbNewExophones <- forM req.exoPhones $ \exophones -> do
    CQExophone.deleteByMerchantOpCityId merchantOpCityId
    forM (toList exophones) $ \exophoneReq -> do
      exophone <- buildExophone merchant.id merchantOpCityId now exophoneReq
      CQExophone.create exophone
      pure exophone
  whenJust req.fcmConfig $
    \fcmConfig -> CQTC.updateFCMConfig merchantOpCityId fcmConfig.fcmUrl fcmConfig.fcmServiceAccount

  CQM.clearCache updMerchant
  let oldExophones = maybe [] (filter (\exophone -> exophone.merchantOperatingCityId == merchantOpCityId)) mbAllExophones
  let newExophones = fromMaybe [] mbNewExophones
  unless (null oldExophones && null newExophones) $
    CQExophone.clearCache merchantOpCityId (oldExophones <> newExophones)
  whenJust req.fcmConfig $ \_ -> CQTC.clearCache merchantOpCityId
  whenJust req.fcmConfig $ \_ -> invalidateConfigInMem LYT.TransporterConfig
  logTagInfo "dashboard -> postMerchantUpdate : " (show merchant.id)
  return $ mkMerchantUpdateRes updMerchant

buildExophone :: MonadGuid m => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> UTCTime -> Common.ExophoneReq -> m DExophone.Exophone
buildExophone merchantId merchantOpCityId now req = do
  uid <- generateGUID
  pure
    DExophone.Exophone
      { id = uid,
        merchantId,
        merchantOperatingCityId = merchantOpCityId,
        primaryPhone = req.primaryPhone,
        backupPhone = req.backupPhone,
        isPrimaryDown = False,
        exophoneType = DExophone.CALL_RIDE,
        callService = req.callService,
        updatedAt = now,
        createdAt = now
      }

mkMerchantUpdateRes :: DM.Merchant -> Common.MerchantUpdateRes
mkMerchantUpdateRes DM.Merchant {..} =
  Common.MerchantUpdateRes
    { name,
      description = description,
      contactNumber = mobileCountryCode <> mobileNumber,
      status = castMerchantStatus status,
      enabled = enabled
    }

castMerchantStatus :: DM.Status -> Common.Status
castMerchantStatus = \case
  DM.PENDING_VERIFICATION -> Common.PENDING_VERIFICATION
  DM.APPROVED -> Common.APPROVED
  DM.REJECTED -> Common.REJECTED

---------------------------------------------------------------------
getMerchantConfigCommon :: ShortId DM.Merchant -> Context.City -> Flow Common.MerchantCommonConfigRes
getMerchantConfigCommon merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.getMerchantOpCity merchant (Just opCity)
  let merchantOpCityId = merchantOpCity.id
  config <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  pure $ mkMerchantCommonConfigRes merchantOpCity.currency config

-- Currency comes from the city (not TransporterConfig, which defaults to INR) so it matches the backend's currency checks.
mkMerchantCommonConfigRes :: Currency -> DTC.TransporterConfig -> Common.MerchantCommonConfigRes
mkMerchantCommonConfigRes cityCurrency tc@DTC.TransporterConfig {..} = do
  -- Recompute levers are reported at their EFFECTIVE values: resolved from
  -- the unified fareRecomputePolicy (code defaults for absent fields),
  -- exactly as end-ride billing resolves them. Legacy columns are not read.
  let rcfg = RD.mkRecomputeConfig tc
  Common.MerchantCommonConfigRes
    { maxScheduledHoldsPerDriver = scheduledRideConfig.maxHoldsPerDriver,
      scheduledRideAvgSpeedKmph = scheduledRideConfig.avgSpeedKmph,
      scheduledRideMinLeadTime = scheduledRideConfig.minLeadTime,
      scheduledRideMaxLeadTime = scheduledRideConfig.maxLeadTime,
      scheduledRideVisibilityStages = A.toJSON <$> scheduledRideConfig.scheduledRideVisibilityStages,
      pickupLocThresholdWithUnit = convertMetersToDistance distanceUnit pickupLocThreshold,
      dropLocThresholdWithUnit = convertMetersToDistance distanceUnit dropLocThreshold,
      -- Retired lever (2026-10-15): the recompute bands gate sub-band deltas
      -- in both directions now; the API field is kept for compatibility.
      actualRideDistanceDiffThreshold = 0,
      upwardsRecomputeBuffer = rcfg.cfgUpwardsRecomputeBuffer,
      upwardsRecomputeBufferPercentage = rcfg.cfgUpwardsRecomputeBufferPercentage,
      actualRideDistanceDiffThresholdWithUnit = convertHighPrecMetersToDistance distanceUnit 0,
      upwardsRecomputeBufferWithUnit = convertHighPrecMetersToDistance distanceUnit rcfg.cfgUpwardsRecomputeBuffer,
      manualTollChargeConfig = mkManualTollChargeConfigItem <$> manualTollChargeConfig,
      rideEvidenceConfig = mkRideEvidenceConfigItem <$> rideEvidenceConfig,
      currency = Just cityCurrency,
      timeDiffFromUtc = Just timeDiffFromUtc,
      enableFleetOperatorDashboardAnalytics = Just analyticsConfig.enableFleetOperatorDashboardAnalytics,
      ..
    }

---------------------------------------------------------------------
mkRideEvidenceConfig :: Common.RideEvidenceConfigItem -> DTC.RideEvidenceConfig
mkRideEvidenceConfig item =
  DTC.RideEvidenceConfig
    { enabled = item.enabled,
      maxFilesPerRide = item.maxFilesPerRide,
      completedRideWindowHours = item.completedRideWindowHours,
      linkExpirySeconds = item.linkExpirySeconds
    }

mkRideEvidenceConfigItem :: DTC.RideEvidenceConfig -> Common.RideEvidenceConfigItem
mkRideEvidenceConfigItem config =
  Common.RideEvidenceConfigItem
    { enabled = config.enabled,
      maxFilesPerRide = config.maxFilesPerRide,
      completedRideWindowHours = config.completedRideWindowHours,
      linkExpirySeconds = config.linkExpirySeconds
    }

mkManualTollChargeConfig :: Common.ManualTollChargeConfigItem -> DTC.ManualTollChargeConfig
mkManualTollChargeConfig item =
  DTC.ManualTollChargeConfig
    { tripCategories = item.tripCategories,
      maxAmountWithoutEstimate = item.maxAmountWithoutEstimate,
      approvalTimeoutSeconds = item.approvalTimeoutSeconds,
      maxApprovalAttempts = item.maxApprovalAttempts
    }

mkManualTollChargeConfigItem :: DTC.ManualTollChargeConfig -> Common.ManualTollChargeConfigItem
mkManualTollChargeConfigItem config =
  Common.ManualTollChargeConfigItem
    { tripCategories = config.tripCategories,
      maxAmountWithoutEstimate = config.maxAmountWithoutEstimate,
      approvalTimeoutSeconds = config.approvalTimeoutSeconds,
      maxApprovalAttempts = config.maxApprovalAttempts
    }

mkDistanceField :: Meters -> Maybe (MandatoryValue Distance) -> Maybe (MandatoryValue Meters) -> Meters
mkDistanceField oldField reqFieldWithUnit reqField =
  fromMaybe oldField $
    (distanceToMeters . (.value) <$> reqFieldWithUnit)
      <|> ((.value) <$> reqField)

mkOptionalDistanceField :: Maybe Meters -> Maybe (OptionalValue Distance) -> Maybe (OptionalValue Meters) -> Maybe Meters
mkOptionalDistanceField oldField reqFieldWithUnit reqField =
  fromMaybe oldField $
    ((distanceToMeters <$>) . (.value) <$> reqFieldWithUnit)
      <|> ((.value) <$> reqField)

postMerchantConfigCommonUpdate :: ShortId DM.Merchant -> Context.City -> Common.MerchantCommonConfigUpdateReq -> Flow APISuccess
postMerchantConfigCommonUpdate merchantShortId opCity req = do
  runRequestValidation Common.validateMerchantCommonConfigUpdateReq req
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  config <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  visibilityStages <- case req.scheduledRideVisibilityStages of
    Nothing -> pure config.scheduledRideConfig.scheduledRideVisibilityStages
    Just optionalStages -> case optionalStages.value of
      Nothing -> pure Nothing
      Just stagesJson -> either (throwError . InvalidRequest) (pure . Just) (SRV.parseVisibilityStagesJson stagesJson)
  let updConfig =
        config{DTC.pickupLocThreshold = mkDistanceField config.pickupLocThreshold req.pickupLocThresholdWithUnit req.pickupLocThreshold,
               DTC.dropLocThreshold = mkDistanceField config.dropLocThreshold req.dropLocThresholdWithUnit req.dropLocThreshold,
               DTC.rideTimeEstimatedThreshold = maybe config.rideTimeEstimatedThreshold (.value) req.rideTimeEstimatedThreshold,
               DTC.defaultPopupDelay = maybe config.defaultPopupDelay (.value) req.defaultPopupDelay,
               DTC.popupDelayToAddAsPenalty = maybe config.popupDelayToAddAsPenalty (.value) req.popupDelayToAddAsPenalty,
               DTC.thresholdCancellationScore = maybe config.thresholdCancellationScore (.value) req.thresholdCancellationScore,
               DTC.minRidesForCancellationScore = maybe config.minRidesForCancellationScore (.value) req.minRidesForCancellationScore,
               DTC.negativeFareAdjustmentCongestionThreshold = maybe config.negativeFareAdjustmentCongestionThreshold (.value) req.negativeFareAdjustmentCongestionThreshold,
               DTC.negativeFareAdjustmentMinDistanceMeters = maybe config.negativeFareAdjustmentMinDistanceMeters (.value) req.negativeFareAdjustmentMinDistanceMeters,
               DTC.negativeFareAdjustmentMaxAmount = maybe config.negativeFareAdjustmentMaxAmount (.value) req.negativeFareAdjustmentMaxAmount,
               DTC.mediaFileUrlPattern = maybe config.mediaFileUrlPattern (.value) req.mediaFileUrlPattern,
               DTC.mediaFileSizeUpperLimit = maybe config.mediaFileSizeUpperLimit (.value) req.mediaFileSizeUpperLimit,
               DTC.onboardingTryLimit = maybe config.onboardingTryLimit (.value) req.onboardingTryLimit,
               DTC.onboardingRetryTimeInHours = maybe config.onboardingRetryTimeInHours (.value) req.onboardingRetryTimeInHours,
               DTC.checkImageExtractionForDashboard = maybe config.checkImageExtractionForDashboard (.value) req.checkImageExtractionForDashboard,
               DTC.searchRepeatLimit = maybe config.searchRepeatLimit (.value) req.searchRepeatLimit,
               DTC.driverPaymentCycleBuffer = maybe config.driverPaymentCycleBuffer (.value) req.driverPaymentCycleBuffer,
               DTC.driverPaymentCycleDuration = maybe config.driverPaymentCycleDuration (.value) req.driverPaymentCycleDuration,
               DTC.driverPaymentCycleStartTime = maybe config.driverPaymentCycleStartTime (.value) req.driverPaymentCycleStartTime,
               DTC.driverPaymentReminderInterval = maybe config.driverPaymentReminderInterval (.value) req.driverPaymentReminderInterval,
               DTC.timeDiffFromUtc = maybe config.timeDiffFromUtc (.value) req.timeDiffFromUtc,
               DTC.driverAutoPayNotificationTime = maybe config.driverAutoPayNotificationTime (.value) req.driverAutoPayNotificationTime,
               DTC.driverAutoPayExecutionTime = maybe config.driverAutoPayExecutionTime (.value) req.driverAutoPayExecutionTime,
               DTC.driverFeeMandateNotificationBatchSize = maybe config.driverFeeMandateNotificationBatchSize (.value) req.driverFeeMandateNotificationBatchSize,
               DTC.driverFeeMandateExecutionBatchSize = maybe config.driverFeeMandateExecutionBatchSize (.value) req.driverFeeMandateExecutionBatchSize,
               DTC.mandateNotificationRescheduleInterval = maybe config.mandateNotificationRescheduleInterval (.value) req.mandateNotificationRescheduleInterval,
               DTC.mandateExecutionRescheduleInterval = maybe config.mandateExecutionRescheduleInterval (.value) req.mandateExecutionRescheduleInterval,
               DTC.driverFeeCalculationTime = maybe config.driverFeeCalculationTime (.value) req.driverFeeCalculationTime,
               DTC.driverFeeCalculatorBatchSize = maybe config.driverFeeCalculatorBatchSize (.value) req.driverFeeCalculatorBatchSize,
               DTC.driverFeeCalculatorBatchGap = maybe config.driverFeeCalculatorBatchGap (.value) req.driverFeeCalculatorBatchGap,
               DTC.orderAndNotificationStatusCheckTime = fromMaybe config.orderAndNotificationStatusCheckTime (req.orderAndNotificationStatusCheckTime >>= (.value)),
               DTC.orderAndNotificationStatusCheckTimeLimit = fromMaybe config.orderAndNotificationStatusCheckTimeLimit (req.orderAndNotificationStatusCheckTimeLimit >>= (.value)),
               DTC.snapToRoadConfidenceThreshold = maybe config.snapToRoadConfidenceThreshold (.value) req.snapToRoadConfidenceThreshold,
               DTC.useWithSnapToRoadFallback = maybe config.useWithSnapToRoadFallback (.value) req.useWithSnapToRoadFallback,
               DTC.graceTimeForScheduledRidePickup = maybe config.graceTimeForScheduledRidePickup (.value) req.graceTimeForScheduledRidePickup,
               DTC.scheduleRideBufferTime = maybe config.scheduleRideBufferTime (.value) req.scheduleRideBufferTime,
               DTC.scheduledRideJobRescheduleTime = maybe config.scheduledRideJobRescheduleTime (.value) req.scheduledRideJobRescheduleTime,
               DTC.scheduledRideSearchRepeatLimit = maybe config.scheduledRideSearchRepeatLimit (.value) req.scheduledRideSearchRepeatLimit,
               DTC.enableScheduleReallocation = maybe config.enableScheduleReallocation (.value) req.enableScheduleReallocation,
               DTC.disableListScheduledBookingAPI = maybe config.disableListScheduledBookingAPI (.value) req.disableListScheduledBookingAPI,
               DTC.driverCoolOffPeriod = maybe config.driverCoolOffPeriod (.value) req.driverCoolOffPeriod,
               DTC.manualTollChargeConfig = maybe config.manualTollChargeConfig (fmap mkManualTollChargeConfig . (.value)) req.manualTollChargeConfig,
               DTC.rideEvidenceConfig = maybe config.rideEvidenceConfig (fmap mkRideEvidenceConfig . (.value)) req.rideEvidenceConfig,
               DTC.scheduledRideConfig =
                 DTC.ScheduledRideConfig
                   { maxHoldsPerDriver = maybe config.scheduledRideConfig.maxHoldsPerDriver (.value) req.maxScheduledHoldsPerDriver,
                     avgSpeedKmph = maybe config.scheduledRideConfig.avgSpeedKmph (.value) req.scheduledRideAvgSpeedKmph,
                     minLeadTime = maybe config.scheduledRideConfig.minLeadTime (.value) req.scheduledRideMinLeadTime,
                     maxLeadTime = maybe config.scheduledRideConfig.maxLeadTime (.value) req.scheduledRideMaxLeadTime,
                     enableScheduledRideActivationChecks = config.scheduledRideConfig.enableScheduledRideActivationChecks,
                     activationCheckTripCategories = config.scheduledRideConfig.activationCheckTripCategories,
                     driverActivationWindow = config.scheduledRideConfig.driverActivationWindow,
                     scheduledRideVisibilityStages = visibilityStages,
                     enableScheduledRidePenaltyOrReward = config.scheduledRideConfig.enableScheduledRidePenaltyOrReward,
                     topDriversFirstAdvanceTime = config.scheduledRideConfig.topDriversFirstAdvanceTime
                   }
              }
  whenJust ((,) <$> updConfig.scheduledRideConfig.minLeadTime <*> updConfig.scheduledRideConfig.maxLeadTime) $ \(mn, mx) ->
    when (mn >= mx) $ throwError (InvalidRequest "scheduledRideMaxLeadTime must be greater than scheduledRideMinLeadTime")
  whenJust (req.rideEvidenceConfig >>= (.value)) $ \evidence -> do
    when (maybe False (< 1) evidence.maxFilesPerRide) $ throwError (InvalidRequest "rideEvidenceConfig.maxFilesPerRide must be at least 1")
    when (maybe False (< 0) evidence.completedRideWindowHours) $ throwError (InvalidRequest "rideEvidenceConfig.completedRideWindowHours cannot be negative")
    when (maybe False (> 1000) evidence.maxFilesPerRide) $ throwError (InvalidRequest "rideEvidenceConfig.maxFilesPerRide cannot exceed 1000")
    when (maybe False (> 720) evidence.completedRideWindowHours) $ throwError (InvalidRequest "rideEvidenceConfig.completedRideWindowHours cannot exceed 720 (30 days)")
    when (maybe False (< 60) evidence.linkExpirySeconds) $ throwError (InvalidRequest "rideEvidenceConfig.linkExpirySeconds must be at least 60")
    when (maybe False (> 3600) evidence.linkExpirySeconds) $ throwError (InvalidRequest "rideEvidenceConfig.linkExpirySeconds cannot exceed 3600")
  whenJust (req.manualTollChargeConfig >>= (.value)) $ \toll -> do
    when (toll.maxAmountWithoutEstimate < 0) $ throwError (InvalidRequest "manualTollChargeConfig.maxAmountWithoutEstimate cannot be negative")
    when (maybe False (< 1) toll.approvalTimeoutSeconds) $ throwError (InvalidRequest "manualTollChargeConfig.approvalTimeoutSeconds must be at least 1")
    when (maybe False (< 1) toll.maxApprovalAttempts) $ throwError (InvalidRequest "manualTollChargeConfig.maxApprovalAttempts must be at least 1")
    when (maybe False (> 3600) toll.approvalTimeoutSeconds) $ throwError (InvalidRequest "manualTollChargeConfig.approvalTimeoutSeconds cannot exceed 3600")
    when (maybe False (> 20) toll.maxApprovalAttempts) $ throwError (InvalidRequest "manualTollChargeConfig.maxApprovalAttempts cannot exceed 20")
    when (toll.maxAmountWithoutEstimate > 100000) $ throwError (InvalidRequest "manualTollChargeConfig.maxAmountWithoutEstimate cannot exceed 100000")
  _ <- CQTC.update updConfig
  CQTC.clearCache merchantOpCityId
  invalidateConfigInMem LYT.TransporterConfig
  logTagInfo "dashboard -> postMerchantConfigCommonUpdate : " (show merchant.id)
  pure Success

getMerchantConfigCalling :: ShortId DM.Merchant -> Context.City -> Flow Common.CallingConfigRes
getMerchantConfigCalling merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  config <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  callingOption <- DRideUI.effectiveCallingOption config
  let mode = case callingOption of
        DTC.ForceDirectCall -> Common.FORCED_DIRECT_CALLING
        DTC.DirectCall -> Common.DIRECT_CALLING_WITH_CONSENT
        DTC.DualCall -> Common.DIRECT_CALLING_WITH_CONSENT
        DTC.AnonymousCall -> Common.CLOUD_CALLING
  pure Common.CallingConfigRes {mode, callingMode = config.callingMode}

-- | What a city has set for its drivers' preferences: its rules, and from when they cover drivers (the row's creation:
-- only drivers who joined at or after it). Nothing when the city has set none.
getMerchantConfigDriverPreferencePolicy :: ShortId DM.Merchant -> Context.City -> Flow Common.CityDriverPreferencePolicyRes
getMerchantConfigDriverPreferencePolicy merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  mbRow <- QDPL.findByLockerTypeAndLockerId DPL.City merchantOpCityId.getId
  pure Common.CityDriverPreferencePolicyRes {preferencePolicy = (.policy) <$> mbRow, rulesCoverDriversFrom = (.createdAt) <$> mbRow}

-- | Sets a city's driver preference rules: checked like a fleet's, saved as the city's lock row, and the drivers they cover
-- are marked to be rebuilt. An empty policy clears them.
postMerchantConfigDriverPreferencePolicyUpdate :: ShortId DM.Merchant -> Context.City -> Common.UpdateCityDriverPreferencePolicyReq -> Flow APISuccess
postMerchantConfigDriverPreferencePolicyUpdate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  DPP.saveCityPreferencePolicy merchant.id merchantOpCityId req.preferencePolicy
  logTagInfo "dashboard -> postMerchantConfigDriverPreferencePolicyUpdate : " (show merchantOpCityId)
  pure Success

postMerchantConfigCallingUpdate :: ShortId DM.Merchant -> Context.City -> Common.UpdateCallingConfigReq -> Flow APISuccess
postMerchantConfigCallingUpdate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  _ <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let (callingOption, legacyOption, legacyForceDirect) = case req.mode of
        Common.CLOUD_CALLING -> (DTC.AnonymousCall, DTC.AnonymousCall, False)
        Common.DIRECT_CALLING_WITH_CONSENT -> (DTC.DirectCall, DTC.DirectCall, False)
        Common.FORCED_DIRECT_CALLING -> (DTC.ForceDirectCall, DTC.DirectCall, True)
  QTC.updateCallingMode (Just (show callingOption)) (Just legacyOption) (Just legacyForceDirect) merchantOpCityId
  CQTC.clearCache merchantOpCityId
  invalidateConfigInMem LYT.TransporterConfig
  logTagInfo "dashboard -> postMerchantConfigCallingUpdate : " (show merchantOpCityId <> " mode: " <> show req.mode)
  pure Success

getMerchantConfigSpecialLocationList :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Maybe SL.SpecialLocationType -> Maybe [SL.SpecialLocationType] -> Flow [QSL.SpecialLocationFull]
getMerchantConfigSpecialLocationList merchantShortId opCity mbLimit mbOffset mbLocationType mbLocationTypes = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)

  let finalLocationTypes = case mbLocationType of
        Just locationType -> Just [locationType]
        Nothing -> mbLocationTypes
  specialLocations <- QSL.findAllSpecialLocationsWithGeoJSON merchantOpCity.id.getId mbLimit mbOffset finalLocationTypes
  QSL.enrichSpecialLocationsWithPriority merchant.id.getId specialLocations

postMerchantSchedulerTrigger :: ShortId DM.Merchant -> Context.City -> Common.SchedulerTriggerReq -> Flow APISuccess
postMerchantSchedulerTrigger merchantShortId opCity req = do
  void $ findMerchantByShortId merchantShortId
  now <- getCurrentTime
  case req.scheduledAt of
    Just utcTime -> do
      let diffTimeS = diffUTCTime utcTime now
      triggerScheduler req.jobName req.jobData diffTimeS
    _ -> throwError $ InternalError "invalid scheduled at time"
  where
    triggerScheduler :: Maybe Common.JobName -> Text -> NominalDiffTime -> Flow APISuccess
    triggerScheduler jobName jobDataRaw diffTimeS = do
      case jobName of
        Just Common.DriverFeeCalculationTrigger -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe CalculateDriverFeesJobData
          case jobData' of
            Just jobData -> do
              let serviceName = fromMaybe Plan.YATRI_SUBSCRIPTION jobData.serviceName
                  mbMerchantOpCityId = jobData.merchantOperatingCityId
                  merchantId = jobData.merchantId
              merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
              merchantOpCityId <- CQMOC.getMerchantOpCityId mbMerchantOpCityId merchant Nothing
              when (serviceName == Plan.YATRI_RENTAL) $ do
                SDF.setCreateDriverFeeForServiceInSchedulerKey serviceName merchantOpCityId True
              createJobIn @_ @'CalculateDriverFees (Just merchant.id) (Just merchantOpCityId) diffTimeS (jobData :: CalculateDriverFeesJobData)
              setDriverFeeCalcJobCache jobData.startTime jobData.endTime merchantOpCityId serviceName diffTimeS
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        Just Common.BadDebtCalculationTrigger -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe BadDebtCalculationJobData
          case jobData' of
            Just jobData -> do
              createJobIn @_ @'BadDebtCalculation (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) diffTimeS (jobData :: BadDebtCalculationJobData)
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        Just Common.ReferralPayoutTrigger -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe DriverReferralPayoutJobData
          case jobData' of
            Just jobData -> do
              createJobIn @_ @'DriverReferralPayout (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) diffTimeS (jobData :: DriverReferralPayoutJobData)
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        Just Common.SupplyDemandCalculation -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe SupplyDemandRequestJobData
          case jobData' of
            Just jobData -> do
              mbMerchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity
              let mbMerchantOpCityId = mbMerchantOperatingCity <&> (.id)
              let mbMerchantId = mbMerchantOperatingCity <&> (.merchantId)
              createJobIn @_ @'SupplyDemand mbMerchantId mbMerchantOpCityId diffTimeS (jobData :: SupplyDemandRequestJobData)
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        Just Common.CongestionChargeCalculation -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe CongestionChargeCalculationRequestJobData
          case jobData' of
            Just jobData -> do
              mbMerchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId opCity
              let mbMerchantOpCityId = mbMerchantOperatingCity <&> (.id)
              let mbMerchantId = mbMerchantOperatingCity <&> (.merchantId)
              createJobIn @_ @'CongestionCharge mbMerchantId mbMerchantOpCityId diffTimeS (jobData :: CongestionChargeCalculationRequestJobData)
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        Just Common.ReconciliationTrigger -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe Lib.Finance.Reconciliation.Job.RecipeJobInput
          case jobData' of
            Just jobData -> do
              createJobIn @_ @'Reconciliation
                (Just (Id jobData.scope.merchantId))
                (Just (Id jobData.scope.merchantOperatingCityId))
                diffTimeS
                (jobData :: Lib.Finance.Reconciliation.Job.RecipeJobInput)
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        Just Common.ScheduledBatchPayoutTrigger -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe ScheduledBatchPayoutJobData
          case jobData' of
            Just jobData -> do
              createJobIn @_ @'ScheduledBatchPayout (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) diffTimeS (jobData :: ScheduledBatchPayoutJobData)
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        Just Common.IffcoTokioInsuranceTrigger -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe IffcoTokioInsuranceJobData
          case jobData' of
            Just jobData -> do
              createJobIn @_ @'IffcoTokioInsurance Nothing (Just jobData.merchantOperatingCityId) diffTimeS (jobData :: IffcoTokioInsuranceJobData)
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        Just Common.AggregatedCommissionInvoiceCreationTrigger -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe AggregatedCommissionInvoiceCreationJobData
          case jobData' of
            Just jobData -> do
              createJobIn @_ @'AggregatedCommissionInvoiceCreation (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) diffTimeS (jobData :: AggregatedCommissionInvoiceCreationJobData)
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        Just Common.RetryAutopayCollectionTrigger -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe RetryAutopayCollectionJobData
          case jobData' of
            Just jobData -> do
              merchant <- CQM.findById jobData.merchantId >>= fromMaybeM (MerchantNotFound jobData.merchantId.getId)
              merchantOpCityId <- CQMOC.getMerchantOpCityId jobData.merchantOperatingCityId merchant Nothing
              createJobIn @_ @'RetryAutopayCollection (Just merchant.id) (Just merchantOpCityId) diffTimeS (jobData :: RetryAutopayCollectionJobData)
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        Just Common.SendLegalPolicyNotificationTrigger -> do
          let jobData' = decodeFromText jobDataRaw :: Maybe SendLegalPolicyNotificationJobData
          case jobData' of
            Just jobData -> do
              createJobIn @_ @'SendLegalPolicyNotification (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) diffTimeS (jobData :: SendLegalPolicyNotificationJobData)
              pure Success
            Nothing -> throwError $ InternalError "invalid job data"
        _ -> throwError $ InternalError "invalid job name"

postMerchantSchedulerRevive :: ShortId DM.Merchant -> Context.City -> Common.ReviveSchedulerJobsReq -> Flow Common.ReviveSchedulerJobsRes
postMerchantSchedulerRevive merchantShortId _opCity req = do
  void $ findMerchantByShortId merchantShortId
  let jobIds = Id <$> req.jobIds
  existingJobs :: [AnyJob AllocatorJobType] <- QDBJ.getTasksById jobIds
  let existingIds = map (\(AnyJob j) -> j.id.getId) existingJobs
  unless (null existingIds) $ QDBJ.reviveJobs (Id <$> existingIds)
  pure $ Common.ReviveSchedulerJobsRes {list = map (\jid -> if jid.getId `elem` existingIds then Right jid.getId else Left jid.getId) jobIds}

---------------------------------------------------------------------
getMerchantConfigDriverPool :: ShortId DM.Merchant -> Context.City -> Maybe Meters -> Maybe HighPrecDistance -> Maybe DistanceUnit -> Flow Common.DriverPoolConfigRes
getMerchantConfigDriverPool merchantShortId opCity reqTripDistance reqTripDistanceValue reqDistanceUnit = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let mbTripDistance =
        distanceToMeters <$> (Distance <$> reqTripDistanceValue <*> reqDistanceUnit)
          <|> reqTripDistance
  configs <- case mbTripDistance of
    Nothing -> getConfig (DriverPoolConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, tripDistance = Nothing, area = Nothing, vehicleVariant = Nothing, tripCategory = Nothing}) Nothing
    Just tripDistance -> getConfig (DriverPoolConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, tripDistance = Just tripDistance, area = Nothing, vehicleVariant = Nothing, tripCategory = Nothing}) (Just (maybeToList <$> CQDPC.findByMerchantOpCityIdAndTripDistance merchantOpCityId tripDistance (Just []) Nothing))
  pure $ mkDriverPoolConfigRes <$> configs

mkDriverPoolConfigRes :: DDPC.DriverPoolConfig -> Common.DriverPoolConfigItem
mkDriverPoolConfigRes DDPC.DriverPoolConfig {..} =
  Common.DriverPoolConfigItem
    { poolSortingType = Common.Tagged,
      minRadiusOfSearchWithUnit = convertMetersToDistance distanceUnit minRadiusOfSearch,
      maxRadiusOfSearchWithUnit = convertMetersToDistance distanceUnit maxRadiusOfSearch,
      actualDistanceThresholdWithUnit = convertMetersToDistance distanceUnit <$> actualDistanceThreshold,
      tripDistanceWithUnit = convertMetersToDistance distanceUnit tripDistance,
      radiusShrinkValueForDriversOnRideWithUnit = convertMetersToDistance distanceUnit radiusShrinkValueForDriversOnRide,
      driverToDestinationDistanceThresholdWithUnit = convertMetersToDistance distanceUnit driverToDestinationDistanceThreshold,
      actualDistanceThresholdOnRideWithUnit = convertMetersToDistance distanceUnit <$> actualDistanceThresholdOnRide,
      ..
    }

---------------------------------------------------------------------
getMerchantConfigDriverPoolList :: ShortId DM.Merchant -> Context.City -> Flow Common.DriverPoolConfigListRes
getMerchantConfigDriverPoolList merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  configs <- getConfig (DriverPoolConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, tripDistance = Nothing, area = Nothing, vehicleVariant = Nothing, tripCategory = Nothing}) Nothing
  pure $ mkDriverPoolConfigListItem <$> configs

mkDriverPoolConfigListItem :: DDPC.DriverPoolConfig -> Common.DriverPoolConfigListItem
mkDriverPoolConfigListItem DDPC.DriverPoolConfig {..} =
  Common.DriverPoolConfigListItem
    { poolSortingType = Common.Tagged,
      enableUnifiedPooling = Just True,
      distanceBasedBatchSplit = mkBatchSplitByPickupDistance <$> distanceBasedBatchSplit,
      onRideBatchSplitConfig = mkBatchSplitByPickupDistanceOnRide <$> onRideBatchSplitConfig,
      onRideRadiusConfig = mkOnRideRadiusConfig distanceUnit <$> onRideRadiusConfig,
      timeBounds = show timeBounds,
      ..
    }

mkBatchSplitByPickupDistance :: DriverPool.BatchSplitByPickupDistance -> Common.BatchSplitByPickupDistance
mkBatchSplitByPickupDistance DriverPool.BatchSplitByPickupDistance {..} =
  Common.BatchSplitByPickupDistance {..}

mkBatchSplitByPickupDistanceOnRide :: DriverPool.BatchSplitByPickupDistanceOnRide -> Common.BatchSplitByPickupDistanceOnRide
mkBatchSplitByPickupDistanceOnRide DriverPool.BatchSplitByPickupDistanceOnRide {..} =
  Common.BatchSplitByPickupDistanceOnRide {..}

mkOnRideRadiusConfig :: DistanceUnit -> DriverPool.OnRideRadiusConfig -> Common.OnRideRadiusConfig
mkOnRideRadiusConfig distUnit DriverPool.OnRideRadiusConfig {..} =
  Common.OnRideRadiusConfig
    { onRideRadiusWithUnit = Just $ convertMetersToDistance distUnit onRideRadius,
      ..
    }

---------------------------------------------------------------------
postMerchantConfigDriverPoolUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe HighPrecDistance ->
  Maybe DistanceUnit ->
  Maybe Common.VehicleVariant ->
  Maybe Text ->
  Meters ->
  SL.Area ->
  Common.DriverPoolConfigUpdateReq ->
  Flow APISuccess
postMerchantConfigDriverPoolUpdate merchantShortId opCity reqTripDistanceValue reqDistanceUnit mbVariant mbTripCategory reqTripDistance area req = do
  runRequestValidation Common.validateDriverPoolConfigUpdateReq req
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let tripDistance = maybe reqTripDistance distanceToMeters (Distance <$> reqTripDistanceValue <*> reqDistanceUnit)
  let tripCategory = fromMaybe "All" mbTripCategory
  let serviceTier = DVeh.castVariantToServiceTier <$> mbVariant
  config <- getOneConfig (DriverPoolConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, tripDistance = Just tripDistance, area = Just area, vehicleVariant = serviceTier, tripCategory = Just tripCategory}) (Just (maybeToList <$> CQDPC.findByMerchantOpCityIdAndTripDistanceAndAreaAndDVeh merchantOpCityId tripDistance serviceTier tripCategory area (Just []) Nothing)) >>= fromMaybeM (DriverPoolConfigDoesNotExist merchantOpCityId.getId tripDistance)
  let updConfig =
        config{DDPC.minRadiusOfSearch = mkDistanceField config.minRadiusOfSearch req.minRadiusOfSearchWithUnit req.minRadiusOfSearch,
               DDPC.maxRadiusOfSearch = mkDistanceField config.maxRadiusOfSearch req.maxRadiusOfSearchWithUnit req.maxRadiusOfSearch,
               DDPC.driverPositionInfoExpiry = maybe config.driverPositionInfoExpiry (.value) req.driverPositionInfoExpiry,
               DDPC.actualDistanceThreshold = mkOptionalDistanceField config.actualDistanceThreshold req.actualDistanceThresholdWithUnit req.actualDistanceThreshold,
               DDPC.actualDistanceThresholdOnRide = mkOptionalDistanceField config.actualDistanceThresholdOnRide req.actualDistanceThresholdOnRideWithUnit req.actualDistanceThresholdOnRide,
               DDPC.maxDriverQuotesRequired = maybe config.maxDriverQuotesRequired (.value) req.maxDriverQuotesRequired,
               DDPC.driverQuoteLimit = maybe config.driverQuoteLimit (.value) req.driverQuoteLimit,
               DDPC.driverRequestCountLimit = maybe config.driverRequestCountLimit (.value) req.driverRequestCountLimit,
               DDPC.driverBatchSize = maybe config.driverBatchSize (.value) req.driverBatchSize,
               DDPC.maxNumberOfBatches = maybe config.maxNumberOfBatches (.value) req.maxNumberOfBatches,
               DDPC.maxParallelSearchRequests = maybe config.maxParallelSearchRequests (.value) req.maxParallelSearchRequests,
               DDPC.maxParallelSearchRequestsOnRide = maybe config.maxParallelSearchRequestsOnRide (.value) req.maxParallelSearchRequestsOnRide,
               DDPC.singleBatchProcessTime = maybe config.singleBatchProcessTime (.value) req.singleBatchProcessTime,
               DDPC.distanceBasedBatchSplit = maybe config.distanceBasedBatchSplit (map castBatchSplitByPickupDistance . (.value)) req.distanceBasedBatchSplit
              }
  _ <- CQDPC.update updConfig
  CQDPC.clearCache merchantOpCityId
  logTagInfo "dashboard -> postMerchantConfigDriverPoolUpdate : " $ show merchant.id <> "tripDistance : " <> show tripDistance
  pure Success

castBatchSplitByPickupDistance :: Common.BatchSplitByPickupDistance -> DriverPool.BatchSplitByPickupDistance
castBatchSplitByPickupDistance Common.BatchSplitByPickupDistance {..} = DriverPool.BatchSplitByPickupDistance {..}

castOnRideSplitByPickupDistance :: Common.BatchSplitByPickupDistanceOnRide -> DriverPool.BatchSplitByPickupDistanceOnRide
castOnRideSplitByPickupDistance Common.BatchSplitByPickupDistanceOnRide {..} = DriverPool.BatchSplitByPickupDistanceOnRide {..}

castOnRideRadiusConfig :: Common.OnRideRadiusConfig -> DriverPool.OnRideRadiusConfig
castOnRideRadiusConfig Common.OnRideRadiusConfig {..} = DriverPool.OnRideRadiusConfig {onRideRadius = maybe onRideRadius distanceToMeters onRideRadiusWithUnit, ..}

---------------------------------------------------------------------
postMerchantConfigDriverPoolCreate ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe HighPrecDistance ->
  Maybe DistanceUnit ->
  Maybe Common.VehicleVariant ->
  Maybe Text ->
  Meters ->
  SL.Area ->
  Common.DriverPoolConfigCreateReq ->
  Flow APISuccess
postMerchantConfigDriverPoolCreate merchantShortId opCity reqTripDistanceValue reqDistanceUnit mbVariant mbTripCategory reqTripDistance area req = do
  runRequestValidation Common.validateDriverPoolConfigCreateReq req
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.getMerchantOpCity merchant (Just opCity)
  let (distanceUnit, merchantOpCityId) = (merchantOpCity.distanceUnit, merchantOpCity.id)
  let tripDistance = maybe reqTripDistance distanceToMeters (Distance <$> reqTripDistanceValue <*> reqDistanceUnit)
  let tripCategory = fromMaybe "All" mbTripCategory
  let serviceTier = DVeh.castVariantToServiceTier <$> mbVariant
  mbConfig <- getOneConfig (DriverPoolConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, tripDistance = Just tripDistance, area = Just area, vehicleVariant = serviceTier, tripCategory = Just tripCategory}) (Just (maybeToList <$> CQDPC.findByMerchantOpCityIdAndTripDistanceAndAreaAndDVeh merchantOpCityId tripDistance serviceTier tripCategory area (Just []) Nothing))
  whenJust mbConfig $ \_ -> throwError (DriverPoolConfigAlreadyExists merchantOpCityId.getId tripDistance)
  newConfig <- buildDriverPoolConfig merchant.id merchantOpCityId tripDistance distanceUnit area serviceTier tripCategory req
  _ <- CQDPC.create newConfig
  -- We should clear cache here, because cache contains list of all configs for current merchantId
  CQDPC.clearCache merchantOpCityId
  logTagInfo "dashboard -> postMerchantConfigDriverPoolCreate : " $ show merchant.id <> "tripDistance : " <> show tripDistance
  pure Success

buildDriverPoolConfig ::
  (MonadTime m, MonadGuid m) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Meters ->
  DistanceUnit ->
  SL.Area ->
  Maybe ServiceTierType ->
  Text ->
  Common.DriverPoolConfigCreateReq ->
  m DDPC.DriverPoolConfig
buildDriverPoolConfig merchantId merchantOpCityId tripDistance distanceUnit area vehicleVariant tripCategory Common.DriverPoolConfigCreateReq {..} = do
  now <- getCurrentTime
  id <- generateGUID
  pure
    DDPC.DriverPoolConfig
      { merchantId,
        merchantOperatingCityId = merchantOpCityId,
        distanceBasedBatchSplit = map castBatchSplitByPickupDistance distanceBasedBatchSplit,
        scheduleTryTimes = [],
        updatedAt = now,
        createdAt = now,
        thresholdToIgnoreActualDistanceThreshold = Nothing,
        onRideBatchSplitConfig = map castOnRideSplitByPickupDistance onRideBatchSplitConfig,
        onRideRadiusConfig = map castOnRideRadiusConfig onRideRadiusConfig,
        batchSizeOnRide = batchSizeOnRide,
        timeBounds = Unbounded,
        minRadiusOfSearch = maybe minRadiusOfSearch distanceToMeters minRadiusOfSearchWithUnit,
        maxRadiusOfSearch = maybe maxRadiusOfSearch distanceToMeters maxRadiusOfSearchWithUnit,
        radiusStepSize = Nothing,
        -- Not settable from the dashboard yet; all are opt-in dispatch tuning driven from config.
        softMaxParallelSearchRequests = Nothing,
        autoAssignMaxPickupDistance = Nothing,
        enableDynamicPickupDistanceAndDuration = Nothing,
        enableEarlyBatchAdvanceOnFullReject = Nothing,
        batchingMode = Nothing,
        nextBatchScheduleTime = Nothing,
        srdCountersBulkChunkSize = Nothing,
        idleBulkChunkSize = Nothing,
        actualDistanceThreshold = distanceToMeters <$> actualDistanceThresholdWithUnit <|> actualDistanceThreshold,
        radiusShrinkValueForDriversOnRide = maybe radiusShrinkValueForDriversOnRide distanceToMeters radiusShrinkValueForDriversOnRideWithUnit,
        driverToDestinationDistanceThreshold = maybe driverToDestinationDistanceThreshold distanceToMeters driverToDestinationDistanceThresholdWithUnit,
        actualDistanceThresholdOnRide = distanceToMeters <$> actualDistanceThresholdOnRideWithUnit <|> actualDistanceThresholdOnRide,
        selfRequestIfRiderIsDriver = False,
        ..
      }

---------------------------------------------------------------------
postMerchantConfigDriverPoolUpsert ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.UpsertDriverPoolConfigCsvReq ->
  Flow Common.APISuccessWithUnprocessedEntities
postMerchantConfigDriverPoolUpsert merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.getMerchantOpCity merchant (Just opCity)
  let (distanceUnit, merchantOpCityId) = (merchantOpCity.distanceUnit, merchantOpCity.id)

  driverPoolConfigs <- readDriverPoolConfigCsv req.file distanceUnit merchant.id merchantOpCityId

  unprocessedEntities <-
    foldlM
      ( \unprocessedEntities config -> do
          withTryCatch
            "processDriverPoolConfigUpsert"
            (upsertDriverPoolConfig merchantOpCityId config)
            >>= \case
              Left err -> return $ unprocessedEntities <> ["Unable to upsert driver pool config: " <> show err]
              Right _ -> return unprocessedEntities
      )
      []
      driverPoolConfigs

  CQDPC.clearCache merchantOpCityId
  logTagInfo "dashboard -> postMerchantConfigDriverPoolUpsert : " $ show merchant.id
  return $ Common.APISuccessWithUnprocessedEntities unprocessedEntities
  where
    readDriverPoolConfigCsv :: FilePath -> DistanceUnit -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow [DDPC.DriverPoolConfig]
    readDriverPoolConfigCsv csvFile distanceUnit merchantId merchantOpCityId = do
      csvData <- L.runIO $ BS.readFile csvFile
      case (decodeByName $ LBS.fromStrict csvData :: Either String (Header, V.Vector DriverPoolConfigCSVRow)) of
        Left err -> throwError (InvalidRequest $ "CSV parsing error: " <> show err)
        Right (_, v) -> V.imapM (makeDriverPoolConfig distanceUnit merchantId merchantOpCityId) v >>= (pure . V.toList)

    makeDriverPoolConfig :: DistanceUnit -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Int -> DriverPoolConfigCSVRow -> Flow DDPC.DriverPoolConfig
    makeDriverPoolConfig distanceUnit merchantId merchantOpCityId idx row = do
      now <- getCurrentTime
      configId <- generateGUID

      tripDistance :: Meters <- readCSVField idx row.tripDistance "Trip Distance"
      area :: SL.Area <- readCSVField idx row.area "Area"
      tripCategory :: Text <- cleanCSVField idx row.tripCategory "Trip Category"
      let vehicleVariant :: Maybe ServiceTierType = readMaybeCSVField idx row.vehicleVariant "Vehicle Variant"
      let enablePriorityTagSplit :: Maybe Bool = readMaybeCSVField idx (fromMaybe "" row.enablePriorityTagSplit) "Enable Priority Tag Split"

      minRadiusOfSearch :: Meters <- readCSVField idx row.minRadiusOfSearch "Min Radius Of Search"
      maxRadiusOfSearch :: Meters <- readCSVField idx row.maxRadiusOfSearch "Max Radius Of Search"
      driverBatchSize :: Int <- readCSVField idx row.driverBatchSize "Driver Batch Size"
      maxNumberOfBatches :: Int <- readCSVField idx row.maxNumberOfBatches "Max Number Of Batches"
      maxParallelSearchRequests :: Int <- readCSVField idx row.maxParallelSearchRequests "Max Parallel Search Requests"
      maxParallelSearchRequestsOnRide :: Int <- readCSVField idx row.maxParallelSearchRequestsOnRide "Max Parallel Search Requests On Ride"
      singleBatchProcessTime :: Seconds <- readCSVField idx row.singleBatchProcessTime "Single Batch Process Time"
      radiusShrinkValueForDriversOnRide :: Meters <- readCSVField idx row.radiusShrinkValueForDriversOnRide "Radius Shrink Value For Drivers On Ride"
      driverToDestinationDistanceThreshold :: Meters <- readCSVField idx row.driverToDestinationDistanceThreshold "Driver To Destination Distance Threshold"
      driverToDestinationDuration :: Seconds <- readCSVField idx row.driverToDestinationDuration "Driver To Destination Duration"
      maxDriverQuotesRequired :: Int <- readCSVField idx row.maxDriverQuotesRequired "Max Driver Quotes Required"
      driverQuoteLimit :: Int <- readCSVField idx row.driverQuoteLimit "Driver Quote Limit"
      driverRequestCountLimit :: Int <- readCSVField idx row.driverRequestCountLimit "Driver Request Count Limit"
      driverPositionInfoExpiry :: Maybe Seconds <- readCSVField idx row.driverPositionInfoExpiry "Driver Position Info Expiry"
      actualDistanceThreshold :: Maybe Meters <- readCSVField idx row.actualDistanceThreshold "Actual Distance Threshold"
      actualDistanceThresholdOnRide :: Maybe Meters <- readCSVField idx row.actualDistanceThresholdOnRide "Actual Distance Threshold On Ride"
      enableForwardBatching :: Bool <- readCSVField idx row.enableForwardBatching "Enable Forward Batching"
      batchSizeOnRide :: Int <- readCSVField idx row.batchSizeOnRide "Batch Size On Ride"
      thresholdToIgnoreActualDistanceThreshold :: Maybe Meters <- readCSVField idx row.thresholdToIgnoreActualDistanceThreshold "Threshold To Ignore Actual Distance Threshold"
      selfRequestIfRiderIsDriver :: Bool <- readCSVField idx row.selfRequestIfRiderIsDriver "Self Request If Rider Is Driver"
      batchSizeOnRideWithStraightLineDistance :: Maybe Int <- readCSVField idx row.batchSizeOnRideWithStraightLineDistance "Batch Size On Ride With Straight Line Distance"
      useOneToOneOsrmMapping :: Maybe Bool <- readCSVField idx row.useOneToOneOsrmMapping "Use One To One Osrm Mapping"
      dynamicBatchSize :: [Int] <- readCSVField idx row.dynamicBatchSize "Dynamic Batch Size"
      distanceBasedBatchSplit :: [DriverPool.BatchSplitByPickupDistance] <- readCSVField idx row.distanceBasedBatchSplit "Distance Based Batch Split"
      scheduleTryTimes :: [Int] <- readCSVField idx row.scheduleTryTimes "Schedule Try Times"
      onRideBatchSplitConfig :: [DriverPool.BatchSplitByPickupDistanceOnRide] <- readCSVField idx row.onRideBatchSplitConfig "On Ride Batch Split Config"
      onRideRadiusConfig :: [DriverPool.OnRideRadiusConfig] <- readCSVField idx row.onRideRadiusConfig "On Ride Radius Config"
      timeBounds :: TimeBound <- readCSVField idx row.timeBounds "Time Bounds"
      currentRideTripCategoryValidForForwardBatching :: [Text] <- readCSVField idx row.currentRideTripCategoryValidForForwardBatching "Current Ride Trip Category Valid For Forward Batching"

      pure
        DDPC.DriverPoolConfig
          { id = configId,
            merchantId,
            merchantOperatingCityId = merchantOpCityId,
            tripDistance,
            area,
            tripCategory,
            vehicleVariant,
            minRadiusOfSearch,
            maxRadiusOfSearch,
            radiusStepSize = Nothing,
            driverBatchSize,
            maxNumberOfBatches,
            maxParallelSearchRequests,
            maxParallelSearchRequestsOnRide,
            -- Not part of the CSV upload yet; all are opt-in dispatch tuning driven from config.
            softMaxParallelSearchRequests = Nothing,
            autoAssignMaxPickupDistance = Nothing,
            enableDynamicPickupDistanceAndDuration = Nothing,
            enableEarlyBatchAdvanceOnFullReject = Nothing,
            batchingMode = Nothing,
            nextBatchScheduleTime = Nothing,
            srdCountersBulkChunkSize = Nothing,
            idleBulkChunkSize = Nothing,
            singleBatchProcessTime,
            radiusShrinkValueForDriversOnRide,
            driverToDestinationDistanceThreshold,
            driverToDestinationDuration,
            maxDriverQuotesRequired,
            driverQuoteLimit,
            driverRequestCountLimit,
            driverPositionInfoExpiry,
            actualDistanceThreshold,
            actualDistanceThresholdOnRide,
            enableForwardBatching,
            batchSizeOnRide,
            distanceUnit,
            distanceBasedBatchSplit,
            scheduleTryTimes,
            onRideBatchSplitConfig,
            onRideRadiusConfig,
            thresholdToIgnoreActualDistanceThreshold,
            timeBounds,
            selfRequestIfRiderIsDriver,
            enablePriorityTagSplit,
            batchSizeOnRideWithStraightLineDistance,
            currentRideTripCategoryValidForForwardBatching,
            useOneToOneOsrmMapping,
            dynamicBatchSize = V.fromList dynamicBatchSize,
            createdAt = now,
            updatedAt = now
          }

    upsertDriverPoolConfig :: Id DMOC.MerchantOperatingCity -> DDPC.DriverPoolConfig -> Flow ()
    upsertDriverPoolConfig merchantOpCityId config = do
      mbExistingConfig <-
        getOneConfig
          (DriverPoolConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, tripDistance = Just config.tripDistance, area = Just config.area, vehicleVariant = config.vehicleVariant, tripCategory = Just config.tripCategory})
          (Just (maybeToList <$> CQDPC.findByMerchantOpCityIdAndTripDistanceAndAreaAndDVeh merchantOpCityId config.tripDistance config.vehicleVariant config.tripCategory config.area (Just []) Nothing))
      case mbExistingConfig of
        Just existingConfig -> do
          let updatedConfig =
                existingConfig
                  { DDPC.minRadiusOfSearch = config.minRadiusOfSearch,
                    DDPC.maxRadiusOfSearch = config.maxRadiusOfSearch,
                    DDPC.driverBatchSize = config.driverBatchSize,
                    DDPC.maxNumberOfBatches = config.maxNumberOfBatches,
                    DDPC.maxParallelSearchRequests = config.maxParallelSearchRequests,
                    DDPC.maxParallelSearchRequestsOnRide = config.maxParallelSearchRequestsOnRide,
                    DDPC.singleBatchProcessTime = config.singleBatchProcessTime,
                    DDPC.radiusShrinkValueForDriversOnRide = config.radiusShrinkValueForDriversOnRide,
                    DDPC.driverToDestinationDistanceThreshold = config.driverToDestinationDistanceThreshold,
                    DDPC.driverToDestinationDuration = config.driverToDestinationDuration,
                    DDPC.maxDriverQuotesRequired = config.maxDriverQuotesRequired,
                    DDPC.driverQuoteLimit = config.driverQuoteLimit,
                    DDPC.driverRequestCountLimit = config.driverRequestCountLimit,
                    DDPC.driverPositionInfoExpiry = config.driverPositionInfoExpiry,
                    DDPC.actualDistanceThreshold = config.actualDistanceThreshold,
                    DDPC.actualDistanceThresholdOnRide = config.actualDistanceThresholdOnRide,
                    DDPC.enableForwardBatching = config.enableForwardBatching,
                    DDPC.batchSizeOnRide = config.batchSizeOnRide,
                    DDPC.distanceBasedBatchSplit = config.distanceBasedBatchSplit,
                    DDPC.scheduleTryTimes = config.scheduleTryTimes,
                    DDPC.onRideBatchSplitConfig = config.onRideBatchSplitConfig,
                    DDPC.onRideRadiusConfig = config.onRideRadiusConfig,
                    DDPC.thresholdToIgnoreActualDistanceThreshold = config.thresholdToIgnoreActualDistanceThreshold,
                    DDPC.timeBounds = config.timeBounds,
                    DDPC.selfRequestIfRiderIsDriver = config.selfRequestIfRiderIsDriver,
                    DDPC.enablePriorityTagSplit = config.enablePriorityTagSplit,
                    DDPC.batchSizeOnRideWithStraightLineDistance = config.batchSizeOnRideWithStraightLineDistance,
                    DDPC.currentRideTripCategoryValidForForwardBatching = config.currentRideTripCategoryValidForForwardBatching,
                    DDPC.useOneToOneOsrmMapping = config.useOneToOneOsrmMapping,
                    DDPC.dynamicBatchSize = config.dynamicBatchSize,
                    DDPC.updatedAt = config.updatedAt
                  }
          CQDPC.update updatedConfig
        Nothing -> do
          CQDPC.create config

data DriverPoolConfigCSVRow = DriverPoolConfigCSVRow
  { tripDistance :: Text,
    area :: Text,
    tripCategory :: Text,
    vehicleVariant :: Text,
    minRadiusOfSearch :: Text,
    maxRadiusOfSearch :: Text,
    driverBatchSize :: Text,
    maxNumberOfBatches :: Text,
    maxParallelSearchRequests :: Text,
    maxParallelSearchRequestsOnRide :: Text,
    singleBatchProcessTime :: Text,
    radiusShrinkValueForDriversOnRide :: Text,
    driverToDestinationDistanceThreshold :: Text,
    driverToDestinationDuration :: Text,
    maxDriverQuotesRequired :: Text,
    driverQuoteLimit :: Text,
    driverRequestCountLimit :: Text,
    driverPositionInfoExpiry :: Text,
    actualDistanceThreshold :: Text,
    actualDistanceThresholdOnRide :: Text,
    enableForwardBatching :: Text,
    batchSizeOnRide :: Text,
    thresholdToIgnoreActualDistanceThreshold :: Text,
    selfRequestIfRiderIsDriver :: Text,
    enablePriorityTagSplit :: Maybe Text,
    batchSizeOnRideWithStraightLineDistance :: Text,
    useOneToOneOsrmMapping :: Text,
    dynamicBatchSize :: Text,
    distanceBasedBatchSplit :: Text,
    scheduleTryTimes :: Text,
    onRideBatchSplitConfig :: Text,
    onRideRadiusConfig :: Text,
    timeBounds :: Text,
    currentRideTripCategoryValidForForwardBatching :: Text
  }
  deriving (Generic, Show)

instance FromNamedRecord DriverPoolConfigCSVRow where
  parseNamedRecord r =
    DriverPoolConfigCSVRow
      <$> r .: "tripDistance"
      <*> r .: "area"
      <*> r .: "tripCategory"
      <*> r .: "vehicleVariant"
      <*> r .: "minRadiusOfSearch"
      <*> r .: "maxRadiusOfSearch"
      <*> r .: "driverBatchSize"
      <*> r .: "maxNumberOfBatches"
      <*> r .: "maxParallelSearchRequests"
      <*> r .: "maxParallelSearchRequestsOnRide"
      <*> r .: "singleBatchProcessTime"
      <*> r .: "radiusShrinkValueForDriversOnRide"
      <*> r .: "driverToDestinationDistanceThreshold"
      <*> r .: "driverToDestinationDuration"
      <*> r .: "maxDriverQuotesRequired"
      <*> r .: "driverQuoteLimit"
      <*> r .: "driverRequestCountLimit"
      <*> r .: "driverPositionInfoExpiry"
      <*> r .: "actualDistanceThreshold"
      <*> r .: "actualDistanceThresholdOnRide"
      <*> r .: "enableForwardBatching"
      <*> r .: "batchSizeOnRide"
      <*> r .: "thresholdToIgnoreActualDistanceThreshold"
      <*> r .: "selfRequestIfRiderIsDriver"
      <*> optional (r .: "enablePriorityTagSplit")
      <*> r .: "batchSizeOnRideWithStraightLineDistance"
      <*> r .: "useOneToOneOsrmMapping"
      <*> r .: "dynamicBatchSize"
      <*> r .: "distanceBasedBatchSplit"
      <*> r .: "scheduleTryTimes"
      <*> r .: "onRideBatchSplitConfig"
      <*> r .: "onRideRadiusConfig"
      <*> r .: "timeBounds"
      <*> r .: "currentRideTripCategoryValidForForwardBatching"

---------------------------------------------------------------------
getMerchantConfigDriverIntelligentPool :: ShortId DM.Merchant -> Context.City -> Flow Common.DriverIntelligentPoolConfigRes
getMerchantConfigDriverIntelligentPool merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  config <- CDIPC.getDriverIntelligentPoolConfigFromDB merchantOpCityId >>= fromMaybeM (DriverIntelligentPoolConfigNotFound merchantOpCityId.getId)
  pure $ mkDriverIntelligentPoolConfigRes config

mkDriverIntelligentPoolConfigRes :: DDIPC.DriverIntelligentPoolConfig -> Common.DriverIntelligentPoolConfigRes
mkDriverIntelligentPoolConfigRes DDIPC.DriverIntelligentPoolConfig {..} = Common.DriverIntelligentPoolConfigRes {..}

---------------------------------------------------------------------
postMerchantConfigDriverIntelligentPoolUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.DriverIntelligentPoolConfigUpdateReq ->
  Flow APISuccess
postMerchantConfigDriverIntelligentPoolUpdate merchantShortId opCity req = do
  runRequestValidation Common.validateDriverIntelligentPoolConfigUpdateReq req
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  config <- CDIPC.getDriverIntelligentPoolConfigFromDB merchantOpCityId >>= fromMaybeM (DriverIntelligentPoolConfigNotFound merchantOpCityId.getId)
  let updConfig =
        config{DDIPC.availabilityTimeWeightage = maybe config.availabilityTimeWeightage (.value) req.availabilityTimeWeightage,
               DDIPC.availabilityTimeWindowOption = fromMaybe config.availabilityTimeWindowOption req.availabilityTimeWindowOption,
               DDIPC.acceptanceRatioWeightage = maybe config.acceptanceRatioWeightage (.value) req.acceptanceRatioWeightage,
               DDIPC.acceptanceRatioWindowOption = fromMaybe config.acceptanceRatioWindowOption req.acceptanceRatioWindowOption,
               DDIPC.cancellationRatioWeightage = maybe config.cancellationRatioWeightage (.value) req.cancellationRatioWeightage,
               DDIPC.cancellationAndRideFrequencyRatioWindowOption = fromMaybe config.cancellationAndRideFrequencyRatioWindowOption req.cancellationAndRideFrequencyRatioWindowOption,
               DDIPC.minQuotesToQualifyForIntelligentPool = maybe config.minQuotesToQualifyForIntelligentPool (.value) req.minQuotesToQualifyForIntelligentPool,
               DDIPC.minQuotesToQualifyForIntelligentPoolWindowOption = fromMaybe config.minQuotesToQualifyForIntelligentPoolWindowOption req.minQuotesToQualifyForIntelligentPoolWindowOption,
               DDIPC.intelligentPoolPercentage = maybe config.intelligentPoolPercentage (.value) req.intelligentPoolPercentage,
               DDIPC.speedNormalizer = maybe config.speedNormalizer (.value) req.speedNormalizer,
               DDIPC.driverSpeedWeightage = maybe config.driverSpeedWeightage (.value) req.driverSpeedWeightage,
               DDIPC.minLocationUpdates = maybe config.minLocationUpdates (.value) req.minLocationUpdates,
               DDIPC.locationUpdateSampleTime = maybe config.locationUpdateSampleTime (.value) req.locationUpdateSampleTime,
               DDIPC.defaultDriverSpeed = maybe config.defaultDriverSpeed (.value) req.defaultDriverSpeed
              }
  _ <- CQDIPC.update updConfig
  CQDIPC.clearCache merchantOpCityId
  logTagInfo "dashboard -> postMerchantConfigDriverIntelligentPoolUpdate : " (show merchant.id)
  pure Success

---------------------------------------------------------------------
getMerchantConfigOnboardingDocument :: ShortId DM.Merchant -> Context.City -> Maybe Common.DocumentType -> Maybe Common.VehicleCategory -> Maybe Common.DocumentVerificationConfigRole -> Flow Common.DocumentVerificationConfigRes
getMerchantConfigOnboardingDocument merchantShortId opCity mbReqDocumentType mbCategory mbReqRole = do
  let role = castDocumentVerificationConfigRole mbReqRole
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  configs <- getConfig (DocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = castDocumentType <$> mbReqDocumentType, vehicleCategory = mbCategory, onboardingType = Just (roleOnboardingType role), role = Just role}) Nothing
  pure $ mkDocumentVerificationConfigRes <$> configs

mkDocumentVerificationConfigRes :: DVC.DocumentVerificationConfig -> Common.DocumentVerificationConfigItem
mkDocumentVerificationConfigRes DVC.DocumentVerificationConfig {..} =
  Common.DocumentVerificationConfigItem
    { documentType = castDDocumentType documentType,
      vehicleClassCheckType = castDVehicleClassCheckType vehicleClassCheckType,
      supportedVehicleClasses = castDSupportedVehicleClasses supportedVehicleClasses,
      rcNumberPrefixList = Just rcNumberPrefixList,
      documentFlowGrouping = castDocumentFlowGrouping $ fromMaybe DVC.STANDARD documentFlowGrouping,
      ..
    }

castDSupportedVehicleClasses :: DVC.SupportedVehicleClasses -> Common.SupportedVehicleClasses
castDSupportedVehicleClasses = \case
  DVC.DLValidClasses cfg -> Common.DLValidClasses cfg
  DVC.RCValidClasses cfg -> Common.RCValidClasses (castDClassVariantMap <$> cfg)

castDClassVariantMap :: DVC.VehicleClassVariantMap -> Common.VehicleClassVariantMap
castDClassVariantMap DVC.VehicleClassVariantMap {..} =
  Common.VehicleClassVariantMap
    { vehicleVariant = vehicleVariant,
      vehicleModel = fromMaybe "" vehicleModel,
      ..
    }

castDVehicleClassCheckType :: DVC.VehicleClassCheckType -> Common.VehicleClassCheckType
castDVehicleClassCheckType = \case
  DVC.Infix -> Common.Infix
  DVC.Prefix -> Common.Prefix
  DVC.Suffix -> Common.Suffix
  DVC.Exact -> Common.Exact

castDocumentFlowGrouping :: DVC.DocumentFlowGrouping -> Common.DocumentFlowGrouping
castDocumentFlowGrouping = \case
  DVC.COMMON -> Common.COMMON
  DVC.STANDARD -> Common.STANDARD

castDDocumentType :: DVC.DocumentType -> Common.DocumentType
castDDocumentType = \case
  DVC.DriverLicense -> Common.DL
  DVC.VehicleRegistrationCertificate -> Common.RC
  DVC.VehiclePUC -> Common.VehiclePUC
  DVC.VehiclePermit -> Common.VehiclePermit
  DVC.VehicleInsurance -> Common.VehicleInsurance
  DVC.VehicleFitnessCertificate -> Common.VehicleFitnessCertificate
  DVC.VehicleInspectionForm -> Common.VehicleInspectionForm
  DVC.DriverInspectionForm -> Common.DriverInspectionForm
  DVC.TrainingForm -> Common.TrainingForm
  DVC.InspectionHub -> Common.InspectionHub
  DVC.DriverInspectionHub -> Common.DriverInspectionHub
  DVC.ProfilePhoto -> Common.ProfilePhoto
  DVC.PanCard -> Common.PanCard
  DVC.VehicleNOC -> Common.VehicleNOC
  DVC.DriverVehicleNOC -> Common.DriverVehicleNOC
  DVC.BusinessLicense -> Common.BusinessLicense
  DVC.Odometer -> Common.Odometer
  DVC.AadhaarCard -> Common.AadhaarCard
  DVC.GSTCertificate -> Common.GSTCertificate
  DVC.Permissions -> Common.Permissions
  DVC.SubscriptionPlan -> Common.SubscriptionPlan
  DVC.ProfileDetails -> Common.ProfileDetails
  DVC.SocialSecurityNumber -> Common.SocialSecurityNumber
  DVC.BackgroundVerification -> Common.BackgroundVerification
  DVC.UploadProfile -> Common.UploadProfile
  DVC.VehicleFront -> Common.VehicleFront
  DVC.VehicleBack -> Common.VehicleBack
  DVC.VehicleRight -> Common.VehicleRight
  DVC.VehicleLeft -> Common.VehicleLeft
  DVC.VehicleFrontInterior -> Common.VehicleFrontInterior
  DVC.VehicleBackInterior -> Common.VehicleBackInterior
  DVC.KIWADriverCard -> Common.KIWADriverCard
  DVC.KIWATaxiPermit -> Common.KIWATaxiPermit
  DVC.KvKChamberOfCommerceRegistration -> Common.KvKChamberOfCommerceRegistration
  DVC.TAXDetails -> Common.TAXDetails
  DVC.BankingDetails -> Common.BankingDetails
  DVC.VehicleDetails -> Common.VehicleDetails
  DVC.SchipolAirportAgreement -> Common.SchipolAirportAgreement
  DVC.SchipolSmartcardProof -> Common.SchipolSmartcardProof
  DVC.TXQualityMark -> Common.TXQualityMark
  DVC.TaxiDriverPermit -> Common.TaxiDriverPermit
  DVC.TaxiTransportLicense -> Common.TaxiTransportLicense
  DVC.FinnishIDResidencePermit -> Common.FinnishIDResidencePermit
  DVC.BusinessRegistrationExtract -> Common.BusinessRegistrationExtract
  DVC.PersonalId -> Common.PersonalId
  DVC.LocalResidenceProof -> Common.LocalResidenceProof
  DVC.PoliceVerificationCertificate -> Common.PoliceVerificationCertificate
  DVC.DrivingSchoolCertificate -> Common.DrivingSchoolCertificate
  DVC.LDCCertificate -> Common.LDCCertificate
  DVC.TDSCertificate -> Common.TDSCertificate
  DVC.TANCertificate -> Common.TANCertificate
  DVC.UDYAMCertificate -> Common.UDYAMCertificate
  DVC.PanAadhaarLinkage -> Common.PanAadhaarLink
  DVC.VoterIdCard -> Common.VoterIdCard
  DVC.OperatorPartnerCode -> Common.OperatorPartnerCode
  DVC.MedicalCertificate -> Common.MedicalCertificate
  DVC.Rating -> Common.Rating
  DVC.BotApproval -> Common.BotApproval
  DVC.NomineeDetails -> Common.NomineeDetails
  DVC.FleetRegistration -> Common.FleetRegistration
  DVC.NationalID -> Common.NationalID
  DVC.WorkingHoursMeter -> Common.WorkingHoursMeter
  DVC.IndividualLegalEntityId -> Common.IndividualLegalEntityId
  DVC.IndividualTAXDetails -> Common.IndividualTAXDetails
  DVC.IndividualCompanyDetails -> Common.IndividualCompanyDetails
  DVC.LegalEntityLegalEntityId -> Common.LegalEntityLegalEntityId
  DVC.LegalEntityTAXDetails -> Common.LegalEntityTAXDetails
  DVC.LegalEntityCompanyDetails -> Common.LegalEntityCompanyDetails
  DVC.TermsAndConditions -> Common.TermsAndConditions
  DVC.LedgerAdjustmentProof -> Common.LedgerAdjustmentProof
  DVC.BusinessAgreement -> Common.BusinessAgreement
  DVC.RoadTax -> Common.RoadTax
  DVC.SpeedLimiter -> Common.SpeedLimiter
  DVC.ChallanStatus -> Common.ChallanStatus
  DVC.ApplicantAadhaar -> Common.ApplicantAadhaar
  DVC.DriverAadhaar -> Common.DriverAadhaar

---------------------------------------------------------------------
postMerchantConfigOnboardingDocumentUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Common.DocumentVerificationConfigRole ->
  Common.DocumentType ->
  Common.VehicleCategory ->
  Common.DocumentVerificationConfigUpdateReq ->
  Flow APISuccess
postMerchantConfigOnboardingDocumentUpdate merchantShortId opCity mbReqRole reqDocumentType reqCategory req = do
  let role = castDocumentVerificationConfigRole mbReqRole
  validateDocumentVerificationConfigCategory role reqCategory
  -- runRequestValidation Common.validateDocumentVerificationConfigUpdateReq req
  merchant <- findMerchantByShortId merchantShortId
  let documentType = castDocumentType reqDocumentType
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  config <- getOneConfig (DocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = Just documentType, vehicleCategory = Just reqCategory, onboardingType = Just (roleOnboardingType role), role = Just role}) Nothing >>= fromMaybeM (DocumentVerificationConfigDoesNotExist merchantOpCityId.getId $ show documentType)
  let updConfig =
        config{DVC.checkExtraction = maybe config.checkExtraction (.value) req.checkExtraction,
               DVC.checkExpiry = maybe config.checkExpiry (.value) req.checkExpiry,
               DVC.supportedVehicleClasses = maybe config.supportedVehicleClasses castSupportedVehicleClasses req.supportedVehicleClasses,
               DVC.vehicleClassCheckType = maybe config.vehicleClassCheckType (castVehicleClassCheckType . (.value)) req.vehicleClassCheckType,
               DVC.rcNumberPrefixList = maybe config.rcNumberPrefixList (.value) req.rcNumberPrefixList,
               DVC.maxRetryCount = maybe config.maxRetryCount (.value) req.maxRetryCount,
               DVC.documentFlowGrouping = maybe config.documentFlowGrouping (Just . castDocumentFlowGroupingFromReq . (.value)) req.documentFlowGrouping
              }
  _ <- CQDVC.update updConfig
  CQDVC.clearCache merchantOpCityId
  logTagInfo "dashboard -> postMerchantConfigOnboardingDocumentUpdate : " $ show merchant.id <> "documentType : " <> show documentType
  pure Success

castSupportedVehicleClasses :: Common.SupportedVehicleClasses -> DVC.SupportedVehicleClasses
castSupportedVehicleClasses = \case
  Common.DLValidClasses cfg -> DVC.DLValidClasses cfg
  Common.RCValidClasses cfg -> DVC.RCValidClasses (castClassVariantMap <$> cfg)

castClassVariantMap :: Common.VehicleClassVariantMap -> DVC.VehicleClassVariantMap
castClassVariantMap Common.VehicleClassVariantMap {..} =
  DVC.VehicleClassVariantMap
    { vehicleVariant = vehicleVariant,
      vehicleModel = Just vehicleModel,
      ..
    }

castVehicleClassCheckType :: Common.VehicleClassCheckType -> DVC.VehicleClassCheckType
castVehicleClassCheckType = \case
  Common.Infix -> DVC.Infix
  Common.Prefix -> DVC.Prefix
  Common.Suffix -> DVC.Suffix
  Common.Exact -> DVC.Exact

castDocumentVerificationConfigRole :: Maybe Common.DocumentVerificationConfigRole -> DP.Role
castDocumentVerificationConfigRole = \case
  Nothing -> DP.DRIVER
  Just Common.FLEET_OWNER -> DP.FLEET_OWNER
  Just Common.FLEET_BUSINESS -> DP.FLEET_BUSINESS

validateDocumentVerificationConfigCategory :: (MonadThrow m, Log m) => DP.Role -> DVC.VehicleCategory -> m ()
validateDocumentVerificationConfigCategory role category =
  when (role /= DP.DRIVER && category /= DVC.CAR) $
    throwError $ InvalidRequest "Only CAR vehicleCategory is allowed for non-DRIVER roles"

roleOnboardingType :: DP.Role -> DFO.OnboardingType
roleOnboardingType DP.DRIVER = DFO.individualBaseOnboardingType
roleOnboardingType _ = DFO.FleetOnboarding DFO.AnyFleet

castDocumentType :: Common.DocumentType -> DVC.DocumentType
castDocumentType = \case
  Common.DL -> DVC.DriverLicense
  Common.RC -> DVC.VehicleRegistrationCertificate
  Common.VehiclePUC -> DVC.VehiclePUC
  Common.VehiclePermit -> DVC.VehiclePermit
  Common.VehicleInsurance -> DVC.VehicleInsurance
  Common.VehicleFitnessCertificate -> DVC.VehicleFitnessCertificate
  Common.VehicleInspectionForm -> DVC.VehicleInspectionForm
  Common.DriverInspectionForm -> DVC.DriverInspectionForm
  Common.TrainingForm -> DVC.TrainingForm
  Common.ProfilePhoto -> DVC.ProfilePhoto
  Common.PanCard -> DVC.PanCard
  Common.VehicleNOC -> DVC.VehicleNOC
  Common.DriverVehicleNOC -> DVC.DriverVehicleNOC
  Common.BusinessLicense -> DVC.BusinessLicense
  Common.Odometer -> DVC.Odometer
  Common.InspectionHub -> DVC.InspectionHub
  Common.DriverInspectionHub -> DVC.DriverInspectionHub
  Common.AadhaarCard -> DVC.AadhaarCard
  Common.GSTCertificate -> DVC.GSTCertificate
  Common.Permissions -> DVC.Permissions
  Common.SubscriptionPlan -> DVC.SubscriptionPlan
  Common.ProfileDetails -> DVC.ProfileDetails
  Common.SocialSecurityNumber -> DVC.SocialSecurityNumber
  Common.BackgroundVerification -> DVC.BackgroundVerification
  Common.UploadProfile -> DVC.UploadProfile
  Common.VehicleFront -> DVC.VehicleFront
  Common.VehicleBack -> DVC.VehicleBack
  Common.VehicleRight -> DVC.VehicleRight
  Common.VehicleLeft -> DVC.VehicleLeft
  Common.VehicleFrontInterior -> DVC.VehicleFrontInterior
  Common.VehicleBackInterior -> DVC.VehicleBackInterior
  Common.KIWADriverCard -> DVC.KIWADriverCard
  Common.KIWATaxiPermit -> DVC.KIWATaxiPermit
  Common.KvKChamberOfCommerceRegistration -> DVC.KvKChamberOfCommerceRegistration
  Common.TAXDetails -> DVC.TAXDetails
  Common.BankingDetails -> DVC.BankingDetails
  Common.VehicleDetails -> DVC.VehicleDetails
  Common.SchipolAirportAgreement -> DVC.SchipolAirportAgreement
  Common.SchipolSmartcardProof -> DVC.SchipolSmartcardProof
  Common.TXQualityMark -> DVC.TXQualityMark
  Common.TaxiDriverPermit -> DVC.TaxiDriverPermit
  Common.TaxiTransportLicense -> DVC.TaxiTransportLicense
  Common.FinnishIDResidencePermit -> DVC.FinnishIDResidencePermit
  Common.BusinessRegistrationExtract -> DVC.BusinessRegistrationExtract
  Common.PersonalId -> DVC.PersonalId
  Common.LocalResidenceProof -> DVC.LocalResidenceProof
  Common.PoliceVerificationCertificate -> DVC.PoliceVerificationCertificate
  Common.DrivingSchoolCertificate -> DVC.DrivingSchoolCertificate
  Common.LDCCertificate -> DVC.LDCCertificate
  Common.TDSCertificate -> DVC.TDSCertificate
  Common.TANCertificate -> DVC.TANCertificate
  Common.UDYAMCertificate -> DVC.UDYAMCertificate
  Common.PanAadhaarLink -> DVC.PanAadhaarLinkage
  Common.VoterIdCard -> DVC.VoterIdCard
  Common.OperatorPartnerCode -> DVC.OperatorPartnerCode
  Common.MedicalCertificate -> DVC.MedicalCertificate
  Common.Rating -> DVC.Rating
  Common.BotApproval -> DVC.BotApproval
  Common.NomineeDetails -> DVC.NomineeDetails
  Common.FleetRegistration -> DVC.FleetRegistration
  Common.NationalID -> DVC.NationalID
  Common.WorkingHoursMeter -> DVC.WorkingHoursMeter
  Common.IndividualLegalEntityId -> DVC.IndividualLegalEntityId
  Common.IndividualTAXDetails -> DVC.IndividualTAXDetails
  Common.IndividualCompanyDetails -> DVC.IndividualCompanyDetails
  Common.LegalEntityLegalEntityId -> DVC.LegalEntityLegalEntityId
  Common.LegalEntityTAXDetails -> DVC.LegalEntityTAXDetails
  Common.LegalEntityCompanyDetails -> DVC.LegalEntityCompanyDetails
  Common.TermsAndConditions -> DVC.TermsAndConditions
  Common.LedgerAdjustmentProof -> DVC.LedgerAdjustmentProof
  Common.BusinessAgreement -> DVC.BusinessAgreement
  Common.RoadTax -> DVC.RoadTax
  Common.SpeedLimiter -> DVC.SpeedLimiter
  Common.ChallanStatus -> DVC.ChallanStatus
  Common.ApplicantAadhaar -> DVC.ApplicantAadhaar
  Common.DriverAadhaar -> DVC.DriverAadhaar

---------------------------------------------------------------------
postMerchantConfigOnboardingDocumentCreate ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Common.DocumentVerificationConfigRole ->
  Common.DocumentType ->
  Common.VehicleCategory ->
  Common.DocumentVerificationConfigCreateReq ->
  Flow APISuccess
postMerchantConfigOnboardingDocumentCreate merchantShortId opCity mbReqRole reqDocumentType reqCategory req = do
  let role = castDocumentVerificationConfigRole mbReqRole
  validateDocumentVerificationConfigCategory role reqCategory
  -- runRequestValidation Common.validateDocumentVerificationConfigCreateReq req
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let documentType = castDocumentType reqDocumentType
  mbConfig <- getOneConfig (DocumentVerificationConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, documentType = Just documentType, vehicleCategory = Just reqCategory, onboardingType = Just (roleOnboardingType role), role = Just role}) Nothing
  whenJust mbConfig $ \_ -> throwError (DocumentVerificationConfigAlreadyExists merchantOpCityId.getId $ show documentType)
  newConfig <- buildDocumentVerificationConfig merchant.id merchantOpCityId role documentType req
  isBackfilled <- any (\c -> c.role == DP.DRIVER && c.onboardingType == DFO.FleetOnboarding DFO.AnyFleet) <$> QDVC.findAllByMerchantOpCityId Nothing Nothing merchantOpCityId
  if role == DP.DRIVER && isBackfilled
    then do
      CQDVC.create newConfig {DVC.applicableTo = DVC.INDIVIDUAL}
      CQDVC.create newConfig {DVC.onboardingType = DFO.FleetOnboarding DFO.AnyFleet, DVC.applicableTo = DVC.FLEET}
    else CQDVC.create newConfig
  -- We should clear cache here, because cache contains list of all configs for current merchantId
  CQDVC.clearCache merchantOpCityId
  logTagInfo "dashboard -> postMerchantConfigOnboardingDocumentCreate : " $ show merchant.id <> "documentType : " <> show documentType
  pure Success

buildDocumentVerificationConfig ::
  MonadTime m =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DP.Role ->
  DVC.DocumentType ->
  Common.DocumentVerificationConfigCreateReq ->
  m DVC.DocumentVerificationConfig
buildDocumentVerificationConfig merchantId merchantOpCityId role documentType Common.DocumentVerificationConfigCreateReq {..} = do
  now <- getCurrentTime
  pure
    DVC.DocumentVerificationConfig
      { aiImageVerificationEnabled = Nothing,
        onboardingType = roleOnboardingType role,
        role = role,
        merchantId = merchantId,
        merchantOperatingCityId = merchantOpCityId,
        vehicleClassCheckType = castVehicleClassCheckType vehicleClassCheckType,
        supportedVehicleClasses = castSupportedVehicleClasses supportedVehicleClasses,
        rcNumberPrefixList = fromMaybe [] rcNumberPrefixList,
        dependencyDocumentType = [],
        description = Nothing,
        disableWarning = Nothing,
        isDisabled = False,
        isHidden = False,
        isMandatory = False,
        isMandatoryForEnabling = Just False,
        title = "Empty title",
        vehicleCategory = if role == DP.DRIVER then DVC.AUTO_CATEGORY else DVC.CAR,
        order = 0,
        isDefaultEnabledOnManualVerification = fromMaybe True isDefaultEnabledOnManualVerification,
        isImageValidationRequired = fromMaybe True isImageValidationRequired,
        doStrictVerifcation = fromMaybe True doStrictVerifcation,
        applicableTo = DVC.FLEET_AND_INDIVIDUAL,
        documentFields = Nothing,
        updatedAt = now,
        createdAt = now,
        documentCategory = castDocumentCategory <$> documentCategory,
        documentFlowGrouping = Just $ maybe DVC.STANDARD castDocumentFlowGroupingFromReq documentFlowGrouping,
        allowLicenseTransfer = Just False,
        forceImageVerification = Just False,
        failedAttemptLimit = Nothing,
        failedAttemptWindowSeconds = Nothing,
        rolesAllowedToUploadDocument = Nothing,
        isApprovalSupported = Nothing,
        isReminderSupported = Nothing,
        onlyImageVerificationStatusLookupRequired = Nothing,
        faceMatchSourceDoc = Nothing,
        markImageValidOnValidationSkip = Nothing,
        doNotValidateDuringOnboarding = Nothing,
        documentOnboardingStage = SDO.castDocumentOnboardingStageFromCommon <$> documentOnboardingStage,
        isDefaultVerifiedOnManualVerification = Nothing,
        allowNonTransportVehicle = Nothing,
        permitType = Just DVC.NONE,
        ..
      }
  where
    castDocumentCategory :: API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding.DocumentCategory -> DVC.DocumentCategory
    castDocumentCategory = \case
      API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding.Driver -> DVC.Driver
      API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding.Vehicle -> DVC.Vehicle
      API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding.Permission -> DVC.Permission
      API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding.Training -> DVC.Training
      API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding.Fleet -> DVC.Fleet
      API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding.SelfDeclaration -> DVC.SelfDeclaration

castDocumentFlowGroupingFromReq :: Common.DocumentFlowGrouping -> DVC.DocumentFlowGrouping
castDocumentFlowGroupingFromReq = \case
  Common.COMMON -> DVC.COMMON
  Common.STANDARD -> DVC.STANDARD

---------------------------------------------------------------------
postMerchantServiceConfigMapsUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.MapsServiceConfigUpdateReq ->
  Flow APISuccess
postMerchantServiceConfigMapsUpdate merchantShortId city req = do
  merchant <- findMerchantByShortId merchantShortId
  merchanOperatingCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just city)
  let serviceName = DMSC.MapsService $ Common.getMapsServiceFromReq req
  serviceConfig <- DMSC.MapsServiceConfig <$> Common.buildMapsServiceConfig req
  merchantServiceConfig <- DMSC.buildMerchantServiceConfig merchant.id serviceConfig merchanOperatingCityId
  CQMSC.upsertMerchantServiceConfig merchantServiceConfig merchanOperatingCityId
  CQMSC.clearCache serviceName merchanOperatingCityId
  logTagInfo "dashboard -> postMerchantServiceConfigMapsUpdate : " (show merchant.id)
  pure Success

---------------------------------------------------------------------
postMerchantServiceConfigSmsUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.SmsServiceConfigUpdateReq ->
  Flow APISuccess
postMerchantServiceConfigSmsUpdate merchantShortId city req = do
  merchant <- findMerchantByShortId merchantShortId
  merchanOperatingCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just city)
  let serviceName = DMSC.SmsService $ Common.getSmsServiceFromReq req
  serviceConfig <- DMSC.SmsServiceConfig <$> Common.buildSmsServiceConfig req
  merchantServiceConfig <- DMSC.buildMerchantServiceConfig merchant.id serviceConfig merchanOperatingCityId
  CQMSC.upsertMerchantServiceConfig merchantServiceConfig merchanOperatingCityId
  CQMSC.clearCache serviceName merchanOperatingCityId
  logTagInfo "dashboard -> postMerchantServiceConfigSmsUpdate : " (show merchant.id)
  pure Success

---------------------------------------------------------------------
getMerchantServiceUsageConfig ::
  ShortId DM.Merchant ->
  Context.City ->
  Flow Common.ServiceUsageConfigRes
getMerchantServiceUsageConfig merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  config <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  pure $ mkServiceUsageConfigRes config

mkServiceUsageConfigRes :: DMSUC.MerchantServiceUsageConfig -> Common.ServiceUsageConfigRes
mkServiceUsageConfigRes DMSUC.MerchantServiceUsageConfig {..} =
  Common.ServiceUsageConfigRes
    { getEstimatedPickupDistances = Just getEstimatedPickupDistances,
      getPickupRoutes = Just getPickupRoutes,
      getTripRoutes = Just getTripRoutes,
      ..
    }

---------------------------------------------------------------------
postMerchantServiceUsageConfigMapsUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.MapsServiceUsageConfigUpdateReq ->
  Flow APISuccess
postMerchantServiceUsageConfigMapsUpdate merchantShortId opCity req = do
  runRequestValidation Common.validateMapsServiceUsageConfigUpdateReq req
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  forM_ Maps.availableMapsServices $ \service -> do
    when (Common.mapsServiceUsedInReq req service) $ do
      void $
        getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DMSC.MapsService service)}) Nothing
          >>= fromMaybeM (InvalidRequest $ "Merchant config for maps service " <> show service <> " is not provided")

  merchantServiceUsageConfig <-
    getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  let updMerchantServiceUsageConfig =
        merchantServiceUsageConfig{DMSUC.getDistances = fromMaybe merchantServiceUsageConfig.getDistances req.getDistances,
                                   DMSUC.getEstimatedPickupDistances = fromMaybe merchantServiceUsageConfig.getEstimatedPickupDistances req.getEstimatedPickupDistances,
                                   DMSUC.getRoutes = fromMaybe merchantServiceUsageConfig.getRoutes req.getRoutes,
                                   DMSUC.snapToRoad = fromMaybe merchantServiceUsageConfig.snapToRoad req.snapToRoad,
                                   DMSUC.getPlaceName = fromMaybe merchantServiceUsageConfig.getPlaceName req.getPlaceName,
                                   DMSUC.getPlaceDetails = fromMaybe merchantServiceUsageConfig.getPlaceDetails req.getPlaceDetails,
                                   DMSUC.autoComplete = fromMaybe merchantServiceUsageConfig.autoComplete req.autoComplete,
                                   DMSUC.getEstimatedPickupDistancesFallback = fromMaybe merchantServiceUsageConfig.getEstimatedPickupDistancesFallback (Just <$> req.getEstimatedPickupDistancesFallback)
                                  }
  _ <- CQMSUC.updateMerchantServiceUsageConfig updMerchantServiceUsageConfig
  CQMSUC.clearCache merchantOpCityId
  invalidateConfigInMem LYT.MerchantServiceUsageConfigDriver
  logTagInfo "dashboard -> mapsServiceUsageConfigUpdate : " (show merchant.id)
  pure Success

---------------------------------------------------------------------
postMerchantServiceUsageConfigSmsUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.SmsServiceUsageConfigUpdateReq ->
  Flow APISuccess
postMerchantServiceUsageConfigSmsUpdate merchantShortId opCity req = do
  runRequestValidation Common.validateSmsServiceUsageConfigUpdateReq req
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  forM_ SMS.availableSmsServices $ \service -> do
    when (Common.smsServiceUsedInReq req service) $ do
      void $
        getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DMSC.SmsService service)}) Nothing
          >>= fromMaybeM (InvalidRequest $ "Merchant config for sms service " <> show service <> " is not provided")

  merchantServiceUsageConfig <-
    getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  let updMerchantServiceUsageConfig =
        merchantServiceUsageConfig{DMSUC.smsProvidersPriorityList = req.smsProvidersPriorityList
                                  }
  _ <- CQMSUC.updateMerchantServiceUsageConfig updMerchantServiceUsageConfig
  CQMSUC.clearCache merchantOpCityId
  invalidateConfigInMem LYT.MerchantServiceUsageConfigDriver
  logTagInfo "dashboard -> postMerchantServiceUsageConfigSmsUpdate : " (show merchant.id)
  pure Success

---------------------------------------------------------------------
postMerchantServiceConfigVerificationUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.VerificationServiceConfigUpdateReq ->
  Flow APISuccess
postMerchantServiceConfigVerificationUpdate merchantShortId city req = do
  merchant <- findMerchantByShortId merchantShortId
  merchanOperatingCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just city)
  let serviceName = DMSC.VerificationService $ Common.getVerificationServiceFromReq req
  serviceConfig <- DMSC.VerificationServiceConfig <$> Common.buildVerificationServiceConfig req
  merchantServiceConfig <- DMSC.buildMerchantServiceConfig merchant.id serviceConfig merchanOperatingCityId
  _ <- CQMSC.upsertMerchantServiceConfig merchantServiceConfig merchanOperatingCityId
  CQMSC.clearCache serviceName merchanOperatingCityId
  logTagInfo "dashboard -> postMerchantServiceConfigVerificationUpdate : " (show merchant.id)
  pure Success

---------------------------------------------------------------------
postMerchantConfigFarePolicyDriverExtraFeeBoundsCreate :: ShortId DM.Merchant -> Context.City -> Id Common.FarePolicy -> Maybe HighPrecDistance -> Maybe DistanceUnit -> Meters -> Common.CreateFPDriverExtraFeeReq -> Flow APISuccess
postMerchantConfigFarePolicyDriverExtraFeeBoundsCreate merchantShortId city reqFarePolicyId reqStartDistanceValue reqDistanceUnit reqStartDistance req = do
  let farePolicyId = cast reqFarePolicyId
  merchant <- findMerchantByShortId merchantShortId
  merchantOperatingCity <- CQMOC.getMerchantOpCity merchant (Just city)
  let startDistance = maybe reqStartDistance distanceToMeters (Distance <$> reqStartDistanceValue <*> reqDistanceUnit)
  SMerchant.checkCurrencies merchantOperatingCity.currency [req.minFeeWithCurrency, req.maxFeeWithCurrency, req.stepFeeWithCurrency, req.defaultStepFeeWithCurrency]
  mbFarePolicy <- QFPEFB.findByFarePolicyIdAndStartDistance farePolicyId startDistance
  whenJust mbFarePolicy $ \_ -> throwError $ InvalidRequest "Fare policy with the same id and startDistance already exists"
  farePolicyDetails <- buildFarePolicy farePolicyId startDistance req merchantOperatingCity.distanceUnit
  _ <- QFPEFB.create farePolicyDetails
  CQFP.clearCacheById farePolicyId
  pure Success
  where
    buildFarePolicy fpId strtDistance request distanceUnit = do
      let driverExtraFeeBounds =
            DFPEFB.DriverExtraFeeBounds
              { startDistance = strtDistance,
                minFee = fromMaybe (toHighPrecMoney request.minFee) $ request.minFeeWithCurrency <&> (.amount),
                maxFee = fromMaybe (toHighPrecMoney request.maxFee) $ request.maxFeeWithCurrency <&> (.amount),
                stepFee = fromMaybe (toHighPrecMoney request.stepFee) $ request.stepFeeWithCurrency <&> (.amount),
                defaultStepFee = fromMaybe (toHighPrecMoney request.defaultStepFee) $ request.defaultStepFeeWithCurrency <&> (.amount),
                distanceUnit
              }
      return (fpId, driverExtraFeeBounds)

---------------------------------------------------------------------
postMerchantConfigFarePolicyDriverExtraFeeBoundsUpdate :: ShortId DM.Merchant -> Context.City -> Id Common.FarePolicy -> Maybe HighPrecDistance -> Maybe DistanceUnit -> Meters -> Common.CreateFPDriverExtraFeeReq -> Flow APISuccess
postMerchantConfigFarePolicyDriverExtraFeeBoundsUpdate merchantShortId city reqFarePolicyId reqStartDistanceValue reqDistanceUnit reqStartDistance req = do
  let farePolicyId = cast reqFarePolicyId
  merchant <- findMerchantByShortId merchantShortId
  merchantOperatingCity <- CQMOC.getMerchantOpCity merchant (Just city)
  let startDistance = maybe reqStartDistance distanceToMeters (Distance <$> reqStartDistanceValue <*> reqDistanceUnit)
  SMerchant.checkCurrencies merchantOperatingCity.currency [req.minFeeWithCurrency, req.maxFeeWithCurrency, req.stepFeeWithCurrency, req.defaultStepFeeWithCurrency]
  let reqMinFee = fromMaybe (toHighPrecMoney req.minFee) $ req.minFeeWithCurrency <&> (.amount)
  let reqMaxFee = fromMaybe (toHighPrecMoney req.maxFee) $ req.maxFeeWithCurrency <&> (.amount)
  _ <- QFPEFB.findByFarePolicyIdAndStartDistance farePolicyId startDistance >>= fromMaybeM (InvalidRequest "Fare Policy with given id and startDistance not found")
  _ <- QFPEFB.update farePolicyId startDistance reqMinFee reqMaxFee
  CQFP.clearCacheById farePolicyId
  pure Success

postMerchantConfigFarePolicyPerExtraKmRateUpdate :: ShortId DM.Merchant -> Context.City -> Id Common.FarePolicy -> Meters -> Common.UpdateFPPerExtraKmRateReq -> Flow APISuccess
postMerchantConfigFarePolicyPerExtraKmRateUpdate merchantShortId city reqFarePolicyId startDistance req = do
  let farePolicyId = cast reqFarePolicyId
  merchant <- findMerchantByShortId merchantShortId
  merchantOperatingCity <- CQMOC.getMerchantOpCity merchant (Just city)
  SMerchant.checkCurrencies merchantOperatingCity.currency [req.perExtraKmRateWithCurrency]
  _ <- QFPPDEKM.findByIdAndStartDistance farePolicyId startDistance >>= fromMaybeM (InvalidRequest "Fare Policy Parameters Per Extra Km Section with given id and start distance not found")
  _ <- QFPPDEKM.updatePerExtraKmRate farePolicyId startDistance $ fromMaybe req.perExtraKmRate (req.perExtraKmRateWithCurrency <&> (.amount))
  CQFP.clearCacheById farePolicyId
  pure Success

isBaseFareBelowMin :: Maybe HighPrecMoney -> HighPrecMoney -> Bool
isBaseFareBelowMin Nothing _ = False
isBaseFareBelowMin (Just minVal) baseFare = baseFare < minVal

getAllBaseFaresFromFarePolicy :: FarePolicy.FarePolicy -> [HighPrecMoney]
getAllBaseFaresFromFarePolicy fp = case fp.farePolicyDetails of
  FarePolicy.ProgressiveDetails d -> [d.baseFare]
  FarePolicy.SlabsDetails d -> (.baseFare) <$> NE.toList d.slabs
  FarePolicy.RentalDetails d -> [d.baseFare]
  FarePolicy.InterCityDetails d -> [d.baseFare]
  FarePolicy.AmbulanceDetails d -> (.baseFare) <$> NE.toList d.slabs
  FarePolicy.SharedRouteDetails d -> [d.baseFare, d.seatBaseFare]

postMerchantConfigFarePolicyUpdate :: ShortId DM.Merchant -> Context.City -> Id Common.FarePolicy -> Common.UpdateFarePolicyReq -> Flow APISuccess
postMerchantConfigFarePolicyUpdate _ _ reqFarePolicyId req = do
  let farePolicyId = cast reqFarePolicyId
  farePolicy <- CQFP.findFarePolicyFromDB farePolicyId >>= fromMaybeM (InvalidRequest "Fare Policy with given id not found")
  SMerchant.checkCurrencies farePolicy.currency $
    [ req.serviceChargeWithCurrency,
      req.perMinuteRideExtraTimeChargeWithCurrency,
      req.baseFareWithCurrency,
      req.deadKmFareWithCurrency
    ]
      <> maybe [] FarePolicy.getWaitingChargeFields req.waitingCharge
      <> maybe [] FarePolicy.getWaitingChargeInfoFields req.waitingChargeInfo
      <> maybe [] FarePolicy.getNightShiftChargeFields req.nightShiftCharge
  updatedFarePolicy <- mkUpdatedFarePolicy farePolicy
  CQFP.update' updatedFarePolicy
  CQFP.clearCacheById farePolicyId
  -- Per-(specialLocation, variant) per-km airport-fare results derived from this
  -- policy live in a separate Redis cache; drop them here so the next pickup-zone
  -- notification recomputes against the new policy.
  SpecialZoneDriverDemand.clearAirportPerKmFareCacheForPolicy farePolicyId
  pure Success
  where
    mkUpdatedFarePolicy FarePolicy.FarePolicy {..} = do
      fPDetails <- mkFarePolicyDetails id farePolicyDetails
      pure $
        FarePolicy.FarePolicy
          { serviceCharge = (req.serviceChargeWithCurrency <&> (.amount)) <|> (toHighPrecMoney <$> req.serviceCharge) <|> serviceCharge,
            nightShiftBounds = req.nightShiftBounds <|> nightShiftBounds,
            allowedTripDistanceBounds = (FarePolicy.mkAllowedTripDistanceBounds distanceUnit <$> req.allowedTripDistanceBounds) <|> allowedTripDistanceBounds,
            perMinuteRideExtraTimeCharge = (req.perMinuteRideExtraTimeChargeWithCurrency <&> (.amount)) <|> req.perMinuteRideExtraTimeCharge <|> perMinuteRideExtraTimeCharge,
            tollCharges = req.tollCharges <|> tollCharges,
            petCharges = req.petCharges <|> petCharges,
            driverAllowance = req.driverAllowance <|> driverAllowance,
            airportConvenienceFee = req.airportConvenienceFee <|> airportConvenienceFee,
            priorityCharges = req.priorityCharges <|> priorityCharges,
            businessDiscountPercentage = req.businessDiscountPercentage <|> businessDiscountPercentage,
            personalDiscountPercentage = req.personalDiscountPercentage <|> personalDiscountPercentage,
            pickupBufferInSecsForNightShiftCal = req.pickupBufferInSecsForNightShiftCal <|> pickupBufferInSecsForNightShiftCal,
            farePolicyDetails = fPDetails,
            congestionChargeMultiplier = FarePolicy.mkCongestionChargeMultiplier <$> req.congestionChargeMultiplier <|> congestionChargeMultiplier,
            description = req.description <|> description,
            ..
          }

    mkFarePolicyDetails farePolicyId fPDetails =
      case fPDetails of
        FarePolicy.ProgressiveDetails _ -> do
          (_, fPProgressiveDetails) <- QFPPD.findById' farePolicyId >>= fromMaybeM (InvalidRequest "Fare Policy Progressive Details not found")
          pure $ FarePolicy.ProgressiveDetails $ mkUpdatedFPProgressiveDetails fPProgressiveDetails
        FarePolicy.SlabsDetails _ -> pure fPDetails
        FarePolicy.RentalDetails _ -> pure fPDetails
        FarePolicy.InterCityDetails _ -> pure fPDetails
        FarePolicy.AmbulanceDetails _ -> pure fPDetails
        FarePolicy.SharedRouteDetails _ -> pure fPDetails

    mkUpdatedFPProgressiveDetails FarePolicy.FPProgressiveDetails {..} = do
      FarePolicy.FPProgressiveDetails
        { baseFare = fromMaybe baseFare $ (req.baseFareWithCurrency <&> (.amount)) <|> (toHighPrecMoney <$> req.baseFare),
          baseDistance = fromMaybe baseDistance $ distanceToMeters <$> req.baseDistanceWithUnit <|> req.baseDistance,
          deadKmFare = fromMaybe deadKmFare $ (req.deadKmFareWithCurrency <&> (.amount)) <|> (toHighPrecMoney <$> req.deadKmFare),
          waitingChargeInfo = FarePolicy.mkWaitingChargeInfo <$> req.waitingChargeInfo <|> waitingChargeInfo,
          nightShiftCharge = FarePolicy.mkNightShiftCharge <$> req.nightShiftCharge <|> nightShiftCharge,
          ..
        }

----------------------------------------------- CSV Util Functions -----------------------------------------------
cleanField :: Text -> Maybe Text
cleanField = replaceEmpty . T.strip

readCSVField :: Read a => Int -> Text -> Text -> Flow a
readCSVField idx fieldValue fieldName =
  cleanField fieldValue >>= readMaybe . T.unpack & fromMaybeM (InvalidRequest $ "Invalid " <> fieldName <> ": " <> show fieldValue <> " at row: " <> show idx)

readMaybeCSVField :: Read a => Int -> Text -> Text -> Maybe a
readMaybeCSVField _ fieldValue _ =
  cleanField fieldValue >>= readMaybe . T.unpack

cleanCSVField :: Int -> Text -> Text -> Flow Text
cleanCSVField idx fieldValue fieldName =
  cleanField fieldValue & fromMaybeM (InvalidRequest $ "Invalid " <> fieldName <> ": " <> show fieldValue <> " at row: " <> show idx)

cleanMaybeCSVField :: Int -> Text -> Text -> Maybe Text
cleanMaybeCSVField _ fieldValue _ = cleanField fieldValue

---------------------------------------------------------------------
data FarePolicyCSVRow = FarePolicyCSVRow
  { city :: Text,
    vehicleServiceTier :: Text,
    area :: Text,
    tripCategory :: Text,
    farePolicyKey :: Text,
    nightShiftStart :: Text,
    nightShiftEnd :: Text,
    minAllowedTripDistance :: Text,
    maxAllowedTripDistance :: Text,
    serviceCharge :: Text,
    tollCharges :: Text,
    petCharges :: Text,
    driverAllowance :: Text,
    airportConvenienceFee :: Text,
    businessDiscountPercentage :: Text,
    personalDiscountPercentage :: Text,
    priorityCharges :: Text,
    tipOptions :: Text,
    govtCharges :: Text,
    farePolicyType :: Text,
    description :: Text,
    congestionChargeMultiplier :: Text,
    congestionChargeMultiplierIncludeBaseFare :: Text,
    parkingCharge :: Text,
    perStopCharge :: Text,
    currency :: Text,
    baseDistance :: Text,
    baseFare :: Text,
    deadKmFare :: Text,
    pickupChargesMin :: Text, --HighPrecMoney <- readCSVField idx row.pickupChargesMin "Pickup Charges Min"
    pickupChargesMax :: Text,
    waitingCharge :: Text,
    waitingChargeType :: Text,
    nightShiftCharge :: Text,
    nightShiftChargeType :: Text,
    freeWatingTime :: Text,
    startDistanceDriverAddition :: Text,
    minFee :: Text,
    maxFee :: Text,
    stepFee :: Text,
    defaultStepFee :: Text,
    extraKmRateStartDistance :: Text,
    perExtraKmRate :: Text,
    baseFareDepreciation :: Text,
    perMinRateStartDuration :: Text,
    perMinRate :: Text,
    perMinRateDurationBasis :: Text,
    peakTimings :: Text,
    peakDays :: Text,
    cancellationFarePolicyDescription :: Text,
    freeCancellationTimeSeconds :: Text,
    maxCancellationCharge :: Text,
    maxWaitingTimeAtPickupSeconds :: Text,
    minCancellationCharge :: Text,
    perMetreCancellationCharge :: Text,
    perMinuteCancellationCharge :: Text,
    percentageOfRideFareToBeCharged :: Text,
    platformFeeChargeType :: Text,
    platformFeeCharge :: Text,
    platformFeeCgst :: Text,
    platformFeeSgst :: Text,
    platformFeeChargeFarePolicyLevel :: Text,
    platformFeeCgstFarePolicyLevel :: Text,
    platformFeeSgstFarePolicyLevel :: Text,
    platformFeeChargesBy :: Text,
    perMinuteRideExtraTimeCharge :: Text,
    rideExtraTimeChargeGracePeriod :: Text,
    searchSource :: Text,
    perExtraMinRate :: Text,
    includedKmPerHr :: Text,
    plannedPerKmRate :: Text,
    maxAdditionalKmsLimit :: Text,
    totalAdditionalKmsLimit :: Text,
    timePercentage :: Text,
    distancePercentage :: Text,
    farePercentage :: Text,
    includeActualTimePercentage :: Text,
    includeActualDistPercentage :: Text,
    rideDuration :: Text,
    bufferKms :: Text,
    bufferMeters :: Text,
    perHourCharge :: Text,
    perKmRateOneWay :: Text,
    perKmRateRoundTrip :: Text,
    kmPerPlannedExtraHour :: Text,
    perDayMaxHourAllowance :: Text,
    perDayMaxAllowanceInMins :: Text,
    defaultWaitTimeAtDestination :: Text,
    enabled :: Text,
    pickupBufferInSecsForNightShiftCal :: Text,
    disableRecompute :: Text,
    disableDownwardRecompute :: Text,
    fareRecomputeCapConfig :: Text,
    stateEntryPermitCharges :: Text,
    stateEntryPermitChargesByState :: Text,
    conditionalCharges :: Text,
    driverCancellationNotAllowed :: Text,
    perLuggageCharge :: Text,
    returnFee :: Text,
    boothCharges :: Text,
    schedulingCharge :: Text,
    commissionChargeConfig :: Text,
    negotiationFareMinTolerancePct :: Text,
    negotiationFareMaxTolerancePct :: Text,
    platformFeeSlabSetId :: Text,
    luggageFitEnabled :: Text,
    rideTaxConfig :: Text,
    tollTaxConfig :: Text,
    parkingTaxConfig :: Text,
    commissionTaxConfig :: Text,
    minimumFare :: Text
  }
  deriving (Show)

instance ToNamedRecord FarePolicyCSVRow where
  toNamedRecord FarePolicyCSVRow {..} =
    -- Neutralized on the way out at the single choke point, covering every column rather than
    -- only the obviously free-text ones (description, area, fare_policy_key): columns that are
    -- enum- or number-derived today can become user-controlled later. A value that does not look
    -- like a formula is returned unchanged, so this costs nothing for the numeric columns.
    namedRecord $
      map
        sanitizeNamedField
        [ "city" .= city,
          "vehicle_service_tier" .= vehicleServiceTier,
          "area" .= area,
          "tripCategory" .= tripCategory,
          "fare_policy_key" .= farePolicyKey,
          "night_shift_start" .= nightShiftStart,
          "night_shift_end" .= nightShiftEnd,
          "min_allowed_trip_distance" .= minAllowedTripDistance,
          "max_allowed_trip_distance" .= maxAllowedTripDistance,
          "service_charge" .= serviceCharge,
          "toll_charges" .= tollCharges,
          "pet_charges" .= petCharges,
          "driver_allowance" .= driverAllowance,
          "airport_convenience_fee" .= airportConvenienceFee,
          "business_discount_percentage" .= businessDiscountPercentage,
          "personal_discount_percentage" .= personalDiscountPercentage,
          "priority_charges" .= priorityCharges,
          "tip_options" .= tipOptions,
          "govt_charges" .= govtCharges,
          "fare_policy_type" .= farePolicyType,
          "description" .= description,
          "congestion_charge_multiplier" .= congestionChargeMultiplier,
          "congestion_charge_multiplier_include_base_fare" .= congestionChargeMultiplierIncludeBaseFare,
          "parking_charge" .= parkingCharge,
          "per_stop_charge" .= perStopCharge,
          "currency" .= currency,
          "base_distance" .= baseDistance,
          "base_fare" .= baseFare,
          "dead_km_fare" .= deadKmFare,
          "pickup_charges_min" .= pickupChargesMin,
          "pickup_charges_max" .= pickupChargesMax,
          "waiting_charge" .= waitingCharge,
          "waiting_charge_type" .= waitingChargeType,
          "night_shift_charge" .= nightShiftCharge,
          "night_shift_charge_type" .= nightShiftChargeType,
          "free_wating_time" .= freeWatingTime,
          "start_distance_driver_addition" .= startDistanceDriverAddition,
          "min_fee" .= minFee,
          "max_fee" .= maxFee,
          "step_fee" .= stepFee,
          "default_step_fee" .= defaultStepFee,
          "extra_km_rate_start_distance" .= extraKmRateStartDistance,
          "per_extra_km_rate" .= perExtraKmRate,
          "base_fare_depreciation" .= baseFareDepreciation,
          "per_min_rate_start_duration" .= perMinRateStartDuration,
          "per_min_rate" .= perMinRate,
          "per_min_rate_duration_basis" .= perMinRateDurationBasis,
          "peak_timings" .= peakTimings,
          "peak_days" .= peakDays,
          "cancellation_fare_policy_description" .= cancellationFarePolicyDescription,
          "free_cancellation_time_seconds" .= freeCancellationTimeSeconds,
          "max_cancellation_charge" .= maxCancellationCharge,
          "max_waiting_time_at_pickup_seconds" .= maxWaitingTimeAtPickupSeconds,
          "min_cancellation_charge" .= minCancellationCharge,
          "per_metre_cancellation_charge" .= perMetreCancellationCharge,
          "per_minute_cancellation_charge" .= perMinuteCancellationCharge,
          "percentage_of_ride_fare_to_be_charged" .= percentageOfRideFareToBeCharged,
          "platform_fee_charge_type" .= platformFeeChargeType,
          "platform_fee_charge" .= platformFeeCharge,
          "platform_fee_cgst" .= platformFeeCgst,
          "platform_fee_sgst" .= platformFeeSgst,
          "platform_fee_charge_fare_policy_level" .= platformFeeChargeFarePolicyLevel,
          "platform_fee_cgst_fare_policy_level" .= platformFeeCgstFarePolicyLevel,
          "platform_fee_sgst_pare_policy_level" .= platformFeeSgstFarePolicyLevel,
          "platform_fee_charges_by" .= platformFeeChargesBy,
          "per_minute_ride_extra_time_charge" .= perMinuteRideExtraTimeCharge,
          "ride_extra_time_charge_grace_period" .= rideExtraTimeChargeGracePeriod,
          "search_source" .= searchSource,
          "per_extra_min_rate" .= perExtraMinRate,
          "included_km_per_hr" .= includedKmPerHr,
          "planned_per_km_rate" .= plannedPerKmRate,
          "max_additional_kms_limit" .= maxAdditionalKmsLimit,
          "total_additional_kms_limit" .= totalAdditionalKmsLimit,
          "time_percentage" .= timePercentage,
          "distance_percentage" .= distancePercentage,
          "fare_percentage" .= farePercentage,
          "include_actual_time_percentage" .= includeActualTimePercentage,
          "include_actual_dist_percentage" .= includeActualDistPercentage,
          "ride_duration" .= rideDuration,
          "buffer_kms" .= bufferKms,
          "buffer_meters" .= bufferMeters,
          "per_hour_charge" .= perHourCharge,
          "per_km_rate_one_way" .= perKmRateOneWay,
          "per_km_rate_round_trip" .= perKmRateRoundTrip,
          "km_per_planned_extra_hour" .= kmPerPlannedExtraHour,
          "per_day_max_hour_allowance" .= perDayMaxHourAllowance,
          "per_day_max_allowance_in_mins" .= perDayMaxAllowanceInMins,
          "default_wait_time_at_destination" .= defaultWaitTimeAtDestination,
          "enabled" .= enabled,
          "pickup_buffer_in_secs_for_night_shift_cal" .= pickupBufferInSecsForNightShiftCal,
          "disable_recompute" .= disableRecompute,
          "disable_downward_recompute" .= disableDownwardRecompute,
          "fare_recompute_cap_config" .= fareRecomputeCapConfig,
          "state_entry_permit_charges" .= stateEntryPermitCharges,
          "state_entry_permit_charges_by_state" .= stateEntryPermitChargesByState,
          "additional_charges" .= conditionalCharges,
          "driver_cancellation_not_allowed" .= driverCancellationNotAllowed,
          "per_luggage_charge" .= perLuggageCharge,
          "return_fee" .= returnFee,
          "booth_charges" .= boothCharges,
          "scheduling_charge" .= schedulingCharge,
          "commission_charge_config" .= commissionChargeConfig,
          "negotiation_fare_min_tolerance_pct" .= negotiationFareMinTolerancePct,
          "negotiation_fare_max_tolerance_pct" .= negotiationFareMaxTolerancePct,
          "platform_fee_slab_set_id" .= platformFeeSlabSetId,
          "luggage_fit_enabled" .= luggageFitEnabled,
          "ride_tax_config" .= rideTaxConfig,
          "toll_tax_config" .= tollTaxConfig,
          "parking_tax_config" .= parkingTaxConfig,
          "commission_tax_config" .= commissionTaxConfig,
          "minimum_fare" .= minimumFare
        ]
    where
      sanitizeNamedField (columnName, value) =
        (columnName, TEnc.encodeUtf8 (sanitizeCsvField (decodeUtf8Lenient value)))

farePolicyCSVHeader :: Header
farePolicyCSVHeader =
  V.fromList
    [ "city",
      "vehicle_service_tier",
      "area",
      "tripCategory",
      "fare_policy_key",
      "night_shift_start",
      "night_shift_end",
      "min_allowed_trip_distance",
      "max_allowed_trip_distance",
      "service_charge",
      "toll_charges",
      "pet_charges",
      "driver_allowance",
      "airport_convenience_fee",
      "business_discount_percentage",
      "personal_discount_percentage",
      "priority_charges",
      "tip_options",
      "govt_charges",
      "fare_policy_type",
      "description",
      "congestion_charge_multiplier",
      "congestion_charge_multiplier_include_base_fare",
      "parking_charge",
      "per_stop_charge",
      "currency",
      "base_distance",
      "base_fare",
      "dead_km_fare",
      "pickup_charges_min",
      "pickup_charges_max",
      "waiting_charge",
      "waiting_charge_type",
      "night_shift_charge",
      "night_shift_charge_type",
      "free_wating_time",
      "start_distance_driver_addition",
      "min_fee",
      "max_fee",
      "step_fee",
      "default_step_fee",
      "extra_km_rate_start_distance",
      "per_extra_km_rate",
      "base_fare_depreciation",
      "per_min_rate_start_duration",
      "per_min_rate",
      "per_min_rate_duration_basis",
      "peak_timings",
      "peak_days",
      "cancellation_fare_policy_description",
      "free_cancellation_time_seconds",
      "max_cancellation_charge",
      "max_waiting_time_at_pickup_seconds",
      "min_cancellation_charge",
      "per_metre_cancellation_charge",
      "per_minute_cancellation_charge",
      "percentage_of_ride_fare_to_be_charged",
      "platform_fee_charge_type",
      "platform_fee_charge",
      "platform_fee_cgst",
      "platform_fee_sgst",
      "platform_fee_charge_fare_policy_level",
      "platform_fee_cgst_fare_policy_level",
      "platform_fee_sgst_pare_policy_level",
      "platform_fee_charges_by",
      "per_minute_ride_extra_time_charge",
      "ride_extra_time_charge_grace_period",
      "search_source",
      "per_extra_min_rate",
      "included_km_per_hr",
      "planned_per_km_rate",
      "max_additional_kms_limit",
      "total_additional_kms_limit",
      "time_percentage",
      "distance_percentage",
      "fare_percentage",
      "include_actual_time_percentage",
      "include_actual_dist_percentage",
      "ride_duration",
      "buffer_kms",
      "buffer_meters",
      "per_hour_charge",
      "per_km_rate_one_way",
      "per_km_rate_round_trip",
      "km_per_planned_extra_hour",
      "per_day_max_hour_allowance",
      "per_day_max_allowance_in_mins",
      "default_wait_time_at_destination",
      "enabled",
      "pickup_buffer_in_secs_for_night_shift_cal",
      "disable_recompute",
      "disable_downward_recompute",
      "fare_recompute_cap_config",
      "state_entry_permit_charges",
      "state_entry_permit_charges_by_state",
      "additional_charges",
      "driver_cancellation_not_allowed",
      "per_luggage_charge",
      "return_fee",
      "booth_charges",
      "scheduling_charge",
      "commission_charge_config",
      "negotiation_fare_min_tolerance_pct",
      "negotiation_fare_max_tolerance_pct",
      "platform_fee_slab_set_id",
      "luggage_fit_enabled",
      "ride_tax_config",
      "toll_tax_config",
      "parking_tax_config",
      "commission_tax_config",
      "minimum_fare"
    ]

instance FromNamedRecord FarePolicyCSVRow where
  parseNamedRecord rawRecord =
    -- Mirror of the sanitization applied in ToNamedRecord. This CSV is a round-trip format
    -- (export -> edit -> re-upload), so a value quoted on the way out must be unquoted on the
    -- way back in. Without this every negative number returns as "'-5", fails readMaybe, and is
    -- silently dropped on the endpoint that sets pricing.
    let r = HMS.map (TEnc.encodeUtf8 . desanitizeCsvField . decodeUtf8Lenient) rawRecord
     in FarePolicyCSVRow
          <$> r .: "city"
          <*> r .: "vehicle_service_tier"
          <*> r .: "area"
          <*> r .: "tripCategory"
          <*> r .: "fare_policy_key"
          <*> r .: "night_shift_start"
          <*> r .: "night_shift_end"
          <*> r .: "min_allowed_trip_distance"
          <*> r .: "max_allowed_trip_distance"
          <*> r .: "service_charge"
          <*> r .: "toll_charges"
          <*> r .: "pet_charges"
          <*> r .: "driver_allowance"
          <*> r .: "airport_convenience_fee"
          <*> r .: "business_discount_percentage"
          <*> r .: "personal_discount_percentage"
          <*> r .: "priority_charges"
          <*> r .: "tip_options"
          <*> r .: "govt_charges"
          <*> r .: "fare_policy_type"
          <*> r .: "description"
          <*> r .: "congestion_charge_multiplier"
          <*> r .: "congestion_charge_multiplier_include_base_fare"
          <*> r .: "parking_charge"
          <*> r .: "per_stop_charge"
          <*> r .: "currency"
          <*> r .: "base_distance"
          <*> r .: "base_fare"
          <*> r .: "dead_km_fare"
          <*> r .: "pickup_charges_min"
          <*> r .: "pickup_charges_max"
          <*> r .: "waiting_charge"
          <*> r .: "waiting_charge_type"
          <*> r .: "night_shift_charge"
          <*> r .: "night_shift_charge_type"
          <*> r .: "free_wating_time"
          <*> r .: "start_distance_driver_addition"
          <*> r .: "min_fee"
          <*> r .: "max_fee"
          <*> r .: "step_fee"
          <*> r .: "default_step_fee"
          <*> r .: "extra_km_rate_start_distance"
          <*> r .: "per_extra_km_rate"
          <*> r .: "base_fare_depreciation"
          <*> r .: "per_min_rate_start_duration"
          <*> r .: "per_min_rate"
          <*> (r .: "per_min_rate_duration_basis" <|> pure "") -- optional so older CSV templates keep working
          <*> r .: "peak_timings"
          <*> r .: "peak_days"
          <*> r .: "cancellation_fare_policy_description"
          <*> r .: "free_cancellation_time_seconds"
          <*> r .: "max_cancellation_charge"
          <*> r .: "max_waiting_time_at_pickup_seconds"
          <*> r .: "min_cancellation_charge"
          <*> r .: "per_metre_cancellation_charge"
          <*> r .: "per_minute_cancellation_charge"
          <*> r .: "percentage_of_ride_fare_to_be_charged"
          <*> r .: "platform_fee_charge_type"
          <*> r .: "platform_fee_charge"
          <*> r .: "platform_fee_cgst"
          <*> r .: "platform_fee_sgst"
          <*> r .: "platform_fee_charge_fare_policy_level"
          <*> r .: "platform_fee_cgst_fare_policy_level"
          <*> r .: "platform_fee_sgst_pare_policy_level"
          <*> r .: "platform_fee_charges_by"
          <*> r .: "per_minute_ride_extra_time_charge"
          <*> r .: "ride_extra_time_charge_grace_period"
          <*> r .: "search_source"
          <*> r .: "per_extra_min_rate"
          <*> r .: "included_km_per_hr"
          <*> r .: "planned_per_km_rate"
          <*> r .: "max_additional_kms_limit"
          <*> r .: "total_additional_kms_limit"
          <*> r .: "time_percentage"
          <*> r .: "distance_percentage"
          <*> r .: "fare_percentage"
          <*> r .: "include_actual_time_percentage"
          <*> r .: "include_actual_dist_percentage"
          <*> r .: "ride_duration"
          <*> r .: "buffer_kms"
          <*> r .: "buffer_meters"
          <*> r .: "per_hour_charge"
          <*> r .: "per_km_rate_one_way"
          <*> r .: "per_km_rate_round_trip"
          <*> r .: "km_per_planned_extra_hour"
          <*> r .: "per_day_max_hour_allowance"
          <*> r .: "per_day_max_allowance_in_mins"
          <*> r .: "default_wait_time_at_destination"
          <*> r .: "enabled"
          <*> r .: "pickup_buffer_in_secs_for_night_shift_cal"
          <*> r .: "disable_recompute"
          <*> r .: "disable_downward_recompute"
          <*> (r .: "fare_recompute_cap_config" <|> pure "")
          <*> r .: "state_entry_permit_charges"
          -- optional column: old fare-policy CSV templates don't have it
          <*> (r .: "state_entry_permit_charges_by_state" <|> pure "")
          <*> r .: "additional_charges"
          -- optional column: old fare-policy CSV templates don't have it
          <*> (r .: "driver_cancellation_not_allowed" <|> pure "")
          <*> r .: "per_luggage_charge"
          <*> r .: "return_fee"
          <*> r .: "booth_charges"
          -- optional column: old fare-policy CSV templates don't have it
          <*> (r .: "scheduling_charge" <|> pure "")
          <*> r .: "commission_charge_config"
          -- optional columns: old fare-policy CSV templates don't have them
          <*> (r .: "negotiation_fare_min_tolerance_pct" <|> pure "")
          <*> (r .: "negotiation_fare_max_tolerance_pct" <|> pure "")
          <*> (r .: "platform_fee_slab_set_id" <|> pure "")
          <*> (r .: "luggage_fit_enabled" <|> pure "")
          <*> (r .: "ride_tax_config" <|> pure "")
          <*> (r .: "toll_tax_config" <|> pure "")
          <*> (r .: "parking_tax_config" <|> pure "")
          <*> (r .: "commission_tax_config" <|> pure "")
          <*> (r .: "minimum_fare" <|> pure "")

-- | Total UTF-8 decode. TEnc.decodeUtf8 is partial and throws UnicodeException; the CSV paths
-- must not fail on a byte sequence Postgres happened to accept.
decodeUtf8Lenient :: BS.ByteString -> Text
decodeUtf8Lenient = decodeUtf8With lenientDecode

merchantCityLockKey :: Text -> Text
merchantCityLockKey id = "Driver:MerchantOperating:CityId-" <> id

ambulanceSlabsCreateLockKey :: Text -> Text
ambulanceSlabsCreateLockKey cityId = "Driver:FarePolicy:AmbulanceSlabs:CreateLock:" <> cityId

-- | Export all enabled fare policies for a merchant operating city as CSV
getMerchantConfigFarePolicyDetails :: ShortId DM.Merchant -> Context.City -> Id Common.FarePolicy -> Flow Common.FarePolicyDetailsResp
getMerchantConfigFarePolicyDetails _ _ reqFarePolicyId = do
  let farePolicyId = cast reqFarePolicyId
  farePolicy <- CQFP.findFarePolicyFromDB farePolicyId >>= fromMaybeM (InvalidRequest "Fare Policy with given id not found")
  let curr = farePolicy.currency
  let (farePolicyType, mbBaseFare, mbBaseDistance, mbDeadKmFare, mbWaitingChargeInfo, mbNightShiftCharge, mbPerMinRateSections, mbPerMinRateDurationBasis) = case farePolicy.farePolicyDetails of
        FarePolicy.ProgressiveDetails d ->
          ( "Progressive" :: Text,
            Just d.baseFare,
            Just d.baseDistance,
            Just d.deadKmFare,
            toApiWaitingChargeInfo curr <$> d.waitingChargeInfo,
            toApiNightShiftCharge curr <$> d.nightShiftCharge,
            map toApiPerMinRateSection . NE.toList <$> d.perMinRateSections,
            show <$> d.perMinRateDurationBasis
          )
        FarePolicy.SlabsDetails _ -> ("Slabs", Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
        FarePolicy.RentalDetails _ -> ("Rental", Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
        FarePolicy.InterCityDetails _ -> ("InterCity", Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
        FarePolicy.AmbulanceDetails _ -> ("Ambulance", Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
        FarePolicy.SharedRouteDetails _ -> ("SharedRoute", Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
  pure
    Common.FarePolicyDetailsResp
      { id = cast farePolicy.id,
        serviceCharge = farePolicy.serviceCharge,
        perMinuteRideExtraTimeCharge = farePolicy.perMinuteRideExtraTimeCharge,
        tollCharges = farePolicy.tollCharges,
        petCharges = farePolicy.petCharges,
        driverAllowance = farePolicy.driverAllowance,
        airportConvenienceFee = farePolicy.airportConvenienceFee,
        priorityCharges = farePolicy.priorityCharges,
        businessDiscountPercentage = farePolicy.businessDiscountPercentage,
        personalDiscountPercentage = farePolicy.personalDiscountPercentage,
        pickupBufferInSecsForNightShiftCal = farePolicy.pickupBufferInSecsForNightShiftCal,
        nightShiftBounds = farePolicy.nightShiftBounds,
        allowedTripDistanceBounds = toApiAllowedTripDistanceBounds <$> farePolicy.allowedTripDistanceBounds,
        congestionChargeMultiplier = toApiCongestionChargeMultiplier <$> farePolicy.congestionChargeMultiplier,
        description = farePolicy.description,
        farePolicyType,
        baseFare = mbBaseFare,
        baseDistance = mbBaseDistance,
        deadKmFare = mbDeadKmFare,
        waitingChargeInfo = mbWaitingChargeInfo,
        nightShiftCharge = mbNightShiftCharge,
        perMinRateSections = mbPerMinRateSections,
        perMinRateDurationBasis = mbPerMinRateDurationBasis
      }
  where
    toApiPerMinRateSection section =
      Common.PerMinRateSectionAPIEntity
        { rideDurationInMin = section.rideDurationInMin,
          perMinRate = section.perMinRate.amount
        }
    toApiCongestionChargeMultiplier = \case
      FarePolicy.BaseFareAndExtraDistanceFare v -> Common.BaseFareAndExtraDistanceFare v
      FarePolicy.ExtraDistanceFare v -> Common.ExtraDistanceFare v
    toApiAllowedTripDistanceBounds bounds =
      Common.AllowedTripDistanceBoundsAPIEntity
        { maxAllowedTripDistance = bounds.maxAllowedTripDistance,
          minAllowedTripDistance = bounds.minAllowedTripDistance,
          maxAllowedTripDistanceWithUnit = Nothing,
          minAllowedTripDistanceWithUnit = Nothing
        }
    toApiWaitingChargeInfo curr wci =
      Common.WaitingChargeInfoAPIEntity
        { freeWaitingTime = wci.freeWaitingTime,
          waitingCharge = toApiWaitingCharge curr wci.waitingCharge
        }
    -- Surface domain WaitingCharge via the *WithCurrency variants so HighPrecMoney isn't truncated to Money.
    toApiWaitingCharge curr = \case
      FarePolicy.PerMinuteWaitingCharge v -> Common.PerMinuteWaitingChargeWithCurrency (PriceAPIEntity {amount = v, currency = curr})
      FarePolicy.ConstantWaitingCharge v -> Common.ConstantWaitingChargeWithCurrency (PriceAPIEntity {amount = v, currency = curr})
    -- ConstantNightShiftCharge in domain is HighPrecMoney; use the *WithCurrency API variant to preserve precision.
    toApiNightShiftCharge curr = \case
      FarePolicy.ProgressiveNightShiftCharge v -> Common.ProgressiveNightShiftCharge v
      FarePolicy.ConstantNightShiftCharge v -> Common.ConstantNightShiftChargeWithCurrency (PriceAPIEntity {amount = v, currency = curr})

getMerchantConfigFareProductList ::
  ShortId DM.Merchant ->
  Context.City ->
  SL.Area ->
  Bool ->
  TripCategory ->
  Flow Common.FareProductListRes
getMerchantConfigFareProductList merchantShortId opCity area enabled tripCategory = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM
        (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let mbSpecialLocationId = case area of
        SL.Pickup pId _ -> Just pId.getId
        SL.PickupDrop pId _ _ -> Just pId.getId
        _ -> Nothing
  fareProducts <-
    SQF.findAllByMerchantOpCityIdAreaTripCategoryEnabled
      merchantOpCity.id
      area
      tripCategory
      enabled
  items <- mapM (mkItem merchantOpCity.id mbSpecialLocationId) fareProducts
  pure $ Common.FareProductListRes {fareProducts = items}
  where
    mkItem merchantOpCityId mbSpecialLocationId fp = do
      mbVst <- CQVST.findByServiceTierTypeAndCityId fp.vehicleServiceTier merchantOpCityId mbSpecialLocationId
      pure
        Common.FareProductListItem
          { farePolicyId = fp.farePolicyId.getId,
            timeBounds = fp.timeBounds,
            vehicleVariant = fp.vehicleServiceTier,
            serviceTierName = maybe "" (.name) mbVst
          }

-- Airport-ops enable/disable: flip FareProduct.enabled in place for every (area, vehicle)
-- across all peaks/trip-categories/search-sources. FarePolicy is never touched, so fare
-- values survive for re-enable; duplicate rows of a key are collapsed to one.
postMerchantConfigFareProductSetEnabled ::
  ShortId DM.Merchant ->
  Context.City ->
  DCM.SetFareProductEnabledReq ->
  Flow APISuccess
postMerchantConfigFareProductSetEnabled merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM
        (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  -- An empty selection must not silently report success.
  when (null req.areas) $ throwError (InvalidRequest "areas must be non-empty")
  when (null req.vehicleServiceTiers) $ throwError (InvalidRequest "vehicleServiceTiers must be non-empty")
  whenJust req.tripCategories $ \tcs -> when (null tcs) $ throwError (InvalidRequest "tripCategories, if provided, must be non-empty")
  whenJust req.searchSources $ \ss -> when (null ss) $ throwError (InvalidRequest "searchSources, if provided, must be non-empty")
  areas <- forM req.areas $ \a ->
    fromMaybeM (InvalidRequest $ "Invalid area: " <> a) (readMaybe (T.unpack a) :: Maybe SL.Area)
  tiers <- forM req.vehicleServiceTiers $ \t ->
    fromMaybeM (InvalidRequest $ "Invalid vehicleServiceTier: " <> t) (readMaybe (T.unpack t) :: Maybe ServiceTierType)
  mbTripCats <- forM req.tripCategories $
    mapM $ \tc ->
      fromMaybeM (InvalidRequest $ "Invalid tripCategory: " <> tc) (readMaybe (T.unpack tc) :: Maybe TripCategory)
  mbSources <- forM req.searchSources $
    mapM $ \s ->
      fromMaybeM (InvalidRequest $ "Invalid searchSource: " <> s) (readMaybe (T.unpack s) :: Maybe DFareProduct.SearchSource)
  -- Gather every matching product, grouped into one logical config per
  -- (tripCategory, searchSource, timeBounds) — peak + non-peak included.
  let groupKey :: DFareProduct.FareProduct -> (Text, Text, Text)
      groupKey p = (show p.tripCategory, show p.searchSource, show p.timeBounds)
      matches p =
        maybe True (p.tripCategory `elem`) mbTripCats
          && maybe True (p.searchSource `elem`) mbSources
  groups <-
    fmap concat $
      forM areas $ \area ->
        fmap concat $
          forM tiers $ \tier -> do
            products <- filter matches <$> SQF.findAllByMerchantOpCityIdAreaVehicle merchantOpCity.id area tier
            pure $ DL.groupBy (\x y -> groupKey x == groupKey y) (DL.sortOn groupKey products)
  -- Per group, keep EXACTLY ONE row (prefer the currently-live one so its
  -- FarePolicy/fares survive; otherwise a deterministic pick by id), set it to the
  -- requested state, and collapse the rest. Always keeping one row is what
  -- guarantees a later re-enable can find the config — disabling twice is a no-op.
  let resolveGroup grp = case DL.find (.enabled) grp of
        Just keeper -> Just (keeper, filter (\p -> p.id /= keeper.id) grp)
        Nothing -> case DL.sortOn (\p -> p.id.getId) grp of
          (keeper : rest) -> Just (keeper, rest)
          [] -> Nothing
      resolved = concatMap (\g -> maybe [] (\r -> [r]) (resolveGroup g)) groups
      keepers = map fst resolved
      deletions = concatMap snd resolved
  forM_ keepers $ \k -> when (k.enabled /= req.enabled) $ SQF.updateFareProductEnabled req.enabled k.id
  forM_ deletions (CQFProduct.delete . (.id))
  -- clearCache also drops the city-list key, so list/export see the new state immediately.
  forM_ (keepers <> deletions) CQFProduct.clearCache
  scheduleDeleteUnreferencedFarePolicies merchant.id merchantOpCity.id (map (.farePolicyId) deletions)
  pure Success

getMerchantConfigFarePolicyExport :: ShortId DM.Merchant -> Context.City -> Flow Text
getMerchantConfigFarePolicyExport merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  logTagInfo "Exporting Fare Policies for merchant: " (show merchant.id <> " and city: " <> show opCity)

  -- Fetch all enabled fare products for this city
  fareProducts <- CQFProduct.findAllFareProductByMerchantOpCityId merchantOpCity.id

  -- Deduplicate and batch-fetch fare policies (avoids N+1 queries)
  let uniqueFpIds = DL.nub $ map (.farePolicyId) fareProducts
  logTagInfo "FarePolicyExport" $ "Found " <> show (length fareProducts) <> " fare products with " <> show (length uniqueFpIds) <> " unique fare policies"
  farePolicies <- catMaybes <$> mapM CQFP.findFarePolicyFromDB uniqueFpIds
  let farePolicyMap = Map.fromList $ map (\fp -> (fp.id, fp)) farePolicies

  -- Deduplicate and batch-fetch cancellation policies
  let uniqueCfpIds = DL.nub $ catMaybes $ map (.cancellationFarePolicyId) farePolicies
  cancellationPolicies <- catMaybes <$> mapM QCFP.findById uniqueCfpIds
  let cancellationPolicyMap = Map.fromList $ map (\cp -> (cp.id, cp)) cancellationPolicies

  -- Build CSV rows using pre-fetched maps (pure, no further DB calls)
  let csvRows =
        concatMap
          ( \fp ->
              case Map.lookup fp.farePolicyId farePolicyMap of
                Nothing -> []
                Just farePolicy ->
                  let mbCancellationPolicy = farePolicy.cancellationFarePolicyId >>= (`Map.lookup` cancellationPolicyMap)
                   in farePolicyToCSVRows opCity merchantOpCity.distanceUnit fp farePolicy mbCancellationPolicy
          )
          fareProducts

  let csvContent = TEnc.decodeUtf8 $ LBS.toStrict $ encodeByNameWith defaultEncodeOptions farePolicyCSVHeader csvRows
  return csvContent
  where
    -- Convert FareProduct + FarePolicy to list of FarePolicyCSVRows (one per distance slab section)
    farePolicyToCSVRows :: Context.City -> DistanceUnit -> DFareProduct.FareProduct -> FarePolicy.FarePolicy -> Maybe DTCFP.CancellationFarePolicy -> [FarePolicyCSVRow]
    farePolicyToCSVRows city _distanceUnit fp farePolicy mbCancellationPolicy =
      let -- Extract fare policy type
          farePolicyTypeText = case farePolicy.farePolicyDetails of
            FarePolicy.ProgressiveDetails _ -> "Progressive"
            FarePolicy.SlabsDetails _ -> "Slabs"
            FarePolicy.RentalDetails _ -> "Rental"
            FarePolicy.InterCityDetails _ -> "InterCity"
            FarePolicy.AmbulanceDetails _ -> "Ambulance"
            FarePolicy.SharedRouteDetails _ -> "SharedRoute"

          -- Extract congestion charge multiplier info
          (congestionMultiplierVal, includeBaseFare) = case farePolicy.congestionChargeMultiplier of
            Just (FarePolicy.BaseFareAndExtraDistanceFare val) -> (showT val, "True")
            Just (FarePolicy.ExtraDistanceFare val) -> (showT val, "False")
            Nothing -> ("", "")

          -- Extract night shift bounds
          (nightShiftStartVal, nightShiftEndVal) = case farePolicy.nightShiftBounds of
            Just bounds -> (showT bounds.nightShiftStart, showT bounds.nightShiftEnd)
            Nothing -> ("00:00:00", "00:00:00")

          -- Extract allowed trip distance bounds
          (minTripDist, maxTripDist) = case farePolicy.allowedTripDistanceBounds of
            Just bounds -> (showT bounds.minAllowedTripDistance, showT bounds.maxAllowedTripDistance)
            Nothing -> ("0", "100000")

          -- Extract time bounds for peak timings/days
          (peakTimingsVal, peakDaysVal) = case fp.timeBounds of
            TB.Unbounded -> ("" :: Text, "" :: Text)
            TB.BoundedByDay _ -> ("" :: Text, "" :: Text)
            TB.BoundedByWeekday bounds ->
              let allTimings = bounds.monday ++ bounds.tuesday ++ bounds.wednesday ++ bounds.thursday ++ bounds.friday ++ bounds.saturday ++ bounds.sunday
                  days =
                    catMaybes
                      [ if not (null bounds.monday) then Just Monday else Nothing,
                        if not (null bounds.tuesday) then Just Tuesday else Nothing,
                        if not (null bounds.wednesday) then Just Wednesday else Nothing,
                        if not (null bounds.thursday) then Just Thursday else Nothing,
                        if not (null bounds.friday) then Just Friday else Nothing,
                        if not (null bounds.saturday) then Just Saturday else Nothing,
                        if not (null bounds.sunday) then Just Sunday else Nothing
                      ]
               in (showT (DL.nub allTimings), showT days)

          -- Extract cancellation policy info
          (cfpDesc, cfpFreeSecs, cfpMaxCharge, cfpMaxWaitSecs, cfpMinCharge, cfpPerMetre, cfpPerMin, cfpPercent) =
            case mbCancellationPolicy of
              Just cfp ->
                ( cfp.description,
                  showT cfp.freeCancellationTimeSeconds,
                  showT cfp.maxCancellationCharge,
                  showT cfp.maxWaitingTimeAtPickupSeconds,
                  showT cfp.minCancellationCharge,
                  showT cfp.perMetreCancellationCharge,
                  showT cfp.perMinuteCancellationCharge,
                  showT cfp.percentageOfRideFareToBeCharged
                )
              Nothing -> ("", "", "", "", "", "", "", "")

          -- Progressive details extraction (base fields, shared across all sections)
          (baseDist, baseFareVal, deadKmFare, pickupMin, pickupMax, waitCharge, waitType, nightCharge, nightType, freeWait, progressiveSections, platformFeeType, platformFeeVal, pfCgst, pfSgst, _pfInfo, perMinSections) =
            case farePolicy.farePolicyDetails of
              FarePolicy.ProgressiveDetails details ->
                let (wc, wt, fw) = case details.waitingChargeInfo of
                      Just wci -> (extractWaitingCharge wci.waitingCharge, extractWaitingChargeType wci.waitingCharge, showT wci.freeWaitingTime)
                      Nothing -> ("0", "PerMinuteWaitingCharge", "0")
                    (nc, nt) = case details.nightShiftCharge of
                      Just (FarePolicy.ProgressiveNightShiftCharge val) -> (showT val, "ProgressiveNightShiftCharge")
                      Just (FarePolicy.ConstantNightShiftCharge val) -> (showT val, "ConstantNightShiftCharge")
                      Nothing -> ("", "")
                    perMinSectionsList = case details.perMinRateSections of
                      Just perMinSecs -> NE.toList perMinSecs
                      Nothing -> []
                 in ( showT details.baseDistance,
                      showT details.baseFare,
                      showT details.deadKmFare,
                      showT details.pickupCharges.pickupChargesMin,
                      showT details.pickupCharges.pickupChargesMax,
                      wc,
                      wt,
                      nc,
                      nt,
                      fw,
                      NE.toList details.perExtraKmRateSections,
                      "" :: Text,
                      "" :: Text,
                      "" :: Text,
                      "" :: Text,
                      "" :: Text, -- platformFeeInfo fields empty for progressive
                      perMinSectionsList
                    )
              FarePolicy.RentalDetails details ->
                let (wc, wt, fw) = case details.waitingChargeInfo of
                      Just wci -> (extractWaitingCharge wci.waitingCharge, extractWaitingChargeType wci.waitingCharge, showT wci.freeWaitingTime)
                      Nothing -> ("0", "PerMinuteWaitingCharge", "0")
                    (nc, nt) = case details.nightShiftCharge of
                      Just (FarePolicy.ProgressiveNightShiftCharge val) -> (showT val, "ProgressiveNightShiftCharge")
                      Just (FarePolicy.ConstantNightShiftCharge val) -> (showT val, "ConstantNightShiftCharge")
                      Nothing -> ("", "")
                 in ( "",
                      showT details.baseFare,
                      showT details.deadKmFare,
                      "",
                      "",
                      wc,
                      wt,
                      nc,
                      nt,
                      fw,
                      [],
                      "" :: Text,
                      "" :: Text,
                      "" :: Text,
                      "" :: Text,
                      "" :: Text,
                      []
                    )
              FarePolicy.InterCityDetails details ->
                let (wc, wt, fw) = case details.waitingChargeInfo of
                      Just wci -> (extractWaitingCharge wci.waitingCharge, extractWaitingChargeType wci.waitingCharge, showT wci.freeWaitingTime)
                      Nothing -> ("0", "PerMinuteWaitingCharge", "0")
                    (nc, nt) = case details.nightShiftCharge of
                      Just (FarePolicy.ProgressiveNightShiftCharge val) -> (showT val, "ProgressiveNightShiftCharge")
                      Just (FarePolicy.ConstantNightShiftCharge val) -> (showT val, "ConstantNightShiftCharge")
                      Nothing -> ("", "")
                 in ( "",
                      showT details.baseFare,
                      showT details.deadKmFare,
                      "",
                      "",
                      wc,
                      wt,
                      nc,
                      nt,
                      fw,
                      [],
                      "" :: Text,
                      "" :: Text,
                      "" :: Text,
                      "" :: Text,
                      "" :: Text,
                      []
                    )
              _ -> ("", "", "", "", "", "0", "PerMinuteWaitingCharge", "", "", "0", [], "", "", "", "", "", [])

          -- Driver extra fee bounds (all elements, not just the first)
          driverExtraFeeBoundsList =
            case farePolicy.driverExtraFeeBounds of
              Just bounds -> NE.toList bounds
              Nothing -> []

          -- Rental details (with full lists for multi-row export)
          (perExtraMinRateVal, includedKmPerHrVal, plannedPerKmRateVal, maxAddKmsVal, totalAddKmsVal, rentalDistBuffersList, perHourChargeVal, nonProgressivePerExtraKmRateVal) =
            case farePolicy.farePolicyDetails of
              FarePolicy.RentalDetails details ->
                ( showT details.perExtraMinRate,
                  showT details.includedKmPerHr,
                  showT details.plannedPerKmRate,
                  showT details.maxAdditionalKmsLimit,
                  showT details.totalAdditionalKmsLimit,
                  map (\b -> (showT b.rideDuration, showT b.bufferKms, showT b.bufferMeters)) (NE.toList details.distanceBuffers),
                  showT details.perHourCharge,
                  showT details.perExtraKmRate
                )
              FarePolicy.InterCityDetails details ->
                ( showT details.perExtraMinRate,
                  "",
                  "",
                  "",
                  "",
                  [],
                  showT details.perHourCharge,
                  showT details.perExtraKmRate
                )
              _ -> ("", "", "", "", "", [], "", "")

          -- Rental/InterCity pricing slabs (full lists for multi-row export)
          pricingSlabsList =
            case farePolicy.farePolicyDetails of
              FarePolicy.RentalDetails details ->
                map (\s -> (showT s.timePercentage, showT s.distancePercentage, showT s.farePercentage, showT s.includeActualTimePercentage, showT s.includeActualDistPercentage)) (NE.toList details.pricingSlabs)
              FarePolicy.InterCityDetails details ->
                map (\s -> (showT s.timePercentage, showT s.distancePercentage, showT s.farePercentage, showT s.includeActualTimePercentage, showT s.includeActualDistPercentage)) (NE.toList details.pricingSlabs)
              _ -> []

          slabsList =
            case farePolicy.farePolicyDetails of
              FarePolicy.SlabsDetails details -> NE.toList details.slabs
              _ -> []
          ambulanceSlabsList =
            case farePolicy.farePolicyDetails of
              FarePolicy.AmbulanceDetails details -> NE.toList details.slabs
              _ -> []

          -- InterCity details
          (perKmOneWay, perKmRoundTrip, kmPerExtraHour, perDayMaxHour, perDayMaxMins, defaultWaitDest, stateEntryPermitByState) =
            case farePolicy.farePolicyDetails of
              FarePolicy.InterCityDetails details ->
                ( showT details.perKmRateOneWay,
                  showT details.perKmRateRoundTrip,
                  showT details.kmPerPlannedExtraHour,
                  showT details.perDayMaxHourAllowance,
                  maybe "" showT details.perDayMaxAllowanceInMins,
                  showT details.defaultWaitTimeAtDestination,
                  maybe "" (TEnc.decodeUtf8 . LBS.toStrict . A.encode) details.stateEntryPermitChargesByState
                )
              _ -> ("", "", "", "", "", "", "")

          -- JSON encode complex fields
          conditionalChargesJson = if null farePolicy.conditionalCharges then "" else TEnc.decodeUtf8 $ LBS.toStrict $ A.encode farePolicy.conditionalCharges
          commissionChargeJson = maybe "" (TEnc.decodeUtf8 . LBS.toStrict . A.encode) farePolicy.commissionChargeConfig
          fareRecomputeCapConfigJson = maybe "" (TEnc.decodeUtf8 . LBS.toStrict . A.encode) farePolicy.fareRecomputeCapConfig
          taxConfigJson = maybe "" (TEnc.decodeUtf8 . LBS.toStrict . A.encode)
          returnFeeVal = maybe "" showT farePolicy.returnFee
          boothChargesVal = maybe "" showT farePolicy.boothCharges
          schedulingChargeVal = maybe "" showT farePolicy.schedulingCharge
          -- Determine the number of rows to produce.
          -- For Progressive, we need one row per perExtraKmRateSection.
          -- For other types, just one row.
          numRows = case farePolicy.farePolicyDetails of
            FarePolicy.ProgressiveDetails _ ->
              maximum
                [ 1,
                  length progressiveSections,
                  length driverExtraFeeBoundsList,
                  length perMinSections
                ]
            -- the shared-route detail is one row; the CSV carries none of its fields (it is set through the fare policy API)
            FarePolicy.SharedRouteDetails _ -> maximum [1, length driverExtraFeeBoundsList]
            FarePolicy.RentalDetails _ ->
              maximum
                [ 1,
                  length pricingSlabsList,
                  length rentalDistBuffersList,
                  length driverExtraFeeBoundsList
                ]
            FarePolicy.InterCityDetails _ ->
              maximum
                [ 1,
                  length pricingSlabsList,
                  length driverExtraFeeBoundsList
                ]
            FarePolicy.SlabsDetails _ ->
              maximum
                [ 1,
                  length slabsList,
                  length driverExtraFeeBoundsList
                ]
            FarePolicy.AmbulanceDetails _ ->
              maximum
                [ 1,
                  length ambulanceSlabsList,
                  length driverExtraFeeBoundsList
                ]

          -- Build a row for a given section index
          buildRow sectionIdx =
            let -- Get the per-extra-km-rate section values for this index
                (extraKmStart, perExtraKm, baseFareDeprec) =
                  case progressiveSections of
                    [] -> ("", nonProgressivePerExtraKmRateVal, "")
                    _ ->
                      let section = progressiveSections !! min sectionIdx (length progressiveSections - 1)
                       in (showT section.startDistance, showT section.perExtraKmRate, showT section.baseFareDepreciation)

                -- Get rental distance buffer values for this index
                (rowRideDur, rowBufKms, rowBufMeters) =
                  case rentalDistBuffersList of
                    [] -> ("", "", "")
                    _ -> rentalDistBuffersList !! min sectionIdx (length rentalDistBuffersList - 1)

                -- Get rental/intercity pricing slab values for this index
                (rowTimePct, rowDistPct, rowFarePct, rowActualTimePct, rowActualDistPct) =
                  case pricingSlabsList of
                    [] -> ("", "", "", "", "")
                    _ -> pricingSlabsList !! min sectionIdx (length pricingSlabsList - 1)

                -- Get the driver extra fee bounds values for this index
                (driverAddStart, driverMinFee, driverMaxFee, driverStepFee, driverDefaultStep) =
                  case driverExtraFeeBoundsList of
                    [] -> ("", "", "", "", "")
                    _ ->
                      let elem' = driverExtraFeeBoundsList !! min sectionIdx (length driverExtraFeeBoundsList - 1)
                       in (showT elem'.startDistance, showT elem'.minFee, showT elem'.maxFee, showT elem'.stepFee, showT elem'.defaultStepFee)

                -- Get the per-min-rate section values for this index
                (perMinRateStartDur, perMinRateVal) =
                  case perMinSections of
                    [] -> ("", "")
                    _ ->
                      let perMinSec = perMinSections !! min sectionIdx (length perMinSections - 1)
                       in (showT perMinSec.rideDurationInMin, showT perMinSec.perMinRate.amount)

                -- Only emit cancellation fields on the first row to avoid duplicate policies on import
                (rowCfpDesc, rowCfpFreeSecs, rowCfpMaxCharge, rowCfpMaxWaitSecs, rowCfpMinCharge, rowCfpPerMetre, rowCfpPerMin, rowCfpPercent) =
                  if sectionIdx == 0
                    then (cfpDesc, cfpFreeSecs, cfpMaxCharge, cfpMaxWaitSecs, cfpMinCharge, cfpPerMetre, cfpPerMin, cfpPercent)
                    else ("", "", "", "", "", "", "", "")

                ( rowBaseDistance,
                  rowBaseFare,
                  rowWaitCharge,
                  rowWaitType,
                  rowFreeWait,
                  rowNightCharge,
                  rowNightType,
                  rowPlatformFeeType,
                  rowPlatformFeeVal,
                  rowPfCgst,
                  rowPfSgst,
                  rowPerKmOneWay
                  ) =
                    let extractNight nsc = case nsc of
                          Just (FarePolicy.ProgressiveNightShiftCharge val) -> (showT val, "ProgressiveNightShiftCharge")
                          Just (FarePolicy.ConstantNightShiftCharge val) -> (showT val, "ConstantNightShiftCharge")
                          Nothing -> ("", "")
                        extractWait mbWci = case mbWci of
                          Just wci -> (extractWaitingCharge wci.waitingCharge, extractWaitingChargeType wci.waitingCharge, showT wci.freeWaitingTime)
                          Nothing -> ("0", "PerMinuteWaitingCharge", "0")
                        extractPlatformFee mbPfi = case mbPfi of
                          Just pfi -> case pfi.platformFeeCharge of
                            FarePolicy.ProgressivePlatformFee val -> ("ProgressivePlatformFee", showT val, showT pfi.cgst, showT pfi.sgst)
                            FarePolicy.ConstantPlatformFee val -> ("ConstantPlatformFee", showT val, showT pfi.cgst, showT pfi.sgst)
                          Nothing -> ("", "", "", "")
                     in case (slabsList, ambulanceSlabsList) of
                          (_ : _, _) ->
                            let slab = slabsList !! min sectionIdx (length slabsList - 1)
                                (wc, wt, fw) = extractWait slab.waitingChargeInfo
                                (nc, nt) = extractNight slab.nightShiftCharge
                                (pfType, pfVal, pfCg, pfSg) = extractPlatformFee slab.platformFeeInfo
                             in (showT slab.startDistance, showT slab.baseFare, wc, wt, fw, nc, nt, pfType, pfVal, pfCg, pfSg, perKmOneWay)
                          -- TODO: Ambulance slabs are age-banded by `vehicleAge`, but there is no CSV
                          -- column for it, so it is not emitted here and the import side hardcodes
                          -- vehicleAge = 0. Multi-band ambulance policies therefore do not round-trip
                          -- faithfully. Add a vehicleAge column (export + import) to fix.
                          (_, _ : _) ->
                            let slab = ambulanceSlabsList !! min sectionIdx (length ambulanceSlabsList - 1)
                                (wc, wt, fw) = extractWait slab.waitingChargeInfo
                                (nc, nt) = extractNight slab.nightShiftCharge
                                (pfType, pfVal, pfCg, pfSg) = extractPlatformFee slab.platformFeeInfo
                             in (showT slab.baseDistance, showT slab.baseFare, wc, wt, fw, nc, nt, pfType, pfVal, pfCg, pfSg, showT slab.perKmRate)
                          _ -> (baseDist, baseFareVal, waitCharge, waitType, freeWait, nightCharge, nightType, platformFeeType, platformFeeVal, pfCgst, pfSgst, perKmOneWay)
             in FarePolicyCSVRow
                  { city = showT city,
                    vehicleServiceTier = showT fp.vehicleServiceTier,
                    area = showT fp.area,
                    tripCategory = showT fp.tripCategory,
                    farePolicyKey = farePolicy.id.getId,
                    nightShiftStart = nightShiftStartVal,
                    nightShiftEnd = nightShiftEndVal,
                    minAllowedTripDistance = minTripDist,
                    maxAllowedTripDistance = maxTripDist,
                    serviceCharge = maybe "" showT farePolicy.serviceCharge,
                    tollCharges = maybe "" showT farePolicy.tollCharges,
                    petCharges = maybe "" showT farePolicy.petCharges,
                    driverAllowance = maybe "" showT farePolicy.driverAllowance,
                    airportConvenienceFee = maybe "" showT farePolicy.airportConvenienceFee,
                    businessDiscountPercentage = maybe "" showT farePolicy.businessDiscountPercentage,
                    personalDiscountPercentage = maybe "" showT farePolicy.personalDiscountPercentage,
                    priorityCharges = maybe "" showT farePolicy.priorityCharges,
                    tipOptions = maybe "" showT farePolicy.tipOptions,
                    govtCharges = "",
                    farePolicyType = farePolicyTypeText,
                    description = fromMaybe "" farePolicy.description,
                    congestionChargeMultiplier = congestionMultiplierVal,
                    congestionChargeMultiplierIncludeBaseFare = includeBaseFare,
                    parkingCharge = maybe "" showT farePolicy.parkingCharge,
                    perStopCharge = maybe "" showT farePolicy.perStopCharge,
                    currency = showT farePolicy.currency,
                    baseDistance = rowBaseDistance,
                    baseFare = rowBaseFare,
                    deadKmFare = deadKmFare,
                    pickupChargesMin = pickupMin,
                    pickupChargesMax = pickupMax,
                    waitingCharge = rowWaitCharge,
                    waitingChargeType = rowWaitType,
                    nightShiftCharge = rowNightCharge,
                    nightShiftChargeType = rowNightType,
                    freeWatingTime = rowFreeWait,
                    startDistanceDriverAddition = driverAddStart,
                    minFee = driverMinFee,
                    maxFee = driverMaxFee,
                    stepFee = driverStepFee,
                    defaultStepFee = driverDefaultStep,
                    extraKmRateStartDistance = extraKmStart,
                    perExtraKmRate = perExtraKm,
                    baseFareDepreciation = baseFareDeprec,
                    perMinRateStartDuration = perMinRateStartDur,
                    perMinRate = perMinRateVal,
                    perMinRateDurationBasis = case farePolicy.farePolicyDetails of
                      FarePolicy.ProgressiveDetails details -> maybe "" showT details.perMinRateDurationBasis
                      _ -> "",
                    peakTimings = peakTimingsVal,
                    peakDays = peakDaysVal,
                    cancellationFarePolicyDescription = rowCfpDesc,
                    freeCancellationTimeSeconds = rowCfpFreeSecs,
                    maxCancellationCharge = rowCfpMaxCharge,
                    maxWaitingTimeAtPickupSeconds = rowCfpMaxWaitSecs,
                    minCancellationCharge = rowCfpMinCharge,
                    perMetreCancellationCharge = rowCfpPerMetre,
                    perMinuteCancellationCharge = rowCfpPerMin,
                    percentageOfRideFareToBeCharged = rowCfpPercent,
                    platformFeeChargeType = rowPlatformFeeType,
                    platformFeeCharge = rowPlatformFeeVal,
                    platformFeeCgst = rowPfCgst,
                    platformFeeSgst = rowPfSgst,
                    platformFeeChargeFarePolicyLevel = maybe "" showT farePolicy.platformFee,
                    platformFeeCgstFarePolicyLevel = maybe "" showT farePolicy.cgst,
                    platformFeeSgstFarePolicyLevel = maybe "" showT farePolicy.sgst,
                    platformFeeChargesBy = showT farePolicy.platformFeeChargesBy,
                    perMinuteRideExtraTimeCharge = maybe "" showT farePolicy.perMinuteRideExtraTimeCharge,
                    rideExtraTimeChargeGracePeriod = maybe "" showT farePolicy.rideExtraTimeChargeGracePeriod,
                    searchSource = showT fp.searchSource,
                    perExtraMinRate = perExtraMinRateVal,
                    includedKmPerHr = includedKmPerHrVal,
                    plannedPerKmRate = plannedPerKmRateVal,
                    maxAdditionalKmsLimit = maxAddKmsVal,
                    totalAdditionalKmsLimit = totalAddKmsVal,
                    timePercentage = rowTimePct,
                    distancePercentage = rowDistPct,
                    farePercentage = rowFarePct,
                    includeActualTimePercentage = rowActualTimePct,
                    includeActualDistPercentage = rowActualDistPct,
                    rideDuration = rowRideDur,
                    bufferKms = rowBufKms,
                    bufferMeters = rowBufMeters,
                    perHourCharge = perHourChargeVal,
                    perKmRateOneWay = rowPerKmOneWay,
                    perKmRateRoundTrip = perKmRoundTrip,
                    kmPerPlannedExtraHour = kmPerExtraHour,
                    perDayMaxHourAllowance = perDayMaxHour,
                    perDayMaxAllowanceInMins = perDayMaxMins,
                    defaultWaitTimeAtDestination = defaultWaitDest,
                    enabled = showT fp.enabled,
                    pickupBufferInSecsForNightShiftCal = maybe "" showT farePolicy.pickupBufferInSecsForNightShiftCal,
                    disableRecompute = maybe "" showT fp.disableRecompute,
                    disableDownwardRecompute = maybe "" showT fp.disableDownwardRecompute,
                    fareRecomputeCapConfig = fareRecomputeCapConfigJson,
                    stateEntryPermitCharges = "", -- no longer read, see state_entry_permit_charges_by_state
                    stateEntryPermitChargesByState = stateEntryPermitByState,
                    conditionalCharges = conditionalChargesJson,
                    driverCancellationNotAllowed = maybe "" showT farePolicy.driverCancellationNotAllowed,
                    perLuggageCharge = maybe "" showT farePolicy.perLuggageCharge,
                    returnFee = returnFeeVal,
                    boothCharges = boothChargesVal,
                    schedulingCharge = schedulingChargeVal,
                    commissionChargeConfig = commissionChargeJson,
                    negotiationFareMinTolerancePct = maybe "" showT farePolicy.negotiationFareMinTolerancePct,
                    negotiationFareMaxTolerancePct = maybe "" showT farePolicy.negotiationFareMaxTolerancePct,
                    platformFeeSlabSetId = fromMaybe "" farePolicy.platformFeeSlabSetId,
                    luggageFitEnabled = maybe "" showT farePolicy.luggageFitEnabled,
                    rideTaxConfig = taxConfigJson farePolicy.rideTaxConfig,
                    tollTaxConfig = taxConfigJson farePolicy.tollTaxConfig,
                    parkingTaxConfig = taxConfigJson farePolicy.parkingTaxConfig,
                    commissionTaxConfig = taxConfigJson farePolicy.commissionTaxConfig,
                    minimumFare = maybe "" showT farePolicy.minimumFare
                  }
       in map buildRow [0 .. numRows - 1]

    -- Helper functions
    showT :: Show a => a -> Text
    showT = T.pack . show

    extractWaitingCharge :: FarePolicy.WaitingCharge -> Text
    extractWaitingCharge (FarePolicy.PerMinuteWaitingCharge val) = showT val
    extractWaitingCharge (FarePolicy.ConstantWaitingCharge val) = showT val

    extractWaitingChargeType :: FarePolicy.WaitingCharge -> Text
    extractWaitingChargeType (FarePolicy.PerMinuteWaitingCharge _) = "PerMinuteWaitingCharge"
    extractWaitingChargeType (FarePolicy.ConstantWaitingCharge _) = "ConstantWaitingCharge"

-- | Filter enabled unbounded fare products from a pre-fetched snapshot matching
-- the given (area, vehicleServiceTier, tripCategory, searchSource) key.
-- Extracted for testability — pure, no DB access.
filterUnboundedFareProducts ::
  [DFareProduct.FareProduct] ->
  SL.Area ->
  ServiceTierType ->
  TripCategory ->
  DFareProduct.SearchSource ->
  [DFareProduct.FareProduct]
filterUnboundedFareProducts allFareProducts area vehicleServiceTier tripCategory searchSource =
  filter
    ( \fp ->
        fp.area == area
          && fp.vehicleServiceTier == vehicleServiceTier
          && fp.tripCategory == tripCategory
          && fp.timeBounds == TB.Unbounded
          && fp.searchSource == searchSource
    )
    allFareProducts

-- | Filter bounded (timeBounds ≠ Unbounded) fare products from a pre-fetched snapshot,
-- replicating the InterCity-with-city fallback of 'findAllBoundedByMerchantOpCityIdVariantArea'.
-- Returns the matched fare products AND the effective TripCategory that was used for the match
-- (which may differ from the input when the InterCity fallback fires).
-- The caller must key 'boundedAlreadyDeletedMap' on this effective category so that a later
-- group whose city-agnostic tripCategory resolves to the same old fare products sees the guard
-- entry and skips re-processing them.
-- Extracted for testability — pure, no DB access.
filterBoundedFareProductsFromSnapshot ::
  [DFareProduct.FareProduct] ->
  SL.Area ->
  ServiceTierType ->
  TripCategory ->
  DFareProduct.SearchSource ->
  ([DFareProduct.FareProduct], TripCategory)
filterBoundedFareProductsFromSnapshot allFareProducts area vehicleServiceTier tripCategory searchSource =
  let boundedFilter tc =
        filter
          ( \fp ->
              fp.area == area
                && fp.vehicleServiceTier == vehicleServiceTier
                && fp.tripCategory == tc
                && fp.timeBounds /= TB.Unbounded
                && fp.searchSource == searchSource
          )
          allFareProducts
      results = boundedFilter tripCategory
   in if null results && SQF.isInterCityWithCity tripCategory
        then (boundedFilter (SQF.removeCityFromTripCategory tripCategory), SQF.removeCityFromTripCategory tripCategory)
        else (results, tripCategory)

-- | 'CQFP.create' does not write conditional charges, so every path that creates a policy
-- under a fresh id writes them here, re-keyed to that id.
createConditionalCharges :: Id FarePolicy.FarePolicy -> [DAC.ConditionalCharges] -> Flow ()
createConditionalCharges farePolicyId charges = do
  now <- getCurrentTime
  forM_ (DL.nubBy (\a b -> a.chargeCategory == b.chargeCategory) charges) $ \charge ->
    QCC.create charge {DAC.farePolicyId = farePolicyId.getId, DAC.createdAt = now, DAC.updatedAt = now}

postMerchantConfigFarePolicyUpsert :: ShortId DM.Merchant -> Context.City -> Common.UpsertFarePolicyReq -> Flow Common.UpsertFarePolicyResp
postMerchantConfigFarePolicyUpsert merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  result <-
    Hedis.whenWithLockRedisAndReturnValue (merchantCityLockKey merchantOpCity.id.getId) 60 $ do
      logTagInfo "Updating Fare Policies for merchant: " (show merchant.id <> " and city: " <> show opCity)
      flatFarePolicies <- readCsv merchant.id merchantOpCity.distanceUnit req.file merchantOpCity.id
      logTagInfo "Read file: " (show flatFarePolicies)
      -- Pre-fetch ALL fare products for this city (enabled AND disabled) in two queries,
      -- used to find old fare products to replace — disabled ones must also be replaced so
      -- the domain stays unique (consistent with the upfront uniqueness check below).
      enabledCityFareProducts <- SQF.findAllFareProductByMerchantOpCityId merchantOpCity.id True
      disabledCityFareProducts <- SQF.findAllFareProductByMerchantOpCityId merchantOpCity.id False
      let allCityFareProducts = enabledCityFareProducts ++ disabledCityFareProducts
      -- Reject conflicting groups upfront: two groups with the same lookup domain
      -- (area, vehicleServiceTier, tripCategory, searchSource, timeBounds) but different
      -- enabled/disableRecompute would both create a FareProduct for the same domain,
      -- leaving duplicates in DB. Fail fast with a clear error.
      let groups = groupFarePolices flatFarePolicies
          lookupKey (_, _, t, tr, a, tb, ss, _, _) = (t, tr, a, tb, ss)
          groupKeys = map (lookupKey . head) groups
          duplicateKeys = map head . filter ((> 1) . length) . DL.group . DL.sort $ groupKeys
      unless (null duplicateKeys) $
        throwError $
          InvalidRequest $
            "CSV contains conflicting rows that map to the same fare policy lookup domain "
              <> "(vehicleServiceTier, tripCategory, area, timeBound, searchSource). "
              <> "Please deduplicate: "
              <> show duplicateKeys

      let pricingSlabIssues =
            [ (lookupKey (head fpGroup), reason)
              | fpGroup@((_, _, _, _, _, _, _, True, _) : _) <- groups,
                Just reason <- [validateGroupPricingSlabs fpGroup]
            ]
      unless (null pricingSlabIssues) $
        throwError $
          InvalidRequest $
            "Invalid pricing slabs, rides on such a fare policy could not be ended: "
              <> show pricingSlabIssues
      let boundedAlreadyDeletedMap = Map.empty :: Map.Map Text Bool
      (farePolicyErrors, farePolicyWarnings, _) <-
        foldlM (processFarePolicyGroup merchantOpCity allCityFareProducts) ([], [], boundedAlreadyDeletedMap) groups
          `finally` CQFProduct.clearCacheById merchantOpCity.id
      return $
        Common.UpsertFarePolicyResp
          { unprocessedFarePolicies = farePolicyErrors,
            success = "Fare Policies updated successfully",
            warnings = if null farePolicyWarnings then Nothing else Just farePolicyWarnings
          }
  case result of
    Right res -> do
      SDA.notifyDashboardConfigChange
        SDA.dashboardAudiences
        merchantOpCity.id.getId
        DAlertData.FareConfigUpdated
        [ ("merchantName", merchant.name),
          ("cityName", show opCity),
          ("unprocessedCount", show (length res.unprocessedFarePolicies))
        ]
        (Id "system")
        merchant.id
        merchantOpCity.id
      return res
    Left e -> throwError $ InvalidRequest (show e)
  where
    readCsv merchantId distanceUnit csvFile merchantOpCity = do
      csvData <- L.runIO $ BS.readFile csvFile
      case (decodeByName $ LBS.fromStrict csvData :: Either String (Header, V.Vector FarePolicyCSVRow)) of
        Left err -> throwError (InvalidRequest $ show err)
        Right (_, v) -> V.imapM (makeFarePolicy merchantId merchantOpCity distanceUnit) v >>= (pure . V.toList)

    validateGroupPricingSlabs :: [((Maybe Bool, Maybe Bool), Context.City, ServiceTierType, TripCategory, SL.Area, TimeBound, DFareProduct.SearchSource, Bool, FarePolicy.FarePolicy)] -> Maybe Text
    validateGroupPricingSlabs fpGroup =
      case (NE.nonEmpty interCitySlabs, NE.nonEmpty rentalSlabs) of
        (Just slabs, _) -> validateInterCityPricingSlabs slabs
        (_, Just slabs) -> validateRentalPricingSlabs slabs
        _ -> Nothing
      where
        allFarePolicyDetails = [farePolicy.farePolicyDetails | (_, _, _, _, _, _, _, _, farePolicy) <- fpGroup]
        interCitySlabs = [slab | FarePolicy.InterCityDetails details <- allFarePolicyDetails, slab <- NE.toList details.pricingSlabs]
        rentalSlabs = [slab | FarePolicy.RentalDetails details <- allFarePolicyDetails, slab <- NE.toList details.pricingSlabs]

    validateInterCityPricingSlabs :: NonEmpty FPIDPS.FPInterCityDetailsPricingSlabs -> Maybe Text
    validateInterCityPricingSlabs slabs
      | not (any FPIDPS.isBasePricingSlab slabs) =
        Just "InterCity pricing slabs must include a row with time_percentage = 0 and distance_percentage = 0"
      | not (FPIDPS.isFullFarePricingSlab (FPIDPS.findFPInterCityDetailsByTimeAndDistancePercentage 100 100 slabs)) =
        Just "the InterCity pricing slab picked for a fully completed ride must charge the whole fare, add a row with fare_percentage = 100 above the others"
      | otherwise = Nothing

    validateRentalPricingSlabs :: NonEmpty FPRDPS.FPRentalDetailsPricingSlabs -> Maybe Text
    validateRentalPricingSlabs slabs
      | not (any FPRDPS.isBasePricingSlab slabs) =
        Just "Rental pricing slabs must include a row with time_percentage = 0 and distance_percentage = 0"
      | not (FPRDPS.isFullFarePricingSlab (FPRDPS.findFPRentalDetailsByTimeAndDistancePercentage 100 100 slabs)) =
        Just "the Rental pricing slab picked for a fully completed ride must charge the whole base fare, add a row with fare_percentage = 100 above the others"
      | otherwise = Nothing

    groupFarePolices :: [((Maybe Bool, Maybe Bool), Context.City, ServiceTierType, TripCategory, SL.Area, TimeBound, DFareProduct.SearchSource, Bool, FarePolicy.FarePolicy)] -> [[((Maybe Bool, Maybe Bool), Context.City, ServiceTierType, TripCategory, SL.Area, TimeBound, DFareProduct.SearchSource, Bool, FarePolicy.FarePolicy)]]
    groupFarePolices = DL.groupBy (\a b -> fst7 a == fst7 b) . DL.sortBy (compare `on` fst7)
      where
        fst7 (dr, c, t, tr, a, tb, ss, en, _) = (dr, c, t, tr, a, tb, ss, en)

    -- Errors are groups that were not saved; warnings are groups that were saved anyway.
    processFarePolicyGroup :: DMOC.MerchantOperatingCity -> [DFareProduct.FareProduct] -> ([Text], [Text], Map.Map Text Bool) -> [((Maybe Bool, Maybe Bool), Context.City, ServiceTierType, TripCategory, SL.Area, TimeBound, DFareProduct.SearchSource, Bool, FarePolicy.FarePolicy)] -> Flow ([Text], [Text], Map.Map Text Bool)
    processFarePolicyGroup _ _ _ [] = throwError $ InvalidRequest "Empty Fare Policy Group"
    processFarePolicyGroup merchantOpCity allCityFareProducts (errors, groupWarnings, boundedAlreadyDeletedMap) (x : xs) = do
      let ((disableRecompute, disableDownwardRecompute), city, vehicleServiceTier, tripCategory, area, timeBounds, searchSource, enabled', firstFarePolicy) = x
      if city /= opCity
        then return (errors <> ["Can't process fare policy for different city: " <> show city <> ", please login with this city in dashboard"], groupWarnings, boundedAlreadyDeletedMap)
        else do
          let mergeFarePolicy newId firstFarePolicy'@FarePolicy.FarePolicy {..} = do
                let remainingfarePolicies = map (\(_, _, _, _, _, _, _, _, fp) -> fp) xs
                let mergedCancellationFarePolicyId =
                      listToMaybe $ catMaybes $ map (.cancellationFarePolicyId) (firstFarePolicy' : remainingfarePolicies)
                let driverExtraFeeBounds' = NE.nonEmpty $ maybe [] NE.toList driverExtraFeeBounds <> concatMap (maybe [] NE.toList . (.driverExtraFeeBounds)) remainingfarePolicies
                let driverExtraFeeBoundsDuplicateRemoved = NE.nubBy (\a b -> a.startDistance == b.startDistance) <$> driverExtraFeeBounds'
                farePolicyDetails' <-
                  case farePolicyDetails of
                    FarePolicy.ProgressiveDetails FarePolicy.FPProgressiveDetails {currency = _currency', distanceUnit = _distanceUnit', ..} -> do
                      remainingPerKmSections <-
                        mapM
                          ( \f ->
                              case f.farePolicyDetails of
                                FarePolicy.ProgressiveDetails details -> return $ NE.toList details.perExtraKmRateSections
                                _ -> throwError $ InvalidRequest "Please have same fare policy type for all fare policies of a area, service tier, trip category and time bound"
                          )
                          remainingfarePolicies
                      let perExtraKmRateSections' =
                            case remainingPerKmSections of
                              [] -> perExtraKmRateSections
                              _ -> perExtraKmRateSections <> NE.fromList (concat remainingPerKmSections)
                      let perExtraKmRateSectionsDuplicateRemoved = NE.nubBy (\a b -> a.startDistance == b.startDistance) perExtraKmRateSections'
                      remainingPerMinSections <-
                        mapM
                          ( \f ->
                              case f.farePolicyDetails of
                                FarePolicy.ProgressiveDetails details -> return $ maybe [] NE.toList details.perMinRateSections
                                _ -> return []
                          )
                          remainingfarePolicies
                      let perMinRateSections' =
                            case (perMinRateSections, concat remainingPerMinSections) of
                              (Nothing, []) -> Nothing
                              (Just existing, []) -> Just existing
                              (Nothing, remaining) -> NE.nonEmpty remaining
                              (Just existing, remaining) -> Just $ existing <> NE.fromList remaining
                      let perMinRateSectionsDuplicateRemoved = NE.nubBy (\a b -> a.rideDurationInMin == b.rideDurationInMin) <$> perMinRateSections'
                      return $ FarePolicy.ProgressiveDetails FarePolicy.FPProgressiveDetails {perExtraKmRateSections = perExtraKmRateSectionsDuplicateRemoved, perMinRateSections = perMinRateSectionsDuplicateRemoved, ..}
                    FarePolicy.SlabsDetails FarePolicy.FPSlabsDetails {..} -> do
                      remainingSlabs <-
                        mapM
                          ( \f ->
                              case f.farePolicyDetails of
                                FarePolicy.SlabsDetails details -> return $ NE.toList details.slabs
                                _ -> throwError $ InvalidRequest "Please have same fare policy type for all fare policies of a area, service tier, trip category and time bound"
                          )
                          remainingfarePolicies
                      let slabs' =
                            case remainingSlabs of
                              [] -> slabs
                              _ -> slabs <> NE.fromList (concat remainingSlabs)
                      let slabsDuplicateRemoved = NE.nubBy (\a b -> a.startDistance == b.startDistance) slabs'
                      return $ FarePolicy.SlabsDetails FarePolicy.FPSlabsDetails {slabs = slabsDuplicateRemoved}
                    FarePolicy.RentalDetails FarePolicy.FPRentalDetails {currency = _currency', ..} -> do
                      remainingRentalDistanceBuffer <-
                        mapM
                          ( \f ->
                              case f.farePolicyDetails of
                                FarePolicy.RentalDetails details -> return $ NE.toList details.distanceBuffers
                                _ -> throwError $ InvalidRequest "Please have same fare policy type for all fare policies of a area, service tier, trip category and time bound"
                          )
                          remainingfarePolicies
                      remainingPricingSlabs <-
                        mapM
                          ( \f ->
                              case f.farePolicyDetails of
                                FarePolicy.RentalDetails details -> return $ NE.toList details.pricingSlabs
                                _ -> throwError $ InvalidRequest "Please have same fare policy type for all fare policies of a area, service tier, trip category and time bound"
                          )
                          remainingfarePolicies
                      let pricingSlabs' =
                            case remainingPricingSlabs of
                              [] -> pricingSlabs
                              _ -> pricingSlabs <> NE.fromList (concat remainingPricingSlabs)
                      let distanceBuffers' =
                            case remainingRentalDistanceBuffer of
                              [] -> distanceBuffers
                              _ -> distanceBuffers <> NE.fromList (concat remainingRentalDistanceBuffer)
                      let distanceBuffersDuplicateRemoved = NE.nubBy (\a b -> a.rideDuration == b.rideDuration) distanceBuffers'
                      let pricingSlabsDuplicateRemoved = NE.nubBy (\a b -> a.timePercentage == b.timePercentage && a.distancePercentage == b.distancePercentage) pricingSlabs'
                      return $ FarePolicy.RentalDetails FarePolicy.FPRentalDetails {distanceBuffers = distanceBuffersDuplicateRemoved, pricingSlabs = pricingSlabsDuplicateRemoved, ..}
                    FarePolicy.InterCityDetails FarePolicy.FPInterCityDetails {currency = _currency', ..} -> do
                      remainingPricingSlabs <-
                        mapM
                          ( \f ->
                              case f.farePolicyDetails of
                                FarePolicy.InterCityDetails details -> return $ NE.toList details.pricingSlabs
                                _ -> throwError $ InvalidRequest "Please have same fare policy type for all fare policies of a area, service tier, trip category and time bound"
                          )
                          remainingfarePolicies
                      let pricingSlabs' =
                            case remainingPricingSlabs of
                              [] -> pricingSlabs
                              _ -> pricingSlabs <> NE.fromList (concat remainingPricingSlabs)

                      let pricingSlabsDuplicateRemoved = NE.nubBy (\a b -> a.timePercentage == b.timePercentage && a.distancePercentage == b.distancePercentage) pricingSlabs'
                      return $ FarePolicy.InterCityDetails FarePolicy.FPInterCityDetails {pricingSlabs = pricingSlabsDuplicateRemoved, ..}
                    _ -> return farePolicyDetails
                return $
                  FarePolicy.FarePolicy
                    { id = newId,
                      cancellationFarePolicyId = mergedCancellationFarePolicyId,
                      driverExtraFeeBounds = driverExtraFeeBoundsDuplicateRemoved,
                      farePolicyDetails = farePolicyDetails',
                      ..
                    }

          newId <- generateGUID
          finalFarePolicy <- mergeFarePolicy newId firstFarePolicy
          mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
          let baseFares = getAllBaseFaresFromFarePolicy finalFarePolicy
              minBaseFare = mbTransporterConfig >>= (.minBaseFare)
              allowUpdate = fromMaybe True (mbTransporterConfig >>= (.allowFarePolicyUpdateBelowMinBaseFare))
              anyBelowMin = any (isBaseFareBelowMin minBaseFare) baseFares
              belowMinMsg = "Base fare is below the minimum base fare for this city (area: " <> show area <> ", vehicleServiceTier: " <> show vehicleServiceTier <> ", tripCategory: " <> show tripCategory <> ")."
              newWarnings = if anyBelowMin then groupWarnings <> [belowMinMsg] else groupWarnings
          if anyBelowMin && not allowUpdate
            then return (errors <> [belowMinMsg], groupWarnings, boundedAlreadyDeletedMap)
            else do
              CQFP.create finalFarePolicy
              -- Like every other column, additional_charges is what the new policy gets: blank means none.
              createConditionalCharges finalFarePolicy.id $
                fromMaybe [] (find (not . null) (map (\(_, _, _, _, _, _, _, _, fp) -> fp.conditionalCharges) (x : xs)))
              case finalFarePolicy.farePolicyDetails of
                FarePolicy.AmbulanceDetails details ->
                  Hedis.withWaitAndLockRedis (ambulanceSlabsCreateLockKey merchantOpCity.id.getId) 60 50000 $ do
                    QueriesFPAD.delete finalFarePolicy.id
                    forM_ (NE.toList details.slabs) $ \slab ->
                      QueriesFPAD.create (finalFarePolicy.id, slab)
                _ -> pure ()
              let merchanOperatingCityId = merchantOpCity.id
              -- Find old fare products from the pre-fetched city snapshot instead of per-group DB queries.
              --
              -- Conflicts (two groups for the same lookup domain) are already rejected upfront.
              -- The ":U" suffix for unbounded keys and the plain makeKey for bounded keys both
              -- serve as a defence-in-depth guard: for bounded, multiple groups legitimately share
              -- the same (area, tier, tripCategory, searchSource) key with different timeBounds,
              -- so only the FIRST group deletes old fare products for that key; later groups in
              -- the same timeBound set just create new ones.  The unbounded case mirrors that.
              (oldFareProducts, newBoundedAlreadyDeletedMap) <-
                case timeBounds of
                  Unbounded -> do
                    -- Suffix ":U" distinguishes unbounded keys from bounded keys in the same map.
                    let key = makeKey merchanOperatingCityId vehicleServiceTier tripCategory area searchSource <> ":U"
                    if isJust (Map.lookup key boundedAlreadyDeletedMap)
                      then return ([], boundedAlreadyDeletedMap)
                      else do
                        let fareProducts = filterUnboundedFareProducts allCityFareProducts area vehicleServiceTier tripCategory searchSource
                        return (fareProducts, Map.insert key True boundedAlreadyDeletedMap)
                  _ -> do
                    let key = makeKey merchanOperatingCityId vehicleServiceTier tripCategory area searchSource
                    -- Also check the generic (city-agnostic) key: a prior group may have used
                    -- the InterCity fallback and stored its guard under the generic category.
                    let genericKey = makeKey merchanOperatingCityId vehicleServiceTier (SQF.removeCityFromTripCategory tripCategory) area searchSource
                    if isJust (Map.lookup key boundedAlreadyDeletedMap)
                      || (SQF.isInterCityWithCity tripCategory && isJust (Map.lookup genericKey boundedAlreadyDeletedMap))
                      then return ([], boundedAlreadyDeletedMap)
                      else do
                        -- filterBoundedFareProductsFromSnapshot returns the effective TripCategory
                        -- (which may be the city-agnostic fallback).  Key the guard entry on that
                        -- effective category so later groups that resolve to the same old fare
                        -- products are correctly blocked.
                        let (fareProducts, effectiveTripCategory) = filterBoundedFareProductsFromSnapshot allCityFareProducts area vehicleServiceTier tripCategory searchSource
                        -- Store both the original key and the effective key so the guard fires
                        -- regardless of which category a later group presents.
                        let updatedBoundedAlreadyDeletedMap =
                              markBoundedAreadyDeleted merchanOperatingCityId vehicleServiceTier effectiveTripCategory area searchSource $
                                markBoundedAreadyDeleted merchanOperatingCityId vehicleServiceTier tripCategory area searchSource boundedAlreadyDeletedMap
                        return (fareProducts, updatedBoundedAlreadyDeletedMap)

              -- Delete old fare products first.  Their fare policies are deleted by a delayed
              -- job (scheduled below), which checks whether ANY FareProduct (across all
              -- cities / merchants) still references each one.  A per-city in-memory count
              -- would undercount policies shared across cities (e.g. cloned via
              -- postMerchantConfigOperatingCityCreate), silently orphaning them.
              -- NOTE: the FareProduct cache is invalidated once for the whole upload, by the
              -- caller after all groups ran (see postMerchantConfigFarePolicyUpsert).
              forM_ oldFareProducts $ \fp -> CQFProduct.delete fp.id

              id <- generateGUID
              let farePolicyId = finalFarePolicy.id
              let fareProduct = DFareProduct.FareProduct {enabled = enabled', merchantId = merchantOpCity.merchantId, merchantOperatingCityId = merchantOpCity.id, ..}
              CQFProduct.create fareProduct

              scheduleDeleteUnreferencedFarePolicies merchantOpCity.merchantId merchantOpCity.id (map (.farePolicyId) oldFareProducts)

              return (errors, newWarnings, newBoundedAlreadyDeletedMap)

    checkIfvehicleServiceTierExists vehicleServiceTier merchanOperatingCityId = CQVST.findByServiceTierTypeAndCityId vehicleServiceTier merchanOperatingCityId Nothing >>= fromMaybeM (VehicleServiceTierNotFound $ show vehicleServiceTier)

    makeFarePolicy :: Id DM.Merchant -> Id MerchantOperatingCity -> DistanceUnit -> Int -> FarePolicyCSVRow -> Flow ((Maybe Bool, Maybe Bool), Context.City, ServiceTierType, TripCategory, SL.Area, TimeBound, DFareProduct.SearchSource, Bool, FarePolicy.FarePolicy)
    makeFarePolicy merchantId merchantOpCity distanceUnit idx row = do
      now <- getCurrentTime
      let createdAt = now
      let updatedAt = now
      let mbPeakTimings = cleanField row.peakTimings
      timeBound <-
        case mbPeakTimings of
          Nothing -> return Unbounded
          _ -> do
            peakTimings :: [(TimeOfDay, TimeOfDay)] <- readCSVField idx row.peakTimings "Peak Timings"
            peakDays :: [DayOfWeek] <- readCSVField idx row.peakDays "Peak Days"
            let bounds =
                  BoundedPeaks
                    { monday = if Monday `elem` peakDays then peakTimings else [],
                      tuesday = if Tuesday `elem` peakDays then peakTimings else [],
                      wednesday = if Wednesday `elem` peakDays then peakTimings else [],
                      thursday = if Thursday `elem` peakDays then peakTimings else [],
                      friday = if Friday `elem` peakDays then peakTimings else [],
                      saturday = if Saturday `elem` peakDays then peakTimings else [],
                      sunday = if Sunday `elem` peakDays then peakTimings else []
                    }
            return $ BoundedByWeekday bounds
      city :: Context.City <- readCSVField idx row.city "City"
      vehicleServiceTier :: ServiceTierType <- readCSVField idx row.vehicleServiceTier "Vehicle Service Tier"
      _ <- checkIfvehicleServiceTierExists vehicleServiceTier merchantOpCity
      area :: SL.Area <- readCSVField idx row.area "Area"
      idText <- cleanCSVField idx row.farePolicyKey "Fare Policy Key"
      tripCategory :: TripCategory <- readCSVField idx row.tripCategory "Trip Category"
      enabled :: Bool <- readCSVField idx row.enabled "Enabled"
      let searchSource :: DFareProduct.SearchSource = fromMaybe DFareProduct.ALL $ readMaybeCSVField idx row.searchSource "Search Source"
      nightShiftStart :: TimeOfDay <- readCSVField idx row.nightShiftStart "Night Shift Start"
      nightShiftEnd :: TimeOfDay <- readCSVField idx row.nightShiftEnd "Night Shift End"
      let nightShiftBounds = Just $ Common.NightShiftBounds nightShiftStart nightShiftEnd
      minAllowedTripDistance :: Meters <- readCSVField idx row.minAllowedTripDistance "Min Allowed Trip Distance"
      maxAllowedTripDistance :: Meters <- readCSVField idx row.maxAllowedTripDistance "Max Allowed Trip Distance"
      let allowedTripDistanceBounds = Just $ FarePolicy.AllowedTripDistanceBounds {distanceUnit, minAllowedTripDistance, maxAllowedTripDistance}
      let serviceCharge :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.serviceCharge "Service Charge"
      let driverCancellationNotAllowed :: (Maybe Bool) = readMaybeCSVField idx row.driverCancellationNotAllowed "Driver Cancellation Not Allowed"
      let tollCharges :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.tollCharges "Toll Charge"
      let petCharges :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.petCharges "Pet Charges"
      let driverAllowance :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.driverAllowance "Driver Allowance"
      let airportConvenienceFee :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.airportConvenienceFee "Airport Convenience Fee"
      let businessDiscountPercentage :: (Maybe Double) = readMaybeCSVField idx row.businessDiscountPercentage "Business Discount Percentage"
      let personalDiscountPercentage :: (Maybe Double) = readMaybeCSVField idx row.personalDiscountPercentage "Personal Discount Percentage"
      let negotiationFareMinTolerancePct :: (Maybe Double) = readMaybeCSVField idx row.negotiationFareMinTolerancePct "Negotiation Fare Min Tolerance Pct"
      let negotiationFareMaxTolerancePct :: (Maybe Double) = readMaybeCSVField idx row.negotiationFareMaxTolerancePct "Negotiation Fare Max Tolerance Pct"
      let luggageFitEnabled :: (Maybe Bool) = readMaybeCSVField idx row.luggageFitEnabled "Luggage Fit Enabled"
      let minimumFare :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.minimumFare "Minimum Fare"
      whenJust minimumFare $ \fare ->
        when (fare < 0) $ throwError $ InvalidRequest "Minimum Fare must not be negative"
      let validateNegotiationTolerance label mbPct =
            whenJust mbPct $ \pct ->
              when (pct < 0 || pct > FarePolicy.maxNegotiationTolerancePct) $
                throwError $ InvalidRequest $ label <> " must be between 0 and " <> show FarePolicy.maxNegotiationTolerancePct
      validateNegotiationTolerance "Negotiation Fare Min Tolerance Pct" negotiationFareMinTolerancePct
      validateNegotiationTolerance "Negotiation Fare Max Tolerance Pct" negotiationFareMaxTolerancePct
      let priorityCharges :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.priorityCharges "Priority Charges"
      let pickupBufferInSecsForNightShiftCal :: (Maybe Seconds) = readMaybeCSVField idx row.pickupBufferInSecsForNightShiftCal "Pickup Buffer In Secs For Night Shift Cal"
      let tipOptions :: (Maybe [Int]) = readMaybeCSVField idx row.tipOptions "Tip Options"
      let perMinuteRideExtraTimeCharge :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.perMinuteRideExtraTimeCharge "Per Minute Ride Extra Time Charge"
      let rideExtraTimeChargeGracePeriod :: (Maybe Seconds) = readMaybeCSVField idx row.rideExtraTimeChargeGracePeriod "Ride Extra Time Charge Grace Period"
      let _govtCharges :: (Maybe Double) = readMaybeCSVField idx row.govtCharges "Govt Charges"
      farePolicyType :: FarePolicy.FarePolicyType <- readCSVField idx row.farePolicyType "Fare Policy Type"
      void $ validateFarePolicyType farePolicyType tripCategory
      let platformFeeChargeFarePolicyLevel :: Maybe HighPrecMoney = readMaybeCSVField idx row.platformFeeChargeFarePolicyLevel "Platform Fee Charge"
      let platformFeeCgstFarePolicyLevel :: Maybe HighPrecMoney = readMaybeCSVField idx row.platformFeeCgstFarePolicyLevel "Platform Fee CGST Amount"
      let platformFeeSgstFarePolicyLevel :: Maybe HighPrecMoney = readMaybeCSVField idx row.platformFeeSgstFarePolicyLevel "Platform Fee SGST Amount"
      let platformFeeChargesBy :: Maybe FarePolicy.PlatformFeeMethods = readMaybeCSVField idx row.platformFeeChargesBy "Platform Fee Charges By"
      let platformFeeSlabSetId = cleanMaybeCSVField idx row.platformFeeSlabSetId "Platform Fee Slab Set Id"
      description <- cleanCSVField idx row.description "Description"
      let mbCongestionChargeMultiplierValue :: (Maybe Centesimal) = readMaybeCSVField idx row.congestionChargeMultiplier "Congestion Charge Multiplier"
      let congestionChargeMultiplier =
            case mbCongestionChargeMultiplierValue of
              Nothing -> Nothing
              Just congestionChargeMultiplierValue -> do
                let congestionChargeMultiplierIncludeBaseFare :: Bool = (mapToBool . T.toLower) row.congestionChargeMultiplierIncludeBaseFare
                if congestionChargeMultiplierIncludeBaseFare
                  then Just $ FarePolicy.BaseFareAndExtraDistanceFare congestionChargeMultiplierValue
                  else Just $ FarePolicy.ExtraDistanceFare congestionChargeMultiplierValue
      let parkingCharge :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.parkingCharge "Parking Charge"
      let perStopCharge :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.perStopCharge "Per Stop Charge"
      let perLuggageCharge :: (Maybe HighPrecMoney) = readMaybeCSVField idx row.perLuggageCharge "Per Luggage Charge"
      let returnFee :: (Maybe FarePolicy.ReturnFee) = readMaybeCSVField idx row.returnFee "Return Fee"
      let boothCharges :: (Maybe FarePolicy.BoothCharge) = readMaybeCSVField idx row.boothCharges "Booth Charges"
      let schedulingCharge :: (Maybe FarePolicy.SchedulingCharge) = readMaybeCSVField idx row.schedulingCharge "Scheduling Charge"
      let additionalChargesJson :: (Maybe DAT.Value) = readMaybeCSVField idx row.conditionalCharges "Additional Charges"
      let conditionalCharges' = maybe (DAT.Success []) DAT.fromJSON additionalChargesJson
      conditionalCharges <- do
        case conditionalCharges' of
          DAT.Success (resp :: [DAC.ConditionalCharges]) -> return resp
          DAT.Error err -> throwError $ InvalidRequest ("Additional charges Parsing failed :: " <> show err)

      let commissionChargeConfigText = cleanMaybeCSVField idx row.commissionChargeConfig "Commission Charge Config"
      commissionChargeConfig <- case commissionChargeConfigText of
        Nothing -> return Nothing
        Just text -> case A.eitherDecode (LBS.fromStrict $ TEnc.encodeUtf8 text) of
          Left err -> throwError $ InvalidRequest ("Commission Charge Config parsing failed :: " <> T.pack err)
          Right config -> return (Just config)

      currency :: Currency <- readCSVField idx row.currency "Currency"

      (freeWatingTime, waitingCharges, mbNightCharges) <- do
        freeWatingTime :: Minutes <- readCSVField idx row.freeWatingTime "Free Waiting Time"
        waitingCharge :: HighPrecMoney <- readCSVField idx row.waitingCharge "Waiting Charge"
        waitingChargeType <- cleanCSVField idx row.waitingChargeType "Waiting Charge Type"
        let waitingCharges =
              case waitingChargeType of
                "PerMinuteWaitingCharge" -> FarePolicy.PerMinuteWaitingCharge waitingCharge
                "ConstantWaitingCharge" -> FarePolicy.ConstantWaitingCharge waitingCharge
                _ -> FarePolicy.PerMinuteWaitingCharge waitingCharge
        let nightShiftChargeType = cleanMaybeCSVField idx row.nightShiftChargeType "Night Shift Charge Type"
        mbNightCharges <-
          case nightShiftChargeType of
            Just "ProgressiveNightShiftCharge" -> do
              nightShiftCharge :: Float <- readCSVField idx row.nightShiftCharge "Night Shift Charge"
              return (Just $ FarePolicy.ProgressiveNightShiftCharge nightShiftCharge)
            Just "ConstantNightShiftCharge" -> do
              nightShiftCharge :: HighPrecMoney <- readCSVField idx row.nightShiftCharge "Night Shift Charge"
              return (Just $ FarePolicy.ConstantNightShiftCharge nightShiftCharge)
            _ -> return Nothing
        return (freeWatingTime, waitingCharges, mbNightCharges)

      -- TODO: Add support for insurance charge and card charges in csv file
      let perDistanceUnitInsuranceCharge = Nothing
          cardCharge =
            Just
              FarePolicy.CardCharge
                { perDistanceUnitMultiplier = Nothing,
                  fixed = Nothing
                }

      cancellationFarePolicyId <- do
        let cancellationFarePolicyDescription :: Maybe Text = readMaybeCSVField idx row.cancellationFarePolicyDescription "Cancellation Fare Policy Description"
        case cancellationFarePolicyDescription of
          Nothing -> return Nothing
          Just cancellationFarePolicyDesc -> do
            freeCancellationTimeSeconds :: Seconds <- readCSVField idx row.freeCancellationTimeSeconds "Free Cancellation Time Seconds"
            maxCancellationCharge :: HighPrecMoney <- readCSVField idx row.maxCancellationCharge "Max Cancellation Charge"
            maxWaitingTimeAtPickupSeconds :: Seconds <- readCSVField idx row.maxWaitingTimeAtPickupSeconds "Max Waiting Time At Pickup Seconds"
            minCancellationCharge :: HighPrecMoney <- readCSVField idx row.minCancellationCharge "Min Cancellation Charge"
            perMetreCancellationCharge :: HighPrecMoney <- readCSVField idx row.perMetreCancellationCharge "Per Metre Cancellation Charge"
            perMinuteCancellationCharge :: HighPrecMoney <- readCSVField idx row.perMinuteCancellationCharge "Per Minute Cancellation Charge"
            percentageOfRideFareToBeCharged :: Centesimal <- readCSVField idx row.percentageOfRideFareToBeCharged "Percentage Of Ride Fare To Be Charged"
            newId <- generateGUID
            let cancellationFarePolicy =
                  DTCFP.CancellationFarePolicy
                    { id = newId,
                      description = cancellationFarePolicyDesc,
                      freeCancellationTimeSeconds,
                      maxCancellationCharge,
                      maxWaitingTimeAtPickupSeconds,
                      minCancellationCharge,
                      perMetreCancellationCharge,
                      perMinuteCancellationCharge,
                      percentageOfRideFareToBeCharged,
                      currency,
                      createdAt = now,
                      updatedAt = now
                    }
            QCFP.create cancellationFarePolicy
            return (Just newId)

      let mbPlatformFeeInfo = do
            let platformFeeType :: Maybe Text = cleanMaybeCSVField idx row.platformFeeChargeType "Platform Fee Charge Type"
                platformFeeCharge :: Maybe HighPrecMoney = readMaybeCSVField idx row.platformFeeCharge "Platform Fee Charge"
                platformFeeCgst :: Maybe Double = readMaybeCSVField idx row.platformFeeCgst "Platform Fee CGST %"
                platformFeeSgst :: Maybe Double = readMaybeCSVField idx row.platformFeeSgst "Platform Fee SGST %"
            case (platformFeeType, platformFeeCharge, platformFeeCgst, platformFeeSgst) of
              (Just "ProgressivePlatformFee", Just charge, Just cgstCharge, Just sgstCharge) -> Just $ FarePolicy.PlatformFeeInfo (FarePolicy.ProgressivePlatformFee charge) cgstCharge sgstCharge
              (Just "ConstantPlatformFee", Just charge, Just cgstCharge, Just sgstCharge) -> Just $ FarePolicy.PlatformFeeInfo (FarePolicy.ConstantPlatformFee charge) cgstCharge sgstCharge
              (_, _, _, _) -> Nothing

      farePolicyDetails <-
        case farePolicyType of
          FarePolicy.SharedRoute -> throwError $ InvalidRequest ("Shared route fare policies are set through the fare policy API, not the CSV, at row: " <> show idx)
          FarePolicy.Progressive -> do
            baseDistance :: Meters <- readCSVField idx row.baseDistance "Base Distance"
            baseFare :: HighPrecMoney <- readCSVField idx row.baseFare "Base Fare"
            deadKmFare :: HighPrecMoney <- readCSVField idx row.deadKmFare "Dead Km Fare"
            pickupChargesMin :: HighPrecMoney <- readCSVField idx row.pickupChargesMin "Pickup Charges Min"
            pickupChargesMax :: HighPrecMoney <- readCSVField idx row.pickupChargesMax "Pickup Charges Max"
            let waitingChargeInfo =
                  Just
                    FarePolicy.WaitingChargeInfo
                      { waitingCharge = waitingCharges,
                        freeWaitingTime = freeWatingTime
                      }
            startDistance :: Meters <- readCSVField idx row.extraKmRateStartDistance "Extra Km Rate Start Distance"
            perExtraKmRate :: HighPrecMoney <- readCSVField idx row.perExtraKmRate "Per Extra Km Rate"
            let pickupCharges = FarePolicy.PickupCharges {pickupChargesMin = pickupChargesMin, pickupChargesMax = pickupChargesMax}
            let baseFareDepreciation :: HighPrecMoney = fromMaybe (HighPrecMoney 0.0) (readMaybeCSVField idx row.baseFareDepreciation "Base fare depreciation")
            let perMinRateDurationBasis :: Maybe FarePolicy.PerMinRateDurationBasis = readMaybeCSVField idx row.perMinRateDurationBasis "Per Min Rate Duration Basis"
            let perExtraKmRateSections = NE.fromList [FarePolicy.FPProgressiveDetailsPerExtraKmRateSection {startDistance, distanceUnit, perExtraKmRate, baseFareDepreciation}]
            let perMinRateSections = do
                  rideDurationInMin :: Int <- readMaybeCSVField idx row.perMinRateStartDuration "Per Min Rate Start Duration"
                  perMinRateVal :: HighPrecMoney <- readMaybeCSVField idx row.perMinRate "Per Min Rate"
                  let perMinRatePrice = mkPrice (Just currency) perMinRateVal
                  NE.nonEmpty [FarePolicy.FPProgressiveDetailsPerMinRateSection {rideDurationInMin, perMinRate = perMinRatePrice}]
            return $ FarePolicy.ProgressiveDetails FarePolicy.FPProgressiveDetails {nightShiftCharge = mbNightCharges, ..}
          FarePolicy.Slabs -> do
            baseDistance :: Meters <- readCSVField idx row.baseDistance "Base Distance"
            baseFare :: HighPrecMoney <- readCSVField idx row.baseFare "Base Fare"
            let waitingChargeInfo =
                  Just
                    FarePolicy.WaitingChargeInfo
                      { waitingCharge = waitingCharges,
                        freeWaitingTime = freeWatingTime
                      }
            let slabs = NE.fromList [FarePolicy.FPSlabsDetailsSlab {startDistance = baseDistance, nightShiftCharge = mbNightCharges, platformFeeInfo = mbPlatformFeeInfo, ..}]
            return $ FarePolicy.SlabsDetails FarePolicy.FPSlabsDetails {slabs}
          FarePolicy.Rental -> do
            baseFare :: HighPrecMoney <- readCSVField idx row.baseFare "Base Fare"
            deadKmFare :: HighPrecMoney <- readCSVField idx row.deadKmFare "Dead Km Fare"
            perHourCharge :: HighPrecMoney <- readCSVField idx row.perHourCharge "Per Hour Charge"
            perExtraMinRate :: HighPrecMoney <- readCSVField idx row.perExtraMinRate "Per Extra Min Rate"
            perExtraKmRate :: HighPrecMoney <- readCSVField idx row.perExtraKmRate "Per Extra Km Rate"
            includedKmPerHr :: Kilometers <- readCSVField idx row.includedKmPerHr "Included Km Per Hour"
            plannedPerKmRate :: HighPrecMoney <- readCSVField idx row.plannedPerKmRate "Planned Per Km Rate"
            maxAdditionalKmsLimit :: Kilometers <- readCSVField idx row.maxAdditionalKmsLimit "Max Additional Kms Limit"
            totalAdditionalKmsLimit :: Kilometers <- readCSVField idx row.totalAdditionalKmsLimit "Total Additional Kms Limit"

            -- distanceBuffers
            rideDuration :: Seconds <- readCSVField idx row.rideDuration "Ride Duration"
            bufferKms :: Int <- readCSVField idx row.bufferKms "Buffer Kms"
            bufferMeters :: Int <- readCSVField idx row.bufferMeters "Buffer Meters"

            -- RentalpricingSlabs
            timePercentage :: Int <- readCSVField idx row.timePercentage "Time Percentage"
            distancePercentage :: Int <- readCSVField idx row.distancePercentage "Distance Percentage"
            farePercentage :: Int <- readCSVField idx row.farePercentage "Fare Percentage"
            includeActualTimePercentage :: Bool <- readCSVField idx row.includeActualTimePercentage "Include ActualTime Percentage"
            includeActualDistPercentage :: Bool <- readCSVField idx row.includeActualDistPercentage "Include Actual Dist Percentage"

            let waitingChargeInfo =
                  Just
                    FarePolicy.WaitingChargeInfo
                      { waitingCharge = waitingCharges,
                        freeWaitingTime = freeWatingTime
                      }
            let distanceBuffers = NE.fromList [FPRDDB.FPRentalDetailsDistanceBuffers {..}]
            let pricingSlabs = NE.fromList [FPRDPS.FPRentalDetailsPricingSlabs {..}]
            return $ FarePolicy.RentalDetails FarePolicy.FPRentalDetails {nightShiftCharge = mbNightCharges, ..}
          FarePolicy.InterCity -> do
            baseFare :: HighPrecMoney <- readCSVField idx row.baseFare "Base Fare"
            deadKmFare :: HighPrecMoney <- readCSVField idx row.deadKmFare "Dead Km Fare"
            perHourCharge :: HighPrecMoney <- readCSVField idx row.perHourCharge "Per Hour Charge Amount"
            perExtraMinRate :: HighPrecMoney <- readCSVField idx row.perExtraMinRate "Per Extra Min Rate"
            perExtraKmRate :: HighPrecMoney <- readCSVField idx row.perExtraKmRate "Per Extra Km Rate"
            perKmRateOneWay :: HighPrecMoney <- readCSVField idx row.perKmRateOneWay "Per Km Rate One Way"
            kmPerPlannedExtraHour :: Kilometers <- readCSVField idx row.kmPerPlannedExtraHour "Km Per Planned Extra Hour"
            perDayMaxHourAllowance :: Hours <- readCSVField idx row.perDayMaxHourAllowance "Per Day Max Hour Allowance"
            perDayMaxAllowanceInMins :: Minutes <- readCSVField idx row.perDayMaxAllowanceInMins "Per Day Max Allowance In Mins"
            perKmRateRoundTrip :: HighPrecMoney <- readCSVField idx row.perKmRateRoundTrip "Per Km Rate Round Trip"
            defaultWaitTimeAtDestination :: Minutes <- readCSVField idx row.defaultWaitTimeAtDestination "Default Wait Time At Destination"
            whenJust (cleanMaybeCSVField idx row.stateEntryPermitCharges "State Entry Permit Charges") $ \_ ->
              throwError $ InvalidRequest ("State Entry Permit Charges is no longer used, set State Entry Permit Charges By State instead, at row: " <> show idx)
            let stateEntryPermitChargesByStateText = cleanMaybeCSVField idx row.stateEntryPermitChargesByState "State Entry Permit Charges By State"
            stateEntryPermitChargesByState <- case stateEntryPermitChargesByStateText of
              Nothing -> return Nothing
              Just text -> case A.eitherDecode (LBS.fromStrict $ TEnc.encodeUtf8 text) of
                Left err -> throwError $ InvalidRequest ("State Entry Permit Charges By State parsing failed :: " <> T.pack err)
                Right charges
                  | any (< 0) charges -> throwError $ InvalidRequest ("State Entry Permit Charges By State must not be negative, at row: " <> show idx)
                  | otherwise -> return (Just charges)
            let mbPerDayMaxAllowanceInMins = Just perDayMaxAllowanceInMins
            -- InterCityPricingSlabs
            timePercentage :: Int <- readCSVField idx row.timePercentage "Time Percentage"
            distancePercentage :: Int <- readCSVField idx row.distancePercentage "Distance Percentage"
            farePercentage :: Int <- readCSVField idx row.farePercentage "Fare Percentage"
            includeActualTimePercentage :: Bool <- readCSVField idx row.includeActualTimePercentage "Include ActualTime Percentage"
            includeActualDistPercentage :: Bool <- readCSVField idx row.includeActualDistPercentage "Nnclude Actual Dist Percentage"

            let waitingChargeInfo =
                  Just
                    FarePolicy.WaitingChargeInfo
                      { waitingCharge = waitingCharges,
                        freeWaitingTime = freeWatingTime
                      }

            let pricingSlabs = NE.fromList [FPIDPS.FPInterCityDetailsPricingSlabs {..}]
            -- per km rate sections aren't in the CSV, an uploaded policy is priced at its flat per km rates
            return $ FarePolicy.InterCityDetails FarePolicy.FPInterCityDetails {nightShiftCharge = mbNightCharges, perDayMaxAllowanceInMins = mbPerDayMaxAllowanceInMins, stateEntryPermitCharges = Nothing, perKmRateSectionsOneWay = Nothing, perKmRateSectionsRoundTrip = Nothing, ..}
          FarePolicy.Ambulance -> do
            baseDistance :: Meters <- readCSVField idx row.baseDistance "Base Distance"
            baseFare :: HighPrecMoney <- readCSVField idx row.baseFare "Base Fare"
            perKmRate :: HighPrecMoney <- readCSVField idx row.perKmRateOneWay "Per Km Rate One Way"
            let waitingChargeInfo =
                  Just
                    FarePolicy.WaitingChargeInfo
                      { waitingCharge = waitingCharges,
                        freeWaitingTime = freeWatingTime
                      }

                platformFeeInfo = mbPlatformFeeInfo
                nightShiftCharge = mbNightCharges

                slab :: FarePolicy.FPAmbulanceDetailsSlab
                slab =
                  FarePolicy.FPAmbulanceDetailsSlab
                    { id = 0, -- Placeholder: database will auto-generate
                      baseFare = baseFare,
                      baseDistance = baseDistance,
                      vehicleAge = 0, -- Hardcoded to 0 for now
                      perKmRate = perKmRate,
                      currency = currency,
                      waitingChargeInfo = waitingChargeInfo,
                      platformFeeInfo = platformFeeInfo,
                      nightShiftCharge = nightShiftCharge
                    }
                details = FarePolicy.FPAmbulanceDetails (NE.fromList [slab])
            return $ FarePolicy.AmbulanceDetails details

      driverExtraFeeBounds <- do
        let mbStartDistance :: Maybe Meters = readMaybeCSVField idx row.startDistanceDriverAddition "Start Distance Driver Addition"
        case mbStartDistance of
          Nothing -> return Nothing
          Just startDistance -> do
            minFee :: HighPrecMoney <- readCSVField idx row.minFee "Min Fee"
            maxFee :: HighPrecMoney <- readCSVField idx row.maxFee "Max Fee"
            stepFee :: HighPrecMoney <- readCSVField idx row.stepFee "Step Fee"
            defaultStepFee :: HighPrecMoney <- readCSVField idx row.defaultStepFee "Default Step Fee"
            return $ NE.nonEmpty [DFPEFB.DriverExtraFeeBounds {..}]

      mbExistingFarePolicy <- CQFP.findFarePolicyFromDB (Id idText)
      let fareRecomputeCapConfigText = cleanMaybeCSVField idx row.fareRecomputeCapConfig "Fare Recompute Cap Config"
      fareRecomputeCapConfig <- case fareRecomputeCapConfigText of
        -- Blank/omitted column: preserve whatever's already on this fare
        -- policy row -- an incremental CSV update that only touches unrelated
        -- fields (and so leaves this column blank, or predates the column
        -- entirely) must not silently wipe an existing cap config out. A
        -- present-but-empty config here is also how capping gets turned off,
        -- since the config's presence IS the on/off switch.
        Nothing -> return (mbExistingFarePolicy >>= (.fareRecomputeCapConfig))
        Just text -> case A.eitherDecode (LBS.fromStrict $ TEnc.encodeUtf8 text) of
          Left err -> throwError $ InvalidRequest ("Fare Recompute Cap Config parsing failed :: " <> T.pack err)
          Right config -> case FarePolicy.validateFareRecomputeCapConfig config of
            Left validationErr -> throwError $ InvalidRequest ("Fare Recompute Cap Config invalid (row " <> show idx <> ") :: " <> validationErr)
            Right () -> return (Just config)

      let parseTaxConfig fieldValue fieldName existingTaxConfig =
            case cleanMaybeCSVField idx fieldValue fieldName of
              Nothing -> return (mbExistingFarePolicy >>= existingTaxConfig)
              Just text -> case A.eitherDecode (LBS.fromStrict $ TEnc.encodeUtf8 text) of
                Left err -> throwError $ InvalidRequest (fieldName <> " parsing failed (row " <> show idx <> ") :: " <> T.pack err)
                Right config -> return config
      rideTaxConfig <- parseTaxConfig row.rideTaxConfig "Ride Tax Config" (.rideTaxConfig)
      tollTaxConfig <- parseTaxConfig row.tollTaxConfig "Toll Tax Config" (.tollTaxConfig)
      parkingTaxConfig <- parseTaxConfig row.parkingTaxConfig "Parking Tax Config" (.parkingTaxConfig)
      commissionTaxConfig <- parseTaxConfig row.commissionTaxConfig "Commission Tax Config" (.commissionTaxConfig)

      return (((Just . mapToBool) row.disableRecompute, (Just . mapToBool) row.disableDownwardRecompute), city, vehicleServiceTier, tripCategory, area, timeBound, searchSource, enabled, FarePolicy.FarePolicy {id = Id idText, description = Just description, platformFee = platformFeeChargeFarePolicyLevel, sgst = platformFeeSgstFarePolicyLevel, cgst = platformFeeCgstFarePolicyLevel, platformFeeChargesBy = fromMaybe FarePolicy.Subscription platformFeeChargesBy, additionalCongestionCharge = 0, merchantId = Just merchantId, merchantOperatingCityId = Just merchantOpCity, conditionalCharges = conditionalCharges, perLuggageCharge = perLuggageCharge, returnFee = returnFee, boothCharges = boothCharges, schedulingCharge = schedulingCharge, commissionChargeConfig = commissionChargeConfig, rideTaxConfig = rideTaxConfig, tollTaxConfig = tollTaxConfig, parkingTaxConfig = parkingTaxConfig, commissionTaxConfig = commissionTaxConfig, fareRecomputeCapConfig = fareRecomputeCapConfig, ..})

    validateFarePolicyType farePolicyType = \case
      InterCity _ _ -> unless (farePolicyType `elem` [FarePolicy.InterCity, FarePolicy.Progressive]) $ throwError $ InvalidRequest "Fare Policy Type not supported for intercity"
      Rental _ -> unless (farePolicyType == FarePolicy.Rental) $ throwError $ InvalidRequest "Fare Policy Type not supported for rental"
      IntercityRental _ _ -> unless (farePolicyType == FarePolicy.Rental) $ throwError $ InvalidRequest "Fare Policy Type not supported for rental"
      Ambulance _ -> unless (farePolicyType == FarePolicy.Ambulance) $ throwError $ InvalidRequest "Fare Policy Type not supported for ambulance"
      _ -> pure ()

    makeKey :: Id DMOC.MerchantOperatingCity -> ServiceTierType -> TripCategory -> SL.Area -> DFareProduct.SearchSource -> Text
    makeKey cityId vehicleServiceTier tripCategory area searchSource =
      T.intercalate ":" [cityId.getId, show vehicleServiceTier, show area, show tripCategory, show searchSource]

    markBoundedAreadyDeleted :: Id DMOC.MerchantOperatingCity -> ServiceTierType -> TripCategory -> SL.Area -> DFareProduct.SearchSource -> Map.Map Text Bool -> Map.Map Text Bool
    markBoundedAreadyDeleted cityId vehicleServiceTier tripCategory area searchSource mapObj = do
      let key = makeKey cityId vehicleServiceTier tripCategory area searchSource
      Map.insert key True mapObj

---------------------------------------------------------------------
---------------------------------------------------------------------
postMerchantConfigSpecialLocationUpsert :: ShortId DM.Merchant -> Context.City -> Common.UpsertSpecialLocationCsvReq -> Flow Common.APISuccessWithUnprocessedEntities
postMerchantConfigSpecialLocationUpsert merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  SLU.upsertSpecialLocationsFromCsv opCity merchantOpCity req.file req.locationGeoms req.gateGeoms

---------------------------------------------------------------------
-- Toll
---------------------------------------------------------------------
postMerchantConfigTollUpsert :: ShortId DM.Merchant -> Context.City -> Common.UpsertTollCsvReq -> Flow Common.APISuccessWithUnprocessedEntities
postMerchantConfigTollUpsert merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  TU.upsertTollsFromCsv opCity merchantOpCity req.file

getMerchantConfigTollList :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Flow [Common.TollAPIEntity]
getMerchantConfigTollList merchantShortId opCity mbLimit mbOffset = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  tolls <- CQToll.findAllTollsByMerchantOperatingCity merchantOpCity.id.getId
  pure $ map tollToAPIEntity $ applyPagination mbLimit mbOffset tolls

postMerchantTollUpsert :: ShortId DM.Merchant -> Context.City -> Maybe (Id Toll.Toll) -> Common.UpsertTollReq -> Flow APISuccess
postMerchantTollUpsert merchantShortId opCity mbTollId request = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  mbExisting <- maybe (return Nothing) QToll.findByPrimaryKey mbTollId
  whenJust mbExisting $ \toll ->
    when (toll.merchantOperatingCityId /= Just merchantOpCity.id.getId) $
      throwError $ InvalidRequest "Toll does not belong to this merchant operating city"
  tollId <- maybe generateGUID (return . (.id)) mbExisting
  now <- getCurrentTime
  let toll =
        mkTollFromUpsertReq
          request
          tollId
          now
          merchantOpCity.id.getId
          merchant.id.getId
          mbExisting
  void $
    if isJust mbExisting
      then QToll.updateByPrimaryKey toll
      else QToll.create toll
  invalidateTollCache merchantOpCity.id.getId
  pure Success

deleteMerchantTollDelete :: ShortId DM.Merchant -> Context.City -> Id Toll.Toll -> Flow APISuccess
deleteMerchantTollDelete merchantShortId opCity tollId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  toll <- QToll.findByPrimaryKey tollId >>= fromMaybeM (InvalidRequest "Toll with given id not found")
  when (toll.merchantOperatingCityId /= Just merchantOpCity.id.getId) $
    throwError $ InvalidRequest "Toll does not belong to this merchant operating city"
  QTollExtra.deleteById tollId
  invalidateTollCache merchantOpCity.id.getId
  pure Success

getMerchantToll :: ShortId DM.Merchant -> Context.City -> Id Toll.Toll -> Flow Common.TollAPIEntity
getMerchantToll merchantShortId opCity tollId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  toll <- QToll.findByPrimaryKey tollId >>= fromMaybeM (InvalidRequest "Toll with given id not found")
  when (toll.merchantOperatingCityId /= Just merchantOpCity.id.getId) $
    throwError $ InvalidRequest "Toll with given id not found"
  pure $ tollToAPIEntity toll

-----------------------------------------------------------------------------------------------------------------------------------------------------------------
postMerchantSpecialLocationUpsert :: ShortId DM.Merchant -> Context.City -> Maybe (Id SL.SpecialLocation) -> Common.UpsertSpecialLocationReqT -> Flow APISuccess
postMerchantSpecialLocationUpsert merchantShortId _city mbSpecialLocationId request = do
  existingSLWithGeom <- maybe (return Nothing) QSL.findByIdWithGeom mbSpecialLocationId
  let mbExistingSL = fst <$> existingSLWithGeom
      mbGeom = snd =<< existingSLWithGeom
  updatedSL <- mkSpecialLocation mbExistingSL mbGeom
  -- Overlap checks. The new pricing polygon comes as GeoJSON in 'pricingGeoJson' ('geom' is PostGIS
  -- hex); without one, the stored pricing polygon still applies.
  let ownPricingGeoJson = request.pricingGeoJson <|> (mbExistingSL >>= (.geomGeoJson) >>= parsesAsPolygon)
      storedQueueGeoJson = mbExistingSL >>= (.queueGeomGeoJson) >>= parsesAsPolygon
      parsesAsPolygon g = g <$ GGeom.parseGatePolygons g
  whenJust request.pricingGeoJson $ QSL.validatePricingGeomOutsideQueueBands mbSpecialLocationId updatedSL.locationName
  -- The queue check's exemption depends on the zone's own pricing polygon, so a kept queue polygon
  -- is re-checked whenever the pricing polygon changes.
  case (request.queueGeom, request.pricingGeoJson) of
    (Just newQueue, _) -> QSL.validateQueueGeomNoOverlap mbSpecialLocationId updatedSL.locationName ownPricingGeoJson newQueue
    (Nothing, Just _) -> whenJust storedQueueGeoJson $ QSL.validateQueueGeomNoOverlap mbSpecialLocationId updatedSL.locationName ownPricingGeoJson
    (Nothing, Nothing) -> pure ()
  void $
    runTransaction $
      if isJust mbExistingSL then QSLG.updateSpecialLocation updatedSL else QSLG.create updatedSL
  QSL.clearSpecialLocationListCache $ mapMaybe (fmap (.getId) . (.merchantOperatingCityId)) (updatedSL : maybeToList mbExistingSL)
  QSL.clearSpecialZoneInMemCache
  return Success
  where
    mkSpecialLocation :: Maybe SL.SpecialLocation -> Maybe Text -> Flow SL.SpecialLocation
    mkSpecialLocation mbExistingSpLoc mbGeometry = do
      let geom = request.geom <|> mbGeometry
          geomGeoJson = geom
      id <- maybe generateGUID (return . (.id)) mbExistingSpLoc
      now <- getCurrentTime
      (merchantOperatingCityId, merchantId) <- case request.city of
        Just opCity -> do
          merchantOperatingCity <-
            CQMOC.findByMerchantShortIdAndCity merchantShortId opCity
              >>= fromMaybeM (MerchantOperatingCityDoesNotExist $ "merchantShortId: " <> merchantShortId.getShortId <> ", opCity: " <> show opCity)
          let merchantOperatingCityId = cast @DMOC.MerchantOperatingCity @SL.MerchantOperatingCity merchantOperatingCity.id
              merchantId = cast @DM.Merchant @SL.Merchant merchantOperatingCity.merchantId
          pure (merchantOperatingCityId, merchantId)
        Nothing -> case (mbExistingSpLoc >>= (.merchantOperatingCityId), mbExistingSpLoc >>= (.merchantId)) of
          (Just merchantOperatingCityId, Just merchantId) -> pure (merchantOperatingCityId, merchantId)
          (Just merchantOperatingCityId, Nothing) -> do
            merchantOperatingCity <-
              CQMOC.findById (cast @SL.MerchantOperatingCity @DMOC.MerchantOperatingCity merchantOperatingCityId)
                >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantOperatingCityId-" <> merchantOperatingCityId.getId)
            let merchantId = cast @DM.Merchant @SL.Merchant merchantOperatingCity.merchantId
            pure (merchantOperatingCityId, merchantId)
          (Nothing, _) -> throwError (InvalidRequest "Valid city should be provided")
      locationName <-
        fromMaybeM (InvalidRequest "Location Name cannot be empty for a new special location") $
          request.locationName <|> (mbExistingSpLoc <&> (.locationName))
      category <- fromMaybeM (InvalidRequest "Category is a required field for a new special location") $ request.category <|> (mbExistingSpLoc <&> (.category))
      return $
        SL.SpecialLocation
          { gates = [],
            enabled = True,
            isOpenMarketEnabled = maybe True (.isOpenMarketEnabled) mbExistingSpLoc,
            createdAt = maybe now (.createdAt) mbExistingSpLoc,
            updatedAt = now,
            merchantOperatingCityId = Just merchantOperatingCityId,
            linkedLocationsIds = maybe [] (.linkedLocationsIds) mbExistingSpLoc,
            locationType = SL.Closed,
            merchantId = Just merchantId,
            priority = 0,
            isQueueEnabled = request.isQueueEnabled <|> (mbExistingSpLoc >>= (.isQueueEnabled)),
            parkingFeeExemptionEnabled = request.parkingFeeExemptionEnabled <|> (mbExistingSpLoc >>= (.parkingFeeExemptionEnabled)),
            enforceTollRoute = mbExistingSpLoc >>= (.enforceTollRoute),
            render = request.render <|> (mbExistingSpLoc >>= (.render)),
            fetchAllGateFareProduct = mbExistingSpLoc >>= (.fetchAllGateFareProduct),
            supportNumber = request.supportNumber,
            paymentModes = request.paymentModes <|> (mbExistingSpLoc >>= (.paymentModes)) <|> Just SL.defaultPaymentModes,
            fareSettlementType = request.fareSettlementType,
            boothSpecificFleet = mbExistingSpLoc >>= (.boothSpecificFleet),
            poolingMode = request.poolingMode <|> (mbExistingSpLoc >>= (.poolingMode)),
            queueGeomGeoJson = request.queueGeom <|> (mbExistingSpLoc >>= (.queueGeomGeoJson)),
            skipQueue = mbExistingSpLoc >>= (.skipQueue),
            isDriverSelectionEnabled = mbExistingSpLoc >>= (.isDriverSelectionEnabled),
            ..
          }

deleteMerchantSpecialLocationDelete :: ShortId DM.Merchant -> Context.City -> Id SL.SpecialLocation -> Flow APISuccess
deleteMerchantSpecialLocationDelete _merchantShortid _city specialLocationId = do
  specialLocation <- QSL.findById specialLocationId >>= fromMaybeM (InvalidRequest "Special Location with given id not found")
  void $ runTransaction $ QSL.deleteById specialLocationId
  QGI.deleteAll specialLocationId
  QSL.clearSpecialLocationListCache $ mapMaybe (fmap (.getId) . (.merchantOperatingCityId)) [specialLocation]
  QSL.clearSpecialZoneInMemCache
  pure Success

postMerchantSpecialLocationGatesUpsert :: ShortId DM.Merchant -> Context.City -> Id SL.SpecialLocation -> Common.UpsertSpecialLocationGateReqT -> Flow APISuccess
postMerchantSpecialLocationGatesUpsert _merchantShortId _city specialLocationId request = do
  specialLocation <- QSL.findById specialLocationId >>= fromMaybeM (InvalidRequest "Cound not find a special location with the provided id")
  existingGates <- QGI.findAllGatesBySpecialLocationId specialLocationId
  createOrUpdateGate specialLocation existingGates request
  QSL.clearSpecialLocationListCache $ mapMaybe (fmap (.getId) . (.merchantOperatingCityId)) [specialLocation]
  QSL.clearSpecialZoneInMemCache
  return Success
  where
    createOrUpdateGate :: SL.SpecialLocation -> [(D.GateInfo, Maybe Text)] -> Common.UpsertSpecialLocationGateReqT -> Flow ()
    createOrUpdateGate specialLocation existingGates req = do
      let existingGateWithGeom = find (\(gate, _mbGeom) -> normalizeName gate.name == normalizeName req.name) existingGates
          existingGate = fst <$> existingGateWithGeom
          mbGeom = snd =<< existingGateWithGeom
      updatedGate <- mkGate specialLocation req existingGate mbGeom
      if isNothing existingGate then QGI.create updatedGate else QGI.updateGate updatedGate

    mkGate :: SL.SpecialLocation -> Common.UpsertSpecialLocationGateReqT -> Maybe D.GateInfo -> Maybe Text -> Flow D.GateInfo
    mkGate specialLocation reqT mbGate mbGeom = do
      id <- cast <$> maybe generateGUID (return . (.id)) mbGate
      now <- getCurrentTime
      latitude <- fromMaybeM (InvalidRequest "Latitude cannot be empty for a new gate") $ reqT.latitude <|> (mbGate <&> (.point.lat))
      longitude <- fromMaybeM (InvalidRequest "Longitude cannot be empty for a new gate") $ reqT.longitude <|> (mbGate <&> (.point.lon))
      address <- fromMaybeM (InvalidRequest "Address cannot be empty for a new gate") $ reqT.address <|> (mbGate >>= (.address))
      let canQueueUpOnGate = fromMaybe False $ reqT.canQueueUpOnGate <|> (mbGate <&> (.canQueueUpOnGate))
          defaultDriverExtra = reqT.defaultDriverExtra <|> (mbGate >>= (.defaultDriverExtra))
          geomGeoJson = reqT.geom <|> mbGeom
          gateTags = reqT.gateTags <|> (mbGate >>= (.gateTags))
          walkDescription = reqT.walkDescription <|> (mbGate >>= (.walkDescription))
      return $
        D.GateInfo
          { name = reqT.name,
            address = Just address,
            createdAt = maybe now (.createdAt) mbGate,
            updatedAt = now,
            point = LatLong {lat = latitude, lon = longitude},
            gateType = D.Pickup,
            merchantId = specialLocation.merchantId,
            merchantOperatingCityId = specialLocation.merchantOperatingCityId,
            entryFeeAmount = mbGate >>= (.entryFeeAmount),
            feeItems = reqT.feeItems <|> (mbGate >>= (.feeItems)),
            minBalanceRequired = reqT.minBalanceRequired <|> (mbGate >>= (.minBalanceRequired)),
            minDriverThresholds = mbGate >>= (.minDriverThresholds),
            maxDriverThresholds = mbGate >>= (.maxDriverThresholds),
            demandThresholds = mbGate >>= (.demandThresholds),
            defaultMinDriverThreshold = mbGate >>= (.defaultMinDriverThreshold),
            defaultMaxDriverThreshold = mbGate >>= (.defaultMaxDriverThreshold),
            defaultDemandThreshold = mbGate >>= (.defaultDemandThreshold),
            notificationCooldownInSec = mbGate >>= (.notificationCooldownInSec),
            maxRideSkipsBeforeQueueRemoval = reqT.maxRideSkipsBeforeQueueRemoval <|> (mbGate >>= (.maxRideSkipsBeforeQueueRemoval)),
            pickupZoneArrivalTimeoutInSec = mbGate >>= (.pickupZoneArrivalTimeoutInSec),
            pickupRequestResponseTimeoutInSec = mbGate >>= (.pickupRequestResponseTimeoutInSec),
            notificationActiveTillInSec = mbGate >>= (.notificationActiveTillInSec),
            enableQueueFilter = mbGate >>= (.enableQueueFilter),
            entryFeeDisabledServiceTiers = mbGate >>= (.entryFeeDisabledServiceTiers),
            gateConfig = mbGate >>= (.gateConfig),
            navigationInstructions = mbGate >>= (.navigationInstructions),
            ..
          }

deleteMerchantSpecialLocationGatesDelete :: ShortId DM.Merchant -> Context.City -> Id SL.SpecialLocation -> Text -> Flow APISuccess
deleteMerchantSpecialLocationGatesDelete _merchantShortId _city specialLocationId gateName = do
  specialLocation <- QSL.findById specialLocationId >>= fromMaybeM (InvalidRequest "Cound not find a special location with the provided id")
  existingGates <- QGI.findAllGatesBySpecialLocationId specialLocationId
  let existingGate = fst <$> find (\(gate, _mbGeom) -> normalizeName gate.name == normalizeName gateName) existingGates
  case existingGate of
    Nothing -> throwError $ InvalidRequest "Could not find any gates with the specified name for the given specialLocationId"
    Just gate -> QGI.deleteById gate.id
  QSL.clearSpecialLocationListCache $ mapMaybe (fmap (.getId) . (.merchantOperatingCityId)) [specialLocation]
  QSL.clearSpecialZoneInMemCache
  return Success

normalizeName :: Text -> Text
normalizeName = T.strip . T.toLower

upsertMerchantAllowedDestinationStates :: Id DM.Merchant -> Context.IndianState -> [Context.IndianState] -> UTCTime -> Flow ()
upsertMerchantAllowedDestinationStates merchantId state allowedDestinationStates' now = do
  let allowedDestinationStates = DL.nub (state : allowedDestinationStates')
  QMerchantState.findByPrimaryKey merchantId state >>= \case
    Just merchantState -> QMerchantState.updateByPrimaryKey merchantState {DMerchantState.allowedDestinationStates = allowedDestinationStates}
    Nothing ->
      QMerchantState.create
        DMerchantState.MerchantState
          { merchantId = merchantId,
            state = state,
            allowedDestinationStates = allowedDestinationStates,
            createdAt = now,
            updatedAt = now
          }

syncMerchantStateMesh :: Id DM.Merchant -> Context.IndianState -> UTCTime -> Flow ()
syncMerchantStateMesh merchantId newState now =
  -- If the state already has a row it is already part of the mesh (and any manual override via the
  -- upsert API must be respected), so there is nothing to do and we skip the findAll entirely.
  QMerchantState.findByPrimaryKey merchantId newState >>= \case
    Just _ -> pure ()
    Nothing -> do
      existingRows <- QMerchantState.findAllByMerchantId merchantId
      let siblingStates = DL.nub $ map (.state) existingRows
      QMerchantState.create
        DMerchantState.MerchantState
          { merchantId = merchantId,
            state = newState,
            allowedDestinationStates = DL.nub (newState : siblingStates),
            createdAt = now,
            updatedAt = now
          }
      forM_ existingRows $ \row ->
        QMerchantState.updateByPrimaryKey row {DMerchantState.allowedDestinationStates = DL.nub (row.allowedDestinationStates <> [newState])}
      forM_ (newState : siblingStates) $ CQMerchantState.clearCache merchantId

postMerchantConfigOperatingCityCreate :: ShortId DM.Merchant -> Context.City -> Common.CreateMerchantOperatingCityReqT -> Flow Common.CreateMerchantOperatingCityRes
postMerchantConfigOperatingCityCreate merchantShortId city req = do
  logDebug $ "postMerchantConfigOperatingCityCreate: merchantShortId: " <> merchantShortId.getShortId <> ", city: " <> show city <> ", req: " <> show req
  when (req.city == Context.City "AnyCity") $ throwError $ InvalidRequest "This Operation is not Allowed For AnyCity"
  baseMerchant <- findMerchantByShortId merchantShortId
  logDebug $ "createOperatingCity: baseMerchant: " <> show baseMerchant
  baseMerchantCity <- case req.baseRequestCity of
    Just baseMerchantCity -> return baseMerchantCity
    Nothing -> return city
  baseRequestedCityMerchant <- case req.baseRequestMerchant of
    Just merchant -> findMerchantByShortId (ShortId merchant)
    Nothing -> return baseMerchant
  logDebug $ "createOperatingCity: baseRequestedCityMerchant: " <> show baseRequestedCityMerchant <> ", baseMerchantCity: " <> show baseMerchantCity
  let baseMerchantId = baseMerchant.id
  baseOperatingCityId <- (.id) <$> (QMOC.findByMerchantIdAndCity baseRequestedCityMerchant.id baseMerchantCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> baseRequestedCityMerchant.id.getId <> "-city-" <> show baseMerchantCity))
  logDebug $ "createOperatingCity: baseOperatingCityId: " <> baseOperatingCityId.getId
  now <- getCurrentTime

  let newMerchantId =
        case req.merchantData of
          Just merchantData -> Id merchantData.subscriberId
          Nothing -> baseMerchantId
  logDebug $ "createOperatingCity: newMerchantId: " <> newMerchantId.getId

  -- merchant
  (targetMerchant, mbNewMerchant) <-
    case req.merchantData of
      Just merchantData -> do
        existingMerchant <- QM.findById newMerchantId
        logDebug $ "createOperatingCity: existing Merchant for newMerchantId: " <> show existingMerchant
        case existingMerchant of
          Just merchant -> return (merchant, Nothing)
          Nothing -> do
            merchant <- QM.findById baseMerchantId >>= fromMaybeM (InvalidRequest "Base Merchant not found")
            logDebug $ "createOperatingCity: base Merchant: " <> show merchant
            let newMerchant = buildMerchant newMerchantId merchantData now merchant
            return (newMerchant, Just newMerchant)
      Nothing -> return (baseMerchant, Nothing)

  cityAlreadyCreated <- QMOC.findByMerchantIdAndCity newMerchantId req.city
  logDebug $ "createOperatingCity: cityAlreadyCreated: " <> show cityAlreadyCreated

  newMerchantOperatingCityId :: Id MerchantOperatingCity <-
    case cityAlreadyCreated of
      Just newCity -> return newCity.id
      Nothing -> generateGUID
  logDebug $ "createOperatingCity: newMerchantOperatingCityId: " <> newMerchantOperatingCityId.getId

  -- city
  baseOperatingCity <- QMOC.findById baseOperatingCityId >>= fromMaybeM (InvalidRequest "Base Operating City not found")
  logDebug $ "createOperatingCity: baseOperatingCity: " <> show baseOperatingCity
  let newMerchantShortId = targetMerchant.shortId
  mbNewOperatingCity <-
    case cityAlreadyCreated of
      Nothing -> do
        cityStdCode <- getCityStdCode req.city req.cityStdCode >>= fromMaybeM (InvalidRequest "City std code not found")
        logDebug $ "createOperatingCity: cityStdCode: " <> cityStdCode
        return $ Just $ buildMerchantOperatingCity newMerchantId baseOperatingCity newMerchantOperatingCityId newMerchantShortId cityStdCode
      _ -> return Nothing

  -- intelligent pool config
  mbInteglligentPoolConfig <- do
    existingIntelligentPoolConfig <- QDIPC.findByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing DriverIntelligentPoolConfig for new city: " <> show existingIntelligentPoolConfig
    case existingIntelligentPoolConfig of
      Nothing -> do
        intelligentPoolConfig <- QDIPC.findByMerchantOpCityId baseOperatingCityId >>= fromMaybeM (InvalidRequest "Intelligent Pool Config not found")
        logDebug $ "createOperatingCity: base DriverIntelligentPoolConfig: " <> show intelligentPoolConfig
        let newIntelligentPoolConfig = buildIntelligentPoolConfig newMerchantId newMerchantOperatingCityId now intelligentPoolConfig
        return $ Just newIntelligentPoolConfig
      _ -> return Nothing

  -- driver pool config
  mbDriverPoolConfigs <- do
    existingDriverPoolConfigs <- QDPC.findAllByMerchantOpCityId Nothing Nothing newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing DriverPoolConfigs for new city: " <> show existingDriverPoolConfigs
    case existingDriverPoolConfigs of
      [] -> do
        driverPoolConfigs <- QDPC.findAllByMerchantOpCityId Nothing Nothing baseOperatingCityId
        logDebug $ "createOperatingCity: base DriverPoolConfigs: " <> show driverPoolConfigs
        newDriverPoolConfigs <- mapM (buildPoolConfig newMerchantId newMerchantOperatingCityId now) driverPoolConfigs
        return $ Just newDriverPoolConfigs
      _ -> return Nothing

  -- fare products (skip if replicateFareProducts is explicitly False)
  let shouldReplicateFareProducts = fromMaybe True req.replicateFareProducts
  logDebug $ "createOperatingCity: shouldReplicateFareProducts: " <> show shouldReplicateFareProducts
  mbFareProducts <-
    if shouldReplicateFareProducts
      then do
        existingFareProducts <- SQF.findAllFareProductByMerchantOpCityIdAndArea newMerchantOperatingCityId SL.Default True
        logDebug $ "createOperatingCity: existing FareProducts for new city: " <> show existingFareProducts
        case existingFareProducts of
          [] -> do
            fareProducts <- SQF.findAllFareProductByMerchantOpCityIdAndArea baseOperatingCityId SL.Default True
            logDebug $ "createOperatingCity: base FareProducts: " <> show fareProducts
            newFareProducts <- mapM (buildFareProduct newMerchantId newMerchantOperatingCityId now) fareProducts
            return $ Just newFareProducts
          _ -> return Nothing
      else return Nothing

  -- vehicle service tier
  mbVehicleServiceTier <- do
    existingVehicleServiceTiers <- QVST.findAllByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing VehicleServiceTiers for new city: " <> show existingVehicleServiceTiers
    case existingVehicleServiceTiers of
      [] -> do
        vehicleServiceTiers <- QVST.findAllByMerchantOpCityId baseOperatingCityId
        logDebug $ "createOperatingCity: base VehicleServiceTiers: " <> show vehicleServiceTiers
        newVehicleServiceTiers <- mapM (buildVehicleServiceTier newMerchantId newMerchantOperatingCityId) vehicleServiceTiers
        return $ Just newVehicleServiceTiers
      _ -> return Nothing

  -- go home config
  mbGoHomeConfig <- do
    existingGoHomeConfig <- QGHC.findByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing GoHomeConfig for new city: " <> show existingGoHomeConfig
    case existingGoHomeConfig of
      Nothing -> do
        mbBaseGoHomeConfig <- QGHC.findByMerchantOpCityId baseOperatingCityId
        logDebug $ "createOperatingCity: base GoHomeConfig: " <> show mbBaseGoHomeConfig
        return $ buildGoHomeConfig newMerchantId newMerchantOperatingCityId now <$> mbBaseGoHomeConfig
      Just _ -> return Nothing

  -- leader board configs
  mbLeaderBoardConfig <- do
    existingLeaderBoardConfigs <- QLBC.findAllByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing LeaderBoardConfigs for new city: " <> show existingLeaderBoardConfigs
    case existingLeaderBoardConfigs of
      [] -> do
        leaderBoardConfigs <- QLBC.findAllByMerchantOpCityId baseOperatingCityId
        logDebug $ "createOperatingCity: base LeaderBoardConfigs: " <> show leaderBoardConfigs
        newLeaderBoardConfigs <- mapM (buildLeaderBoardConfig newMerchantId newMerchantOperatingCityId) leaderBoardConfigs
        return $ Just newLeaderBoardConfigs
      _ -> return Nothing

  -- merchant message
  mbMerchantMessages <- do
    existingMerchantMessages <- QMM.findAllByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing MerchantMessages for new city: " <> show existingMerchantMessages
    case existingMerchantMessages of
      [] -> do
        merchantMessages <- QMM.findAllByMerchantOpCityId baseOperatingCityId
        logDebug $ "createOperatingCity: base MerchantMessages: " <> show merchantMessages
        let newMerchantMessages = map (buildMerchantMessage newMerchantId newMerchantOperatingCityId now) merchantMessages
        return $ Just newMerchantMessages
      _ -> return Nothing

  -- merchant overlay
  mbMerchantOverlays <- do
    existingMerchantOverlays <- QMO.findAllByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing Overlays for new city: " <> show existingMerchantOverlays
    case existingMerchantOverlays of
      [] -> do
        merchantOverlays <- QMO.findAllByMerchantOpCityId baseOperatingCityId
        logDebug $ "createOperatingCity: base Overlays: " <> show merchantOverlays
        newMerchantOverlays <- mapM (buildMerchantOverlay newMerchantId newMerchantOperatingCityId) merchantOverlays
        return $ Just newMerchantOverlays
      _ -> return Nothing

  -- merchant payment method
  mbMerchantPaymentMethods <- do
    existingMerchantPaymentMethods <- QMPM.findAllByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing MerchantPaymentMethods for new city: " <> show (existingMerchantPaymentMethods <&> \mpm -> (mpm.id.getId, mpm.paymentType, mpm.paymentInstrument, mpm.collectedBy))
    case existingMerchantPaymentMethods of
      [] -> do
        merchantPaymentMethods <- QMPM.findAllByMerchantOpCityId baseOperatingCityId
        logDebug $ "createOperatingCity: base MerchantPaymentMethods: " <> show (merchantPaymentMethods <&> \mpm -> (mpm.id.getId, mpm.paymentType, mpm.paymentInstrument, mpm.collectedBy))
        newMerchantPaymentMethods <- mapM (buildMerchantPaymentMethod newMerchantId newMerchantOperatingCityId now) merchantPaymentMethods
        return $ Just newMerchantPaymentMethods
      _ -> return Nothing

  -- merchant service usage config
  mbMerchantServiceUsageConfig <- do
    existingMerchantServiceUsageConfig <- QMSUC.findByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing MerchantServiceUsageConfig for new city: " <> show existingMerchantServiceUsageConfig
    case existingMerchantServiceUsageConfig of
      Nothing -> do
        merchantServiceUsageConfig <- QMSUC.findByMerchantOpCityId baseOperatingCityId >>= fromMaybeM (InvalidRequest "Merchant Service Usage Config not found")
        logDebug $ "createOperatingCity: base MerchantServiceUsageConfig: " <> show merchantServiceUsageConfig
        let newMerchantServiceUsageConfig = buildMerchantServiceUsageConfig newMerchantId newMerchantOperatingCityId now merchantServiceUsageConfig
        return $ Just newMerchantServiceUsageConfig
      _ -> return Nothing

  -- merchant service config
  mbMerchantServiceConfigs <- do
    existingMerchantServiceConfigs <- QMSC.findAllMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing MerchantServiceConfigs for new city: " <> show existingMerchantServiceConfigs
    case existingMerchantServiceConfigs of
      [] -> do
        merchantServiceConfigs <- QMSC.findAllMerchantOpCityId baseOperatingCityId
        logDebug $ "createOperatingCity: base MerchantServiceConfigs: " <> show merchantServiceConfigs
        let newMerchantServiceConfigs = map (buildMerchantServiceConfig newMerchantId newMerchantOperatingCityId now) merchantServiceConfigs
        return $ Just newMerchantServiceConfigs
      _ -> return Nothing

  -- merchant push notification
  mbMerchantPushNotification <- do
    existingMerchantPushNotifications <- QMPN.findAllByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing MerchantPushNotifications for new city: " <> show existingMerchantPushNotifications
    case existingMerchantPushNotifications of
      [] -> do
        merchantPushNotification <- QMPN.findAllByMerchantOpCityId baseOperatingCityId
        logDebug $ "createOperatingCity: base MerchantPushNotifications: " <> show merchantPushNotification
        newMerchantPushNotifications <- mapM (buildMerchantPushNotification newMerchantId newMerchantOperatingCityId now) merchantPushNotification
        return $ Just newMerchantPushNotifications
      _ -> return Nothing

  -- onboarding document config
  mbDocumentVerificationConfigs <- do
    existingDocumentVerificationConfigs <- QDVC.findAllByMerchantOpCityId Nothing Nothing newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing DocumentVerificationConfigs for new city: " <> show existingDocumentVerificationConfigs
    case existingDocumentVerificationConfigs of
      [] -> do
        documentVerificationConfigs <- QDVC.findAllByMerchantOpCityId Nothing Nothing baseOperatingCityId
        logDebug $ "createOperatingCity: base DocumentVerificationConfigs: " <> show documentVerificationConfigs
        let newDocumentVerificationConfigs = map (buildNewDocumentVerificationConfig newMerchantId newMerchantOperatingCityId now) documentVerificationConfigs
        return $ Just newDocumentVerificationConfigs
      _ -> return Nothing

  -- payout config
  mbPayoutConfigs <- do
    existingPayoutConfigs <- QPC.findAllByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing PayoutConfigs for new city: " <> show existingPayoutConfigs
    case existingPayoutConfigs of
      [] -> do
        payoutConfigs <- QPC.findAllByMerchantOpCityId baseOperatingCityId
        logDebug $ "createOperatingCity: base PayoutConfigs: " <> show payoutConfigs
        let newPayoutConfigs = map (buildPayoutConfig newMerchantId newMerchantOperatingCityId now) payoutConfigs
        return $ Just newPayoutConfigs
      _ -> return Nothing

  -- transporter config
  mbTransporterConfig <- do
    existingTransporterConfig <- QTC.findByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing TransporterConfig for new city: " <> show existingTransporterConfig
    case existingTransporterConfig of
      Nothing -> do
        transporterConfig <- QTC.findByMerchantOpCityId baseOperatingCityId >>= fromMaybeM (InvalidRequest "Transporter Config not found")
        logDebug $ "createOperatingCity: base TransporterConfig: " <> show transporterConfig
        let newTransporterConfig = buildTransporterConfig newMerchantId newMerchantOperatingCityId now transporterConfig
        return $ Just newTransporterConfig
      Just _ -> return Nothing

  -- geometry
  mbGeometry <- do
    existingGeometry <- QGeo.findGeometryByStateAndCity req.city req.state
    logDebug $ "createOperatingCity: existing Geometry for state and city: " <> show existingGeometry
    case existingGeometry of
      Nothing -> Just <$> buildGeometry
      _ -> return Nothing

  -- call ride exophone
  mbExophone <- do
    existingCallRideExophones <- filter (\exophone -> exophone.exophoneType == DExophone.CALL_RIDE) <$> QExophone.findAllByMerchantOpCityId newMerchantOperatingCityId
    logDebug $ "createOperatingCity: existing CALL_RIDE Exophones for new city: " <> show existingCallRideExophones
    case existingCallRideExophones of
      [] -> do
        exophones <- filter (\exophone -> exophone.exophoneType == DExophone.CALL_RIDE) <$> QExophone.findAllByMerchantOpCityId baseOperatingCityId
        logDebug $ "createOperatingCity: base CALL_RIDE Exophones: " <> show exophones
        return $ Just exophones
      _ -> return Nothing

  -- issue config
  mbIssueConfig <- do
    existingIssueConfig <- QIssueConfig.findByMerchantOpCityId (cast newMerchantOperatingCityId)
    logDebug $ "createOperatingCity: existing IssueConfig for new city: " <> show existingIssueConfig
    case existingIssueConfig of
      Nothing -> do
        issueConfig <- QIssueConfig.findByMerchantOpCityId (cast baseOperatingCityId) >>= fromMaybeM (InvalidRequest "Issue Config not found")
        logDebug $ "createOperatingCity: base IssueConfig: " <> show issueConfig
        newIssueConfig <- buildIssueConfig newMerchantId newMerchantOperatingCityId now issueConfig
        return $ Just newIssueConfig
      _ -> return Nothing

  -- beckn config
  mbBecknConfig <-
    case req.merchantData of
      Just _ -> do
        existingBecknConfigs <- SQBC.findAllByMerchantId (Just newMerchantId)
        logDebug $ "createOperatingCity: existing BecknConfigs for new merchant: " <> show existingBecknConfigs
        case existingBecknConfigs of
          [] -> do
            becknConfig <- SQBC.findAllByMerchantId (Just baseMerchantId)
            logDebug $ "createOperatingCity: base BecknConfigs: " <> show becknConfig
            newBecknConfig <- mapM (buildBecknConfig newMerchantId now) becknConfig
            return $ Just newBecknConfig
          _ -> return Nothing
      Nothing -> return Nothing

  -- subscription config
  subscriptionConfigs <- do
    cfgs <- mapM (QSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName (Just (cast newMerchantOperatingCityId))) [Plan.YATRI_SUBSCRIPTION, Plan.YATRI_RENTAL]
    logDebug $ "createOperatingCity: existing SubscriptionConfigs for new city: " <> show cfgs
    subscriptionCfgs <- mapM (QSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName (Just (cast baseOperatingCityId))) $
      case cfgs of
        [Nothing, Nothing] -> [Plan.YATRI_SUBSCRIPTION, Plan.YATRI_RENTAL]
        [Nothing, _] -> [Plan.YATRI_SUBSCRIPTION]
        [_, Nothing] -> [Plan.YATRI_RENTAL]
        _ -> []
    logDebug $ "createOperatingCity: base SubscriptionConfigs: " <> show subscriptionCfgs
    return $ map (buildSubscriptionConfig newMerchantId newMerchantOperatingCityId now <$>) subscriptionCfgs

  nyRegistryBaseUrl <- asks (.nyRegistryUrl)

  let uniqueKeyId = targetMerchant.uniqueKeyId
      subscriberId = targetMerchant.subscriberId.getShortId
      subType = BecknSub.BPP
      domain = Context.MOBILITY
      baseLookupReq = SimpleLookupRequest {unique_key_id = baseMerchant.uniqueKeyId, subscriber_id = baseMerchant.subscriberId.getShortId, merchant_id = baseMerchant.id.getId, subscriber_type = subType, ..}
      lookupReq = SimpleLookupRequest {unique_key_id = uniqueKeyId, subscriber_id = subscriberId, merchant_id = targetMerchant.id.getId, subscriber_type = subType, ..}

  oldSubscriber <- Registry.registryLookup nyRegistryBaseUrl baseLookupReq baseMerchant.subscriberId.getShortId
  logDebug $ "createOperatingCity: registry lookup base subscriber: " <> show oldSubscriber
  targetSubscriber <-
    if targetMerchant.id == baseMerchant.id
      then return oldSubscriber
      else Registry.registryLookup nyRegistryBaseUrl lookupReq baseMerchant.subscriberId.getShortId
  logDebug $ "createOperatingCity: registry lookup target subscriber: " <> show targetSubscriber
  let createTargetSubscriber = isJust req.merchantData && isNothing targetSubscriber
  case oldSubscriber of
    Just sub -> do
      when createTargetSubscriber $ do
        let newSubscriberUrlText = T.replace baseMerchant.id.getId targetMerchant.id.getId (showBaseUrl sub.subscriber_url)
            ukId = targetMerchant.uniqueKeyId
            subId = T.replace baseMerchant.id.getId targetMerchant.id.getId sub.subscriber_id
            subscriberType = BecknSub.BPP
            subDomain = Context.MOBILITY
            newCities = req.city
            country = req.country
            signingPublicKey = sub.signing_public_key
            createdAt = now
        newSubscriberUrl <- parseBaseUrl newSubscriberUrlText
        void $ RegistryIF.createSubscriber nyRegistryBaseUrl (RegistryT.createNewSubscriberReq ukId subId newSubscriberUrl subscriberType subDomain newCities country signingPublicKey createdAt)
    Nothing -> do
      logInfo $ "No existing subscriber found for " <> baseMerchant.subscriberId.getShortId <> " skipping subscriber creation"
  mbAddCityReq <-
    if createTargetSubscriber
      then return Nothing
      else do
        case targetSubscriber of
          Nothing -> do
            logError $ "No entry found for subscriberId: " <> subscriberId <> ", uniqueKeyId: " <> uniqueKeyId <> " in NY registry"
            return Nothing
          Just sub | req.city `elem` sub.city -> return Nothing
          Just _ -> do
            cityStdCode <- getCityStdCode req.city req.cityStdCode >>= fromMaybeM (InvalidRequest "City std code not found")
            Just <$> RegistryT.buildAddCityNyReq (Context.City cityStdCode :| []) uniqueKeyId subscriberId subType domain

  whenJust mbNewOperatingCity $ \newOperatingCity ->
    whenJust newOperatingCity.stdCode $ \stdCode -> do
      let (Context.City cityText) = newOperatingCity.city
      mbMappingError <- City.validateAndAppendCityStdCodeMapping cityText stdCode
      whenJust mbMappingError $ \mappingError -> throwError $ InvalidRequest mappingError

  finally
    ( do
        whenJust mbGeometry $ \geometry -> do
          logDebug $ "createOperatingCity: inserting Geometry: " <> show geometry
          QGeo.create geometry
        whenJust mbNewMerchant $ \newMerchant -> do
          logDebug $ "createOperatingCity: inserting Merchant: " <> show newMerchant
          QM.create newMerchant
        whenJust mbNewOperatingCity $ \newOperatingCity -> do
          logDebug $ "createOperatingCity: inserting MerchantOperatingCity: " <> show newOperatingCity
          CQMOC.create newOperatingCity
        whenJust mbInteglligentPoolConfig $ \newIntelligentPoolConfig -> do
          logDebug $ "createOperatingCity: inserting DriverIntelligentPoolConfig: " <> show newIntelligentPoolConfig
          CQDIPC.create newIntelligentPoolConfig
        whenJust mbDriverPoolConfigs $ \newDriverPoolConfigs ->
          forM_ newDriverPoolConfigs $ \newDriverPoolConfig -> do
            logDebug $ "createOperatingCity: inserting DriverPoolConfig: " <> show newDriverPoolConfig
            CQDPC.create newDriverPoolConfig
        whenJust mbFareProducts $ \newFareProductPairs ->
          forM_ newFareProductPairs $ \(mbClonedPolicy, fareProduct) -> do
            whenJust mbClonedPolicy $ \cloned -> do
              logDebug $ "createOperatingCity: inserting FarePolicy: " <> show cloned
              CQFP.create cloned
              createConditionalCharges cloned.id cloned.conditionalCharges
              case cloned.farePolicyDetails of
                FarePolicy.AmbulanceDetails details ->
                  forM_ (NE.toList details.slabs) $ \slab -> do
                    logDebug $ "createOperatingCity: inserting FarePolicyAmbulanceDetailsSlab: " <> show (cloned.id, slab)
                    QueriesFPAD.create (cloned.id, slab)
                _ -> pure ()
            logDebug $ "createOperatingCity: inserting FareProduct: " <> show fareProduct
            CQFProduct.create fareProduct
        whenJust mbVehicleServiceTier $ \newVehicleServiceTiers -> do
          logDebug $ "createOperatingCity: inserting VehicleServiceTiers: " <> show newVehicleServiceTiers
          CQVST.createMany newVehicleServiceTiers
        whenJust mbGoHomeConfig $ \newGoHomeConfig -> do
          logDebug $ "createOperatingCity: inserting GoHomeConfig: " <> show newGoHomeConfig
          CGHC.create newGoHomeConfig
        whenJust mbLeaderBoardConfig $ \newLeaderBoardConfigs ->
          forM_ newLeaderBoardConfigs $ \newLeaderBoardConfig -> do
            logDebug $ "createOperatingCity: inserting LeaderBoardConfig: " <> show newLeaderBoardConfig
            CQLBC.create newLeaderBoardConfig
        whenJust mbMerchantMessages $ \newMerchantMessages ->
          forM_ newMerchantMessages $ \newMerchantMessage -> do
            logDebug $ "createOperatingCity: inserting MerchantMessage: " <> show newMerchantMessage
            CQMM.create newMerchantMessage
        whenJust mbMerchantOverlays $ \newMerchantOverlays ->
          forM_ newMerchantOverlays $ \newMerchantOverlay -> do
            logDebug $ "createOperatingCity: inserting Overlay: " <> show newMerchantOverlay
            CQMO.create newMerchantOverlay
        whenJust mbMerchantPaymentMethods $ \newMerchantPaymentMethods ->
          forM_ newMerchantPaymentMethods $ \newMerchantPaymentMethod -> do
            logDebug $ "createOperatingCity: inserting MerchantPaymentMethod: " <> show (newMerchantPaymentMethod.id.getId, newMerchantPaymentMethod.paymentType, newMerchantPaymentMethod.paymentInstrument, newMerchantPaymentMethod.collectedBy)
            CQMPM.create newMerchantPaymentMethod
        whenJust mbMerchantServiceUsageConfig $ \newMerchantServiceUsageConfig -> do
          logDebug $ "createOperatingCity: inserting MerchantServiceUsageConfig: " <> show newMerchantServiceUsageConfig
          CQMSUC.create newMerchantServiceUsageConfig
        whenJust mbMerchantServiceConfigs $ \newMerchantServiceConfigs ->
          forM_ newMerchantServiceConfigs $ \newMerchantServiceConfig -> do
            logDebug $ "createOperatingCity: inserting MerchantServiceConfig: " <> show newMerchantServiceConfig
            CQMSC.create newMerchantServiceConfig
        whenJust mbMerchantPushNotification $ \newMerchantPushNotifications ->
          forM_ newMerchantPushNotifications $ \newMerchantPushNotification -> do
            logDebug $ "createOperatingCity: inserting MerchantPushNotification: " <> show newMerchantPushNotification
            CQMPN.create newMerchantPushNotification
        whenJust mbDocumentVerificationConfigs $ \newDocumentVerificationConfigs ->
          forM_ newDocumentVerificationConfigs $ \newDocumentVerificationConfig -> do
            logDebug $ "createOperatingCity: inserting DocumentVerificationConfig: " <> show newDocumentVerificationConfig
            CQDVC.create newDocumentVerificationConfig
        whenJust mbPayoutConfigs $ \newPayoutConfigs ->
          forM_ newPayoutConfigs $ \newPayoutConfig -> do
            logDebug $ "createOperatingCity: inserting PayoutConfig: " <> show newPayoutConfig
            CPC.create newPayoutConfig
        whenJust mbTransporterConfig $ \newTransporterConfig -> do
          logDebug $ "createOperatingCity: inserting TransporterConfig: " <> show newTransporterConfig
          CQTC.create newTransporterConfig
        whenJust mbBecknConfig $ \becknConfig ->
          forM_ becknConfig $ \becknConfig' -> do
            logDebug $ "createOperatingCity: inserting BecknConfig: " <> show becknConfig'
            SQBC.create becknConfig'
        forM_ subscriptionConfigs $ \mbSubscriptionConfig ->
          whenJust mbSubscriptionConfig $ \subscriptionConfig -> do
            logDebug $ "createOperatingCity: inserting SubscriptionConfig: " <> show subscriptionConfig
            QSC.create subscriptionConfig

        whenJust mbExophone $ \exophones ->
          whenJust (find (\exophone -> exophone.exophoneType == DExophone.CALL_RIDE) exophones) $ \exophone -> do
            exophone' <- buildNewExophone newMerchantId newMerchantOperatingCityId now exophone
            logDebug $ "createOperatingCity: inserting Exophone: " <> show exophone'
            CQExophone.create exophone'
        whenJust mbIssueConfig $ \newIssueConfig -> do
          logDebug $ "createOperatingCity: inserting IssueConfig: " <> show newIssueConfig
          CQIssueConfig.create newIssueConfig

        when (req.enableForMerchant) $ do
          let origin = targetMerchant.geofencingConfig.origin
              destination = targetMerchant.geofencingConfig.destination
              newOrigin = updateGeoRestriction origin
              newDestination = updateGeoRestriction destination

          when (checkGeofencingConfig origin && checkGeofencingConfig destination) $ do
            CQM.updateGeofencingConfig newMerchantId newOrigin newDestination
            CQM.clearCache targetMerchant

        logDebug $ "createOperatingCity: syncing MerchantState mesh for state " <> show req.state
        syncMerchantStateMesh newMerchantId req.state now

        whenJust mbAddCityReq $ \addCityReq ->
          void $ RegistryIF.updateSubscriber addCityReq
    )
    ( do
        CQDIPC.clearCache newMerchantOperatingCityId
        CQDPC.clearCache newMerchantOperatingCityId
        CQFProduct.clearCacheById newMerchantOperatingCityId
        CQVST.clearCache newMerchantOperatingCityId
        CQLBC.clearCache newMerchantOperatingCityId
        CQMM.clearCacheById newMerchantOperatingCityId
        CQMO.clearCache newMerchantOperatingCityId
        CQMPM.clearCache newMerchantOperatingCityId
        CQMSUC.clearCache newMerchantOperatingCityId
        invalidateConfigInMem LYT.MerchantServiceUsageConfigDriver
        CQMSC.clearCacheById newMerchantOperatingCityId
        CQMPN.clearCacheById newMerchantOperatingCityId
        CQDVC.clearCache newMerchantOperatingCityId
        CPC.clearCacheById newMerchantOperatingCityId
        CQTC.clearCache newMerchantOperatingCityId
        invalidateConfigInMem LYT.TransporterConfig
        CQIssueConfig.clearIssueConfigCache (cast newMerchantOperatingCityId) ICommon.DRIVER
        exoPhone <- filter (\exophone -> exophone.exophoneType == DExophone.CALL_RIDE) <$> QExophone.findAllByMerchantOpCityId newMerchantOperatingCityId
        logDebug $ "createOperatingCity: CALL_RIDE Exophones for new city on cache clear: " <> show exoPhone
        CQExophone.clearCache newMerchantOperatingCityId exoPhone
        whenJust mbAddCityReq $ \_ -> Hedis.del $ cacheRegistryKey <> lookupRequestToRedisKey lookupReq
    )

  SDA.notifyDashboardConfigChange
    SDA.dashboardAudiences
    newMerchantOperatingCityId.getId
    DAlertData.OperatingCityCreated
    [ ("merchantName", baseRequestedCityMerchant.name),
      ("cityName", show req.city),
      ("baseCityName", show baseMerchantCity)
    ]
    (Id "system")
    baseRequestedCityMerchant.id
    baseOperatingCityId

  pure $
    Common.CreateMerchantOperatingCityRes
      { cityId = newMerchantOperatingCityId.getId,
        merchantId = newMerchantId.getId,
        subscriberId = targetMerchant.subscriberId.getShortId,
        uniqueKeyId = targetMerchant.uniqueKeyId
      }
  where
    getCityStdCode newCity mbCityStdCode = do
      mbMerchantOperatingCity <- CQMOC.findByCity newCity
      case (mbMerchantOperatingCity >>= (.stdCode), mbCityStdCode) of
        (_, Just cityStdCode) -> return $ Just cityStdCode
        (Just merchantOpCityStdCode, _) -> return $ Just merchantOpCityStdCode
        (_, _) -> return Nothing

    updateGeoRestriction = \case
      Unrestricted -> Unrestricted
      Regions regions -> Regions $ regions <> [show req.city]

    checkGeofencingConfig = \case
      Regions regions -> notElem (show req.city) regions
      Unrestricted -> True

    buildGeometry = do
      id <- generateGUID
      pure
        DGEO.Geometry
          { id,
            region = show req.city,
            state = req.state,
            city = req.city,
            geom = Just req.geomGeoJson
          }

    buildMerchant merchantId merchantData currentTime DM.Merchant {city = _city, ..} =
      DM.Merchant
        { id = merchantId,
          subscriberId = ShortId $ T.replace id.getId merchantId.getId subscriberId.getShortId,
          shortId = ShortId merchantData.shortId,
          name = merchantData.name,
          city = req.city,
          state = req.state,
          country = req.country,
          geofencingConfig =
            GeofencingConfig
              { origin = Regions [show req.city],
                destination = Regions [show req.city]
              },
          uniqueKeyId = merchantData.uniqueKeyId,
          gatewayAndRegistryPriorityList = maybe gatewayAndRegistryPriorityList (map castNetworkEnums) req.gatewayAndRegistryPriorityList,
          createdAt = currentTime,
          updatedAt = currentTime,
          ..
        }

    buildMerchantOperatingCity merchantId baseCity newCityId newMerchantShortId cityStdCode = do
      DMOC.MerchantOperatingCity
        { id = newCityId,
          merchantId,
          merchantShortId = newMerchantShortId,
          location = Maps.LatLong req.lat req.long,
          city = req.city,
          state = req.state,
          country = req.country,
          countryDialCode = req.countryDialCode <|> baseCity.countryDialCode,
          supportNumber = req.supportNumber <|> baseCity.supportNumber,
          supportEmails = req.supportEmails <|> baseCity.supportEmails,
          stdCode = Just cityStdCode,
          language = fromMaybe baseCity.language req.primaryLanguage,
          currency = fromMaybe baseCity.currency req.currency,
          distanceUnit = fromMaybe baseCity.distanceUnit req.distanceUnit,
          cloudType = Nothing,
          cloudBaseUrl = Nothing,
          gstin = req.gstin <|> baseCity.gstin,
          address = Nothing
        }

    buildIntelligentPoolConfig mId newCityId currentTime DDIPC.DriverIntelligentPoolConfig {..} =
      DDIPC.DriverIntelligentPoolConfig
        { merchantOperatingCityId = newCityId,
          merchantId = mId,
          createdAt = currentTime,
          updatedAt = currentTime,
          ..
        }

    buildPoolConfig mId newCityId currentTime DDPC.DriverPoolConfig {..} = do
      newId <- generateGUID
      return $
        DDPC.DriverPoolConfig
          { id = newId,
            merchantId = mId,
            merchantOperatingCityId = newCityId,
            createdAt = currentTime,
            updatedAt = currentTime,
            ..
          }

    buildNewExophone mId newCityId currentTime DExophone.Exophone {..} = do
      newId <- generateGUID
      return $
        DExophone.Exophone
          { id = newId,
            merchantId = mId,
            merchantOperatingCityId = newCityId,
            primaryPhone = req.exophone,
            backupPhone = req.exophone,
            callService = req.callService,
            isPrimaryDown = False,
            createdAt = currentTime,
            updatedAt = currentTime,
            ..
          }

    -- Clone the source FarePolicy so the new FareProduct owns its own row.
    -- Reusing the base city's farePolicyId breaks the CSV upsert flow, which
    -- decides orphaning from a per-city snapshot and can delete a policy still
    -- referenced by the base city.  Returns the cloned policy (to be created
    -- alongside the product) or Nothing if the source policy is missing.
    buildFareProduct mId newCityId currentTime DFareProduct.FareProduct {..} = do
      newId <- generateGUID
      mbSourcePolicy <- CQFP.findFarePolicyFromDB farePolicyId
      (mbClonedPolicy, newFarePolicyId) <- case mbSourcePolicy of
        Nothing -> do
          logError $ "buildFareProduct: source FarePolicy " <> farePolicyId.getId <> " not found; new FareProduct will reference the original id"
          return (Nothing, farePolicyId)
        Just sourcePolicy -> do
          newFpId <- generateGUID
          let cloned =
                (sourcePolicy :: FarePolicy.FarePolicy)
                  { DFarePolicy.id = newFpId,
                    DFarePolicy.merchantId = Just mId,
                    DFarePolicy.merchantOperatingCityId = Just newCityId,
                    DFarePolicy.createdAt = currentTime,
                    DFarePolicy.updatedAt = currentTime
                  }
          return (Just cloned, newFpId)
      return
        ( mbClonedPolicy,
          DFareProduct.FareProduct
            { id = newId,
              merchantId = mId,
              merchantOperatingCityId = newCityId,
              farePolicyId = newFarePolicyId,
              ..
            }
        )

    buildVehicleServiceTier mId newCityId DVST.VehicleServiceTier {..} = do
      newId <- generateGUID
      return $
        DVST.VehicleServiceTier
          { id = newId,
            merchantId = mId,
            merchantOperatingCityId = newCityId,
            ..
          }

    buildGoHomeConfig mId newCityId currentTime DGoHomeConfig.GoHomeConfig {..} =
      DGoHomeConfig.GoHomeConfig
        { merchantOperatingCityId = newCityId,
          merchantId = mId,
          enableGoHome = False,
          createdAt = currentTime,
          updatedAt = currentTime,
          ..
        }

    buildLeaderBoardConfig mId newCityId DLC.LeaderBoardConfigs {..} = do
      newId <- generateGUID
      return $
        DLC.LeaderBoardConfigs
          { id = newId,
            merchantId = mId,
            merchantOperatingCityId = newCityId,
            ..
          }

    buildMerchantMessage mId newCityId currentTime DMM.MerchantMessage {..} =
      DMM.MerchantMessage
        { merchantOperatingCityId = newCityId,
          merchantId = mId,
          createdAt = currentTime,
          updatedAt = currentTime,
          ..
        }

    buildMerchantOverlay mId newCityId DMO.Overlay {..} = do
      newId <- generateGUID
      return $
        DMO.Overlay
          { id = newId,
            merchantId = mId,
            merchantOperatingCityId = newCityId,
            ..
          }

    buildMerchantPaymentMethod mId newCityId currentTime DMPM.MerchantPaymentMethod {..} = do
      newId <- generateGUID
      return $
        DMPM.MerchantPaymentMethod
          { id = newId,
            merchantId = mId,
            merchantOperatingCityId = newCityId,
            createdAt = currentTime,
            updatedAt = currentTime,
            ..
          }

    buildMerchantServiceUsageConfig mId newCityId currentTime DMSUC.MerchantServiceUsageConfig {..} =
      DMSUC.MerchantServiceUsageConfig
        { merchantOperatingCityId = newCityId,
          merchantId = mId,
          createdAt = currentTime,
          updatedAt = currentTime,
          ..
        }

    buildMerchantServiceConfig mId newCityId currentTime DMSC.MerchantServiceConfig {..} =
      DMSC.MerchantServiceConfig
        { merchantOperatingCityId = Just newCityId,
          merchantId = mId,
          createdAt = currentTime,
          updatedAt = currentTime,
          ..
        }

    buildMerchantPushNotification mId newCityId currentTime DMPN.MerchantPushNotification {..} = do
      newId <- generateGUID
      return $
        DMPN.MerchantPushNotification
          { merchantOperatingCityId = newCityId,
            merchantId = mId,
            createdAt = currentTime,
            updatedAt = currentTime,
            id = newId,
            ..
          }

    buildNewDocumentVerificationConfig mId newCityId currentTime DVC.DocumentVerificationConfig {..} =
      DVC.DocumentVerificationConfig
        { merchantOperatingCityId = newCityId,
          merchantId = mId,
          rcNumberPrefixList = fromMaybe rcNumberPrefixList req.rcNumberPrefixList,
          createdAt = currentTime,
          updatedAt = currentTime,
          ..
        }

    buildPayoutConfig mId newCityId currentTime DPC.PayoutConfig {..} = do
      DPC.PayoutConfig
        { merchantOperatingCityId = newCityId,
          isPayoutEnabled = False,
          merchantId = mId,
          createdAt = currentTime,
          updatedAt = currentTime,
          ..
        }

    buildTransporterConfig mId newCityId currentTime DTC.TransporterConfig {..} =
      DTC.TransporterConfig
        { merchantOperatingCityId = newCityId,
          merchantId = mId,
          createdAt = currentTime,
          updatedAt = currentTime,
          ..
        }

    buildIssueConfig mId newCityId currentTime DIConfig.IssueConfig {..} = do
      newId <- generateGUID
      return $
        DIConfig.IssueConfig
          { id = newId,
            merchantId = cast mId,
            merchantOperatingCityId = cast newCityId,
            createdAt = currentTime,
            updatedAt = currentTime,
            ..
          }

    buildBecknConfig newMerchantId currentTime DBC.BecknConfig {..} = do
      newId <- generateGUID
      let newSubscriberUrlText = maybe (showBaseUrl subscriberUrl) (\mId -> T.replace mId.getId newMerchantId.getId (showBaseUrl subscriberUrl)) merchantId
      newSubscriberUrl <- parseBaseUrl newSubscriberUrlText
      return
        DBC.BecknConfig
          { id = newId,
            merchantId = Just newMerchantId,
            merchantOperatingCityId = Nothing,
            subscriberId = maybe subscriberId (\mId -> T.replace mId.getId newMerchantId.getId subscriberId) merchantId,
            subscriberUrl = newSubscriberUrl,
            uniqueKeyId = fromMaybe uniqueKeyId (req.merchantData <&> (.uniqueKeyId)),
            createdAt = currentTime,
            updatedAt = currentTime,
            ..
          }
    buildSubscriptionConfig newMerchantId newCityId currentTime DSC.SubscriptionConfig {..} =
      DSC.SubscriptionConfig
        { merchantId = Just newMerchantId,
          merchantOperatingCityId = Just newCityId,
          createdAt = currentTime,
          updatedAt = currentTime,
          ..
        }

mapToBool :: Text -> Bool
mapToBool = \case
  "yes" -> True
  "no" -> False
  "true" -> True
  "false" -> False
  _ -> False

replaceEmpty :: Text -> Maybe Text
replaceEmpty = \case
  "" -> Nothing
  "no constraint" -> Nothing
  "no_constraint" -> Nothing
  x -> Just x

data VehicleVariantMappingCSVRow = VehicleVariantMappingCSVRow
  { vehicleClass :: Text,
    vehicleCapacity :: Text,
    vehicleVariant :: Text,
    manufacturer :: Text,
    manufacturerModel :: Text,
    reviewRequired :: Text,
    vehicleModel :: Text,
    priority :: Text
  }

instance FromNamedRecord VehicleVariantMappingCSVRow where
  parseNamedRecord r =
    VehicleVariantMappingCSVRow
      <$> r .: "vehicle_class"
      <*> r .: "vehicle_capacity"
      <*> r .: "vehicle_variant"
      <*> r .: "manufacturer"
      <*> r .: "manufacturer_model"
      <*> r .: "review_required"
      <*> r .: "vehicle_model"
      <*> r .: "priority"

postMerchantUpdateOnboardingVehicleVariantMapping :: ShortId DM.Merchant -> Context.City -> Common.UpdateOnboardingVehicleVariantMappingReq -> Flow APISuccess
postMerchantUpdateOnboardingVehicleVariantMapping merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  logTagInfo "Updating onboarding vehicle variant mapping for merchant: " (show merchant.id <> " and city: " <> show opCity)
  fetchedCategory <- validateCategory req.vehicleCategory
  configs <- readCsv req.file
  logTagInfo "Read file: " (show configs)
  CQDVC.updateSupportedVehicleClassesJSON merchantOpCity.id (DVC.RCValidClasses configs) fetchedCategory
  logTagInfo "Read file Done" ""
  CQDVC.clearCache merchantOpCity.id
  return Success
  where
    readCsv csvFile = do
      csvData <- L.runIO $ BS.readFile csvFile
      case (decodeByName $ LBS.fromStrict csvData :: Either String (Header, V.Vector VehicleVariantMappingCSVRow)) of
        Left err -> throwError (InvalidRequest $ show err)
        Right (_, v) -> V.imapM makeConfig v >>= (pure . V.toList)

    makeConfig :: Int -> VehicleVariantMappingCSVRow -> Flow DVC.VehicleClassVariantMap
    makeConfig idx row = do
      let cleanFieldToLower = replaceEmpty . T.toLower . T.strip
      vehicleVariant <- readMaybe (T.unpack row.vehicleVariant) & fromMaybeM (InvalidRequest $ "Invalid vehicle variant: " <> show row.vehicleVariant <> " at row: " <> show idx)
      vehicleClass <- cleanFieldToLower row.vehicleClass & fromMaybeM (InvalidRequest $ "Vehicle class cannot be empty or without constraint: " <> show row.vehicleClass <> " at row: " <> show idx)
      vehicleModel <- replaceEmpty (T.strip row.vehicleModel) & fromMaybeM (InvalidRequest $ "Vehicle Model cannot be empty or without constraint: " <> show row.vehicleModel <> " at row: " <> show idx)
      return $
        DVC.VehicleClassVariantMap
          { vehicleClass,
            vehicleCapacity = cleanFieldToLower row.vehicleCapacity >>= readMaybe . T.unpack,
            vehicleVariant,
            manufacturer = cleanFieldToLower row.manufacturer,
            manufacturerModel = cleanFieldToLower row.manufacturerModel,
            reviewRequired = cleanFieldToLower row.reviewRequired <&> (mapToBool . T.toLower),
            vehicleModel = Just vehicleModel,
            priority = cleanFieldToLower row.priority >>= readMaybe . T.unpack,
            bodyType = Nothing
          }

    validateCategory :: Text -> Flow Enums.VehicleCategory
    validateCategory fetchedCategory =
      case parseCategory fetchedCategory of
        Just validCat -> pure validCat
        Nothing -> throwError (InvalidRequest "Category not found: ")

    parseCategory :: T.Text -> Maybe Enums.VehicleCategory
    parseCategory t = case T.toUpper (T.strip t) of
      "CAR" -> Just Enums.CAR
      "MOTORCYCLE" -> Just Enums.MOTORCYCLE
      "TRAIN" -> Just Enums.TRAIN
      "BUS" -> Just Enums.BUS
      "FLIGHT" -> Just Enums.FLIGHT
      "AUTO_CATEGORY" -> Just Enums.AUTO_CATEGORY
      "AMBULANCE" -> Just Enums.AMBULANCE
      "TRUCK" -> Just Enums.TRUCK
      "BOAT" -> Just Enums.BOAT
      _ -> Nothing

-- | Invalidate every cached read of a city's SubscriptionConfig: the per-service entry plus both
-- UI-enabled listings, which are cached under their own keys and would otherwise keep serving the
-- pre-update value to the driver app for the full config TTL.
clearSubscriptionConfigCacheForCity :: Id DMOC.MerchantOperatingCity -> Plan.ServiceNames -> Flow ()
clearSubscriptionConfigCacheForCity merchantOpCityId serviceName = do
  CQSC.clearCacheByServiceName merchantOpCityId serviceName
  CQSC.clearCacheByUIEnabled merchantOpCityId True
  CQSC.clearCacheByUIEnabled merchantOpCityId False

postMerchantConfigClearCacheSubscription :: ShortId DM.Merchant -> Context.City -> Common.ClearCacheSubscriptionReq -> Flow APISuccess
postMerchantConfigClearCacheSubscription merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  case req.tableName of
    Just Common.PLAN -> clearPlanCache merchantOpCity
    Just Common.SUBSCRIPTION_CONFIG -> clearSubscriptionConfigCache merchantOpCity req.serviceName
    Just Common.PLAN_TRANSLATION -> clearPlanTranslation
    Just Common.VENDOR_SPLIT_DETAILS -> clearVendorSplitCache merchantOpCity
    Nothing -> clearPlanCache merchantOpCity
  where
    clearPlanCache merchantOpCity = do
      plans <- QPlan.fetchAllPlanByMerchantOperatingCityMbServiceName merchantOpCity.id (castServiceName <$> req.serviceName)
      let plansToClearCache = filter (filterCriteriaPlan req.serviceName (Id <$> req.planId)) plans
      forM_ plansToClearCache CQPlan.clearPlanCacheForPlan
      Hedis.del SPayment.makeOfferListCacheVersionKey
      return Success
    clearSubscriptionConfigCache merchantOpCity mbServiceName = do
      let serviceName = maybe Plan.YATRI_SUBSCRIPTION castServiceName mbServiceName
      clearSubscriptionConfigCacheForCity merchantOpCity.id serviceName
      return Success
    clearPlanTranslation = do
      pts <- SQPT.findAllByPlanId . Id =<< (pure req.planId >>= fromMaybeM (InvalidRequest $ "plan id not provided"))
      let keysToClear = map (\pt -> SCQPT.makePlanIdAndLanguageKey pt.planId pt.language) pts
      -- PlanTranslation is read via withCrossAppRedis (see CachedQueries.PlanTranslation),
      Hedis.withCrossAppRedis $ forM_ keysToClear $ \key -> Hedis.del key
      return Success
    clearVendorSplitCache merchantOpCity = do
      planIds <- case req.planId of
        Just planId -> pure [Id planId]
        Nothing -> map (\p -> p.id) <$> QPlan.fetchAllPlanByMerchantOperatingCityMbServiceName merchantOpCity.id (castServiceName <$> req.serviceName)
      forM_ planIds $ \planId -> do
        rows <- QVSD.findAllByCityAndPlan merchantOpCity.id (Just $ getId planId)
        let keysToClear =
              CQVSD.makeCityAndPlanKey merchantOpCity.id planId :
              map CQVSD.makeRowAreaKey rows
        forM_ keysToClear $ \key -> Hedis.del key

      planlessRows <- QVSD.findAllByCityAndPlan merchantOpCity.id Nothing
      forM_ (map CQVSD.makeRowAreaKey planlessRows) $ \key -> Hedis.del key
      return Success
    filterCriteriaPlan mbServiceName mbPlanId =
      case (mbServiceName, mbPlanId) of
        (Just serviceName, Just planId) -> \plan -> plan.serviceName == castServiceName serviceName && plan.id == planId
        (Just serviceName, Nothing) -> \plan -> plan.serviceName == castServiceName serviceName
        (Nothing, Just planId) -> \plan -> plan.id == planId
        (Nothing, Nothing) -> \_ -> True
    castServiceName = \case
      Common.YATRI_RENTAL -> Plan.YATRI_RENTAL
      Common.YATRI_SUBSCRIPTION -> Plan.YATRI_SUBSCRIPTION
      Common.PREPAID_SUBSCRIPTION -> Plan.PREPAID_SUBSCRIPTION
      Common.DASHCAM_RENTAL_CAUTIO -> Plan.DASHCAM_RENTAL Plan.CAUTIO

postMerchantConfigUpsertPlanAndConfigSubscription :: ShortId DM.Merchant -> Context.City -> Common.UpsertPlanAndConfigReq -> Flow Common.UpsertPlanAndConfigResp
postMerchantConfigUpsertPlanAndConfigSubscription merchantShortId city req = do
  merchantOperatingCity <-
    CQMOC.findByMerchantShortIdAndCity merchantShortId city
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show city)
  case req.action of
    Common.UPDATE_CONFIG -> applyOperation Common.UPDATE_CONFIG merchantOperatingCity req
    Common.CREATE_CONFIG -> applyOperation Common.CREATE_CONFIG merchantOperatingCity req
  where
    applyOperation :: Common.Action -> DMOC.MerchantOperatingCity -> Common.UpsertPlanAndConfigReq -> Flow Common.UpsertPlanAndConfigResp
    applyOperation actionType merchantOpCity Common.UpsertPlanAndConfigReq {command, tableName, config} =
      case command of
        Common.VIEW_DIFF -> do
          existingConfig <- case tableName of
            Common.SUBSCRIPTION_CONFIG -> runWithDecodeToType config tableName True (\(k :: SubscriptionConfigKey) -> QSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName (Just merchantOpCity.id) k.serviceName)
            Common.PLAN -> runWithDecodeToType config tableName True (\(val :: Plan.Plan) -> QPlan.findByIdAndPaymentModeWithServiceName val.id val.paymentMode val.serviceName)
            Common.PLAN_TRANSLATION -> runWithDecodeToType config tableName True (\(val :: [PlanTrans.PlanTranslation]) -> catMaybes <$> mapM (\ele -> SQPT.findByPlanIdAndLanguage ele.planId ele.language) val)
            Common.VENDOR_SPLIT_DETAILS -> runWithDecodeToType config tableName True (\(val :: [DVSD.VendorSplitDetails]) -> catMaybes <$> mapM (\ele -> QVSD.findByPrimaryKey ele.area ele.merchantOperatingCityId ele.vehicleVariant ele.vendorId) val)
          diffVal <- do
            case existingConfig of
              JsonVal val -> pure $ Just (jsonDiff val config)
              _ -> pure Nothing
          pure
            Common.UpsertPlanAndConfigResp
              { respCode = Success,
                executedAction = actionType,
                executedCommand = Common.VIEW_DIFF,
                error_resp = Nothing,
                diff = diffVal
              }
        Common.COMMIT -> do
          let resolvedMerchantId = merchantOpCity.merchantId
              resolvedMerchantOpCityId = merchantOpCity.id
              withResolvedPlanIds plan = plan {Plan.merchantId = resolvedMerchantId, Plan.merchantOpCityId = resolvedMerchantOpCityId}
              withResolvedVendorSplitCity vendorSplit = vendorSplit {DVSD.merchantOperatingCityId = resolvedMerchantOpCityId}
              withResolvedSubscriptionConfigCity subscriptionConfig = subscriptionConfig {DSC.merchantOperatingCityId = Just resolvedMerchantOpCityId}
          _ <- case (actionType, tableName) of
            (Common.CREATE_CONFIG, Common.SUBSCRIPTION_CONFIG) -> do
              templates <- QSC.findAllByMerchantOpCityId (Just resolvedMerchantOpCityId)
              template <- fromMaybeM (InvalidRequest "No existing subscription config in this city to clone as a create template") (listToMaybe (DL.sortOn (\c -> c.serviceName) templates))
              runWithDecodeToType (mergeJsonObjects (toJSON template) config) tableName False $ \(sc :: DSC.SubscriptionConfig) -> do
                let scToCreate = withResolvedSubscriptionConfigCity sc
                QSC.create scToCreate
                clearSubscriptionConfigCacheForCity resolvedMerchantOpCityId scToCreate.serviceName
            (Common.CREATE_CONFIG, Common.PLAN) -> runWithDecodeToType config tableName False $ \(plan :: Plan.Plan) -> do
              let planToCreate = withResolvedPlanIds plan
              QPlan.create planToCreate
              CQPlan.clearPlanCacheForPlan planToCreate
            (Common.CREATE_CONFIG, Common.PLAN_TRANSLATION) -> runWithDecodeToType config tableName False $ \(val :: [PlanTrans.PlanTranslation]) -> do
              forM_ val SQPT.create
              Hedis.withCrossAppRedis $ forM_ val $ \pt -> Hedis.del (SCQPT.makePlanIdAndLanguageKey pt.planId pt.language)
            (Common.CREATE_CONFIG, Common.VENDOR_SPLIT_DETAILS) -> runWithDecodeToType config tableName False $ \(val :: [DVSD.VendorSplitDetails]) -> do
              let vendorSplitsToCreate = map withResolvedVendorSplitCity val
              forM_ vendorSplitsToCreate QVSD.create
              forM_ vendorSplitsToCreate clearVendorSplitRowCache
            (Common.UPDATE_CONFIG, Common.SUBSCRIPTION_CONFIG) ->
              runWithDecodeToType config tableName False $ \(k :: SubscriptionConfigKey) -> do
                existing <- QSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName (Just resolvedMerchantOpCityId) k.serviceName >>= fromMaybeM (InvalidRequest "SubscriptionConfig not found for update")
                void $
                  runWithDecodeToType (mergeJsonObjects (toJSON existing) config) tableName False $ \(sc :: DSC.SubscriptionConfig) -> do
                    let scToUpdate = withResolvedSubscriptionConfigCity sc
                    QSC.updateByPrimaryKey scToUpdate
                    clearSubscriptionConfigCacheForCity resolvedMerchantOpCityId scToUpdate.serviceName
            (Common.UPDATE_CONFIG, Common.PLAN) -> runWithDecodeToType config tableName False $ \(plan :: Plan.Plan) -> do
              let planToUpdate = withResolvedPlanIds plan
              mbOldPlan <- QPlan.findByPrimaryKey planToUpdate.id
              QPlanE.updateByPrimaryKeyP planToUpdate
              whenJust mbOldPlan CQPlan.clearPlanCacheForPlan
              CQPlan.clearPlanCacheForPlan planToUpdate
            (Common.UPDATE_CONFIG, Common.PLAN_TRANSLATION) -> runWithDecodeToType config tableName False $ \(val :: [PlanTrans.PlanTranslation]) -> do
              forM_ val SQPT.updateByPrimaryKey
              Hedis.withCrossAppRedis $ forM_ val $ \pt -> Hedis.del (SCQPT.makePlanIdAndLanguageKey pt.planId pt.language)
            (Common.UPDATE_CONFIG, Common.VENDOR_SPLIT_DETAILS) -> runWithDecodeToType config tableName False $ \(val :: [DVSD.VendorSplitDetails]) ->
              forM_ val $ \rawVendorSplit -> do
                let vendorSplitToUpdate = withResolvedVendorSplitCity rawVendorSplit
                mbOldRow <- QVSD.findByPrimaryKey vendorSplitToUpdate.area vendorSplitToUpdate.merchantOperatingCityId vendorSplitToUpdate.vehicleVariant vendorSplitToUpdate.vendorId
                QVSD.updateByPrimaryKey vendorSplitToUpdate
                whenJust mbOldRow clearVendorSplitRowCache
                clearVendorSplitRowCache vendorSplitToUpdate
          pure
            Common.UpsertPlanAndConfigResp
              { respCode = Success,
                executedAction = actionType,
                executedCommand = Common.COMMIT,
                error_resp = Nothing,
                diff = Nothing
              }
    runWithDecodeToType ::
      (FromJSON a, ToJSON b) =>
      Value ->
      Common.TableName ->
      Bool ->
      (a -> Flow b) ->
      Flow ReturnWithDecode
    runWithDecodeToType val _tableName returnValue func = do
      case DAT.fromJSON val of
        DAT.Success parsed -> do
          result <- func parsed
          if returnValue
            then pure $ JsonVal (toJSON result)
            else pure $ Void ()
        DAT.Error err ->
          throwError $ InvalidRequest (show err)
    -- VendorSplit caches live in the default namespace (plain safeGet reads). Used 3× (create,
    -- plus update's old and new rows), so kept as a helper rather than inlined.
    clearVendorSplitRowCache :: DVSD.VendorSplitDetails -> Flow ()
    clearVendorSplitRowCache vendorSplit = do
      whenJust (Id <$> vendorSplit.dailyPlanId) $ \dailyPlanId -> Hedis.del (CQVSD.makeCityAndPlanKey vendorSplit.merchantOperatingCityId dailyPlanId)
      Hedis.del (CQVSD.makeRowAreaKey vendorSplit)

getMerchantConfigVendorSplitDetailsList :: ShortId DM.Merchant -> Context.City -> Flow [Common.VendorSplitDetailsAPIEntity]
getMerchantConfigVendorSplitDetailsList merchantShortId city = do
  merchantOperatingCity <-
    CQMOC.findByMerchantShortIdAndCity merchantShortId city
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show city)
  vendorSplits <- QVSD.findAllByMerchantOperatingCityId merchantOperatingCity.id
  pure $ map toVendorSplitDetailsAPIEntity vendorSplits
  where
    toVendorSplitDetailsAPIEntity vendorSplit =
      Common.VendorSplitDetailsAPIEntity
        { merchantOperatingCityId = getId vendorSplit.merchantOperatingCityId,
          area = show vendorSplit.area,
          vendorId = vendorSplit.vendorId,
          vehicleVariant = show vendorSplit.vehicleVariant,
          splitType = show vendorSplit.splitType,
          splitValue = vendorSplit.splitValue,
          maxVendorFeeAmount = vendorSplit.maxVendorFeeAmount,
          dailyPlanId = vendorSplit.dailyPlanId
        }

getMerchantConfigSubscriptionConfigList :: ShortId DM.Merchant -> Context.City -> Flow [Common.SubscriptionConfigAPIEntity]
getMerchantConfigSubscriptionConfigList merchantShortId city = do
  merchantOperatingCity <-
    CQMOC.findByMerchantShortIdAndCity merchantShortId city
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show city)
  configs <- QSC.findAllByMerchantOpCityId (Just merchantOperatingCity.id)
  pure $ map (toSubscriptionConfigAPIEntity merchantOperatingCity.id) configs
  where
    toSubscriptionConfigAPIEntity mocId cfg =
      Common.SubscriptionConfigAPIEntity
        { merchantOperatingCityId = getId (fromMaybe mocId cfg.merchantOperatingCityId),
          serviceName = show cfg.serviceName,
          allowDriverFeeCalcSchedule = cfg.allowDriverFeeCalcSchedule,
          allowDueAddition = cfg.allowDueAddition,
          allowManualPaymentLinks = cfg.allowManualPaymentLinks,
          enableCityBasedFeeSwitch = cfg.enableCityBasedFeeSwitch,
          enableOffersForMembers = cfg.enableOffersForMembers,
          enableServiceUsageChargeDefault = cfg.enableServiceUsageChargeDefault,
          freeTrialRidesApplicable = cfg.freeTrialRidesApplicable,
          isFreeTrialDaysApplicable = cfg.isFreeTrialDaysApplicable,
          isSubscriptionEnabledAtCategoryLevel = cfg.isSubscriptionEnabledAtCategoryLevel,
          isTriggeredAtEndRide = cfg.isTriggeredAtEndRide,
          isUIEnabled = cfg.isUIEnabled,
          sendDeepLink = cfg.sendDeepLink,
          sendInAppFcmNotifications = cfg.sendInAppFcmNotifications,
          useOverlayService = cfg.useOverlayService,
          autopayEnabled = cfg.autopayEnabled,
          enableDailyPlanVendorSplit = cfg.enableDailyPlanVendorSplit,
          isVendorSplitEnabled = cfg.isVendorSplitEnabled,
          showManualPlansInUI = cfg.showManualPlansInUI,
          subscriptionDown = cfg.subscriptionDown,
          genericBatchSizeForJobs = cfg.genericBatchSizeForJobs,
          maxRetryCount = cfg.maxRetryCount,
          deepLinkExpiryTimeInMinutes = cfg.deepLinkExpiryTimeInMinutes,
          numberOfFreeTrialRides = cfg.numberOfFreeTrialRides,
          waiveOffOfferTitle = cfg.waiveOffOfferTitle,
          waiveOffOfferDescription = cfg.waiveOffOfferDescription,
          defaultCityVehicleCategory = show cfg.defaultCityVehicleCategory,
          paymentLinkChannel = show cfg.paymentLinkChannel,
          paymentServiceName = toJSON cfg.paymentServiceName,
          payoutServiceName = toJSON cfg.payoutServiceName,
          partialDueClearanceMessageKey = show <$> cfg.partialDueClearanceMessageKey,
          cgstPercentageOneTimeSecurityDeposit = toJSON cfg.cgstPercentageOneTimeSecurityDeposit,
          sgstPercentageOneTimeSecurityDeposit = toJSON cfg.sgstPercentageOneTimeSecurityDeposit,
          genericJobRescheduleTime = toJSON cfg.genericJobRescheduleTime,
          genericNextJobScheduleTimeThreshold = toJSON cfg.genericNextJobScheduleTimeThreshold,
          paymentLinkJobTime = toJSON cfg.paymentLinkJobTime,
          manualPaymentLinkRateLimitExpirySeconds = toJSON cfg.manualPaymentLinkRateLimitExpirySeconds,
          sendManualPaymentLinkJobMaxDelay = toJSON cfg.sendManualPaymentLinkJobMaxDelay,
          dataEntityToSend = toJSON cfg.dataEntityToSend,
          disabledVariantsForSubscription = toJSON cfg.disabledVariantsForSubscription,
          eventsEnabledForWebhook = toJSON cfg.eventsEnabledForWebhook,
          executionEnabledForVehicleCategories = toJSON cfg.executionEnabledForVehicleCategories,
          extWebhookConfigs = toJSON (isJust cfg.extWebhookConfigs),
          subscriptionEnabledForVehicleCategories = toJSON cfg.subscriptionEnabledForVehicleCategories,
          vendorMigrationMappings = toJSON cfg.vendorMigrationMappings,
          webhookConfig = toJSON cfg.webhookConfig
        }

-- Minimal decode of just the identifying key from a (possibly partial) subscription-config payload.
data SubscriptionConfigKey = SubscriptionConfigKey {serviceName :: Plan.ServiceNames}
  deriving (Generic)

instance FromJSON SubscriptionConfigKey

-- Right-biased shallow merge of two JSON objects: keys in the patch override the base.
mergeJsonObjects :: Value -> Value -> Value
mergeJsonObjects (DAT.Object base) (DAT.Object patch) = DAT.Object (HM.union patch base)
mergeJsonObjects _ patch = patch

jsonDiff :: Value -> Value -> Value
jsonDiff (DAT.Object a) (DAT.Object b) =
  DAT.Object $ HM.fromList $ concatMap diffField (HM.keys b)
  where
    diffField k = case (HM.lookup k a, HM.lookup k b) of
      (Just va, Just vb) ->
        let d = jsonDiff va vb
         in if d == DAT.Null then [] else [(k, d)]
      (Nothing, Just vb) -> [(k, vb)]
      _ -> []
jsonDiff (DAT.Array a) (DAT.Array b)
  | a == b = DAT.Null
  | otherwise = DAT.Array b
jsonDiff a b
  | a == b = DAT.Null
  | otherwise = b

data ReturnWithDecode = JsonVal Value | Void ()

postMerchantConfigFailover :: ShortId DM.Merchant -> Context.City -> Common.ConfigNames -> Common.ConfigFailoverReq -> Flow APISuccess
postMerchantConfigFailover merchantShortId city configNames req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOperatingCity <- CQMOC.findByMerchantShortIdAndCity merchantShortId city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show city)
  case configNames of
    Common.BecknNetwork -> do
      configureBecknNetworkFailover merchant req
    _ -> do
      configureMessageProviderFailover merchantOperatingCity req
  pure Success

configureBecknNetworkFailover :: DM.Merchant -> Common.ConfigFailoverReq -> Flow ()
configureBecknNetworkFailover merchant req = do
  case req.priorityOrder of
    Just priorityOrder -> do
      CQM.updateGatewayAndRegistryPriorityList merchant (castNetworkEnums <$> priorityOrder.networkTypes)
    Nothing -> do
      let networkPriorityList = reorderList merchant.gatewayAndRegistryPriorityList
      CQM.updateGatewayAndRegistryPriorityList merchant networkPriorityList
  pure ()

configureMessageProviderFailover :: DMOC.MerchantOperatingCity -> Common.ConfigFailoverReq -> Flow ()
configureMessageProviderFailover merchantOperatingCity req = do
  merchantServiceUsageConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCity.id.getId)
  case req.priorityOrder of
    Just priorityOrder -> do
      let smsProviders = fromMaybe merchantServiceUsageConfig.smsProvidersPriorityList (nonEmpty priorityOrder.smsProviders)
          whatsappProviders = fromMaybe merchantServiceUsageConfig.whatsappProvidersPriorityList (nonEmpty priorityOrder.whatsappProviders)
          updatedConfig = merchantServiceUsageConfig {DMSUC.smsProvidersPriorityList = smsProviders, DMSUC.whatsappProvidersPriorityList = whatsappProviders}
      CQMSUC.updateMerchantServiceUsageConfig updatedConfig
    Nothing -> do
      let messageProviderPriorityList = reorderList merchantServiceUsageConfig.smsProvidersPriorityList
          whatsappProviderPriorityList = reorderList merchantServiceUsageConfig.whatsappProvidersPriorityList
      let updatedConfig = merchantServiceUsageConfig {DMSUC.smsProvidersPriorityList = messageProviderPriorityList, DMSUC.whatsappProvidersPriorityList = whatsappProviderPriorityList}
      CQMSUC.updateMerchantServiceUsageConfig updatedConfig
  pure ()

nonEmpty :: [a] -> Maybe [a]
nonEmpty [] = Nothing
nonEmpty xs = Just xs

reorderList :: [a] -> [a]
reorderList [] = []
reorderList (x : xs) = xs ++ [x]

castNetworkEnums :: Common.NetworkEnums -> Domain.Types.GatewayAndRegistryService
castNetworkEnums Common.ONDC = Domain.Types.ONDC
castNetworkEnums Common.NY = Domain.Types.NY
castNetworkEnums Common.Fabric = Domain.Types.Fabric

postMerchantPayoutConfigUpdate :: ShortId DM.Merchant -> Context.City -> Common.PayoutConfigReq -> Flow APISuccess
postMerchantPayoutConfigUpdate merchantShortId city req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show city)
  payoutConfig <- getOneConfig (PayoutConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId, vehicleCategory = Just req.vehicleCategory, isPayoutEnabled = Nothing}) Nothing >>= fromMaybeM (PayoutConfigNotFound (show req.vehicleCategory) merchantOpCity.id.getId)
  QPC.updateConfigValues req payoutConfig merchantOpCity.id
  CPC.clearConfigCache merchantOpCity.id req.vehicleCategory
  pure Success

-- provider side changes here
postMerchantConfigOperatingCityWhiteList :: ShortId DM.Merchant -> Context.City -> Common.WhiteListOperatingCityReq -> Flow Common.WhiteListOperatingCityRes
postMerchantConfigOperatingCityWhiteList _ _ req = do
  merchantId <- fromMaybeM (InvalidRequest "bppMerchantId is required for driver side whitelisting") req.bppMerchantId
  merchantOperatingCityId <- fromMaybeM (InvalidRequest "bppMerchantOperatingCityId is required for driver side whitelisting") req.bppMerchantOperatingCityId
  bapSubId <- fromMaybeM (InvalidRequest "bapSubscriberId is required for driver side whitelisting") req.bapSubscriberId
  let bppDomain = req.bppSubscriberDomain
      source = fromMaybe Common.Internal req.source
      action = fromMaybe Common.WhiteList req.action
  mbBapUniqueKeyId <- case (source, action) of
    (Common.Internal, Common.CreateNew) -> Just <$> fromMaybeM (InvalidRequest "bapUniqueKeyId is required for driver side whitelisting") req.bapUniqueKeyId
    _ -> pure Nothing
  validateWhiteListMerchantAndCity (Id merchantId) (Id merchantOperatingCityId)
  now <- getCurrentTime
  whiteListOrgId <- generateGUID
  let whiteListOrgReq = WLO.WhiteListOrg {domain = bppDomain, id = whiteListOrgId, merchantId = Id merchantId, merchantOperatingCityId = Id merchantOperatingCityId, subscriberId = bapSubId, supportedBecknProtocols = Nothing, createdAt = now, updatedAt = now}
  whiteListCount <- QWLO.countTotalSubscribers (Id merchantId) (Id merchantOperatingCityId)
  let whiteListActive = whiteListCount > 0
  when whiteListActive $ do
    existingWhiteListOrg <- QWLO.findBySubscriberIdDomainMerchantIdAndMerchantOperatingCityId bapSubId bppDomain (Id merchantId) (Id merchantOperatingCityId)
    when (isNothing existingWhiteListOrg) $ do
      QWLO.create whiteListOrgReq
      CQWLO.clearTotalSubscribersCache (Id merchantId) (Id merchantOperatingCityId)
  when (source == Common.Internal) $ do
    -- enableOneShotAssign deliberately Nothing at onboarding: the one-shot assignment
    -- fast path is opted in per subscriber during rollout, never by default.
    let valueAddNpReq = VNP.ValueAddNP {enabled = True, subscriberId = bapSubId.getShortId, enableOneShotAssign = Nothing, createdAt = now, updatedAt = now}
    SQVNP.findByPrimaryKey bapSubId.getShortId >>= \case
      Just existing ->
        unless existing.enabled $
          SQVNP.updateByPrimaryKey existing {VNP.enabled = True, VNP.updatedAt = now}
      Nothing -> SQVNP.create valueAddNpReq
  whenJust mbBapUniqueKeyId $ \bapUniqueKeyId -> do
    nyRegistryBaseUrl <- asks (.nyRegistryUrl)
    let registryMapFallbackReq = RMF.RegistryMapFallback {registryUrl = nyRegistryBaseUrl, subscriberId = bapSubId.getShortId, uniqueId = bapUniqueKeyId}
    existingRegistryMapFallback <- QRMF.findByPrimaryKey bapSubId.getShortId bapUniqueKeyId
    when (isNothing existingRegistryMapFallback) $ QRMF.create registryMapFallbackReq
  pure $
    Common.WhiteListOperatingCityRes
      { whiteListSuccess = True,
        whiteListMessage =
          if whiteListActive
            then "Success"
            else "Success: no whitelist is active for this merchant and city, so all subscribers are already allowed; no whitelist entry added",
        whiteListError = Nothing
      }

getMerchantConfigOperatingCityWhiteListList :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Flow Common.WhiteListOrgListRes
getMerchantConfigOperatingCityWhiteListList merchantShortId city mbLimit mbOffset = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOperatingCity <- CQMOC.findByMerchantIdAndCity merchant.id city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> ", city: " <> show city)
  let limit = min 100 . max 1 $ fromMaybe 10 mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
  whiteListOrgs <- QWLO.findAllByMerchantIdAndMerchantOperatingCityIdWithLimitOffset merchant.id merchantOperatingCity.id limit offset
  pure $ Common.WhiteListOrgListRes {list = map mkWhiteListOrgItem whiteListOrgs}
  where
    mkWhiteListOrgItem wlo =
      Common.WhiteListOrgItem
        { id = wlo.id.getId,
          subscriberId = wlo.subscriberId.getShortId,
          domain = wlo.domain,
          merchantId = wlo.merchantId.getId,
          merchantOperatingCityId = wlo.merchantOperatingCityId.getId,
          createdAt = wlo.createdAt
        }

validateWhiteListMerchantAndCity :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
validateWhiteListMerchantAndCity merchantId merchantOperatingCityId = do
  merchantOperatingCity <- CQMOC.findById merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityDoesNotExist merchantOperatingCityId.getId)
  unless (merchantOperatingCity.merchantId == merchantId) $
    throwError $ InvalidRequest $ "bppMerchantOperatingCityId " <> merchantOperatingCityId.getId <> " does not belong to bppMerchantId " <> merchantId.getId

postMerchantConfigMerchantCreate :: ShortId DM.Merchant -> Context.City -> Common.CreateMerchantOperatingCityReqT -> Flow Common.CreateMerchantOperatingCityRes
postMerchantConfigMerchantCreate = postMerchantConfigOperatingCityCreate

postMerchantConfigAllowedDestinationStates :: ShortId DM.Merchant -> Context.City -> Common.UpsertAllowedDestinationStatesReq -> Flow APISuccess
postMerchantConfigAllowedDestinationStates merchantShortId _ req = do
  merchant <- findMerchantByShortId merchantShortId
  now <- getCurrentTime
  addNonOperatingStatesToDestinationGeofence merchant req.allowedDestinationStates
  upsertMerchantAllowedDestinationStates merchant.id req.state req.allowedDestinationStates now
  CQMerchantState.clearCache merchant.id req.state
  pure Success

addNonOperatingStatesToDestinationGeofence :: DM.Merchant -> [Context.IndianState] -> Flow ()
addNonOperatingStatesToDestinationGeofence merchant destinationStates =
  case merchant.geofencingConfig.destination of
    Unrestricted -> pure ()
    Regions regions -> do
      operatingStates <- DL.nub . map (.state) <$> QMOC.findAllByMerchantId merchant.id
      let nonOperatingStates = filter (`notElem` operatingStates) (DL.nub destinationStates)
      stateRegions <-
        forM nonOperatingStates $ \state ->
          (.region)
            <$> ( QGeo.findGeometryByStateAndCity (Context.City "AnyCity") state
                    >>= fromMaybeM (InvalidRequest $ "No AnyCity geometry found for state: " <> show state)
                )
      let missingRegions = filter (`notElem` regions) (DL.nub stateRegions)
      unless (null missingRegions) $ do
        logInfo $ "Adding regions to destination geofence of merchant " <> merchant.id.getId <> ": " <> show missingRegions
        CQM.updateGeofencingConfig merchant.id merchant.geofencingConfig.origin (Regions $ regions <> missingRegions)
        CQM.clearCache merchant

getMerchantConfigAllowedDestinationStates :: ShortId DM.Merchant -> Context.City -> Text -> Flow Common.AllowedDestinationStatesResp
getMerchantConfigAllowedDestinationStates merchantShortId _ stateText = do
  merchant <- findMerchantByShortId merchantShortId
  state <- readMaybe (T.unpack stateText) & fromMaybeM (InvalidRequest $ "Invalid IndianState: " <> stateText)
  mbMerchantState <- QMerchantState.findByMerchantIdAndState merchant.id state
  pure
    Common.AllowedDestinationStatesResp
      { state = state,
        allowedDestinationStates = maybe [state] (.allowedDestinationStates) mbMerchantState
      }

---------------------------------------------------------------------
-- VehicleServiceTier APIs
---------------------------------------------------------------------

getMerchantConfigVehicleServiceTier ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe ServiceTierType ->
  Flow Common.VehicleServiceTierRes
getMerchantConfigVehicleServiceTier merchantShortId opCity mbServiceTierType = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  configs <- case mbServiceTierType of
    Nothing -> CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing
    Just serviceTierType ->
      maybeToList <$> CQVST.findByServiceTierTypeAndCityId serviceTierType merchantOpCityId Nothing
  pure $ mkVehicleServiceTierItem <$> configs

mkVehicleServiceTierItem :: DVST.VehicleServiceTier -> Common.VehicleServiceTierItem
mkVehicleServiceTierItem DVST.VehicleServiceTier {..} =
  Common.VehicleServiceTierItem
    { vehicleIconUrl = fmap showBaseUrl vehicleIconUrl,
      ..
    }

getMerchantConfigVehicleServiceTierList ::
  ShortId DM.Merchant ->
  Context.City ->
  Flow Common.VehicleServiceTierListRes
getMerchantConfigVehicleServiceTierList merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  configs <- QVST.findByMerchantOpCityIdForList merchantOpCityId
  pure $ mkVehicleServiceTierItem <$> configs

postMerchantConfigVehicleServiceTierUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  ServiceTierType ->
  Common.VehicleServiceTierConfigUpdateReq ->
  Flow APISuccess
postMerchantConfigVehicleServiceTierUpdate merchantShortId opCity serviceTierType req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  -- 1. Find existing config
  existingConfig <-
    QVST.findByServiceTierTypeAndCityIdForUpdate serviceTierType merchantOpCityId
      >>= fromMaybeM (VehicleServiceTierNotFound $ show serviceTierType)

  -- 2. Validate update request
  validateVehicleServiceTierUpdate merchantOpCityId existingConfig req

  -- 3. Build updated config
  let updatedConfig = applyVehicleServiceTierUpdate existingConfig req
  validateAirConditionedThreshold updatedConfig

  -- 4. Update DB
  QVST.updateByPrimaryKey updatedConfig

  -- 5. Clear cache
  CQVST.clearCache merchantOpCityId
  CQVST.clearCacheByServiceTier merchantOpCityId serviceTierType
  whenJust existingConfig.vehicleCategory $ \cat ->
    CQVST.clearCacheByVehicleCategory merchantOpCityId (Just cat)
  whenJust updatedConfig.vehicleCategory $ \cat ->
    CQVST.clearCacheByVehicleCategory merchantOpCityId (Just cat)

  VSTAR.clearVSTAreasCache updatedConfig

  logTagInfo "dashboard -> postMerchantConfigVehicleServiceTierUpdate : " $
    show merchant.id <> " serviceTierType: " <> show serviceTierType

  pure Success

validateVehicleServiceTierUpdate ::
  Id DMOC.MerchantOperatingCity ->
  DVST.VehicleServiceTier ->
  Common.VehicleServiceTierConfigUpdateReq ->
  Flow ()
validateVehicleServiceTierUpdate merchantOpCityId existing req = do
  -- 1. Name cannot be empty or whitespace-only
  whenJust req.name $ \n ->
    when (T.null (T.strip n)) $ throwError $ InvalidRequest "name cannot be empty"

  whenJust (req.minWalletBalanceToGoOnline >>= (.value)) $ \minBalance ->
    when (minBalance <= 0) $ throwError $ InvalidRequest "minWalletBalanceToGoOnline must be positive"
  whenJust (req.autopayTriggerBalance >>= (.value)) $ \triggerBalance ->
    when (triggerBalance <= 0) $ throwError $ InvalidRequest "autopayTriggerBalance must be positive"
  -- Validate the resulting pair, not just the request: the recharge must start at or above the blocking minimum.
  let newMinimum = maybe existing.minWalletBalanceToGoOnline (.value) req.minWalletBalanceToGoOnline
  validateAutopayTriggerNotBelowMinimum newMinimum (maybe existing.autopayTriggerBalance (.value) req.autopayTriggerBalance)
  -- Clearing the last tier minimum while enforcement is on would leave enforcement with nothing to enforce.
  -- Enforcement is the driver wallet class's enforceMinBalance (finance_account_config), with the wallet
  -- on in the effective config (any ConfigPilot patch applied).
  when (isJust existing.minWalletBalanceToGoOnline && isNothing newMinimum) $ do
    mbConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
    minBalanceEnforced <- maybe (pure False) (isMinBalanceEnforced counterpartyDriver) mbConfig
    when minBalanceEnforced $ do
      tiers <- CQVST.findAllByMerchantOpCityId merchantOpCityId Nothing
      when (all (isNothing . (.minWalletBalanceToGoOnline)) (filter ((/= existing.id) . (.id)) tiers)) $
        throwError $ InvalidRequest "Cannot clear the last tier minimum while enforceMinBalance is on for the driver wallet class (finance_account_config); turn enforcement off first"

  -- 2. Seating capacity validation
  whenJust req.seatingCapacity $ \cap ->
    when (cap <= 0 || cap > 100) $
      throwError $ InvalidRequest "seatingCapacity must be between 1 and 100"

  -- 4. Allowed variants cannot be empty
  whenJust req.allowedVehicleVariant $ \vars ->
    when (null vars) $
      throwError $ InvalidRequest "allowedVehicleVariant cannot be empty"

  -- 5. Base tier uniqueness check
  whenJust req.baseVehicleServiceTier $ \isBase ->
    when isBase $ do
      existingBaseTier <-
        CQVST.findBaseServiceTierTypeByCategoryAndCityId
          (req.vehicleCategory <|> existing.vehicleCategory)
          merchantOpCityId
          Nothing
      case existingBaseTier of
        Just base
          | base.id /= existing.id ->
            throwError $
              InvalidRequest $
                "Another tier ("
                  <> show base.serviceTierType
                  <> ") is already base for category "
                  <> show existing.vehicleCategory
                  <> ". Set that to false first."
        _ -> pure ()

  -- 6. Non-negative thresholds
  whenJust req.stopFcmThreshold $ \v ->
    when (v < 0) $
      throwError $ InvalidRequest "stopFcmThreshold cannot be negative"

  whenJust req.stopFcmSuppressCount $ \v ->
    when (v < 0) $
      throwError $ InvalidRequest "stopFcmSuppressCount cannot be negative"

validateAirConditionedThreshold :: DVST.VehicleServiceTier -> Flow ()
validateAirConditionedThreshold vst =
  when (vst.isAirConditioned == Just True && isNothing vst.airConditionedThreshold) $
    throwError $ InvalidRequest "airConditionedThreshold is mandatory when isAirConditioned is true"

-- | The Autopay recharge trigger is the higher of the two tier thresholds: a driver is topped up
--   before they reach the level at which they are blocked from going online.
validateAutopayTriggerNotBelowMinimum :: Maybe HighPrecMoney -> Maybe HighPrecMoney -> Flow ()
validateAutopayTriggerNotBelowMinimum mbMinimum mbTrigger =
  case (mbMinimum, mbTrigger) of
    (Just minBalance, Just triggerBalance)
      | triggerBalance < minBalance ->
        throwError $ InvalidRequest "autopayTriggerBalance must be at least minWalletBalanceToGoOnline"
    _ -> pure ()

applyVehicleServiceTierUpdate ::
  DVST.VehicleServiceTier ->
  Common.VehicleServiceTierConfigUpdateReq ->
  DVST.VehicleServiceTier
applyVehicleServiceTierUpdate existing req =
  existing
    { DVST.name = fromMaybe existing.name req.name,
      DVST.shortDescription = req.shortDescription <|> existing.shortDescription,
      DVST.longDescription = req.longDescription <|> existing.longDescription,
      DVST.seatingCapacity = req.seatingCapacity <|> existing.seatingCapacity,
      DVST.airConditionedThreshold = req.airConditionedThreshold <|> existing.airConditionedThreshold,
      DVST.isAirConditioned = req.isAirConditioned <|> existing.isAirConditioned,
      DVST.driverCancellationNotAllowed = req.driverCancellationNotAllowed <|> existing.driverCancellationNotAllowed,
      DVST.isIntercityEnabled = req.isIntercityEnabled <|> existing.isIntercityEnabled,
      DVST.isRentalsEnabled = req.isRentalsEnabled <|> existing.isRentalsEnabled,
      DVST.isSpotRideEnabled = req.isSpotRideEnabled <|> existing.isSpotRideEnabled,
      DVST.spotServiceTierName = req.spotServiceTierName <|> existing.spotServiceTierName,
      DVST.spotServiceTierShortDesc = req.spotServiceTierShortDesc <|> existing.spotServiceTierShortDesc,
      DVST.spotRideAllowedVariants = req.spotRideAllowedVariants <|> existing.spotRideAllowedVariants,
      DVST.oxygen = req.oxygen <|> existing.oxygen,
      DVST.ventilator = req.ventilator <|> existing.ventilator,
      DVST.luggageCapacity = req.luggageCapacity <|> existing.luggageCapacity,
      DVST.driverRating = req.driverRating <|> existing.driverRating,
      DVST.baseVehicleServiceTier = req.baseVehicleServiceTier <|> existing.baseVehicleServiceTier,
      DVST.fareAdditionPerKmOverBaseServiceTier = req.fareAdditionPerKmOverBaseServiceTier <|> existing.fareAdditionPerKmOverBaseServiceTier,
      DVST.vehicleRating = req.vehicleRating <|> existing.vehicleRating,
      DVST.allowedVehicleVariant = fromMaybe existing.allowedVehicleVariant req.allowedVehicleVariant,
      DVST.autoSelectedVehicleVariant = fromMaybe existing.autoSelectedVehicleVariant req.autoSelectedVehicleVariant,
      DVST.defaultForVehicleVariant = fromMaybe existing.defaultForVehicleVariant req.defaultForVehicleVariant,
      DVST.specialZoneQueueCalloutVariants = fromMaybe existing.specialZoneQueueCalloutVariants req.specialZoneQueueCalloutVariants,
      DVST.vehicleIconUrl = case req.vehicleIconUrl of
        Nothing -> existing.vehicleIconUrl
        Just urlText -> parseBaseUrl urlText,
      DVST.priority = fromMaybe existing.priority req.priority,
      DVST.stopFcmThreshold = req.stopFcmThreshold <|> existing.stopFcmThreshold,
      DVST.stopFcmSuppressCount = req.stopFcmSuppressCount <|> existing.stopFcmSuppressCount,
      DVST.scheduleBookingListEligibilityTags = req.scheduleBookingListEligibilityTags <|> existing.scheduleBookingListEligibilityTags,
      DVST.vehicleCategory = req.vehicleCategory <|> existing.vehicleCategory,
      DVST.isEnabled = req.isEnabled <|> existing.isEnabled,
      DVST.allowedAreas = req.allowedAreas <|> existing.allowedAreas,
      DVST.specialZone = req.specialZone <|> existing.specialZone,
      DVST.cancellationRateConfig = req.cancellationRateConfig <|> existing.cancellationRateConfig,
      DVST.availabilityCheckConfig = req.availabilityCheckConfig <|> existing.availabilityCheckConfig,
      DVST.autoAcceptanceConfig = req.autoAcceptanceConfig <|> existing.autoAcceptanceConfig,
      DVST.regionCondition = req.regionCondition <|> existing.regionCondition,
      -- Omitted keeps the stored minimum; an explicit {"value": null} clears it.
      DVST.minWalletBalanceToGoOnline = maybe existing.minWalletBalanceToGoOnline (.value) req.minWalletBalanceToGoOnline,
      DVST.autopayTriggerBalance = maybe existing.autopayTriggerBalance (.value) req.autopayTriggerBalance,
      DVST.vehicleAgeThreshold = req.vehicleAgeThreshold <|> existing.vehicleAgeThreshold,
      DVST.allowNullVehicleRating = req.allowNullVehicleRating <|> existing.allowNullVehicleRating
    }

getMerchantConfigGeometryList :: ShortId DM.Merchant -> Context.City -> Maybe Int -> Maybe Int -> Flow Common.GeometryResp
getMerchantConfigGeometryList merchantShortId opCity mbLimit mbOffset = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  geoms <- QGEO.findAllGeometriesByCityAndState merchantOpCity.city merchantOpCity.state mbLimit mbOffset
  return $ map toResponse geoms
  where
    toResponse :: DGEO.Geometry -> Common.GeometryAPIEntity
    toResponse geom =
      Common.GeometryAPIEntity
        { region = geom.region,
          state = geom.state,
          city = geom.city,
          geom = geom.geom
        }

putMerchantConfigGeometryUpdate :: ShortId DM.Merchant -> Context.City -> Common.UpdateGeometryReq -> Flow APISuccess
putMerchantConfigGeometryUpdate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let cityParam = merchantOpCity.city
      stateParam = merchantOpCity.state
  newGeom <- getGeomFromKML req.file >>= fromMaybeM (InvalidRequest "Not able to convert the given KML to PostGis geom")
  newGeomGeoJson <- GGeom.getGeoJsonFromKML req.file >>= fromMaybeM (InvalidRequest "Not able to convert the given KML to GeoJSON")
  QGEO.updateGeometry cityParam stateParam req.region (T.pack newGeom) (Just newGeomGeoJson)
  return Success

postMerchantConfigVehicleServiceTierCreate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.VehicleServiceTierConfigCreateReq ->
  Flow APISuccess
postMerchantConfigVehicleServiceTierCreate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)

  whenJust req.minWalletBalanceToGoOnline $ \minBalance ->
    when (minBalance <= 0) $ throwError $ InvalidRequest "minWalletBalanceToGoOnline must be positive"
  whenJust req.autopayTriggerBalance $ \triggerBalance ->
    when (triggerBalance <= 0) $ throwError $ InvalidRequest "autopayTriggerBalance must be positive"
  validateAutopayTriggerNotBelowMinimum req.minWalletBalanceToGoOnline req.autopayTriggerBalance

  existingConfig <- CQVST.findByServiceTierTypeAndCityId req.serviceTierType merchantOpCityId Nothing
  whenJust existingConfig $ \_ ->
    throwError (InvalidRequest $ "Vehicle service tier already exists: " <> show req.serviceTierType)

  newConfig <- buildVehicleServiceTierFromRequest merchant.id merchantOpCityId req.serviceTierType req
  validateAirConditionedThreshold newConfig

  QVST.create newConfig

  CQVST.clearCache merchantOpCityId
  CQVST.clearCacheByServiceTier merchantOpCityId req.serviceTierType

  logTagInfo "dashboard -> postMerchantConfigVehicleServiceTierCreate : " $
    show merchant.id <> " serviceTierType: " <> show req.serviceTierType

  pure Success

buildVehicleServiceTierFromRequest ::
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  ServiceTierType ->
  Common.VehicleServiceTierConfigCreateReq ->
  Flow DVST.VehicleServiceTier
buildVehicleServiceTierFromRequest merchantId merchantOpCityId serviceTierType req = do
  now <- getCurrentTime
  configId <- generateGUID
  vehicleIconBaseUrl <- parseBaseUrl req.vehicleIconUrl

  pure $
    DVST.VehicleServiceTier
      { id = configId,
        merchantId = merchantId,
        merchantOperatingCityId = merchantOpCityId,
        serviceTierType = serviceTierType,
        name = req.name,
        shortDescription = Just req.shortDescription,
        longDescription = req.longDescription,
        seatingCapacity = Just req.seatingCapacity,
        airConditionedThreshold = req.airConditionedThreshold,
        isAirConditioned = req.isAirConditioned,
        driverCancellationNotAllowed = req.driverCancellationNotAllowed,
        isIntercityEnabled = req.isIntercityEnabled,
        isRentalsEnabled = req.isRentalsEnabled,
        isSpotRideEnabled = req.isSpotRideEnabled,
        spotServiceTierName = req.spotServiceTierName,
        spotServiceTierShortDesc = req.spotServiceTierShortDesc,
        spotRideAllowedVariants = req.spotRideAllowedVariants,
        allowedVehicleVariant = req.allowedVehicleVariant,
        autoSelectedVehicleVariant = req.autoSelectedVehicleVariant,
        defaultForVehicleVariant = req.defaultForVehicleVariant,
        vehicleIconUrl = Just vehicleIconBaseUrl,
        driverRating = req.driverRating,
        vehicleRating = req.vehicleRating,
        priority = req.priority,
        baseVehicleServiceTier = Just req.baseVehicleServiceTier,
        fareAdditionPerKmOverBaseServiceTier = req.fareAdditionPerKmOverBaseServiceTier,
        oxygen = req.oxygen,
        ventilator = req.ventilator,
        luggageCapacity = req.luggageCapacity,
        stopFcmThreshold = req.stopFcmThreshold,
        stopFcmSuppressCount = req.stopFcmSuppressCount,
        scheduleBookingListEligibilityTags = req.scheduleBookingListEligibilityTags,
        vehicleCategory = Just req.vehicleCategory,
        isEnabled = Just req.isEnabled,
        allowedAreas = req.allowedAreas,
        vehicleAgeThreshold = req.vehicleAgeThreshold,
        allowNullVehicleRating = req.allowNullVehicleRating,
        specialZone = req.specialZone,
        cancellationRateConfig = req.cancellationRateConfig,
        specialZoneQueueCalloutVariants = req.specialZoneQueueCalloutVariants,
        availabilityCheckConfig = req.availabilityCheckConfig,
        autoAcceptanceConfig = req.autoAcceptanceConfig,
        regionCondition = req.regionCondition,
        minWalletBalanceToGoOnline = req.minWalletBalanceToGoOnline,
        autopayTriggerBalance = req.autopayTriggerBalance,
        createdAt = now,
        updatedAt = now
      }

---------------------------------------------------------------------
postMerchantConfigDebugLogUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  DebugLog.SetJsonLogicDebugReq ->
  Flow APISuccess
postMerchantConfigDebugLogUpdate merchantShortId city req = do
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just city)
  DebugLog.setJsonLogicDebugFlags (cast merchantOpCityId) req
  pure Success

---------------------------------------------------------------------

toDomainMerchantDocRole :: Common.MerchantDocumentRoleT -> DMD.Role
toDomainMerchantDocRole = \case
  Common.Driver -> DMD.Driver
  Common.FleetOwner -> DMD.FleetOwner
  Common.Operator -> DMD.Operator
  Common.Rider -> DMD.Rider
  Common.Admin -> DMD.Admin

toApiMerchantDocRole :: DMD.Role -> Common.MerchantDocumentRoleT
toApiMerchantDocRole = \case
  DMD.Driver -> Common.Driver
  DMD.FleetOwner -> Common.FleetOwner
  DMD.Operator -> Common.Operator
  DMD.Rider -> Common.Rider
  DMD.Admin -> Common.Admin

toDomainMerchantDocPlatformType :: Common.MerchantDocumentPlatformTypeT -> DMD.PlatformType
toDomainMerchantDocPlatformType = \case
  Common.WEB -> DMD.WEB
  Common.ANDROID -> DMD.ANDROID
  Common.IOS -> DMD.IOS

toApiMerchantDocumentItem :: DMD.MerchantDocument -> Common.MerchantDocumentItem
toApiMerchantDocumentItem doc =
  Common.MerchantDocumentItem
    { Common.id = doc.id.getId,
      Common.documentType = doc.documentType,
      Common.role = toApiMerchantDocRole doc.role,
      Common.language = doc.language,
      Common.url = doc.url,
      Common.title = doc.title,
      Common.merchantId = doc.merchantId.getId,
      Common.merchantOperatingCityId = (.getId) <$> doc.merchantOperatingCityId
    }

dashboardMerchantDocGetHitsCountKey :: Text -> Text
dashboardMerchantDocGetHitsCountKey merchantIdText =
  "BPP:Dashboard:MerchantDocument:get:" <> merchantIdText <> ":hitsCount"

getMerchantMerchantDocument ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Language ->
  Common.MerchantDocumentRoleT ->
  Flow Common.MerchantDocumentItem
getMerchantMerchantDocument merchantShortId opCity documentType mbLanguage role = do
  merchant <- findMerchantByShortId merchantShortId
  checkSlidingWindowLimit (dashboardMerchantDocGetHitsCountKey merchant.id.getId)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let language = fromMaybe ENGLISH mbLanguage
  doc <-
    SMD.getMerchantDocument
      (cast merchant.id)
      (Just $ cast merchantOpCityId)
      documentType
      (toDomainMerchantDocRole role)
      language
  pure $ toApiMerchantDocumentItem doc

getMerchantMerchantDocumentList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Language ->
  Common.MerchantDocumentRoleT ->
  Flow Common.MerchantDocumentListResp
getMerchantMerchantDocumentList merchantShortId opCity mbLanguage role = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  docs <-
    SMD.listMerchantDocuments
      (cast merchant.id)
      (Just $ cast merchantOpCityId)
      (toDomainMerchantDocRole role)
      Nothing
      mbLanguage
  pure $ Common.MerchantDocumentListResp {Common.documents = map toApiMerchantDocumentItem docs}

postMerchantMerchantDocumentCreate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.CreateMerchantDocumentReq ->
  Flow Common.MerchantDocumentItem
postMerchantMerchantDocumentCreate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  let cityToUse = fromMaybe opCity req.city
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just cityToUse)
  doc <-
    SMD.createMerchantDocument
      (cast merchant.id)
      (Just $ cast merchantOpCityId)
      req.documentType
      (toDomainMerchantDocRole req.role)
      req.language
      req.url
      req.title
      (toDomainMerchantDocPlatformType <$> req.platformType)
  pure $ toApiMerchantDocumentItem doc

postMerchantMerchantDocumentUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.UpdateMerchantDocumentReq ->
  Flow Common.MerchantDocumentItem
postMerchantMerchantDocumentUpdate merchantShortId _opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  doc <- SMD.updateMerchantDocument (cast merchant.id) (Id req.id) req.url req.title
  pure $ toApiMerchantDocumentItem doc

postMerchantMerchantDocumentDelete ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.DeleteMerchantDocumentReq ->
  Flow APISuccess
postMerchantMerchantDocumentDelete merchantShortId _opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  SMD.deleteMerchantDocument (cast merchant.id) (Id req.id)
  pure Success

getMerchantMerchantMessageCatalog ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.MerchantMessageCatalogType ->
  Flow Common.MerchantMessageCatalogResp
getMerchantMerchantMessageCatalog _merchantShortId _opCity catalogType = do
  let values = case catalogType of
        Common.KEY -> map show [minBound .. maxBound :: DMM.MessageKey]
        Common.CHANNEL -> map show [minBound .. maxBound :: DMM.MediaChannel]
        Common.DOMAIN -> map show [minBound .. maxBound :: DMM.MessageDomain]
  pure $ Common.MerchantMessageCatalogResp {values}

postMerchantMerchantMessageUpsert ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.UpsertMerchantMessageReq ->
  Flow APISuccess
postMerchantMerchantMessageUpsert merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  messageKey <- readMaybe (T.unpack req.messageKey) & fromMaybeM (InvalidRequest $ "Invalid messageKey: " <> req.messageKey)
  channel <- traverse (\c -> readMaybe (T.unpack c) & fromMaybeM (InvalidRequest $ "Invalid channel: " <> c)) req.channel
  domain <- traverse (\d -> readMaybe (T.unpack d) & fromMaybeM (InvalidRequest $ "Invalid domain: " <> d)) req.domain
  let language = fromMaybe ENGLISH req.language
  mbExisting <- QMM.findByMerchantOpCityIdMessageKeyLanguageVehicleCategory merchantOpCity.id messageKey language req.vehicleCategory
  now <- getCurrentTime
  case mbExisting of
    Nothing -> do
      -- A new language row carries the link template and media of the key's English row unless the
      -- request sets them; the builders read them from the row of the recipient's language.
      mbEnglish <-
        if language == ENGLISH || (isJust req.jsonData && isJust req.mediaUrl)
          then pure Nothing
          else QMM.findByMerchantOpCityIdMessageKeyLanguageVehicleCategory merchantOpCity.id messageKey ENGLISH req.vehicleCategory
      parsedJsonData <-
        case req.jsonData of
          Nothing -> pure $ maybe def (.jsonData) mbEnglish
          Just v -> DAT.parseMaybe A.parseJSON v & fromMaybeM (InvalidRequest "Invalid jsonData payload")
      let merchantMessage =
            DMM.MerchantMessage
              { merchantId = merchant.id,
                merchantOperatingCityId = merchantOpCity.id,
                messageKey = messageKey,
                language = language,
                message = req.message,
                templateId = req.templateId,
                containsUrlButton = req.containsUrlButton,
                channel = channel,
                domain = domain,
                jsonData = parsedJsonData,
                messageType = req.messageType,
                senderHeader = req.senderHeader,
                templateName = req.templateName,
                vehicleCategory = req.vehicleCategory,
                mediaUrl = req.mediaUrl <|> (mbEnglish >>= (.mediaUrl)),
                senderEmail = Nothing,
                title = Nothing,
                createdAt = now,
                updatedAt = now
              }
      QMM.create merchantMessage
      CQMM.clearCache merchantOpCity.id messageKey req.vehicleCategory
      CQMM.clearCacheById merchantOpCity.id
    Just existing -> do
      parsedJsonData <-
        case req.jsonData of
          Nothing -> pure existing.jsonData
          Just v -> DAT.parseMaybe A.parseJSON v & fromMaybeM (InvalidRequest "Invalid jsonData payload")
      let updated =
            existing
              { DMM.message = req.message,
                DMM.templateId = req.templateId,
                DMM.containsUrlButton = req.containsUrlButton,
                DMM.channel = channel,
                DMM.domain = domain,
                DMM.jsonData = parsedJsonData,
                DMM.messageType = req.messageType,
                DMM.senderHeader = req.senderHeader,
                DMM.templateName = req.templateName,
                DMM.vehicleCategory = req.vehicleCategory,
                DMM.updatedAt = now
              }
      QMM.updateByPrimaryKey updated
      CQMM.clearCache merchantOpCity.id messageKey existing.vehicleCategory
      when (req.vehicleCategory /= existing.vehicleCategory) $
        CQMM.clearCache merchantOpCity.id messageKey req.vehicleCategory
      CQMM.clearCacheById merchantOpCity.id
  pure Success

deleteMerchantMerchantMessage ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Common.VehicleCategory ->
  Flow APISuccess
deleteMerchantMerchantMessage merchantShortId opCity messageKeyText mbVehicleCategory = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  messageKey <- readMaybe (T.unpack messageKeyText) & fromMaybeM (InvalidRequest $ "Invalid messageKey: " <> messageKeyText)
  -- A row in any language, of the vehicle category or else the general one: the delete removes the
  -- key in every language.
  rows <- concat <$> mapM (QMM.findAllByMerchantOpCityIdAndMessageKeyAndVehicleCategory merchantOpCity.id messageKey) (mbVehicleCategory : [Nothing | isJust mbVehicleCategory])
  when (null rows) $ throwError (InvalidRequest $ "MerchantMessage not found for messageKey: " <> show messageKey)
  QMM.deleteByMerchantOpCityIdAndMessageKeyVehicleCategory merchantOpCity.id messageKey mbVehicleCategory
  CQMM.clearCache merchantOpCity.id messageKey mbVehicleCategory
  CQMM.clearCacheById merchantOpCity.id
  pure Success

getMerchantCityList ::
  ShortId DM.Merchant ->
  Context.City ->
  Flow Common.CityListResp
getMerchantCityList merchantShortId _opCity = getMerchantCityListByMerchant merchantShortId

-- | Every operating city of the merchant. Served without a city segment too:
-- the dashboard's city picker calls it before any city is chosen.
getMerchantCityListByMerchant ::
  ShortId DM.Merchant ->
  Flow Common.CityListResp
getMerchantCityListByMerchant merchantShortId = do
  merchant <- findMerchantByShortId merchantShortId
  operatingCities <- CQMOC.findAllByMerchantId merchant.id
  pure $ Common.CityListResp {Common.supportedCities = map (.city) operatingCities}

-- | Move a merchant to another cloud.
postMerchantCloudUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.MerchantCloudUpdateReq ->
  Flow Common.MerchantCloudUpdateRes
postMerchantCloudUpdate pathMerchantShortId _city req = do
  verifyCloudSwitchPassword req.password
  let targetMerchantShortId = maybe pathMerchantShortId (ShortId . getShortId) req.merchantShortId
  merchant <- findMerchantByShortId targetMerchantShortId
  QM.updateCloudConfig (Just req.cloudType) req.cloudBaseUrl merchant.id
  CQM.clearCache merchant
  CQMOC.clearAllCrossCloudProxyCache

  logTagInfo "dashboard -> postMerchantCloudUpdate : " $
    merchant.id.getId <> " -> " <> show req.cloudType

  pure
    Common.MerchantCloudUpdateRes
      { merchantId = merchant.id.getId,
        merchantShortId = merchant.shortId.getShortId,
        previousCloudType = merchant.cloudType,
        previousCloudBaseUrl = showBaseUrl <$> merchant.cloudBaseUrl,
        updatedCloudType = req.cloudType,
        updatedCloudBaseUrl = showBaseUrl <$> req.cloudBaseUrl
      }

postMerchantCloudCityUpdate ::
  ShortId DM.Merchant ->
  Context.City ->
  Common.MerchantOperatingCityCloudUpdateReq ->
  Flow Common.MerchantOperatingCityCloudUpdateRes
postMerchantCloudCityUpdate pathMerchantShortId pathCity req = do
  verifyCloudSwitchPassword req.password
  cloudBaseUrl <-
    req.cloudBaseUrl
      & fromMaybeM (InvalidRequest "cloudBaseUrl is required for a city-level cloud switch")
  when (null (baseUrlHost cloudBaseUrl)) $
    throwError (InvalidRequest "cloudBaseUrl must have a non-empty host")
  let targetMerchantShortId = maybe pathMerchantShortId (ShortId . getShortId) req.merchantShortId
      targetCity = fromMaybe pathCity req.city
  merchant <- findMerchantByShortId targetMerchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id targetCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> targetMerchantShortId.getShortId <> " ,city: " <> show targetCity)
  QMOC.updateCloudConfig (Just req.cloudType) (Just cloudBaseUrl) merchantOpCity.id
  CQMOC.clearCache merchantOpCity
  CQMOC.clearAllCrossCloudProxyCache

  logTagInfo "dashboard -> postMerchantCloudCityUpdate : " $
    merchantOpCity.id.getId <> " -> " <> show req.cloudType

  pure
    Common.MerchantOperatingCityCloudUpdateRes
      { merchantId = merchant.id.getId,
        merchantShortId = merchant.shortId.getShortId,
        merchantOperatingCityId = merchantOpCity.id.getId,
        city = merchantOpCity.city,
        previousCloudType = merchantOpCity.cloudType,
        previousCloudBaseUrl = showBaseUrl <$> merchantOpCity.cloudBaseUrl,
        updatedCloudType = req.cloudType,
        updatedCloudBaseUrl = Just (showBaseUrl cloudBaseUrl)
      }

verifyCloudSwitchPassword :: Text -> Flow ()
verifyCloudSwitchPassword given = do
  expected <-
    asks (.cloudSwitchPassword)
      >>= fromMaybeM (InvalidRequest "Cloud switch is disabled: cloudSwitchPassword is not configured for this app")
  unless (given == expected) $ throwError AccessDenied

---------------------------------------------------------------------
-- Driver wallet (GST collection via the wallet)
---------------------------------------------------------------------

getMerchantConfigDriverWallet :: ShortId DM.Merchant -> Context.City -> Flow Common.DriverWalletConfigRes
getMerchantConfigDriverWallet merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  config <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  -- Top-up and payout enablement, the subscription from the wallet and the minimum's enforcement are the
  -- kernel's, per wallet class (finance_account_config).
  driverWalletClass <- Wallet.walletClassConfig merchant.id.getId merchantOpCityId.getId FAccount.DRIVER
  let dwc = config.driverWalletConfig
      rideGst = config.taxConfig.rideGst
  pure
    Common.DriverWalletConfigRes
      { enableDriverWallet = dwc.enableDriverWallet,
        enableWalletTopup = driverWalletClass.transferInEnabled,
        enableWalletPayout = driverWalletClass.transferOutEnabled,
        forceOnlineLedger = dwc.forceOnlineLedger,
        subscriptionFromWallet = Just driverWalletClass.subscriptionFromBalance,
        enforceMinWalletBalance = Just driverWalletClass.enforceMinBalance,
        allowNegativeBalance = Just driverWalletClass.allowNegativeBalance,
        instantTransferOutEnabled = Just driverWalletClass.instantTransferOutEnabled,
        minTransferOutAmount = Just driverWalletClass.minTransferOutAmount,
        redeemableCutoffDays = (.days) <$> driverWalletClass.redeemableCutoff,
        redeemableCutoffTimeOfDay = (.timeOfDay) =<< driverWalletClass.redeemableCutoff,
        redeemableCutoffTzOffsetSeconds = (.tzOffsetSeconds) <$> driverWalletClass.redeemableCutoff,
        rideCgstPercentage = rideGst.cgstPercentage,
        rideSgstPercentage = rideGst.sgstPercentage,
        rideIgstPercentage = rideGst.igstPercentage
      }

postMerchantConfigDriverWalletMigratePendingDues :: ShortId DM.Merchant -> Context.City -> Flow APISuccess
postMerchantConfigDriverWalletMigratePendingDues merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  config <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  walletSubscriptionCity <- isDriverWalletSubscriptionCity config
  unless walletSubscriptionCity $
    throwError $ InvalidRequest "Turn on subscriptionFromBalance for the city's driver wallet class (finance_account_config) and enableDriverWallet before moving pending dues"
  -- One migration per city at a time (the job releases the slot when it ends).
  started <- WalletDuesMigration.markDuesMigrationRunning merchantOpCityId
  unless started $ throwError $ InvalidRequest "Pending dues are already being moved into the wallets for this city"
  createJobIn @_ @'MigratePendingDuesToWallet (Just merchant.id) (Just merchantOpCityId) 0 $
    MigratePendingDuesToWalletJobData {merchantId = merchant.id, merchantOperatingCityId = merchantOpCityId}
  pure Success

postMerchantConfigDriverWalletAccountClassUpdate :: ShortId DM.Merchant -> Context.City -> Common.DriverWalletAccountClassUpdateReq -> Flow APISuccess
postMerchantConfigDriverWalletAccountClassUpdate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  now <- getCurrentTime
  rows <- QFAC.findAllByMerchantId merchant.id.getId
  let isDriverWalletClass r = r.merchantOperatingCityId == merchantOpCityId.getId && r.accountType == FAccount.Liability && r.counterpartyType == Just FAccount.DRIVER && isNothing r.subLedger
      applyCutoff current
        | req.clearRedeemableCutoff == Just True = Nothing
        | isNothing req.redeemableCutoffDays && isNothing req.redeemableCutoffTimeOfDay && isNothing req.redeemableCutoffTzOffsetSeconds = current
        | otherwise =
          Just
            CutoffSpec
              { days = fromMaybe (maybe 0 (.days) current) req.redeemableCutoffDays,
                timeOfDay = req.redeemableCutoffTimeOfDay <|> (current >>= (.timeOfDay)),
                tzOffsetSeconds = fromMaybe (maybe 0 (.tzOffsetSeconds) current) req.redeemableCutoffTzOffsetSeconds
              }
      applyReq r =
        r
          { DFAC.allowNegativeBalance = fromMaybe r.allowNegativeBalance req.allowNegativeBalance,
            DFAC.transferOutEnabled = fromMaybe r.transferOutEnabled req.transferOutEnabled,
            DFAC.instantTransferOutEnabled = fromMaybe r.instantTransferOutEnabled req.instantTransferOutEnabled,
            DFAC.minTransferOutAmount = fromMaybe r.minTransferOutAmount req.minTransferOutAmount,
            DFAC.redeemableCutoff = applyCutoff r.redeemableCutoff,
            DFAC.updatedAt = now
          }
  case find isDriverWalletClass rows of
    Just row -> QFAC.updateByPrimaryKey (applyReq row)
    Nothing -> do
      newId <- generateGUID
      let defaults = FinanceAccountConfig.defaultAccountConfig
      QFAC.create $
        applyReq
          DFAC.FinanceAccountConfig
            { id = newId,
              merchantId = merchant.id.getId,
              merchantOperatingCityId = merchantOpCityId.getId,
              accountType = FAccount.Liability,
              counterpartyType = Just FAccount.DRIVER,
              subLedger = Nothing,
              allowNegativeBalance = defaults.allowNegativeBalance,
              minRetainedBalance = defaults.minRetainedBalance,
              redeemableCutoff = defaults.redeemableCutoff,
              transferOutEnabled = defaults.transferOutEnabled,
              instantTransferOutEnabled = defaults.instantTransferOutEnabled,
              minTransferOutAmount = defaults.minTransferOutAmount,
              maxTransferOutPerDay = defaults.maxTransferOutPerDay,
              transferOutFee = defaults.transferOutFee,
              transferInEnabled = defaults.transferInEnabled,
              statusCheckIntervalSec = defaults.statusCheckIntervalSec,
              statusCheckMaxAttempts = defaults.statusCheckMaxAttempts,
              pointsConversionRate = defaults.pointsConversionRate,
              autoTransferOut = defaults.autoTransferOut,
              subscriptionFromBalance = Just defaults.subscriptionFromBalance,
              enforceMinBalance = Just defaults.enforceMinBalance,
              createdAt = now,
              updatedAt = now
            }
  FinanceAccountConfig.clearAccountConfigCache merchant.id.getId
  logTagInfo "dashboard -> postMerchantConfigDriverWalletAccountClassUpdate : " (show merchantOpCityId)
  pure Success

getMerchantConfigFareBreakup :: ShortId DM.Merchant -> Context.City -> Flow Common.FareBreakupConfigRes
getMerchantConfigFareBreakup merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  config <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  pure Common.FareBreakupConfigRes {config = A.toJSON <$> config.customerPayableFareBreakupSubItemsConfig}

postMerchantConfigFareBreakupUpdate :: ShortId DM.Merchant -> Context.City -> Common.FareBreakupConfigUpdateReq -> Flow APISuccess
postMerchantConfigFareBreakupUpdate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  mbSubItemsConfig <- forM req.config $ \val ->
    either (throwError . InvalidRequest) pure (decodeFareBreakupSubItemsConfig val)
  QTC.updateCustomerPayableFareBreakupSubItemsConfig mbSubItemsConfig merchantOpCityId
  CQTC.clearCache merchantOpCityId
  invalidateConfigInMem LYT.TransporterConfig
  logTagInfo "dashboard -> postMerchantConfigFareBreakupUpdate : " (show merchantOpCityId)
  pure Success

decodeFareBreakupSubItemsConfig :: A.Value -> Either Text [DTCExtra.FareBreakupNode]
decodeFareBreakupSubItemsConfig val = case DAT.ifromJSON val of
  DAT.IError path err -> Left ("config does not match the fare breakup shape: " <> T.pack (DAT.formatError path err))
  DAT.ISuccess subItems -> Right subItems

getMerchantConfigWalletItemGroups :: ShortId DM.Merchant -> Context.City -> Flow Common.WalletItemGroupsConfigRes
getMerchantConfigWalletItemGroups merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  config <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  pure
    Common.WalletItemGroupsConfigRes
      { config = A.toJSON <$> config.walletItemGroupsConfig,
        dashboardConfig = A.toJSON <$> config.walletItemGroupsDashboardConfig
      }

postMerchantConfigWalletItemGroupsUpdate :: ShortId DM.Merchant -> Context.City -> Common.WalletItemGroupsConfigUpdateReq -> Flow APISuccess
postMerchantConfigWalletItemGroupsUpdate merchantShortId opCity req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let decodeOrThrow = traverse (either (throwError . InvalidRequest) pure . decodeWalletItemGroupsConfig)
  mbConfig <- decodeOrThrow req.config
  mbDashboardConfig <- decodeOrThrow req.dashboardConfig
  QTC.updateWalletItemGroupsConfig mbConfig mbDashboardConfig merchantOpCityId
  CQTC.clearCache merchantOpCityId
  invalidateConfigInMem LYT.TransporterConfig
  logTagInfo "dashboard -> postMerchantConfigWalletItemGroupsUpdate : " (show merchantOpCityId)
  pure Success

decodeWalletItemGroupsConfig :: A.Value -> Either Text [DTCExtra.WalletItemGroupNode]
decodeWalletItemGroupsConfig val = case DAT.ifromJSON val of
  DAT.IError path err -> Left ("config does not match the wallet item groups shape: " <> T.pack (DAT.formatError path err))
  DAT.ISuccess groups
    | any (T.null . T.strip . (.key)) groups -> Left "every wallet item group needs a key"
    | not (null nested) -> Left ("wallet item groups take reference types only, not sub items: " <> T.intercalate ", " nested)
    | not (null repeated) -> Left ("reference types listed under more than one group: " <> T.intercalate ", " repeated)
    | otherwise -> Right groups
    where
      nested = [key | SubItems.FareBreakupNode key (SubItems.SubItems _) <- groups]
      refs = concat [tags | SubItems.FareBreakupNode _ (SubItems.FareTags tags) <- groups]
      repeated = DL.nub (refs DL.\\ DL.nub refs)
