{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Internal.ReportIssue where

import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.Person as DP
import Domain.Types.Ride
import Domain.Types.ServiceTierType
import Environment
import qualified IssueManagement.Common as ICommon
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.BehaviorTracker.Recorder as BTRecorder
import qualified Lib.BehaviorTracker.Types as BTT
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.AcUpgrade as AcUpgrade
import SharedLogic.BehaviourManagement.IssueBreach (IssueBreachType (..))
import qualified SharedLogic.BehaviourManagement.IssueBreach as Fields
import qualified SharedLogic.BehaviourManagement.IssueBreachMitigation as IBM
import qualified SharedLogic.BehaviourManagement.RecordOffence as RecordOffence
import SharedLogic.BehaviourManagement.RideFacts (mkRideFacts)
import SharedLogic.DriverOnboarding
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields

reportIssue :: Id Ride -> ICommon.IssueReportType -> Maybe Text -> Flow APISuccess
reportIssue rideId issueType apiKey = do
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  booking <- runInReplica $ QBookingLite.findByIdLite ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  merchant <- QM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  -- The events-window '1' (and the judge's pending mark) is written in a fork that never throws, so
  -- it can't slow or fail this request, and a failure of an old counter below can't stop it.
  whenJust (issueDomain issueType) $ \domain ->
    fork "RF record offence" $ RecordOffence.recordOffence domain (mkRideFacts ride booking.vehicleServiceTier)
  -- Only the old counters below; consequences are decided by the judge, never here.
  case issueType of
    -- An AC complaint on a non-AC ride (the rider didn't pay for AC) doesn't count against the driver's AC score
    -- where riders can ask for AC; elsewhere the complaint counts as it always did.
    ICommon.AC_RELATED_ISSUE -> do
      notAcRide <- if ride.isAirConditioned == Just False then AcUpgrade.acUpgradeEnabledFor ride.merchantOperatingCityId booking.vehicleServiceTier else pure False
      unless notAcRide $ do
        cityVehicleServiceTiers <- CQVST.findAllByMerchantOpCityId ride.merchantOperatingCityId Nothing
        -- Keep old AC restriction logic for backward compat
        incrementDriverAcUsageRestrictionCount cityVehicleServiceTiers ride.merchantOperatingCityId ride.driverId
        BTRecorder.incrementCounterOnly (counterConfigFor 365) BTT.DRIVER ride.driverId.getId "AC_RESTRICTION" BTT.ACTION_COUNT
    ICommon.DRIVER_TOLL_RELATED_ISSUE -> handleTollRelatedIssue ride
    ICommon.SYNC_BOOKING -> pure ()
    ICommon.EXTRA_FARE_MITIGATION -> handleExtraFareMitigation ride booking.vehicleServiceTier
    ICommon.DRUNK_AND_DRIVE_VIOLATION -> handleDrunkAndDriveViolation ride
    ICommon.UNHYGIENIC_VEHICLE -> handleUnhygienicVehicle ride
    ICommon.VEHICLE_UNSAFE -> handleVehicleUnsafe ride
  return Success

-- | The behaviour whose events window a complaint of this type goes to (SYNC_BOOKING: none).
issueDomain :: ICommon.IssueReportType -> Maybe LYT.LogicDomain
issueDomain = \case
  ICommon.AC_RELATED_ISSUE -> Just LYT.AC_RESTRICTION_BEHAVIOR
  ICommon.DRIVER_TOLL_RELATED_ISSUE -> Just LYT.TOLL_ISSUE_BEHAVIOR
  ICommon.EXTRA_FARE_MITIGATION -> Just LYT.ISSUE_BREACH_BEHAVIOR
  ICommon.DRUNK_AND_DRIVE_VIOLATION -> Just LYT.DRUNK_DRIVE_BEHAVIOR
  ICommon.UNHYGIENIC_VEHICLE -> Just LYT.UNHYGIENIC_VEHICLE_BEHAVIOR
  ICommon.VEHICLE_UNSAFE -> Just LYT.VEHICLE_UNSAFE_BEHAVIOR
  ICommon.SYNC_BOOKING -> Nothing

-- | Counter config for the old 'bt:' time counters (an action count only).
counterConfigFor :: Integer -> BTT.CounterConfig
counterConfigFor windowSizeDays = BTT.CounterConfig {windowSizeDays, counters = [BTT.ACTION_COUNT], periods = [], hashTagEntityId = False}

handleTollRelatedIssue :: Ride -> Flow ()
handleTollRelatedIssue ride = do
  driverInfo <- QDI.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  let tollRelatedIssueCount = fromMaybe 0 driverInfo.tollRelatedIssueCount + 1
  -- Keep DB counter for backward compat
  void $ QDI.updateTollRelatedIssueCount (Just tollRelatedIssueCount) ride.driverId
  -- Increment Redis counter for visibility
  -- Toll's old counter keeps its 30-day window (the others use 365). The "window" period is copied from the
  -- original config: incrementCounterOnly reads only windowSizeDays and hashTagEntityId, so it doesn't change the key.
  let tollCounterConfig = BTT.CounterConfig {windowSizeDays = 30, counters = [BTT.ACTION_COUNT], periods = [BTT.mkPeriodConfig "window" 30], hashTagEntityId = False}
  BTRecorder.incrementCounterOnly tollCounterConfig BTT.DRIVER ride.driverId.getId "TOLL_RELATED_ISSUE" BTT.ACTION_COUNT

-- | DEPRECATED, do not set: the old extra-fare counting, which runs only if
-- transporter_config.issue_breach_config is set (it must stay unset). The complaint's '1' in the
-- events window is written by RecordOffence above, whatever this config says. To be removed after
-- the events window is live.
handleExtraFareMitigation :: Ride -> ServiceTierType -> Flow ()
handleExtraFareMitigation ride serviceTierType = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound ride.merchantOperatingCityId.getId)
  let ibConfig = IBM.getIssueBreachConfig EXTRA_FARE_MITIGATION transporterConfig
  let allowedSTiers = ibConfig <&> (.ibAllowedServiceTiers)
  let isRideAllowedForCounting = maybe False (\allowedServiceTiers -> null allowedServiceTiers || serviceTierType `elem` allowedServiceTiers) allowedSTiers
  when isRideAllowedForCounting $
    whenJust ibConfig $ \config -> do
      QDI.updateExtraFareMitigation (pure True) ride.driverId
      -- Keep old counter increment for backward compat
      IBM.incrementIssueBreachCounter EXTRA_FARE_MITIGATION ride.driverId (toInteger config.ibCountWindowSizeInDays)

handleDrunkAndDriveViolation :: Ride -> Flow ()
handleDrunkAndDriveViolation ride = do
  driverInfo <- QDI.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  let drunkAndDriveViolationCount = fromMaybe 0 driverInfo.drunkAndDriveViolationCount + 1
  -- Keep DB counter for backward compat
  void $ QDI.updateDrunkAndDriveViolationCount (Just drunkAndDriveViolationCount) ride.driverId
  -- Increment Redis counter for visibility
  BTRecorder.incrementCounterOnly (counterConfigFor 365) BTT.DRIVER ride.driverId.getId "DRUNK_AND_DRIVE" BTT.ACTION_COUNT

handleUnhygienicVehicle :: Ride -> Flow ()
handleUnhygienicVehicle ride =
  handleVehicleQualityViolation
    ride
    ((.unhygienicVehicleViolationCount))
    QDI.updateUnhygienicVehicleViolationCount
    "UNHYGIENIC_VEHICLE"

handleVehicleUnsafe :: Ride -> Flow ()
handleVehicleUnsafe ride =
  handleVehicleQualityViolation
    ride
    ((.vehicleUnsafeViolationCount))
    QDI.updateVehicleUnsafeViolationCount
    "VEHICLE_UNSAFE"

handleVehicleQualityViolation ::
  Ride ->
  (DI.DriverInformation -> Maybe Int) ->
  (Maybe Int -> Id DP.Person -> Flow ()) ->
  Text ->
  Flow ()
handleVehicleQualityViolation ride getCount updateCount actionType = do
  driverInfo <- QDI.findById ride.driverId >>= fromMaybeM DriverInfoNotFound
  let violationCount = fromMaybe 0 (getCount driverInfo) + 1
  void $ updateCount (Just violationCount) ride.driverId
  BTRecorder.incrementCounterOnly (counterConfigFor 365) BTT.DRIVER ride.driverId.getId actionType BTT.ACTION_COUNT
