{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
module SharedLogic.DriverOnboarding.OnboardingComms
  ( setOnboardingAs,
    setOnboardingAsWithoutLock,
    chooseOnboardingAs,
    guardFleetMovesDriver,
    resetOnboardingAsIfNoFleet,
    notifyOnFleetOwnerChange,
    UnlinkInitiator (..),
    notifyOnDriverFleetUnlink,
    notifyOnDriverFleetLink,
    isFleetDriver,
    notifyOnVehicleFleetUnlink,
    notifyFlagChanges,
  )
where

import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as DomainRC
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (DriverPushKey (..), TranslationKey (..))
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Notification.Interface.Types as Notification
import Kernel.External.Types (Language (..))
import Kernel.Prelude
import Kernel.Types.Forkable (Forkable, fork)
import Kernel.Types.Id
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.DashboardAlert as SDA
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import SharedLogic.DriverOnboarding.OnboardingFlags.Types
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.Queries.DriverInformationExtra as QDIExtra
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Person as QPerson
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as TN

driverOnboardingAsChangedKey :: DriverPushKey
driverOnboardingAsChangedKey = DriverPush_Driver_OnboardingAsChanged

fleetOwnerDriverOnboardingAsChangedKey :: DriverPushKey
fleetOwnerDriverOnboardingAsChangedKey = DriverPush_FleetOwner_DriverOnboardingAsChanged

driverFleetOwnerChangedKey :: DriverPushKey
driverFleetOwnerChangedKey = DriverPush_Driver_FleetOwnerChanged

fleetOwnerDriverAddedKey :: DriverPushKey
fleetOwnerDriverAddedKey = DriverPush_FleetOwner_DriverAdded

fleetOwnerDriverRemovedKey :: DriverPushKey
fleetOwnerDriverRemovedKey = DriverPush_FleetOwner_DriverRemoved

driverUnlinkFromFleetKey :: DriverPushKey
driverUnlinkFromFleetKey = DriverPush_FleetOwner_DriverUnlinked

fleetOwnerDriverLeftKey :: DriverPushKey
fleetOwnerDriverLeftKey = DriverPush_FleetOwner_DriverLeft

driverRemovedFromFleetKey :: DriverPushKey
driverRemovedFromFleetKey = DriverPush_Driver_RemovedFromFleet

driverAddedToFleetKey :: DriverPushKey
driverAddedToFleetKey = DriverPush_Driver_AddedToFleet

driverLeftFleetKey :: DriverPushKey
driverLeftFleetKey = DriverPush_Driver_LeftFleet

fleetOwnerVehicleUnlinkedKey :: DriverPushKey
fleetOwnerVehicleUnlinkedKey = DriverPush_FleetOwner_VehicleUnlinked

fleetVehicleUnlinkedKey :: DriverPushKey
fleetVehicleUnlinkedKey = DriverPush_Driver_VehicleUnlinked

driverDeclinedFleetInviteKey :: DriverPushKey
driverDeclinedFleetInviteKey = DriverPush_Driver_DeclinedFleetInvite

fleetOwnerDriverDeclinedInviteKey :: DriverPushKey
fleetOwnerDriverDeclinedInviteKey = DriverPush_FleetOwner_DriverDeclinedInvite

setOnboardingAs :: (OnboardingFlow m r, Forkable m) => DTC.TransporterConfig -> SGuard.Actor -> DP.Person -> DI.OnboardingAs -> m ()
setOnboardingAs transporterConfig actor driver onboardingAs = setOnboardingAsHelper transporterConfig actor driver onboardingAs True False

-- | For callers already inside the driver's onboarding guard: the guard's lock isn't re-entrant,
--   so this skips the guard (and its recompute, which the caller's guard runs).
setOnboardingAsWithoutLock :: (OnboardingFlow m r, Forkable m) => DTC.TransporterConfig -> DP.Person -> DI.OnboardingAs -> m ()
setOnboardingAsWithoutLock transporterConfig driver onboardingAs = setOnboardingAsHelper transporterConfig SGuard.None driver onboardingAs False False

chooseOnboardingAs :: (OnboardingFlow m r, Forkable m) => DTC.TransporterConfig -> SGuard.Actor -> DP.Person -> DI.OnboardingAs -> m ()
chooseOnboardingAs transporterConfig actor driver onboardingAs = setOnboardingAsHelper transporterConfig actor driver onboardingAs True True

guardFleetMovesDriver :: OnboardingFlow m r => DTC.TransporterConfig -> SGuard.Actor -> DP.Person -> m ()
guardFleetMovesDriver transporterConfig actor driver = do
  mbOnboardingAs <- ((.onboardingAs) =<<) <$> QDIExtra.findById (cast driver.id)
  unless (mbOnboardingAs == Just DI.FLEET_DRIVER) $
    SGuard.guardOnboardingAction transporterConfig actor SGuard.SetOnboardingAs (SGuard.TargetDriver driver.id)

setOnboardingAsHelper :: (OnboardingFlow m r, Forkable m) => DTC.TransporterConfig -> SGuard.Actor -> DP.Person -> DI.OnboardingAs -> Bool -> Bool -> m ()
setOnboardingAsHelper transporterConfig actor driver onboardingAs locked chosen = do
  mbCurrent <- ((.onboardingAs) =<<) <$> QDIExtra.findById (cast driver.id)
  -- Same type again: no write and no push, but the guard still runs for its recompute.
  let onboardingAsUnchanged = mbCurrent == Just onboardingAs
  endFleetAssociationsOnLeavingFleetDriver mbCurrent
  guarded actor SGuard.SetOnboardingAs $
    unless (onboardingAsUnchanged && not chosen) $ do
      QDIExtra.updateOnboardingAs (Just onboardingAs) (chosen && onboardingAs == DI.FLEET_DRIVER) (cast driver.id)
  unless onboardingAsUnchanged $
    fork "Onboarding as changed notification" $ do
      notifyOnOnboardingAsChange driver onboardingAs
  where
    guarded guardActor verb body
      | locked = SGuard.withOnboardingAction transporterConfig guardActor verb (SGuard.TargetDriver driver.id) body
      | otherwise = body
    endFleetAssociationsOnLeavingFleetDriver mbCurrent =
      when (onboardingAs /= DI.FLEET_DRIVER) $ do
        when (mbCurrent == Just DI.FLEET_DRIVER) $ do
          associations <- QFDA.findAllByDriverIdWithStatus driver.id
          forM_ associations $ \association ->
            guarded (SGuard.ActorFleetAndDriver (Id association.fleetOwnerId) driver.id) SGuard.UnlinkFromFleet $ do
              when association.isActive $
                DomainRC.endRCAssociationsAndRemoveVehicle transporterConfig (DomainRC.FleetRC association.fleetOwnerId) driver.id
              QFDA.endFleetDriverAssociation association.fleetOwnerId association.driverId
              -- findAllByDriverIdWithStatus returns unexpired rows regardless of isActive, and
              -- only active ones are counted in ACTIVE_DRIVER_COUNT -- so decrement just for those,
              -- otherwise ending a pending invite would push the fleet owner's count below reality.
              when (association.isActive && transporterConfig.analyticsConfig.enableFleetOperatorDashboardAnalytics) $
                Analytics.decrementFleetOwnerAnalyticsActiveDriverCount transporterConfig (Just association.fleetOwnerId) association.driverId
              fork "Driver fleet unlink notification" $
                notifyOnDriverFleetUnlink driver.merchantOperatingCityId driver association.fleetOwnerId ByDriver

resetOnboardingAsIfNoFleet :: (OnboardingFlow m r, Forkable m) => DTC.TransporterConfig -> Id DP.Person -> m ()
resetOnboardingAsIfNoFleet transporterConfig driverId = do
  associations <- QFDA.findAllByDriverIdWithStatus driverId
  when (null associations) $ do
    mbFleetSeeker <- ((.fleetSeeker) =<<) <$> QDIExtra.findById (cast driverId)
    unless (transporterConfig.lookingForFleetSupported == Just True && fromMaybe True mbFleetSeeker) $ do
      mbDriver <- QPerson.findById driverId
      whenJust mbDriver $ \driver ->
        setOnboardingAs transporterConfig SGuard.None driver DI.INDIVIDUAL

notifyOnOnboardingAsChange :: OnboardingFlow m r => DP.Person -> DI.OnboardingAs -> m ()
notifyOnOnboardingAsChange driver onboardingAs = do
  let merchantOpCityId = driver.merchantOperatingCityId
      driverName = mkDriverName driver
      -- The onboarding mode is named in each reader's language.
      dynamicParams recipient = do
        onboardingAsName <- fromMaybe (show onboardingAs) . storedText <$> CQTranslations.findTextByKey (Just merchantOpCityId) (fromMaybe ENGLISH recipient.language) (OnboardingAs_Name onboardingAs)
        pure [("driverName", driverName), ("onboardingAs", onboardingAsName)]
      entityData =
        TN.OnboardingChangeEntityData
          { driverId = driver.id.getId,
            driverName = driverName,
            fleetOwnerId = Nothing,
            onboardingAs = Just (show onboardingAs)
          }
  mbDriverInfo <- QDIExtra.findById (cast driver.id)
  mbFleetOwner <- findActiveFleetOwner driver.id
  when (maybe False (.enabled) mbDriverInfo || isJust mbFleetOwner) $ do
    case (onboardingAs, mbFleetOwner) of
      -- A driver who became a fleet driver with a fleet is told which fleet, in place of the type change.
      (DI.FLEET_DRIVER, Just fleetOwner) -> notifyOnDriverFleetLink merchantOpCityId driver fleetOwner.id.getId
      _ -> do
        driverParams <- dynamicParams driver
        TN.notifyDriverOnMerchantPN merchantOpCityId driver driverOnboardingAsChangedKey Notification.DRIVER_NOTIFY driverParams entityData
    whenJust mbFleetOwner $ \fleetOwner -> do
      fleetOwnerParams <- dynamicParams fleetOwner
      TN.notifyFleetOwnerOnMerchantPN merchantOpCityId fleetOwner fleetOwnerDriverOnboardingAsChangedKey Notification.DRIVER_NOTIFY fleetOwnerParams entityData

notifyOnFleetOwnerChange :: OnboardingFlow m r => Id DMOC.MerchantOperatingCity -> DP.Person -> DP.Person -> Maybe DP.Person -> m ()
notifyOnFleetOwnerChange merchantOpCityId driver newFleetOwner mbOldFleetOwner = do
  let driverName = mkDriverName driver
      dynamicParams =
        [ ("driverName", driverName),
          ("newFleetOwnerName", newFleetOwner.firstName),
          ("oldFleetOwnerName", maybe "" (.firstName) mbOldFleetOwner)
        ]
      entityData =
        TN.OnboardingChangeEntityData
          { driverId = driver.id.getId,
            driverName = driverName,
            fleetOwnerId = Just newFleetOwner.id.getId,
            onboardingAs = Nothing
          }
  whenJust mbOldFleetOwner $ \oldFleetOwner -> do
    TN.notifyDriverOnMerchantPN merchantOpCityId driver driverFleetOwnerChangedKey Notification.DRIVER_NOTIFY dynamicParams entityData
    TN.notifyFleetOwnerOnMerchantPN merchantOpCityId newFleetOwner fleetOwnerDriverAddedKey Notification.DRIVER_NOTIFY dynamicParams entityData
    TN.notifyFleetOwnerOnMerchantPN merchantOpCityId oldFleetOwner fleetOwnerDriverRemovedKey Notification.DRIVER_NOTIFY dynamicParams entityData

data UnlinkInitiator = ByFleetOwner | ByDriver | ByAdmin | ByDriverConsentDecline
  deriving (Show, Eq)

notifyOnDriverFleetUnlink :: OnboardingFlow m r => Id DMOC.MerchantOperatingCity -> DP.Person -> Text -> UnlinkInitiator -> m ()
notifyOnDriverFleetUnlink merchantOpCityId driver fleetOwnerId initiator = do
  mbFleetOwner <- QPerson.findById (Id fleetOwnerId)
  driverNo <- maybe (pure "unknown") decrypt driver.mobileNumber
  let driverName = mkDriverName driver
      dynamicParams =
        [ ("driverName", driverName),
          ("driverNo", driverNo),
          ("fleetName", maybe "" mkDriverName mbFleetOwner)
        ]
      entityData =
        TN.FleetUnlinkEntityData
          { driverId = Just driver.id.getId,
            driverName = Just driverName,
            fleetOwnerId = Just fleetOwnerId,
            vehicleNo = Nothing
          }
      (driverKey, fleetOwnerKey) = case initiator of
        ByDriver -> (driverLeftFleetKey, fleetOwnerDriverLeftKey)
        ByDriverConsentDecline -> (driverDeclinedFleetInviteKey, fleetOwnerDriverDeclinedInviteKey)
        _ -> (driverRemovedFromFleetKey, driverUnlinkFromFleetKey)
  TN.notifyDriverOnMerchantPN merchantOpCityId driver driverKey Notification.DRIVER_NOTIFY dynamicParams entityData
  whenJust mbFleetOwner $ \fleetOwner ->
    TN.notifyFleetOwnerOnMerchantPN merchantOpCityId fleetOwner fleetOwnerKey Notification.DRIVER_UNLINK_FROM_FLEET dynamicParams entityData

-- | Whether the driver is a fleet driver already: setting FLEET_DRIVER again changes nothing and sends no push,
--   so a caller linking such a driver sends 'notifyOnDriverFleetLink' itself.
isFleetDriver :: OnboardingFlow m r => Id DP.Person -> m Bool
isFleetDriver driverId = (== Just DI.FLEET_DRIVER) . ((.onboardingAs) =<<) <$> QDIExtra.findById (cast driverId)

-- | Tells the driver which fleet they were added to. With no row for the city, the English text below is sent.
notifyOnDriverFleetLink :: OnboardingFlow m r => Id DMOC.MerchantOperatingCity -> DP.Person -> Text -> m ()
notifyOnDriverFleetLink merchantOpCityId driver fleetOwnerId = do
  mbFleetOwner <- QPerson.findById (Id fleetOwnerId)
  driverNo <- maybe (pure "unknown") decrypt driver.mobileNumber
  let driverName = mkDriverName driver
      fleetOwnerName = maybe "" mkDriverName mbFleetOwner
      dynamicParams =
        [ ("driverName", driverName),
          ("driverNo", driverNo),
          ("fleetOwnerName", fleetOwnerName)
        ]
      entityData =
        TN.OnboardingChangeEntityData
          { driverId = driver.id.getId,
            driverName = driverName,
            fleetOwnerId = Just fleetOwnerId,
            onboardingAs = Just (show DI.FLEET_DRIVER)
          }
  -- Sent only to merchants that have a DRIVER_ADDED_TO_FLEET row: no built-in fallback text.
  TN.notifyDriverOnMerchantPN merchantOpCityId driver driverAddedToFleetKey Notification.DRIVER_NOTIFY dynamicParams entityData

notifyOnVehicleFleetUnlink :: OnboardingFlow m r => Id DMOC.MerchantOperatingCity -> Text -> Maybe Text -> [DP.Person] -> m ()
notifyOnVehicleFleetUnlink merchantOpCityId vehicleNo mbFleetOwnerId drivers = do
  mbFleetOwner <- maybe (pure Nothing) (QPerson.findById . Id) mbFleetOwnerId
  let mkParams mbDriver =
        [ ("vehicleNo", vehicleNo),
          ("driverName", maybe "" mkDriverName mbDriver),
          ("fleetName", maybe "" mkDriverName mbFleetOwner)
        ]
      mkEntityData mbDriver =
        TN.FleetUnlinkEntityData
          { driverId = (.id.getId) <$> mbDriver,
            driverName = mkDriverName <$> mbDriver,
            fleetOwnerId = mbFleetOwnerId,
            vehicleNo = Just vehicleNo
          }
  whenJust mbFleetOwner $ \fleetOwner ->
    TN.notifyFleetOwnerOnMerchantPN merchantOpCityId fleetOwner fleetOwnerVehicleUnlinkedKey Notification.DRIVER_NOTIFY (mkParams Nothing) (mkEntityData Nothing)
  forM_ drivers $ \driver ->
    TN.notifyDriverOnMerchantPN merchantOpCityId driver fleetVehicleUnlinkedKey Notification.DRIVER_NOTIFY (mkParams $ Just driver) (mkEntityData $ Just driver)

mkDriverName :: DP.Person -> Text
mkDriverName driver = driver.firstName <> maybe "" (" " <>) driver.lastName

findActiveFleetOwner :: OnboardingFlow m r => Id DP.Person -> m (Maybe DP.Person)
findActiveFleetOwner driverId = do
  mbAssoc <- QFDA.findByDriverId driverId True
  maybe (pure Nothing) (QPerson.findById . Id . (.fleetOwnerId)) mbAssoc

notifyFlagChanges :: OnboardingFlow m r => SDA.AlertActor -> [EntityFlagChange] -> m ()
notifyFlagChanges actor changes =
  forM_ changes $ \change -> do
    let audiences = SDA.audiencesFor actor (maybeToList change.efcFleetOwnerId)
    unless (null audiences) $
      forM_ (flagTransitions change) $ \transition ->
        SDA.notifyOnboardingChange
          audiences
          change.efcEntityType
          change.efcEntityId
          transition.ftAction
          transition.ftParams
          (fromMaybe (Id "system") change.efcFleetOwnerId)
          change.efcMerchantId
          change.efcMerchantOperatingCityId
