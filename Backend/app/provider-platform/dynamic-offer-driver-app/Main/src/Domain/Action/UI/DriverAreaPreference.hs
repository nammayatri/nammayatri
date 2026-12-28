-- | Driver-facing CRUD for the "preferred area" preference.
--
-- The driver picks their preferred area in exactly one of two ways -- painting
-- geohash cells on the map, or dropping a pin and growing a radius. The two are
-- mutually exclusive, which is enforced by the write path clearing the other
-- method's tags in the same update.
--
-- Storage: entirely tags on 'person.driverTag' (see 'SharedLogic.DriverPool.AreaPreference'
-- for the encoding)
module Domain.Action.UI.DriverAreaPreference
  ( getDriverAreaPreferenceGetInfo,
    postDriverAreaPreferenceUpdateInfo,
    getDriverAreaPreferenceList,
    campaignAreaPreference,
    CampaignAreaTrigger (..),
    applyCampaignAreaPreference,
  )
where

import qualified API.Types.UI.DriverAreaPreference as APIT
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Text as T
import qualified Domain.Types.DriverPreferencePolicy as DDPP
import qualified Domain.Types.FleetConfig as Fields
import qualified Domain.Types.GeohashArea as Fields
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.TranslationKeys as TK
import qualified Environment
import EulerHS.Prelude hiding (any, forM_, id, length, map, notElem, null, toList, whenJust)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.IncentiveJourney.Assignment as Fields
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import Lib.IncentiveJourney.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.CachedQueries.Assignment as CQAssignment
import qualified Lib.IncentiveJourney.Storage.Queries.CohortJourneyMappingExtra as QCJMExtra
import Lib.IncentiveJourney.Types.Actor (JourneyActor (DriverActor))
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.DriverPool.AreaPreference as AreaPref
import qualified SharedLogic.DriverPreferencePolicy as DPP
import qualified SharedLogic.FleetDriverSettings as FleetDriverSettings
import qualified SharedLogic.IncentiveJourney.CampaignControlsCache as CampaignControlsCache
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.GeohashArea as CQGA
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as QDriverInfo
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Vehicle as QVehicle
import Tools.Error
import qualified Tools.Fields as Fields

getDriverAreaPreferenceGetInfo ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Environment.Flow APIT.AreaPreferenceInfoRes
  )
getDriverAreaPreferenceGetInfo (mbPersonId, _, merchantOpCityId) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  minCells <- getMinCells merchantOpCityId
  fleetDisablesPreference <- isAreaPreferenceDisabledByFleet merchantOpCityId personId
  mbDriverInfo <- QDriverInfo.findById personId
  mbVehicle <- QVehicle.findById personId
  -- The locks once, and the driver's tags with them applied.
  fleetPolicy <- DPP.resolveDriverLocks person mbDriverInfo merchantOpCityId
  shownTags <- case DPP.DriverRecords person <$> mbDriverInfo <*> mbVehicle of
    Just records -> (.driverTag) <$> DPP.applyPreferenceLocks fleetPolicy records
    Nothing -> pure person.driverTag
  hiddenByCampaign <- isAreaPreferenceHiddenByCampaign merchantOpCityId personId
  let lockedByPolicy = DPP.isLockedOrHidden DDPP.AreaPreference fleetPolicy || hiddenByCampaign
  pure $ buildInfoRes fleetDisablesPreference lockedByPolicy minCells shownTags

postDriverAreaPreferenceUpdateInfo ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    APIT.AreaPreferenceUpdateReq ->
    Environment.Flow APIT.AreaPreferenceInfoRes
  )
postDriverAreaPreferenceUpdateInfo (mbPersonId, _, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  fleetDisablesPreference <- isAreaPreferenceDisabledByFleet merchantOpCityId personId
  when (fleetDisablesPreference && req.enabled == Just True) $
    throwError AreaPreferenceDisabledByFleet
  let sentEnabled = req.enabled <|> (True <$ req.selection)
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- A campaign hiding the setting blocks every change, turning it off included.
  hiddenByCampaign <- isAreaPreferenceHiddenByCampaign merchantOpCityId personId
  when hiddenByCampaign $
    throwError . DriverPreferenceLocked =<< DPP.managedByText merchantOpCityId person TK.ManagedByCampaign
  fleetPolicy <-
    DPP.enforcePreferenceLocks person merchantOpCityId DPP.noPreferenceUpdate {DPP.toggles = [(DDPP.AreaPreference, sentEnabled)]}
  minCells <- getMinCells merchantOpCityId
  mbPref <- mapM (validateSelection merchantOpCityId minCells) req.selection
  let existingTags = fromMaybe [] person.driverTag
      tagsAfterSelection = maybe existingTags (`AreaPref.withAreaSelection` existingTags) mbPref
      -- A locked on/off sent back unchanged keeps the driver's own setting.
      updatedTags = maybe tagsAfterSelection (`AreaPref.withAreaEnabled` tagsAfterSelection) (DPP.valueToSave fleetPolicy DDPP.AreaPreference req.enabled)
  QPerson.updateDriverTag (if null updatedTags then Nothing else Just updatedTags) personId
  let lockedByPolicy = DPP.isLockedOrHidden DDPP.AreaPreference fleetPolicy
  pure $ buildInfoRes fleetDisablesPreference lockedByPolicy minCells (Just updatedTags)

getDriverAreaPreferenceList ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
      Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Environment.Flow [APIT.GeohashAreaItem]
  )
getDriverAreaPreferenceList (_, _, merchantOpCityId) = do
  areas <- CQGA.findAllByMerchantOperatingCity merchantOpCityId
  pure [APIT.GeohashAreaItem {geohash = a.geohash, areaName = a.areaName} | a <- areas]

isAreaPreferenceDisabledByFleet :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> Kernel.Types.Id.Id Domain.Types.Person.Person -> Environment.Flow Bool
isAreaPreferenceDisabledByFleet merchantOpCityId personId =
  maybe False (.disableDriverAreaAndDistancePreference) <$> FleetDriverSettings.getDriverFleetAutoAssignConfig personId merchantOpCityId

getMinCells ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m Int
getMinCells merchantOpCityId = do
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  pure $ fromMaybe AreaPref.minSelectableCellsDefault transporterConfig.areaPreferenceMinCells

-- | Reject selections that could never match anything, rather than silently
-- storing a preference that makes the driver invisible to every ride.
validateSelection ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Int ->
  APIT.AreaPreferenceSelection ->
  m AreaPref.DriverAreaPreference
validateSelection merchantOpCityId minCells = \case
  APIT.SelectGeohashCells rawCells -> do
    let cells = filter (not . T.null) (map T.strip rawCells)
    when (length cells < minCells) $
      throwError (InvalidRequest $ "At least " <> show minCells <> " geohash cells must be selected")
    configuredAreas <- CQGA.findAllByMerchantOperatingCity merchantOpCityId
    let areaNameByGeohash = HashMap.fromList [(a.geohash, a.areaName) | a <- configuredAreas]
    when (any (`notElem` HashMap.keys areaNameByGeohash) cells) $
      throwError (InvalidRequest "One or more selected geohash cells are not configured for this city")
    pure $ AreaPref.PreferredGeohashCells [(c, HashMap.lookup c areaNameByGeohash) | c <- cells]
  APIT.SelectRadiusArea sel -> do
    when (sel.radiusMeters <= Meters 0) $ throwError (InvalidRequest "Radius must be greater than zero")
    pure $ AreaPref.PreferredRadius sel.center sel.radiusMeters

-- Campaign areas: an entry {"feature":"AreaPreference","enableIn":..,"config":{"cells":[geohash..],"hideFromDriver":..}}
-- in a campaign's controlFeatures.

data AreaPreferenceEntry = AreaPreferenceEntry
  { enableIn :: Maybe Mg.ControlFeatureEnableIn,
    config :: AreaPreferenceConfig
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON)

data AreaPreferenceConfig = AreaPreferenceConfig
  { cells :: Maybe [Text],
    hideFromDriver :: Maybe Bool
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON)

areaPreferenceEntries :: Maybe A.Value -> A.Result [AreaPreferenceEntry]
areaPreferenceEntries controlFeatures =
  traverse
    (A.fromJSON . A.Object)
    [ entry
      | Just (A.Array entries) <- [controlFeatures],
        A.Object entry <- toList entries,
        KM.lookup "feature" entry == Just "AreaPreference"
    ]

-- | The campaign's cells, validated like a driver's own cell pick (400 when bad); no cells = no areas.
campaignAreaPreference ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Maybe A.Value ->
  m (Maybe AreaPref.DriverAreaPreference)
campaignAreaPreference merchantOpCityId controlFeatures =
  case areaPreferenceEntries controlFeatures of
    A.Error err -> throwError (InvalidRequest $ "Invalid AreaPreference control feature: " <> T.pack err)
    A.Success [] -> pure Nothing
    A.Success [entry] ->
      forM (mfilter (not . null) entry.config.cells) $ \cells -> do
        minCells <- getMinCells merchantOpCityId
        validateSelection merchantOpCityId minCells (APIT.SelectGeohashCells cells)
    A.Success _ -> throwError (InvalidRequest "A campaign can have only one AreaPreference entry")

-- | Enrolment writes the cells; opt-in (and re-assigning an active member) re-writes them only for a campaign that
-- hides them all day (the driver can't have changed them), so a failed or skipped enrolment write still lands.
data CampaignAreaTrigger = OnEnrolment | OnOptIn

-- | Written once when drivers join; a failing driver is logged and skipped so the rest still get it.
applyCampaignAreaPreference ::
  (BeamFlow m r, MonadFlow m, CacheFlow m r, EsqDBFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  CampaignAreaTrigger ->
  Kernel.Types.Id.Id DCJM.CohortJourneyMapping ->
  [Kernel.Types.Id.Id Domain.Types.Person.Person] ->
  m ()
applyCampaignAreaPreference trigger cjmId driverIds = do
  -- Never throws: the driver has already joined, so a bad campaign config is only logged.
  campaign <- withTryCatch "applyCampaignAreaPreference" $ do
    mbCjm <- QCJMExtra.findCohortJourneyMappingById cjmId
    fmap join . forM (mfilter (applies . (.controlFeatures)) mbCjm) $ \cjm ->
      fmap (cjm.merchantOperatingCityId,)
        <$> campaignAreaPreference (Kernel.Types.Id.cast cjm.merchantOperatingCityId) cjm.controlFeatures
  mbPref <- either (\err -> Nothing <$ logError (logPrefix <> "unreadable: " <> show err)) pure campaign
  whenJust mbPref $ \(cityId, pref) -> forM_ driverIds $ \driverId -> do
    result <- withTryCatch "applyCampaignAreaPreference" $ do
      person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      let tags = fromMaybe [] person.driverTag
          updated = AreaPref.withAreaEnabled True (AreaPref.withAreaSelection pref tags)
          inCampaignCity = person.merchantOperatingCityId.getId == cityId.getId
      unless inCampaignCity $
        logInfo $ logPrefix <> "skipped: driver " <> driverId.getId <> " not in the campaign's city"
      when (inCampaignCity && updated /= tags) $ do
        QPerson.updateDriverTag (Just updated) driverId
        logInfo $ logPrefix <> "written for driver " <> driverId.getId
    whenLeft result $ \err ->
      logError $ logPrefix <> "failed for driver " <> driverId.getId <> ": " <> show err
  where
    logPrefix = "Campaign " <> cjmId.getId <> " area preference "
    applies controlFeatures = case trigger of
      OnEnrolment -> True
      OnOptIn -> case areaPreferenceEntries controlFeatures of
        -- Only an all-day hide: with a milestone-hours hide the driver can edit outside it, so don't overwrite.
        A.Success entries -> any (\e -> e.config.hideFromDriver == Just True && e.enableIn == Just Mg.AllDay) entries
        A.Error _ -> False

-- | Any enrolment (OptIn invites included, opted in or not) hides area preference until membership / campaign
-- end while its entry's window is open (city-local time). Reads memberships, not the IJCampaign tag: tags are lazy.
isAreaPreferenceHiddenByCampaign ::
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Types.Id.Id Domain.Types.Person.Person ->
  Environment.Flow Bool
isAreaPreferenceHiddenByCampaign merchantOpCityId personId = do
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  now <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  memberships <- CQAssignment.findMembershipsByUserId DriverActor (Kernel.Types.Id.cast personId) now
  -- Only this city's campaigns: a pending invite from the driver's previous city must not hide the setting here.
  let inCity = filter ((== Kernel.Types.Id.cast merchantOpCityId) . (.cohortJourneyMapping.merchantOperatingCityId)) memberships
  campaigns <- catMaybes <$> mapM (CampaignControlsCache.getCampaignControls . (.cohortJourneyMapping.id)) inCity
  pure $ any (hides now) campaigns
  where
    hides now c =
      c.enabled && now < c.campaignEndDate
        && case areaPreferenceEntries c.controlFeatures of
          A.Success entries -> any (hidesNow now c) entries
          A.Error _ -> False
    hidesNow now c entry =
      entry.config.hideFromDriver == Just True
        && Mg.isControlFeatureActive (fromMaybe Mg.TimeBound entry.enableIn) now c.timeBounds

-- | Reconstruct the response purely from the driver's tag list -- no DB lookup
-- needed at read time, since cell tags already carry their area name as the
-- tag value. minCells is threaded in rather than refetched here, since both
-- callers already have it (from getMinCells).
buildInfoRes :: Bool -> Bool -> Int -> Maybe [LYT.TagNameValueExpiry] -> APIT.AreaPreferenceInfoRes
buildInfoRes fleetDisablesPreference lockedByPolicy minCells mbTags =
  case AreaPref.driverAreaPreferenceFromTags (fromMaybe [] mbTags) of
    Nothing -> APIT.AreaPreferenceInfoRes {selectedGeohashAreas = [], radiusArea = Nothing, minCells = minCells, enabled = enabled, lockedByFleet = locked}
    Just (AreaPref.PreferredRadius center radiusMeters) ->
      APIT.AreaPreferenceInfoRes
        { selectedGeohashAreas = [],
          radiusArea = Just APIT.RadiusAreaSelection {center = center, radiusMeters = radiusMeters},
          minCells = minCells,
          enabled = enabled,
          lockedByFleet = locked
        }
    Just (AreaPref.PreferredGeohashCells cells) ->
      APIT.AreaPreferenceInfoRes
        { selectedGeohashAreas = [APIT.SelectedGeohashArea {geohash = c, areaName = areaName} | (c, areaName) <- cells],
          radiusArea = Nothing,
          minCells = minCells,
          enabled = enabled,
          lockedByFleet = locked
        }
  where
    enabled = not fleetDisablesPreference && AreaPref.isAreaPreferenceEnabled (fromMaybe [] mbTags)
    locked = Just (fleetDisablesPreference || lockedByPolicy)
