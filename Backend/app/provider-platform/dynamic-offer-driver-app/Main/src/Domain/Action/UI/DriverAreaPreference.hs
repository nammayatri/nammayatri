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
  )
where

import qualified API.Types.UI.DriverAreaPreference as APIT
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Text as T
import qualified Domain.Types.DriverPreferencePolicy as DDPP
import qualified Domain.Types.FleetConfig as Fields
import qualified Domain.Types.GeohashArea as Fields
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (any, id, length, map, notElem, null)
import Kernel.Prelude
import Kernel.Types.Common (Meters (..))
import qualified Kernel.Types.Id
import Kernel.Utils.Common (fromMaybeM, throwError)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.DriverPool.AreaPreference as AreaPref
import qualified SharedLogic.DriverPreferencePolicy as DPP
import qualified SharedLogic.FleetDriverSettings as FleetDriverSettings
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
  let lockedByPolicy = DPP.isLockedOrHidden DDPP.AreaPreference fleetPolicy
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
  fleetPolicy <-
    DPP.enforcePreferenceLocks person merchantOpCityId DPP.noPreferenceUpdate {DPP.toggles = [(DDPP.AreaPreference, sentEnabled)]}
  minCells <- getMinCells merchantOpCityId
  mbPref <- mapM (validateSelection merchantOpCityId minCells) req.selection
  let existingTags = fromMaybe [] person.driverTag
      tagsAfterSelection = case mbPref of
        Nothing -> existingTags
        Just pref ->
          let clearedNames = AreaPref.areaPreferenceTagNamesToClear existingTags
              retained = filter (\t -> maybe True (`notElem` clearedNames) (tagNameOf t)) existingTags
              newTags = [LYT.TagNameValueExpiry (name <> "#" <> value) | (name, value) <- AreaPref.tagNamesForSelection pref]
           in retained <> newTags
      -- A locked on/off sent back unchanged keeps the driver's own setting.
      updatedTags = maybe tagsAfterSelection (`setEnabledTag` tagsAfterSelection) (DPP.valueToSave fleetPolicy DDPP.AreaPreference req.enabled)
  QPerson.updateDriverTag (if null updatedTags then Nothing else Just updatedTags) personId
  let lockedByPolicy = DPP.isLockedOrHidden DDPP.AreaPreference fleetPolicy
  pure $ buildInfoRes fleetDisablesPreference lockedByPolicy minCells (Just updatedTags)
  where
    tagNameOf (LYT.TagNameValueExpiry txt) = case T.splitOn "#" txt of
      (name : _) -> Just name
      _ -> Nothing
    setEnabledTag enabled tags =
      filter (\t -> tagNameOf t /= Just AreaPref.areaPreferenceEnabledTagName) tags
        <> [LYT.TagNameValueExpiry (AreaPref.areaPreferenceEnabledTagName <> "#" <> AreaPref.mkEnabledTagValue enabled)]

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
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Environment.Flow Int
getMinCells merchantOpCityId = do
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  pure $ fromMaybe AreaPref.minSelectableCellsDefault transporterConfig.areaPreferenceMinCells

-- | Reject selections that could never match anything, rather than silently
-- storing a preference that makes the driver invisible to every ride.
validateSelection ::
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Int ->
  APIT.AreaPreferenceSelection ->
  Environment.Flow AreaPref.DriverAreaPreference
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
