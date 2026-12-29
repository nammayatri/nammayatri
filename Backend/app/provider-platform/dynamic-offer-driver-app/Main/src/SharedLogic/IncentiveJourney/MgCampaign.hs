{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

-- | Campaign membership via IJCampaign person tag + CJM controlFeatures (in-mem cache).
-- No driver_information / LTS campaign snapshot — rules stay on CJM; tag carries cjmId + expiry.
module SharedLogic.IncentiveJourney.MgCampaign
  ( syncCampaignMembership,
    syncCampaignMembershipBatch,
    clearMgOptedInOnDriverInfo,
    MgPerkSource (..),
    resolveMgPerkSource,
    resolveMgPerkSourceForPerson,
    resolveMgPerkSourceAt,
    resolveMgPerkSourceFromDriverTags,
    extractIjCampaignMemberships,
    isIjCampaignTag,
    campaignControlsFromTags,
    campaignIdsFromTags,
    membershipsFromTags,
    mgForbidsDriverCancellation,
    mgPoolingPriorityValue,
    mgAutoAssignValue,
    mgAutoAssignConfig,
    mgAutoAssignMinFare,
    mgAutoAssignConfigFromSnapshot,
    mgPreferencePolicyValue,
    isAssuredLabelActive,
    inCampaignHours,
    mgSkipBookingOutsideGeo,
    -- Legacy alias used by older call sites during transition.
    syncMgCampaignSnapshot,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AKey
import qualified Data.Aeson.KeyMap as AKM
import Data.List (nubBy)
import qualified Data.Text as T
import qualified Domain.Types as DVST
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.FleetConfig as DFC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as Person
import Domain.Types.TransporterConfig (TransporterConfig (..))
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import "config-pilot" Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.IncentiveJourney.CampaignSync as CampaignSync
import qualified Lib.IncentiveJourney.CampaignTag as CampaignTag
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as IJCommon
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.MgCampaign as MgCampaignSnapshot (MgCampaignSnapshot (..))
import Lib.IncentiveJourney.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Yudhishthira.Tools.Utils as YUtils
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.IncentiveJourney.CampaignControlsCache (CampaignControls (..), getCampaignControls)
import Storage.Beam.IncentiveJourney ()
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PersonExtra as QPersonExtra

data MgPerkSource
  = UseNoCampaign -- no active IJ campaign membership; callers use fleet/driver defaults
  | -- | Membership occupies the perk slot (incl. behaviour-only / empty controlFeatures):
    -- suppress fleet AA / cancel / pooling. Empty controls → driver defaults, not fleet.
    -- perksActive = membership (optedIn + startDate); *PerkActive flags apply enableIn windows.
    CampaignMember
      { snapshot :: Mg.MgCampaignSnapshot,
        perksActive :: Bool,
        cancelPerkActive :: Bool,
        autoAssignPerkActive :: Bool,
        poolingPerkActive :: Bool,
        preferencePolicyPerkActive :: Bool,
        -- | Decided per campaign before merging: one campaign's label never pairs with another's perk.
        assuredLabelActive :: Bool,
        skipBookingOutsideGeoPerkActive :: Bool
      }
  deriving (Show)

-- | Sync / clear IJCampaign tag(s). Just payload upserts one CJM membership; Nothing clears all.
syncCampaignMembership ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id IJCommon.Person ->
  Maybe CampaignSync.CampaignHotPathSync ->
  m ()
syncCampaignMembership personId mbPayload = do
  let driverId = cast personId :: Id Person.Person
  case mbPayload of
    Nothing -> clearIjCampaignTag driverId
    Just payload -> setIjCampaignTag driverId payload.membership payload.validTill

-- | Upsert several Assigned memberships in one person.driverTag write (list ensure).
syncCampaignMembershipBatch ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id IJCommon.Person ->
  [CampaignSync.CampaignHotPathSync] ->
  m ()
syncCampaignMembershipBatch _ [] = pure ()
syncCampaignMembershipBatch personId payloads = do
  let driverId = cast personId :: Id Person.Person
      items = [(p.membership, p.validTill) | p <- payloads]
  setIjCampaignTags driverId items

-- | Legacy name: treat Just snap as membership with that snapshot's fields.
syncMgCampaignSnapshot ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id IJCommon.Person ->
  Maybe Mg.MgCampaignSnapshot ->
  m ()
syncMgCampaignSnapshot personId mbSnap =
  case mbSnap of
    Nothing -> syncCampaignMembership personId Nothing
    Just snap ->
      let membership =
            CampaignTag.CampaignMembership
              { cjmId = snap.cohortJourneyMappingId,
                linkType = if snap.optedIn then DCJM.OptIn else DCJM.Assigned,
                timeBoundKeys = [CampaignTag.timeBoundKeyDaily]
              }
          payload =
            CampaignSync.CampaignHotPathSync
              { membership = membership,
                optedIn = snap.optedIn,
                validTill = snap.validTill,
                snapshot = snap
              }
       in syncCampaignMembership personId (Just payload)

setIjCampaignTag ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id Person.Person ->
  CampaignTag.CampaignMembership ->
  Maybe UTCTime ->
  m ()
setIjCampaignTag driverId membership mbValidTill =
  setIjCampaignTags driverId [(membership, mbValidTill)]

setIjCampaignTags ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id Person.Person ->
  -- | mbValidTill is city-local wall-clock (same convention as UCM.validTill). Converted to
  -- real UTC for tag expiry so filterExpiredTags' (true UTC now) drops perks on time.
  [(CampaignTag.CampaignMembership, Maybe UTCTime)] ->
  m ()
setIjCampaignTags _ [] = pure ()
setIjCampaignTags driverId items = do
  mbPerson <- QPerson.findById driverId
  timeDiffFromUtc <- case mbPerson of
    Nothing -> pure (0 :: Seconds)
    Just person -> do
      mbTc <-
        getOneConfig
          (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId})
          Nothing
      pure $ maybe 0 (.timeDiffFromUtc) mbTc
  let startTags = mbPerson >>= (.driverTag)
      toTagExpiry = fmap (localWallClockToUtc timeDiffFromUtc)
      updated =
        foldl'
          ( \mbTags (membership, mbValidTill) ->
              let tagName = CampaignTag.ijCampaignTagNameFor membership.cjmId
                  tagValue = LYT.TextValue (CampaignTag.encodeMembershipValue membership)
                  newTag = YUtils.mkTagNameValueExpiryAt (LYT.TagName tagName) tagValue (toTagExpiry mbValidTill)
                  withoutLegacy = stripMembershipFromLegacyTag membership.cjmId mbTags
               in Just (YUtils.replaceTagNameValue withoutLegacy newTag)
          )
          startTags
          items
  when (updated /= startTags) $
    QPersonExtra.updateDriverTag updated driverId

-- | UCM / CJM store city-local wall-clock as UTCTime. Tag expiry + filterExpiredTags' use real UTC.
localWallClockToUtc :: Seconds -> UTCTime -> UTCTime
localWallClockToUtc timeDiffFromUtc =
  addUTCTime (negate $ secondsToNominalDiffTime timeDiffFromUtc)

clearIjCampaignTag ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id Person.Person ->
  m ()
clearIjCampaignTag driverId = do
  mbPerson <- QPerson.findById driverId
  case mbPerson >>= (.driverTag) of
    Nothing -> pure ()
    Just tags -> do
      let remaining = filter (not . isIjCampaignTag) tags
      QPersonExtra.updateDriverTag (if null remaining then Nothing else Just remaining) driverId

-- | Remove one CJM tag (keeps other campaigns). Returns True if it was present.
clearMgOptedInOnDriverInfo ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id IJCommon.Person ->
  Id DCJM.CohortJourneyMapping ->
  m Bool
clearMgOptedInOnDriverInfo personId cjmId = do
  let driverId = cast personId :: Id Person.Person
  mbPerson <- QPerson.findById driverId
  case mbPerson >>= (.driverTag) of
    Nothing -> pure False
    Just tags -> do
      let memberships = membershipsFromTags tags
          matched = any (\m -> m.cjmId == cjmId.getId) memberships
      when matched $ do
        let perCjmName = CampaignTag.ijCampaignTagNameFor cjmId.getId
            withoutPerCjm = YUtils.removeTagName (Just tags) (LYT.TagNameValue perCjmName)
            withoutLegacy = fromMaybe [] $ stripMembershipFromLegacyTag cjmId.getId (Just withoutPerCjm)
        QPersonExtra.updateDriverTag (if null withoutLegacy then Nothing else Just withoutLegacy) driverId
      pure matched

isIjCampaignTag :: LYT.TagNameValueExpiry -> Bool
isIjCampaignTag tag =
  case T.splitOn "#" (LYT.getTagNameValueExpiry tag) of
    (name : _) -> CampaignTag.isIjCampaignTagName name
    _ -> False

stripMembershipFromLegacyTag :: Text -> Maybe [LYT.TagNameValueExpiry] -> Maybe [LYT.TagNameValueExpiry]
stripMembershipFromLegacyTag cjmId mbTags =
  case mbTags of
    Nothing -> Nothing
    Just tags ->
      Just $
        concatMap
          ( \tag ->
              case T.splitOn "#" (LYT.getTagNameValueExpiry tag) of
                (name : value : rest)
                  | name == CampaignTag.ijCampaignTagName ->
                    let kept = filter (\m -> m.cjmId /= cjmId) (CampaignTag.decodeMembershipsFromTagValue value)
                     in if null kept
                          then []
                          else
                            let newValue = T.intercalate "&" (map CampaignTag.encodeLegacyMembershipValue kept)
                                expirySuffix = case rest of
                                  (e : _) | not (T.null e) -> "#" <> e
                                  _ -> ""
                             in [LYT.TagNameValueExpiry (name <> "#" <> newValue <> expirySuffix)]
                _ -> [tag]
          )
          tags

membershipsFromTags :: [LYT.TagNameValueExpiry] -> [CampaignTag.CampaignMembership]
membershipsFromTags =
  nubBy (\a b -> a.cjmId == b.cjmId)
    . concatMap
      ( \tag ->
          case T.splitOn "#" (LYT.getTagNameValueExpiry tag) of
            (name : value : _)
              | CampaignTag.isIjCampaignTagName name ->
                CampaignTag.decodeMembershipsFromTag name value
            _ -> []
      )

-- | Controls of the enabled campaigns in these tags.
campaignControlsFromTags :: BeamFlow m r => UTCTime -> [LYT.TagNameValueExpiry] -> m [CampaignControls]
campaignControlsFromTags now tags = do
  mbControls <- forM (campaignIdsFromTags now tags) $ \cjmId -> getCampaignControls (Id cjmId)
  pure $ filter (.enabled) (catMaybes mbControls)

-- | The campaigns of the tags not yet expired.
campaignIdsFromTags :: UTCTime -> [LYT.TagNameValueExpiry] -> [Text]
campaignIdsFromTags now tags = map (.cjmId) (membershipsFromTags (YUtils.filterExpiredTags' now tags))

-- | Resolve from converted driverTags JSON (allocator hot path). Merges multi-campaign tags.
resolveMgPerkSourceFromDriverTags ::
  (BeamFlow m r, EsqDBFlow m r, CacheFlow m r, MonadFlow m) =>
  UTCTime ->
  A.Value ->
  m MgPerkSource
resolveMgPerkSourceFromDriverTags localTime driverTagsJson = do
  let memberships = extractIjCampaignMemberships driverTagsJson
  sources <- forM memberships $ \membership -> do
    mbControls <- getCampaignControls (Id membership.cjmId)
    pure $ resolveFromControls localTime membership True mbControls
  pure $ foldl' mergePerkSources UseNoCampaign sources

extractIjCampaignMemberships :: A.Value -> [CampaignTag.CampaignMembership]
extractIjCampaignMemberships = \case
  A.Object o ->
    nubBy (\a b -> a.cjmId == b.cjmId) $
      concatMap
        ( \(k, v) ->
            let name = AKey.toText k
             in if CampaignTag.isIjCampaignTagName name
                  then case v of
                    A.String s -> CampaignTag.decodeMembershipsFromTag name s
                    A.Array xs ->
                      concatMap
                        ( \case
                            A.String s -> CampaignTag.decodeMembershipsFromTag name s
                            _ -> []
                        )
                        (toList xs)
                    _ -> []
                  else []
        )
        (AKM.toList o)
  _ -> []

resolveFromControls ::
  UTCTime ->
  CampaignTag.CampaignMembership ->
  Bool -> -- optedIn: tag presence (unexpired) implies membership active
  Maybe CampaignControls ->
  MgPerkSource
resolveFromControls localTime membership optedIn = \case
  Nothing -> UseNoCampaign
  Just controls
    | not controls.enabled -> UseNoCampaign
    -- Behaviour-only (no controlFeatures): still CampaignMember so fleet AA/cancel/pooling
    -- are suppressed. Snapshot controls are empty defaults — restore fleet by unassigning.
    | otherwise ->
      let snap =
            Mg.MgCampaignSnapshot
              { journeyId = "",
                cohortJourneyMappingId = membership.cjmId,
                optedIn = optedIn,
                -- Tag presence is post filterExpiredTags'; Assigned tags must carry
                -- min(UCM.validTill, streakEnd) so Unbounded timeBounds cannot outlive the campaign.
                validTill = Nothing,
                timeBounds = controls.timeBounds,
                allowCancellationByDriver = controls.allowCancellationByDriver,
                cancelEnableIn = controls.cancelEnableIn,
                autoAssign = controls.autoAssign,
                autoAssignEnableIn = controls.autoAssignEnableIn,
                poolingPriority = controls.poolingPriority,
                poolingEnableIn = controls.poolingEnableIn,
                preferencePolicy = controls.preferencePolicy,
                preferencePolicyEnableIn = controls.preferencePolicyEnableIn,
                showAssuredLabel = controls.showAssuredLabel,
                skipBookingOutsideGeo = controls.skipBookingOutsideGeo,
                skipBookingOutsideGeoEnableIn = controls.skipBookingOutsideGeoEnableIn
              }
          -- Membership (fleet slot) once startDate <= now; enableIn gates each perk separately.
          membershipActive =
            Mg.isMgMembershipActive localTime snap
              && localTime >= controls.campaignStartDate
          windowOk enableIn = inCampaignHours localTime enableIn controls
          cancelPerkActive = membershipActive && windowOk snap.cancelEnableIn
          autoAssignPerkActive = membershipActive && windowOk snap.autoAssignEnableIn
          poolingPerkActive = membershipActive && windowOk snap.poolingEnableIn
          preferencePolicyPerkActive = membershipActive && windowOk snap.preferencePolicyEnableIn
          skipBookingOutsideGeoPerkActive = membershipActive && windowOk snap.skipBookingOutsideGeoEnableIn
       in CampaignMember
            { snapshot = snap,
              perksActive = membershipActive,
              cancelPerkActive = cancelPerkActive,
              autoAssignPerkActive = autoAssignPerkActive,
              poolingPerkActive = poolingPerkActive,
              preferencePolicyPerkActive = preferencePolicyPerkActive,
              assuredLabelActive =
                snap.showAssuredLabel
                  && ((autoAssignPerkActive && isJust snap.autoAssign) || (poolingPerkActive && isJust snap.poolingPriority)),
              skipBookingOutsideGeoPerkActive = skipBookingOutsideGeoPerkActive
            }

-- | Whether a campaign feature with these hours is on at this city-local time: started, and in its hours. The one
-- test the perks, the lock rows and the auto-accept switch share, so they can't disagree.
inCampaignHours :: UTCTime -> Mg.ControlFeatureEnableIn -> CampaignControls -> Bool
inCampaignHours localNow enableIn campaign =
  campaign.campaignStartDate <= localNow && Mg.isControlFeatureActive enableIn localNow campaign.timeBounds

-- | Merge multi-campaign perk sources: cancel forbidden if any forbids; first AA / pooling / preference policy wins.
mergePerkSources :: MgPerkSource -> MgPerkSource -> MgPerkSource
mergePerkSources UseNoCampaign other = other
mergePerkSources other UseNoCampaign = other
mergePerkSources
  (CampaignMember a activeA cancelA aaA poolA prefA labelA skipGeoA)
  (CampaignMember b activeB cancelB aaB poolB prefB labelB skipGeoB) =
    let active = activeA || activeB
        allowCancel =
          case (cancelA, cancelB) of
            (True, True) -> a.allowCancellationByDriver && b.allowCancellationByDriver
            (True, False) -> a.allowCancellationByDriver
            (False, True) -> b.allowCancellationByDriver
            (False, False) -> True
        -- Only an in-window campaign's policy: a closed one's locks must not leak through.
        policyFrom = listToMaybe [s | (True, s) <- [(prefA, a), (prefB, b)], isJust s.preferencePolicy]
        snap :: Mg.MgCampaignSnapshot
        snap =
          a
            { MgCampaignSnapshot.allowCancellationByDriver = allowCancel,
              MgCampaignSnapshot.autoAssign = (if aaA then a.autoAssign else Nothing) <|> (if aaB then b.autoAssign else Nothing) <|> a.autoAssign <|> b.autoAssign,
              MgCampaignSnapshot.poolingPriority = (if poolA then a.poolingPriority else Nothing) <|> (if poolB then b.poolingPriority else Nothing) <|> a.poolingPriority <|> b.poolingPriority,
              MgCampaignSnapshot.cancelEnableIn = if cancelA then a.cancelEnableIn else if cancelB then b.cancelEnableIn else a.cancelEnableIn,
              MgCampaignSnapshot.autoAssignEnableIn = if aaA then a.autoAssignEnableIn else if aaB then b.autoAssignEnableIn else a.autoAssignEnableIn,
              MgCampaignSnapshot.poolingEnableIn = if poolA then a.poolingEnableIn else if poolB then b.poolingEnableIn else a.poolingEnableIn,
              MgCampaignSnapshot.preferencePolicy = policyFrom >>= (.preferencePolicy),
              MgCampaignSnapshot.preferencePolicyEnableIn =
                maybe a.preferencePolicyEnableIn (.preferencePolicyEnableIn) policyFrom,
              MgCampaignSnapshot.showAssuredLabel = a.showAssuredLabel || b.showAssuredLabel,
              MgCampaignSnapshot.skipBookingOutsideGeo = (skipGeoA && a.skipBookingOutsideGeo) || (skipGeoB && b.skipBookingOutsideGeo),
              MgCampaignSnapshot.skipBookingOutsideGeoEnableIn = if skipGeoA then a.skipBookingOutsideGeoEnableIn else b.skipBookingOutsideGeoEnableIn
            }
     in CampaignMember
          { snapshot = snap,
            perksActive = active,
            cancelPerkActive = cancelA || cancelB,
            autoAssignPerkActive = aaA || aaB,
            poolingPerkActive = poolA || poolB,
            preferencePolicyPerkActive = prefA || prefB,
            assuredLabelActive = labelA || labelB,
            skipBookingOutsideGeoPerkActive = skipGeoA || skipGeoB
          }

resolveMgPerkSourceAt :: UTCTime -> Maybe DI.DriverInformation -> MgPerkSource
resolveMgPerkSourceAt _ _ = UseNoCampaign

resolveMgPerkSource ::
  ( MonadFlow m,
    BeamFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    EsqDBReplicaFlow m r
  ) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe DI.DriverInformation ->
  m MgPerkSource
resolveMgPerkSource merchantOpCityId mbInfo = do
  case mbInfo of
    Nothing -> pure UseNoCampaign
    Just info -> QPerson.findById info.driverId >>= resolveMgPerkSourceForPerson merchantOpCityId

-- | For a caller that already read the driver.
resolveMgPerkSourceForPerson ::
  (MonadFlow m, BeamFlow m r, EsqDBFlow m r, CacheFlow m r, EsqDBReplicaFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe Person.Person ->
  m MgPerkSource
resolveMgPerkSourceForPerson merchantOpCityId mbPerson = do
  transporterConfig <-
    getOneConfig
      (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId})
      Nothing
  now <- getCurrentTime
  localTime <- case transporterConfig of
    Just tc -> getLocalCurrentTime tc.timeDiffFromUtc
    Nothing -> pure now
  case mbPerson >>= (.driverTag) of
    Just tags -> do
      -- Drop expired IJCampaign tags (Assigned must be written with UCM/streak expiry).
      let memberships = membershipsFromTags (YUtils.filterExpiredTags' now tags)
      sources <- forM memberships $ \membership -> do
        mbControls <- getCampaignControls (Id membership.cjmId)
        pure $ resolveFromControls localTime membership True mbControls
      pure $ foldl' mergePerkSources UseNoCampaign sources
    Nothing -> pure UseNoCampaign

isAssuredLabelActive :: MgPerkSource -> Bool
isAssuredLabelActive = \case
  UseNoCampaign -> False
  CampaignMember {assuredLabelActive} -> assuredLabelActive

mgPreferencePolicyValue :: MgPerkSource -> Maybe A.Value
mgPreferencePolicyValue = \case
  UseNoCampaign -> Nothing
  CampaignMember {preferencePolicyPerkActive, snapshot}
    | preferencePolicyPerkActive -> snapshot.preferencePolicy
    | otherwise -> Nothing

mgSkipBookingOutsideGeo :: MgPerkSource -> Bool
mgSkipBookingOutsideGeo = \case
  UseNoCampaign -> False
  CampaignMember {snapshot, skipBookingOutsideGeoPerkActive} -> skipBookingOutsideGeoPerkActive && snapshot.skipBookingOutsideGeo

mgForbidsDriverCancellation :: MgPerkSource -> Maybe Bool
mgForbidsDriverCancellation = \case
  UseNoCampaign -> Nothing
  CampaignMember {cancelPerkActive, snapshot} ->
    Just $ cancelPerkActive && not snapshot.allowCancellationByDriver

mgPoolingPriorityValue :: MgPerkSource -> Maybe A.Value
mgPoolingPriorityValue = \case
  UseNoCampaign -> Nothing
  CampaignMember {poolingPerkActive, snapshot}
    | poolingPerkActive -> snapshot.poolingPriority
    | otherwise -> Nothing

mgAutoAssignValue :: MgPerkSource -> Maybe A.Value
mgAutoAssignValue = \case
  UseNoCampaign -> Nothing
  CampaignMember {autoAssignPerkActive, snapshot}
    | autoAssignPerkActive -> snapshot.autoAssign
    | otherwise -> Nothing

-- | Decode AutoAssign from snapshot regardless of perk window. Used when *applying*
-- driver tags/tiers at opt-in reconcile so settings are ready when the window opens.
-- Runtime silent-assign still uses 'mgAutoAssignConfig' (autoAssignPerkActive / enableIn-gated).
mgAutoAssignConfigFromSnapshot :: Mg.MgCampaignSnapshot -> Maybe DFC.AutoAssignConfig
mgAutoAssignConfigFromSnapshot snap = do
  val <- snap.autoAssign
  case A.fromJSON val of
    A.Success (cfg :: DFC.AutoAssignConfig) -> Just cfg
    _ -> Nothing

mgAutoAssignConfig :: MgPerkSource -> Maybe DFC.AutoAssignConfig
mgAutoAssignConfig src = do
  val <- mgAutoAssignValue src
  case A.fromJSON val of
    A.Success (cfg :: DFC.AutoAssignConfig) -> Just cfg
    A.Error _ -> Nothing

-- | mgAutoAssignMinFare from the CJM AutoAssign config: silent assign skips rides below it.
-- CJM-only, so it is read off the raw config rather than added to DFC.AutoAssignConfig.
-- A number applies to every tier; an object is keyed by service tier (a tier not in it has no minimum).
mgAutoAssignMinFare :: MgPerkSource -> DVST.ServiceTierType -> Maybe HighPrecMoney
mgAutoAssignMinFare src tier = do
  A.Object config <- mgAutoAssignValue src
  val <- AKM.lookup (AKey.fromText "mgAutoAssignMinFare") config
  case val of
    A.Object perTier -> AKM.lookup (AKey.fromText $ show tier) perTier >>= number
    _ -> number val
  where
    -- Numbers only: HighPrecMoney's FromJSON reads null as Infinity, which would block every ride.
    number v@(A.Number _) | A.Success minFare <- A.fromJSON v = Just minFare
    number _ = Nothing
