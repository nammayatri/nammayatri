{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

-- | Payload for driver-app membership sync (tag + optional legacy snapshot for AA reconcile).
module Lib.IncentiveJourney.CampaignSync
  ( CampaignHotPathSync (..),
    mkHotPathSync,
    shouldSyncMembership,
    shouldDeferAssignedTag,
    assignmentOccupiesControlFeaturesSlot,
    isNetOffCampaign,
    SlotOccupant (..),
    SlotConflict (..),
    slotConflictMessage,
    findMgSlotConflict,
  )
where

import Data.List (sortOn)
import Kernel.Prelude
import qualified Kernel.Types.Id as Id
import qualified Lib.IncentiveJourney.CampaignTag as CampaignTag
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as Common
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyMilestone as DIJM
import qualified Lib.IncentiveJourney.Domain.Types.UserCohortMapping as DUCM
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.Streak as Streak

data CampaignHotPathSync = CampaignHotPathSync
  { membership :: CampaignTag.CampaignMembership,
    optedIn :: Bool,
    validTill :: Maybe UTCTime,
    -- | Still used for AutoAssign tag reconcile; not written to DI.
    snapshot :: Mg.MgCampaignSnapshot
  }
  deriving (Eq, Show, Generic)

shouldSyncMembership ::
  DCJM.CohortJourneyMapping ->
  [DIJM.IncentiveJourneyMilestone] ->
  Bool
shouldSyncMembership cjm milestones =
  let linkType = fromMaybe DCJM.Assigned cjm.campaignUserLinkType
      hasControls = Mg.cjmHasControlFeatures cjm
      hasBehavior = any CampaignTag.isBehaviorRelatedMilestone milestones
   in CampaignTag.membershipNeedsMetricTracking linkType hasControls hasBehavior

-- | All Assigned membership tags are deferred to the list-API fork (no assign/bulk person writes).
-- OptIn still syncs eagerly on opt-in only.
shouldDeferAssignedTag :: DCJM.CohortJourneyMapping -> Bool
shouldDeferAssignedTag cjm =
  fromMaybe DCJM.Assigned cjm.campaignUserLinkType == DCJM.Assigned

-- | Whether this assignment is a live campaign for the driver (any campaign, MG or not).
-- Assigned and OptIn alike: an enabled, unexpired UCM is enough. An OptIn invite the driver
-- has not accepted yet still holds the slot, so a driver is never in two MG campaigns.
-- Only in-window campaigns count: not-started (now < startDate) and ended
-- (now >= exclusive end) do not, even if UCM.validTill is still open.
-- A missing UCM (row accepted earlier in the same bulk chunk) counts as enabled.
assignmentIsLive ::
  UTCTime ->
  DIJ.IncentiveJourneyType ->
  DCJM.CohortJourneyMapping ->
  Maybe DUCM.UserCohortMapping ->
  Bool
assignmentIsLive now journeyType cjm mbUcm =
  let campaignEnd = Streak.computeStreakEndDate cjm.startDate cjm.streakRange journeyType
   in cjm.enabled
        && now >= cjm.startDate
        && now < campaignEnd
        && maybe True (\ucm -> ucm.enabled && ucm.validTill >= now) mbUcm

-- | Whether this assignment already occupies the single controlFeatures slot.
assignmentOccupiesControlFeaturesSlot ::
  UTCTime ->
  DIJ.IncentiveJourneyType ->
  DCJM.CohortJourneyMapping ->
  Maybe DUCM.UserCohortMapping ->
  Bool
assignmentOccupiesControlFeaturesSlot now journeyType cjm mbUcm =
  Mg.cjmHasControlFeatures cjm && assignmentIsLive now journeyType cjm mbUcm

-- | NetOff earnings campaign: a milestone pays NetOffEarnings, or the streak-end reward does.
-- These are minimum-guarantee payouts, so a driver can only be in one live at a time.
isNetOffCampaign :: DCJM.CohortJourneyMapping -> [DIJM.IncentiveJourneyMilestone] -> Bool
isNetOffCampaign cjm milestones =
  cjm.streakEndRewardType == Just Common.NetOffEarnings
    || any (\m -> m.rewardType == Common.NetOffEarnings) milestones

-- | A driver's existing assignment, with what the slot check needs to know about it.
data SlotOccupant = SlotOccupant
  { cohortJourneyMapping :: DCJM.CohortJourneyMapping,
    userCohortMapping :: Maybe DUCM.UserCohortMapping,
    journeyType :: DIJ.IncentiveJourneyType,
    -- | Only needs to be right when the new campaign is NetOff; pass False otherwise.
    netOff :: Bool
  }

data SlotConflict
  = ControlFeaturesConflict Text
  | NetOffConflict Text
  deriving (Eq, Show)

slotConflictMessage :: SlotConflict -> Text
slotConflictMessage = \case
  ControlFeaturesConflict otherCjmId -> "Driver already has an active campaign with control features: " <> otherCjmId
  NetOffConflict otherCjmId -> "Driver already has an active NetOff earnings campaign: " <> otherCjmId

-- | Another live campaign already holds the slot the new one needs:
--   * new campaign has controlFeatures -> another live controlFeatures campaign blocks it;
--   * new campaign pays NetOff -> another live NetOff campaign blocks it (controlFeatures not required).
-- Assigned and OptIn campaigns count alike on either side, opted in or not.
findMgSlotConflict ::
  UTCTime ->
  DCJM.CohortJourneyMapping ->
  Bool ->
  [SlotOccupant] ->
  Maybe SlotConflict
findMgSlotConflict now newCjm newIsNetOff occupants =
  case controlsConflict of
    Just conflict -> Just conflict
    Nothing -> netOffConflict
  where
    others = filter (\o -> o.cohortJourneyMapping.id /= newCjm.id) occupants
    controlsConflict
      | Mg.cjmHasControlFeatures newCjm =
        ControlFeaturesConflict . Id.getId . (.cohortJourneyMapping.id)
          <$> find (\o -> assignmentOccupiesControlFeaturesSlot now o.journeyType o.cohortJourneyMapping o.userCohortMapping) others
      | otherwise = Nothing
    netOffConflict
      | newIsNetOff =
        NetOffConflict . Id.getId . (.cohortJourneyMapping.id)
          <$> find (\o -> o.netOff && assignmentIsLive now o.journeyType o.cohortJourneyMapping o.userCohortMapping) others
      | otherwise = Nothing

mkHotPathSync ::
  UTCTime ->
  DIJ.IncentiveJourney ->
  DCJM.CohortJourneyMapping ->
  [DIJM.IncentiveJourneyMilestone] ->
  Bool ->
  Maybe UTCTime ->
  Maybe CampaignHotPathSync
mkHotPathSync now journey cjm milestones optedIn mbValidTill =
  let linkType = fromMaybe DCJM.Assigned cjm.campaignUserLinkType
      sortedMs = sortOn (.order) milestones
      mbTimeBounds = (.timeBounds) =<< listToMaybe sortedMs
      tbKeys = CampaignTag.mkTimeBoundKeysFromMilestones sortedMs
      membership =
        CampaignTag.CampaignMembership
          { cjmId = Id.getId cjm.id,
            linkType = linkType,
            timeBoundKeys = tbKeys
          }
      snap =
        Mg.mkSnapshotFromCjm
          (Id.getId journey.id)
          cjm
          mbTimeBounds
          optedIn
          mbValidTill
   in if shouldSyncMembership cjm milestones
        then -- OptIn: only after optedIn (may write before startDate; perk reads gate on start).
        -- Assigned: list ensure only; never activate tag before startDate.
        case linkType of
          DCJM.OptIn | not optedIn -> Nothing
          DCJM.Assigned | now < cjm.startDate -> Nothing
          _ ->
            Just
              CampaignHotPathSync
                { membership = membership,
                  optedIn = optedIn,
                  validTill = mbValidTill,
                  snapshot = snap
                }
        else Nothing
