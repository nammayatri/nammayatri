{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

module Lib.IncentiveJourney.Common.UI.IncentiveJourney where

import Data.Aeson (Value)
import qualified Domain.Types.ServiceTierType as ServiceTierType
import qualified Domain.Types.VehicleCategory as VehicleCategory
import Kernel.Prelude
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Id
import Kernel.Types.TimeBound (TimeBound)
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as DIJC
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourney as DIJ
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyMilestone as DIJM
import qualified Lib.IncentiveJourney.Domain.Types.IncentiveJourneyStats as DIJS
import qualified Lib.IncentiveJourney.RewardMetadata as RM
import Servant

data SubscriptionWaiveOffConfig = SubscriptionWaiveOffConfig
  { daysValidFor :: Int,
    percentage :: Int,
    serviceName :: Text,
    waiveOffMode :: Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyMilestoneItem = IncentiveJourneyMilestoneItem
  { areaType :: Maybe DIJM.MilestoneAreaType,
    conditionOperator :: DIJM.MilestoneConditionOperator,
    conditionType :: DIJM.MilestoneConditionType,
    -- | Legacy single-number target (RideCompleted / Earnings / …). Ignored for JSONLogic display.
    conditionValue :: Int,
    currentValue :: Int,
    -- | Period progress bag (ride + behaviour + NetOff keys). Compare against evaluation.logic vars.
    currentMetrics :: Maybe Value,
    description :: Maybe Text,
    -- | From milestone template: { "logic": <JsonLogic> }. Null for simple conditionType targets.
    evaluation :: Maybe Value,
    milestoneId :: Id DIJM.IncentiveJourneyMilestone,
    -- | Typed NetOff / slab meta when present (mg + percent + violation). Omitted when empty/SWO-only.
    rewardMetadata :: Maybe RM.MilestoneRewardMeta,
    name :: Maybe Text,
    order :: Int,
    rewardType :: DIJC.MilestoneRewardType,
    -- | Configured / display amount (MG fallback, coins, etc.).
    rewardValue :: Maybe Int,
    -- | Amount actually given (or pending NetOff payout). Null for SWO / unset.
    rewardedAmount :: Maybe Int,
    serviceTierType :: Maybe ServiceTierType.ServiceTierType,
    specialLocationNames :: Maybe [Text],
    status :: DIJS.JourneyMilestoneStatus,
    subscriptionWaiveOff :: Maybe SubscriptionWaiveOffConfig,
    timeBounds :: Maybe TimeBound,
    vehicleCategory :: Maybe VehicleCategory.VehicleCategory
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- | Mirrors dashboard assignment opt-in state so the driver app can show the OptIn popup.
-- NotRequired = Assigned campaign; Pending / OptedIn = OptIn invite state.
data OptInStatus = NotRequired | Pending | OptedIn
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyListItem = IncentiveJourneyListItem
  { campaignUserLinkType :: DCJM.CampaignUserLinkType,
    cohortJourneyMappingId :: Id DCJM.CohortJourneyMapping,
    description :: Maybe Text,
    enabled :: Bool,
    endDate :: UTCTime,
    controlFeatures :: Maybe Value,
    periodDays :: Maybe Int,
    journeyId :: Id DIJ.IncentiveJourney,
    journeyType :: DIJ.IncentiveJourneyType,
    milestones :: [IncentiveJourneyMilestoneItem],
    name :: Text,
    optInStatus :: OptInStatus,
    optedInAt :: Maybe UTCTime,
    -- | Campaign OptIn cadence from CJM (Daily/Weekly). Nothing for Assigned.
    optInPeriod :: Maybe DCJM.OptInPeriod,
    -- | UCM invite / membership expiry — FE uses this for POST /optIn.validTill.
    validTill :: Maybe UTCTime,
    startDate :: UTCTime,
    streakRange :: Int,
    -- | CJM streak-end reward.
    -- Omitted/null when campaign has no streak-end reward configured.
    streakEndRewardType :: Maybe DIJC.MilestoneRewardType,
    streakEndRewardValue :: Maybe Int,
    -- | Typed NetOff / slab meta from streakEndRewardMetadata (same shape as milestone).
    streakEndRewardMetadata :: Maybe RM.MilestoneRewardMeta,
    streakEndSubscriptionWaiveOff :: Maybe SubscriptionWaiveOffConfig,
    cancellationConsequenceAmount :: Maybe HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyListRes = IncentiveJourneyListRes {journeys :: [IncentiveJourneyListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyHistoryItem = IncentiveJourneyHistoryItem
  { areaType :: Maybe DIJM.MilestoneAreaType,
    cohortJourneyMappingId :: Maybe (Id DCJM.CohortJourneyMapping),
    completedAt :: Maybe UTCTime,
    conditionOperator :: DIJM.MilestoneConditionOperator,
    conditionType :: DIJM.MilestoneConditionType,
    conditionValue :: Int,
    currentValue :: Int,
    currentMetrics :: Maybe Value,
    controlFeatures :: Maybe Value,
    -- | Live milestone template evaluation (same as list). Not snapshotted on stats.
    evaluation :: Maybe Value,
    -- | Same as list: typed NetOff / slab meta when present.
    rewardMetadata :: Maybe RM.MilestoneRewardMeta,
    periodDays :: Maybe Int,
    journeyId :: Id DIJ.IncentiveJourney,
    journeyName :: Text,
    journeyDescription :: Maybe Text,
    journeyType :: DIJ.IncentiveJourneyType,
    milestoneDescription :: Maybe Text,
    milestoneId :: Id DIJM.IncentiveJourneyMilestone,
    milestoneName :: Maybe Text,
    milestoneOrder :: Int,
    periodKey :: Text,
    -- | Exclusive end of periodKey (city-local wall-clock). Month ends match campaign startDate clip steps (not anchor+1).
    periodEndExclusive :: Maybe UTCTime,
    rewardType :: DIJC.MilestoneRewardType,
    -- | Configured / display amount from milestone template.
    rewardValue :: Maybe Int,
    -- | Amount actually given (or pending NetOff payout). Null for SWO / unset / no stats row.
    rewardedAmount :: Maybe Int,
    specialLocationNames :: Maybe [Text],
    status :: DIJS.JourneyMilestoneStatus,
    timeBounds :: Maybe TimeBound
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-- | Once per CJM on history. Join via cohortJourneyMappingId.
-- Streak-end config only — date rows stay milestone progress.
data IncentiveJourneyHistoryCampaign = IncentiveJourneyHistoryCampaign
  { cohortJourneyMappingId :: Id DCJM.CohortJourneyMapping,
    journeyId :: Id DIJ.IncentiveJourney,
    periodDays :: Maybe Int,
    streakEndRewardType :: Maybe DIJC.MilestoneRewardType,
    streakEndRewardValue :: Maybe Int,
    streakEndRewardMetadata :: Maybe RM.MilestoneRewardMeta,
    streakEndSubscriptionWaiveOff :: Maybe SubscriptionWaiveOffConfig
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyHistoryRes = IncentiveJourneyHistoryRes
  { history :: [IncentiveJourneyHistoryItem],
    -- | Deduped CJM streak config for campaigns present in `history` (empty when none).
    campaigns :: [IncentiveJourneyHistoryCampaign]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OptInIncentiveJourneyReq = OptInIncentiveJourneyReq
  { cohortJourneyMappingId :: Id DCJM.CohortJourneyMapping,
    validTill :: UTCTime,
    -- | Optional; CJM.optInPeriod wins when set. Missing both → Daily.
    optInPeriod :: Maybe DCJM.OptInPeriod
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type IncentiveJourneyListAPI =
  QueryParam "limit" Int
    :> QueryParam "offset" Int
    :> Get '[JSON] IncentiveJourneyListRes

type IncentiveJourneyHistoryAPI =
  QueryParam "date" Text
    :> QueryParam "limit" Int
    :> QueryParam "offset" Int
    :> Get '[JSON] IncentiveJourneyHistoryRes

type IncentiveJourneyOptInAPI =
  ReqBody '[JSON] OptInIncentiveJourneyReq
    :> Post '[JSON] APISuccess.APISuccess
