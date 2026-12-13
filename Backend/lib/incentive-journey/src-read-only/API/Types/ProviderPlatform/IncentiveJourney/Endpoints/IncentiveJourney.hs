{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.IncentiveJourney.Endpoints.IncentiveJourney where

import qualified Dashboard.Common
import Data.Aeson
import qualified Data.Aeson
import qualified Data.ByteString.Lazy
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified Domain.Types.ServiceTierType
import qualified Domain.Types.VehicleCategory
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import qualified Kernel.Types.TimeBound
import Kernel.Utils.TH
import qualified Lib.IncentiveJourney.Domain.Types.BulkAssignUserCohortFromS3
import Servant hiding (Summary)
import Servant.Client

data AssignUserToIncentiveJourneyReq = AssignUserToIncentiveJourneyReq
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping,
    enabled :: Kernel.Prelude.Bool,
    validTill :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AssignUserToIncentiveJourneyReq where
  hideSecrets = Kernel.Prelude.identity

data AutoApplyCohortMappingListItem = AutoApplyCohortMappingListItem
  { autoApplyCohortMappingId :: Kernel.Types.Id.Id Dashboard.Common.AutoApplyCohortMapping,
    cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping,
    cohortId :: Kernel.Types.Id.Id Dashboard.Common.CohortDetails,
    cohortName :: Kernel.Prelude.Text,
    cohortCategory :: Kernel.Prelude.Text,
    cohortRule :: Kernel.Prelude.Maybe Data.Aeson.Value,
    journeyId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney,
    journeyName :: Kernel.Prelude.Text,
    journeyType :: IncentiveJourneyType,
    cohortMappingEnabled :: Kernel.Prelude.Bool,
    merchantId :: Kernel.Prelude.Text,
    merchantOperatingCityId :: Kernel.Prelude.Text,
    vehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory,
    allowIfNoMapping :: Kernel.Prelude.Bool,
    enabled :: Kernel.Prelude.Bool,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AutoApplyCohortMappingListRes = AutoApplyCohortMappingListRes {mappings :: [AutoApplyCohortMappingListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BulkAssignUserCohortFromS3ListItem = BulkAssignUserCohortFromS3ListItem
  { runId :: Kernel.Prelude.Text,
    s3FilePath :: Kernel.Prelude.Text,
    scheduledAt :: Kernel.Prelude.UTCTime,
    status :: BulkUserCohortMappingRunStatus,
    operationType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    offset :: Kernel.Prelude.Int,
    batchSize :: Kernel.Prelude.Int,
    rescheduleDelaySeconds :: Kernel.Prelude.Int,
    totalRows :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    rowsInserted :: Kernel.Prelude.Int,
    rowsSkipped :: Kernel.Prelude.Int,
    currentSchedulerJobId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    errorMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BulkAssignUserCohortFromS3ListRes = BulkAssignUserCohortFromS3ListRes {runs :: [BulkAssignUserCohortFromS3ListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BulkAssignUserCohortFromS3Res = BulkAssignUserCohortFromS3Res
  { runId :: Kernel.Prelude.Text,
    scheduledAt :: Kernel.Prelude.UTCTime,
    status :: BulkUserCohortMappingRunStatus,
    offset :: Kernel.Prelude.Int,
    batchSize :: Kernel.Prelude.Int,
    rescheduleDelaySeconds :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BulkUserCohortMappingRunStatus
  = Scheduled
  | Running
  | Succeeded
  | Failed
  | Cancelled
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data CampaignUserLinkType
  = Assigned
  | OptIn
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data CohortDetailsListItem = CohortDetailsListItem
  { cohortId :: Kernel.Types.Id.Id Dashboard.Common.CohortDetails,
    name :: Kernel.Prelude.Text,
    category :: Kernel.Prelude.Text,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cohortRule :: Kernel.Prelude.Maybe Data.Aeson.Value,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CohortDetailsListRes = CohortDetailsListRes {cohorts :: [CohortDetailsListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CohortJourneyMappingListItem = CohortJourneyMappingListItem
  { cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping,
    merchantId :: Kernel.Prelude.Text,
    merchantOperatingCityId :: Kernel.Prelude.Text,
    cohortId :: Kernel.Types.Id.Id Dashboard.Common.CohortDetails,
    cohortName :: Kernel.Prelude.Text,
    cohortCategory :: Kernel.Prelude.Text,
    cohortRule :: Kernel.Prelude.Maybe Data.Aeson.Value,
    journeyId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney,
    journeyName :: Kernel.Prelude.Text,
    isActive :: Kernel.Prelude.Bool,
    journeyType :: IncentiveJourneyType,
    campaignUserLinkType :: CampaignUserLinkType,
    optInPeriod :: Kernel.Prelude.Maybe OptInPeriod,
    controlFeatures :: Kernel.Prelude.Maybe Data.Aeson.Value,
    periodDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxWaiveOffCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    startDate :: Kernel.Prelude.UTCTime,
    endDate :: Kernel.Prelude.UTCTime,
    streakRange :: Kernel.Prelude.Int,
    parentId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping),
    streakEndRewardType :: Kernel.Prelude.Maybe MilestoneRewardType,
    streakEndRewardValue :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    streakEndRewardExpirationAt :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    streakEndSubscriptionWaiveOff :: Kernel.Prelude.Maybe SubscriptionWaiveOffConfig,
    streakEndRewardMetadata :: Kernel.Prelude.Maybe Data.Aeson.Value,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CohortJourneyMappingListRes = CohortJourneyMappingListRes {mappings :: [CohortJourneyMappingListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateAutoApplyCohortMappingReq = CreateAutoApplyCohortMappingReq
  { cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping,
    vehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory,
    allowIfNoMapping :: Kernel.Prelude.Bool,
    enabled :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CreateAutoApplyCohortMappingReq where
  hideSecrets = Kernel.Prelude.identity

data CreateAutoApplyCohortMappingRes = CreateAutoApplyCohortMappingRes {autoApplyCohortMappingId :: Kernel.Types.Id.Id Dashboard.Common.AutoApplyCohortMapping}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateCohortDetailsReq = CreateCohortDetailsReq {name :: Kernel.Prelude.Text, category :: Kernel.Prelude.Text, description :: Kernel.Prelude.Maybe Kernel.Prelude.Text, cohortRule :: Kernel.Prelude.Maybe Data.Aeson.Value}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CreateCohortDetailsReq where
  hideSecrets = Kernel.Prelude.identity

data CreateCohortDetailsRes = CreateCohortDetailsRes {cohortId :: Kernel.Types.Id.Id Dashboard.Common.CohortDetails}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateCohortJourneyMappingReq = CreateCohortJourneyMappingReq
  { cohortId :: Kernel.Types.Id.Id Dashboard.Common.CohortDetails,
    journeyId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney,
    startDate :: Kernel.Prelude.UTCTime,
    streakRange :: Kernel.Prelude.Int,
    enabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    maxWaiveOffCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    streakEndRewardType :: Kernel.Prelude.Maybe MilestoneRewardType,
    streakEndRewardValue :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    streakEndRewardExpirationAt :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    streakEndSubscriptionWaiveOff :: Kernel.Prelude.Maybe SubscriptionWaiveOffConfig,
    streakEndRewardMetadata :: Kernel.Prelude.Maybe Data.Aeson.Value,
    campaignUserLinkType :: Kernel.Prelude.Maybe CampaignUserLinkType,
    optInPeriod :: Kernel.Prelude.Maybe OptInPeriod,
    controlFeatures :: Kernel.Prelude.Maybe Data.Aeson.Value,
    periodDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CreateCohortJourneyMappingReq where
  hideSecrets = Kernel.Prelude.identity

data CreateCohortJourneyMappingRes = CreateCohortJourneyMappingRes {cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateIncentiveJourneyMilestoneReq = CreateIncentiveJourneyMilestoneReq
  { journeyId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney,
    order :: Kernel.Prelude.Int,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    conditionType :: MilestoneConditionType,
    conditionOperator :: MilestoneConditionOperator,
    conditionValue :: Kernel.Prelude.Int,
    evaluation :: Kernel.Prelude.Maybe Data.Aeson.Value,
    areaType :: Kernel.Prelude.Maybe MilestoneAreaType,
    specialLocationIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    vehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory,
    serviceTierType :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType,
    rewardType :: MilestoneRewardType,
    rewardValue :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    rewardExpirationAt :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    subscriptionWaiveOff :: Kernel.Prelude.Maybe SubscriptionWaiveOffConfig,
    rewardMetadata :: Kernel.Prelude.Maybe Data.Aeson.Value,
    timeBounds :: Kernel.Prelude.Maybe Kernel.Types.TimeBound.TimeBound
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CreateIncentiveJourneyMilestoneReq where
  hideSecrets = Kernel.Prelude.identity

data CreateIncentiveJourneyMilestoneRes = CreateIncentiveJourneyMilestoneRes {milestoneId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourneyMilestone}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateIncentiveJourneyReq = CreateIncentiveJourneyReq {name :: Kernel.Prelude.Text, description :: Kernel.Prelude.Maybe Kernel.Prelude.Text, journeyType :: IncentiveJourneyType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CreateIncentiveJourneyReq where
  hideSecrets = Kernel.Prelude.identity

data CreateIncentiveJourneyRes = CreateIncentiveJourneyRes {journeyId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyCampaignMemberItem = IncentiveJourneyCampaignMemberItem
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    optInStatus :: OptInStatus,
    optInPeriod :: Kernel.Prelude.Maybe OptInPeriod,
    optedInAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    optedInBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    assignedAt :: Kernel.Prelude.UTCTime,
    enabled :: Kernel.Prelude.Bool,
    validTill :: Kernel.Prelude.UTCTime,
    activeNow :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyCampaignMembersRes = IncentiveJourneyCampaignMembersRes {summary :: IncentiveJourneyCampaignMembersSummary, members :: [IncentiveJourneyCampaignMemberItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyCampaignMembersSummary = IncentiveJourneyCampaignMembersSummary
  { total :: Kernel.Prelude.Int,
    optedIn :: Kernel.Prelude.Int,
    invited :: Kernel.Prelude.Int,
    disabled :: Kernel.Prelude.Int,
    expired :: Kernel.Prelude.Int,
    optedInToday :: Kernel.Prelude.Int,
    optInPeriod :: Kernel.Prelude.Maybe OptInPeriod
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyDriverAssignmentItem = IncentiveJourneyDriverAssignmentItem
  { cohortId :: Kernel.Types.Id.Id Dashboard.Common.CohortDetails,
    cohortName :: Kernel.Prelude.Text,
    cohortCategory :: Kernel.Prelude.Text,
    cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping,
    journeyId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney,
    journeyName :: Kernel.Prelude.Text,
    journeyType :: IncentiveJourneyType,
    controlFeatures :: Kernel.Prelude.Maybe Data.Aeson.Value,
    enabled :: Kernel.Prelude.Bool,
    userEnabled :: Kernel.Prelude.Bool,
    campaignUserLinkType :: CampaignUserLinkType,
    optInStatus :: OptInStatus,
    optedInAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    startDate :: Kernel.Prelude.UTCTime,
    endDate :: Kernel.Prelude.UTCTime,
    streakRange :: Kernel.Prelude.Int,
    assignedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyDriverAssignmentListRes = IncentiveJourneyDriverAssignmentListRes {assignments :: [IncentiveJourneyDriverAssignmentItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyListItem = IncentiveJourneyListItem
  { journeyId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney,
    name :: Kernel.Prelude.Text,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    journeyType :: IncentiveJourneyType,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyListRes = IncentiveJourneyListRes {journeys :: [IncentiveJourneyListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyMilestoneListItem = IncentiveJourneyMilestoneListItem
  { milestoneId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourneyMilestone,
    journeyId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    order :: Kernel.Prelude.Int,
    conditionType :: MilestoneConditionType,
    conditionOperator :: MilestoneConditionOperator,
    conditionValue :: Kernel.Prelude.Int,
    evaluation :: Kernel.Prelude.Maybe Data.Aeson.Value,
    areaType :: Kernel.Prelude.Maybe MilestoneAreaType,
    specialLocationIds :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    vehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory,
    serviceTierType :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType,
    rewardType :: MilestoneRewardType,
    rewardValue :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    rewardExpirationAt :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    subscriptionWaiveOff :: Kernel.Prelude.Maybe SubscriptionWaiveOffConfig,
    rewardMetadata :: Kernel.Prelude.Maybe Data.Aeson.Value,
    timeBounds :: Kernel.Prelude.Maybe Kernel.Types.TimeBound.TimeBound,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyMilestoneListRes = IncentiveJourneyMilestoneListRes {milestones :: [IncentiveJourneyMilestoneListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyStatsHistoryItem = IncentiveJourneyStatsHistoryItem
  { statsId :: Kernel.Prelude.Text,
    driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    journeyId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney,
    journeyName :: Kernel.Prelude.Text,
    cohortJourneyMappingId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping),
    campaignUserLinkType :: CampaignUserLinkType,
    milestoneId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourneyMilestone,
    milestoneName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    periodKey :: Kernel.Prelude.Text,
    periodEndExclusive :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    conditionType :: MilestoneConditionType,
    conditionValue :: Kernel.Prelude.Int,
    currentValue :: Kernel.Prelude.Int,
    currentMetrics :: Kernel.Prelude.Maybe Data.Aeson.Value,
    status :: JourneyMilestoneStatus,
    rewardType :: MilestoneRewardType,
    rewardValue :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    rewardedAmount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyStatsHistoryRes = IncentiveJourneyStatsHistoryRes {stats :: [IncentiveJourneyStatsHistoryItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data IncentiveJourneyType
  = Daily
  | Weekly
  | Monthly
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data InspectStreakEndRewardReq = InspectStreakEndRewardReq
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping,
    periodKey :: Kernel.Prelude.Text,
    trigger :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets InspectStreakEndRewardReq where
  hideSecrets = Kernel.Prelude.identity

data InspectStreakEndRewardRes = InspectStreakEndRewardRes
  { mode :: StreakEndInspectMode,
    campaignKey :: Kernel.Prelude.Text,
    periodKey :: Kernel.Prelude.Text,
    periodDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    sliceStart :: Kernel.Prelude.Maybe Data.Time.Day,
    sliceEndExclusive :: Kernel.Prelude.Maybe Data.Time.Day,
    periodKeysChecked :: [Kernel.Prelude.Text],
    streakEndRewardType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    streakEndRewardValue :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    expectedPayout :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    milestonePeriodStatuses :: [StreakEndMilestonePeriodStatus],
    eligible :: Kernel.Prelude.Bool,
    verdict :: StreakEndInspectVerdict,
    triggered :: Kernel.Prelude.Bool,
    awardedAmount :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data JourneyMilestoneStatus
  = NotStarted
  | InProgress
  | Completed
  | Rewarded
  | WaivedOff
  | RewardPending
  | Disqualified
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MilestoneAreaType
  = Default
  | Pickup
  | Drop
  | PickupDrop
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MilestoneConditionOperator
  = GTE
  | GT
  | EQ
  | LTE
  | LT
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MilestoneConditionType
  = RideCompleted
  | Earnings
  | Distance
  | RideDuration
  | BookingTicket
  | CancellationRate
  | AcceptanceRate
  | OnlineMinutes
  | JSONLogic
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MilestoneRewardType
  = Coins
  | Cash
  | Coupons
  | WalletMoney
  | SubscriptionWaiveOff
  | PoolingPriority
  | NoReward
  | NetOffEarnings
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OptInIncentiveJourneyReq = OptInIncentiveJourneyReq
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping,
    validTill :: Kernel.Prelude.UTCTime,
    optInPeriod :: Kernel.Prelude.Maybe OptInPeriod,
    optedInBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets OptInIncentiveJourneyReq where
  hideSecrets = Kernel.Prelude.identity

data OptInPeriod
  = OptInDaily
  | OptInWeekly
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data OptInStatus
  = NotRequired
  | Pending
  | OptedIn
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data RollCohortJourneyMappingReq = RollCohortJourneyMappingReq {cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping, startDate :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RollCohortJourneyMappingReq where
  hideSecrets = Kernel.Prelude.identity

data RollCohortJourneyMappingRes = RollCohortJourneyMappingRes {cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StreakEndInspectMode
  = ClassicFullStreak
  | PeriodizedSlice
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StreakEndInspectVerdict
  = ReadyToAward
  | NotConfigured
  | NotSliceEndDay
  | SliceIncomplete
  | SliceNotClosed
  | NotLastPeriodOfStreak
  | LastMilestoneIncomplete
  | PriorPeriodsIncomplete
  | NetOffPayoutZero
  | AwardDispatched
  | AwardSkippedByDispatcher
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StreakEndMilestonePeriodStatus = StreakEndMilestonePeriodStatus {milestoneId :: Kernel.Prelude.Text, milestoneOrder :: Kernel.Prelude.Int, periodKey :: Kernel.Prelude.Text, status :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubscriptionWaiveOffConfig = SubscriptionWaiveOffConfig {percentage :: Kernel.Prelude.Int, daysValidFor :: Kernel.Prelude.Int, serviceName :: Kernel.Prelude.Text, waiveOffMode :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UnassignUserFromIncentiveJourneyReq = UnassignUserFromIncentiveJourneyReq {driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver, cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UnassignUserFromIncentiveJourneyReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateAutoApplyCohortMappingReq = UpdateAutoApplyCohortMappingReq
  { autoApplyCohortMappingId :: Kernel.Types.Id.Id Dashboard.Common.AutoApplyCohortMapping,
    vehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory,
    allVehicleCategories :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    allowIfNoMapping :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateAutoApplyCohortMappingReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateCohortJourneyMappingReq = UpdateCohortJourneyMappingReq
  { cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping,
    startDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    streakRange :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    enabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    maxWaiveOffCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    clearMaxWaiveOffCount :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    streakEndRewardType :: Kernel.Prelude.Maybe MilestoneRewardType,
    streakEndRewardValue :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    streakEndRewardExpirationAt :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    streakEndSubscriptionWaiveOff :: Kernel.Prelude.Maybe SubscriptionWaiveOffConfig,
    streakEndRewardMetadata :: Kernel.Prelude.Maybe Data.Aeson.Value,
    clearStreakEndReward :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    campaignUserLinkType :: Kernel.Prelude.Maybe CampaignUserLinkType,
    optInPeriod :: Kernel.Prelude.Maybe OptInPeriod,
    controlFeatures :: Kernel.Prelude.Maybe Data.Aeson.Value,
    periodDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    clearPeriodDays :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateCohortJourneyMappingReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateIncentiveJourneyMilestoneReq = UpdateIncentiveJourneyMilestoneReq {milestoneId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourneyMilestone, rewardMetadata :: Kernel.Prelude.Maybe Data.Aeson.Value}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateIncentiveJourneyMilestoneReq where
  hideSecrets = Kernel.Prelude.identity

data WaiveIncentiveJourneyMilestoneReq = WaiveIncentiveJourneyMilestoneReq
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    journeyId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney,
    cohortJourneyMappingId :: Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping,
    milestoneId :: Kernel.Types.Id.Id Dashboard.Common.IncentiveJourneyMilestone,
    periodKey :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets WaiveIncentiveJourneyMilestoneReq where
  hideSecrets = Kernel.Prelude.identity

type API = "incentiveJourney" :> (GetIncentiveJourneyList :<|> (PostIncentiveJourneyCreate :<|> (GetIncentiveJourneyMilestoneList :<|> (PostIncentiveJourneyMilestoneCreate :<|> (PutIncentiveJourneyMilestoneUpdate :<|> (GetIncentiveJourneyStatsHistory :<|> (PostIncentiveJourneyStatsWaiveOff :<|> (PostIncentiveJourneyStreakEndInspect :<|> (GetIncentiveJourneyDriverAssignments :<|> (GetIncentiveJourneyCohortJourneyMembers :<|> (PostIncentiveJourneyCohortCreate :<|> (GetIncentiveJourneyCohortList :<|> (PostIncentiveJourneyCohortJourneyCreate :<|> (PutIncentiveJourneyCohortJourneyUpdate :<|> (PostIncentiveJourneyCohortJourneyRoll :<|> (GetIncentiveJourneyCohortJourneyList :<|> (PostIncentiveJourneyAssign :<|> (PostIncentiveJourneyOptIn :<|> (PostIncentiveJourneyAutoApplyCohortCreate :<|> (PutIncentiveJourneyAutoApplyCohortUpdate :<|> (GetIncentiveJourneyAutoApplyCohortList :<|> (PostIncentiveJourneyUnassign :<|> (PostIncentiveJourneyAssignBulkFromS3 :<|> (GetIncentiveJourneyAssignBulkFromS3List :<|> (PostIncentiveJourneyUnassignBulkFromS3 :<|> GetIncentiveJourneyUnassignBulkFromS3List)))))))))))))))))))))))))

type GetIncentiveJourneyList =
  "list"
    :> ( QueryParam "limit" Kernel.Prelude.Int
           :> ( QueryParam "offset" Kernel.Prelude.Int
                  :> ( QueryParam
                         "journeyId"
                         (Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney)
                         :> (QueryParam "journeyType" IncentiveJourneyType :> Get ('[JSON]) IncentiveJourneyListRes)
                     )
              )
       )

type PostIncentiveJourneyCreate = "create" :> (ReqBody ('[JSON]) CreateIncentiveJourneyReq :> Post ('[JSON]) CreateIncentiveJourneyRes)

type GetIncentiveJourneyMilestoneList =
  "milestone"
    :> ( Capture "journeyId" (Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney)
           :> ( "list"
                  :> ( QueryParam
                         "limit"
                         Kernel.Prelude.Int
                         :> (QueryParam "offset" Kernel.Prelude.Int :> Get ('[JSON]) IncentiveJourneyMilestoneListRes)
                     )
              )
       )

type PostIncentiveJourneyMilestoneCreate = "milestone" :> ("create" :> (ReqBody ('[JSON]) CreateIncentiveJourneyMilestoneReq :> Post ('[JSON]) CreateIncentiveJourneyMilestoneRes))

type PutIncentiveJourneyMilestoneUpdate = "milestone" :> ("update" :> (ReqBody ('[JSON]) UpdateIncentiveJourneyMilestoneReq :> Put ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type GetIncentiveJourneyStatsHistory =
  "stats"
    :> ( "history"
           :> ( Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
                  :> ( QueryParam
                         "journeyId"
                         (Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney)
                         :> ( QueryParam "limit" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "offset"
                                       Kernel.Prelude.Int
                                       :> ( MandatoryQueryParam
                                              "fromDate"
                                              Data.Time.Day
                                              :> ( MandatoryQueryParam
                                                     "toDate"
                                                     Data.Time.Day
                                                     :> Get
                                                          ('[JSON])
                                                          IncentiveJourneyStatsHistoryRes
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostIncentiveJourneyStatsWaiveOff = "stats" :> ("waiveOff" :> (ReqBody ('[JSON]) WaiveIncentiveJourneyMilestoneReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type PostIncentiveJourneyStreakEndInspect = "streakEnd" :> ("inspect" :> (ReqBody ('[JSON]) InspectStreakEndRewardReq :> Post ('[JSON]) InspectStreakEndRewardRes))

type GetIncentiveJourneyDriverAssignments = "driver" :> (Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("assignments" :> Get ('[JSON]) IncentiveJourneyDriverAssignmentListRes))

type GetIncentiveJourneyCohortJourneyMembers =
  "cohortJourney"
    :> ( Capture
           "cohortJourneyMappingId"
           (Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping)
           :> ( "members"
                  :> ( QueryParam "optInStatus" OptInStatus
                         :> ( QueryParam "optedInFrom" Kernel.Prelude.UTCTime
                                :> ( QueryParam
                                       "optedInTo"
                                       Kernel.Prelude.UTCTime
                                       :> ( QueryParam
                                              "enabled"
                                              Kernel.Prelude.Bool
                                              :> ( QueryParam
                                                     "activeNow"
                                                     Kernel.Prelude.Bool
                                                     :> ( QueryParam
                                                            "driverId"
                                                            (Kernel.Types.Id.Id Dashboard.Common.Driver)
                                                            :> ( QueryParam
                                                                   "limit"
                                                                   Kernel.Prelude.Int
                                                                   :> ( QueryParam
                                                                          "offset"
                                                                          Kernel.Prelude.Int
                                                                          :> Get
                                                                               ('[JSON])
                                                                               IncentiveJourneyCampaignMembersRes
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostIncentiveJourneyCohortCreate = "cohort" :> ("create" :> (ReqBody ('[JSON]) CreateCohortDetailsReq :> Post ('[JSON]) CreateCohortDetailsRes))

type GetIncentiveJourneyCohortList =
  "cohort"
    :> ( "list"
           :> ( QueryParam "limit" Kernel.Prelude.Int
                  :> ( QueryParam "offset" Kernel.Prelude.Int
                         :> ( QueryParam
                                "cohortName"
                                Kernel.Prelude.Text
                                :> (QueryParam "cohortCategory" Kernel.Prelude.Text :> Get ('[JSON]) CohortDetailsListRes)
                            )
                     )
              )
       )

type PostIncentiveJourneyCohortJourneyCreate = "cohortJourney" :> ("create" :> (ReqBody ('[JSON]) CreateCohortJourneyMappingReq :> Post ('[JSON]) CreateCohortJourneyMappingRes))

type PutIncentiveJourneyCohortJourneyUpdate = "cohortJourney" :> ("update" :> (ReqBody ('[JSON]) UpdateCohortJourneyMappingReq :> Put ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type PostIncentiveJourneyCohortJourneyRoll = "cohortJourney" :> ("roll" :> (ReqBody ('[JSON]) RollCohortJourneyMappingReq :> Post ('[JSON]) RollCohortJourneyMappingRes))

type GetIncentiveJourneyCohortJourneyList =
  "cohortJourney"
    :> ( "list"
           :> ( QueryParam "limit" Kernel.Prelude.Int
                  :> ( QueryParam "offset" Kernel.Prelude.Int
                         :> ( QueryParam
                                "cohortName"
                                Kernel.Prelude.Text
                                :> ( QueryParam "cohortId" (Kernel.Types.Id.Id Dashboard.Common.CohortDetails)
                                       :> ( QueryParam
                                              "cohortCategory"
                                              Kernel.Prelude.Text
                                              :> ( QueryParam
                                                     "isActive"
                                                     Kernel.Prelude.Bool
                                                     :> ( QueryParam
                                                            "journeyType"
                                                            IncentiveJourneyType
                                                            :> Get
                                                                 ('[JSON])
                                                                 CohortJourneyMappingListRes
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostIncentiveJourneyAssign = "assign" :> (ReqBody ('[JSON]) AssignUserToIncentiveJourneyReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)

type PostIncentiveJourneyOptIn = "optIn" :> (ReqBody ('[JSON]) OptInIncentiveJourneyReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)

type PostIncentiveJourneyAutoApplyCohortCreate = "autoApplyCohort" :> ("create" :> (ReqBody ('[JSON]) CreateAutoApplyCohortMappingReq :> Post ('[JSON]) CreateAutoApplyCohortMappingRes))

type PutIncentiveJourneyAutoApplyCohortUpdate = "autoApplyCohort" :> ("update" :> (ReqBody ('[JSON]) UpdateAutoApplyCohortMappingReq :> Put ('[JSON]) Kernel.Types.APISuccess.APISuccess))

type GetIncentiveJourneyAutoApplyCohortList =
  "autoApplyCohort"
    :> ( "list"
           :> ( QueryParam "limit" Kernel.Prelude.Int
                  :> ( QueryParam "offset" Kernel.Prelude.Int
                         :> ( QueryParam
                                "vehicleCategory"
                                Domain.Types.VehicleCategory.VehicleCategory
                                :> ( QueryParam "enabled" Kernel.Prelude.Bool
                                       :> Get
                                            ('[JSON])
                                            AutoApplyCohortMappingListRes
                                   )
                            )
                     )
              )
       )

type PostIncentiveJourneyUnassign = "unassign" :> (ReqBody ('[JSON]) UnassignUserFromIncentiveJourneyReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess)

type PostIncentiveJourneyAssignBulkFromS3 =
  "assign"
    :> ( "bulkFromS3"
           :> ( Kernel.ServantMultipart.MultipartForm
                  Kernel.ServantMultipart.Tmp
                  Lib.IncentiveJourney.Domain.Types.BulkAssignUserCohortFromS3.BulkAssignUserCohortFromS3Req
                  :> Post ('[JSON]) BulkAssignUserCohortFromS3Res
              )
       )

type GetIncentiveJourneyAssignBulkFromS3List =
  "assign"
    :> ( "bulkFromS3"
           :> ( "list"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "status"
                                       BulkUserCohortMappingRunStatus
                                       :> Get ('[JSON]) BulkAssignUserCohortFromS3ListRes
                                   )
                            )
                     )
              )
       )

type PostIncentiveJourneyUnassignBulkFromS3 =
  "unassign"
    :> ( "bulkFromS3"
           :> ( Kernel.ServantMultipart.MultipartForm
                  Kernel.ServantMultipart.Tmp
                  Lib.IncentiveJourney.Domain.Types.BulkAssignUserCohortFromS3.BulkAssignUserCohortFromS3Req
                  :> Post ('[JSON]) BulkAssignUserCohortFromS3Res
              )
       )

type GetIncentiveJourneyUnassignBulkFromS3List =
  "unassign"
    :> ( "bulkFromS3"
           :> ( "list"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "status"
                                       BulkUserCohortMappingRunStatus
                                       :> Get ('[JSON]) BulkAssignUserCohortFromS3ListRes
                                   )
                            )
                     )
              )
       )

data IncentiveJourneyAPIs = IncentiveJourneyAPIs
  { getIncentiveJourneyList :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney) -> (Kernel.Prelude.Maybe (IncentiveJourneyType) -> EulerHS.Types.EulerClient IncentiveJourneyListRes)))),
    postIncentiveJourneyCreate :: (CreateIncentiveJourneyReq -> EulerHS.Types.EulerClient CreateIncentiveJourneyRes),
    getIncentiveJourneyMilestoneList :: (Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> EulerHS.Types.EulerClient IncentiveJourneyMilestoneListRes))),
    postIncentiveJourneyMilestoneCreate :: (CreateIncentiveJourneyMilestoneReq -> EulerHS.Types.EulerClient CreateIncentiveJourneyMilestoneRes),
    putIncentiveJourneyMilestoneUpdate :: (UpdateIncentiveJourneyMilestoneReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getIncentiveJourneyStatsHistory :: (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.IncentiveJourney) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Data.Time.Day -> (Data.Time.Day -> EulerHS.Types.EulerClient IncentiveJourneyStatsHistoryRes)))))),
    postIncentiveJourneyStatsWaiveOff :: (WaiveIncentiveJourneyMilestoneReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postIncentiveJourneyStreakEndInspect :: (InspectStreakEndRewardReq -> EulerHS.Types.EulerClient InspectStreakEndRewardRes),
    getIncentiveJourneyDriverAssignments :: (Kernel.Types.Id.Id Dashboard.Common.Driver -> EulerHS.Types.EulerClient IncentiveJourneyDriverAssignmentListRes),
    getIncentiveJourneyCohortJourneyMembers :: (Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping -> (Kernel.Prelude.Maybe (OptInStatus) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> EulerHS.Types.EulerClient IncentiveJourneyCampaignMembersRes))))))))),
    postIncentiveJourneyCohortCreate :: (CreateCohortDetailsReq -> EulerHS.Types.EulerClient CreateCohortDetailsRes),
    getIncentiveJourneyCohortList :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> EulerHS.Types.EulerClient CohortDetailsListRes)))),
    postIncentiveJourneyCohortJourneyCreate :: (CreateCohortJourneyMappingReq -> EulerHS.Types.EulerClient CreateCohortJourneyMappingRes),
    putIncentiveJourneyCohortJourneyUpdate :: (UpdateCohortJourneyMappingReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postIncentiveJourneyCohortJourneyRoll :: (RollCohortJourneyMappingReq -> EulerHS.Types.EulerClient RollCohortJourneyMappingRes),
    getIncentiveJourneyCohortJourneyList :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.CohortDetails) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> (Kernel.Prelude.Maybe (IncentiveJourneyType) -> EulerHS.Types.EulerClient CohortJourneyMappingListRes))))))),
    postIncentiveJourneyAssign :: (AssignUserToIncentiveJourneyReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postIncentiveJourneyOptIn :: (OptInIncentiveJourneyReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postIncentiveJourneyAutoApplyCohortCreate :: (CreateAutoApplyCohortMappingReq -> EulerHS.Types.EulerClient CreateAutoApplyCohortMappingRes),
    putIncentiveJourneyAutoApplyCohortUpdate :: (UpdateAutoApplyCohortMappingReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getIncentiveJourneyAutoApplyCohortList :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Domain.Types.VehicleCategory.VehicleCategory) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Bool) -> EulerHS.Types.EulerClient AutoApplyCohortMappingListRes)))),
    postIncentiveJourneyUnassign :: (UnassignUserFromIncentiveJourneyReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postIncentiveJourneyAssignBulkFromS3 ::
      ( ( Data.ByteString.Lazy.ByteString,
          Lib.IncentiveJourney.Domain.Types.BulkAssignUserCohortFromS3.BulkAssignUserCohortFromS3Req
        ) ->
        EulerHS.Types.EulerClient BulkAssignUserCohortFromS3Res
      ),
    getIncentiveJourneyAssignBulkFromS3List :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (BulkUserCohortMappingRunStatus) -> EulerHS.Types.EulerClient BulkAssignUserCohortFromS3ListRes))),
    postIncentiveJourneyUnassignBulkFromS3 ::
      ( ( Data.ByteString.Lazy.ByteString,
          Lib.IncentiveJourney.Domain.Types.BulkAssignUserCohortFromS3.BulkAssignUserCohortFromS3Req
        ) ->
        EulerHS.Types.EulerClient BulkAssignUserCohortFromS3Res
      ),
    getIncentiveJourneyUnassignBulkFromS3List :: (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (BulkUserCohortMappingRunStatus) -> EulerHS.Types.EulerClient BulkAssignUserCohortFromS3ListRes)))
  }

mkIncentiveJourneyAPIs :: Client EulerHS.Types.EulerClient API -> IncentiveJourneyAPIs
mkIncentiveJourneyAPIs incentiveJourneyClient = (IncentiveJourneyAPIs {..})
  where
    getIncentiveJourneyList :<|> postIncentiveJourneyCreate :<|> getIncentiveJourneyMilestoneList :<|> postIncentiveJourneyMilestoneCreate :<|> putIncentiveJourneyMilestoneUpdate :<|> getIncentiveJourneyStatsHistory :<|> postIncentiveJourneyStatsWaiveOff :<|> postIncentiveJourneyStreakEndInspect :<|> getIncentiveJourneyDriverAssignments :<|> getIncentiveJourneyCohortJourneyMembers :<|> postIncentiveJourneyCohortCreate :<|> getIncentiveJourneyCohortList :<|> postIncentiveJourneyCohortJourneyCreate :<|> putIncentiveJourneyCohortJourneyUpdate :<|> postIncentiveJourneyCohortJourneyRoll :<|> getIncentiveJourneyCohortJourneyList :<|> postIncentiveJourneyAssign :<|> postIncentiveJourneyOptIn :<|> postIncentiveJourneyAutoApplyCohortCreate :<|> putIncentiveJourneyAutoApplyCohortUpdate :<|> getIncentiveJourneyAutoApplyCohortList :<|> postIncentiveJourneyUnassign :<|> postIncentiveJourneyAssignBulkFromS3 :<|> getIncentiveJourneyAssignBulkFromS3List :<|> postIncentiveJourneyUnassignBulkFromS3 :<|> getIncentiveJourneyUnassignBulkFromS3List = incentiveJourneyClient

data IncentiveJourneyUserActionType
  = GET_INCENTIVE_JOURNEY_LIST
  | POST_INCENTIVE_JOURNEY_CREATE
  | GET_INCENTIVE_JOURNEY_MILESTONE_LIST
  | POST_INCENTIVE_JOURNEY_MILESTONE_CREATE
  | PUT_INCENTIVE_JOURNEY_MILESTONE_UPDATE
  | GET_INCENTIVE_JOURNEY_STATS_HISTORY
  | POST_INCENTIVE_JOURNEY_STATS_WAIVE_OFF
  | POST_INCENTIVE_JOURNEY_STREAK_END_INSPECT
  | GET_INCENTIVE_JOURNEY_DRIVER_ASSIGNMENTS
  | GET_INCENTIVE_JOURNEY_COHORT_JOURNEY_MEMBERS
  | POST_INCENTIVE_JOURNEY_COHORT_CREATE
  | GET_INCENTIVE_JOURNEY_COHORT_LIST
  | POST_INCENTIVE_JOURNEY_COHORT_JOURNEY_CREATE
  | PUT_INCENTIVE_JOURNEY_COHORT_JOURNEY_UPDATE
  | POST_INCENTIVE_JOURNEY_COHORT_JOURNEY_ROLL
  | GET_INCENTIVE_JOURNEY_COHORT_JOURNEY_LIST
  | POST_INCENTIVE_JOURNEY_ASSIGN
  | POST_INCENTIVE_JOURNEY_OPT_IN
  | POST_INCENTIVE_JOURNEY_AUTO_APPLY_COHORT_CREATE
  | PUT_INCENTIVE_JOURNEY_AUTO_APPLY_COHORT_UPDATE
  | GET_INCENTIVE_JOURNEY_AUTO_APPLY_COHORT_LIST
  | POST_INCENTIVE_JOURNEY_UNASSIGN
  | POST_INCENTIVE_JOURNEY_ASSIGN_BULK_FROM_S3
  | GET_INCENTIVE_JOURNEY_ASSIGN_BULK_FROM_S3_LIST
  | POST_INCENTIVE_JOURNEY_UNASSIGN_BULK_FROM_S3
  | GET_INCENTIVE_JOURNEY_UNASSIGN_BULK_FROM_S3_LIST
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum (''BulkUserCohortMappingRunStatus))

$(mkHttpInstancesForEnum (''CampaignUserLinkType))

$(mkHttpInstancesForEnum (''IncentiveJourneyType))

$(mkHttpInstancesForEnum (''OptInPeriod))

$(mkHttpInstancesForEnum (''OptInStatus))

$(Data.Singletons.TH.genSingletons [(''IncentiveJourneyUserActionType)])
