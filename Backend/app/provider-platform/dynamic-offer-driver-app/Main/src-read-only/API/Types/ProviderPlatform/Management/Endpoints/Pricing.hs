{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.Pricing where

import qualified Dashboard.Common
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import qualified Kernel.Types.TimeBound
import qualified Lib.Types.SpecialLocation
import Servant

data PricingCustomerSearchRes = PricingCustomerSearchRes {searchRequestId :: Kernel.Prelude.Text, searchCreatedAt :: Kernel.Prelude.UTCTime, estimates :: [PricingEstimateExplainRes]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingEngineShare = PricingEngineShare {engine :: Kernel.Prelude.Text, estimates :: Kernel.Prelude.Int, avgMultiplier :: Kernel.Prelude.Maybe Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingEstimateExplainRes = PricingEstimateExplainRes
  { estimateId :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    vehicleServiceTier :: Dashboard.Common.ServiceTierType,
    tripCategory :: Dashboard.Common.TripCategory,
    minFare :: Kernel.Types.Common.HighPrecMoney,
    maxFare :: Kernel.Types.Common.HighPrecMoney,
    engine :: Kernel.Prelude.Text,
    dpVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    congestionMultiplier :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    supplyDemandRatioFromLoc :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    supplyDemandRatioToLoc :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    fromLocGeohash :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    smartTipSuggestion :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    smartTipReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    shadowSurgeMultiplier :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    shadowSurgeVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    fareAdjustmentId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fareAdjustmentArm :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingGeohashStat = PricingGeohashStat {geohash :: Kernel.Prelude.Text, estimates :: Kernel.Prelude.Int, avgMultiplier :: Kernel.Prelude.Maybe Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingHealthRes = PricingHealthRes
  { windowHours :: Kernel.Prelude.Int,
    tiers :: [PricingTierHealth],
    engines :: [PricingEngineShare],
    topGeohashes :: [PricingGeohashStat],
    shadowComparison :: [PricingShadowComparison]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingShadowComparison = PricingShadowComparison
  { serviceTier :: Dashboard.Common.ServiceTierType,
    shadowVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    estimatesWithShadow :: Kernel.Prelude.Int,
    avgShadowMultiplier :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    avgAppliedMultiplier :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingSurgeConfig = PricingSurgeConfig
  { surgeConfigId :: Kernel.Types.Id.Id Dashboard.Common.SurgeConfig,
    vehicleServiceTier :: Dashboard.Common.ServiceTierType,
    timeBounds :: Kernel.Types.TimeBound.TimeBound,
    version :: Kernel.Prelude.Int,
    status :: PricingSurgeStatus,
    rows :: [PricingSurgeRow],
    minMultiplier :: Kernel.Types.Common.Centesimal,
    maxMultiplier :: Kernel.Types.Common.Centesimal,
    maxDeltaPerUpdate :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    applyOnExtraDistanceOnly :: Kernel.Prelude.Bool,
    excludedAreas :: Kernel.Prelude.Maybe [Lib.Types.SpecialLocation.Area],
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdBy :: Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingSurgeConfigListRes = PricingSurgeConfigListRes {configs :: [PricingSurgeConfig]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingSurgeConfigReq = PricingSurgeConfigReq
  { vehicleServiceTier :: Dashboard.Common.ServiceTierType,
    timeBounds :: Kernel.Types.TimeBound.TimeBound,
    rows :: [PricingSurgeRow],
    minMultiplier :: Kernel.Types.Common.Centesimal,
    maxMultiplier :: Kernel.Types.Common.Centesimal,
    maxDeltaPerUpdate :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    applyOnExtraDistanceOnly :: Kernel.Prelude.Bool,
    excludedAreas :: Kernel.Prelude.Maybe [Lib.Types.SpecialLocation.Area],
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingSurgeConfigTReq = PricingSurgeConfigTReq
  { vehicleServiceTier :: Dashboard.Common.ServiceTierType,
    timeBounds :: Kernel.Types.TimeBound.TimeBound,
    rows :: [PricingSurgeRow],
    minMultiplier :: Kernel.Types.Common.Centesimal,
    maxMultiplier :: Kernel.Types.Common.Centesimal,
    maxDeltaPerUpdate :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    applyOnExtraDistanceOnly :: Kernel.Prelude.Bool,
    excludedAreas :: Kernel.Prelude.Maybe [Lib.Types.SpecialLocation.Area],
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets PricingSurgeConfigReq where
  type ReqWithoutSecrets PricingSurgeConfigReq = PricingSurgeConfigTReq
  hideSecrets (PricingSurgeConfigReq {..}) = (PricingSurgeConfigTReq {rows = map hideSecrets rows, ..})

data PricingSurgeConfigRes = PricingSurgeConfigRes {surgeConfigId :: Kernel.Types.Id.Id Dashboard.Common.SurgeConfig, version :: Kernel.Prelude.Int, status :: PricingSurgeStatus}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingSurgePreviewReq = PricingSurgePreviewReq
  { surgeConfigId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.SurgeConfig),
    rows :: Kernel.Prelude.Maybe [PricingSurgeRow],
    minMultiplier :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    maxMultiplier :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    signals :: PricingSurgeSignals
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingSurgePreviewTReq = PricingSurgePreviewTReq
  { surgeConfigId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.SurgeConfig),
    rows :: Kernel.Prelude.Maybe [PricingSurgeRow],
    minMultiplier :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    maxMultiplier :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    signals :: PricingSurgeSignals
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets PricingSurgePreviewReq where
  type ReqWithoutSecrets PricingSurgePreviewReq = PricingSurgePreviewTReq
  hideSecrets (PricingSurgePreviewReq {..}) = (PricingSurgePreviewTReq {rows = fmap (map hideSecrets) rows, signals = hideSecrets signals, ..})

data PricingSurgePreviewRes = PricingSurgePreviewRes
  { matchedRowIndex :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    congestionMultiplier :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    congestionPerMinCharge :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingSurgeRow = PricingSurgeRow
  { qarMin :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    qarMax :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    supplyDemandRatioMin :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    supplyDemandRatioMax :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    distanceKmMin :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    distanceKmMax :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    durationMinutesMin :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    durationMinutesMax :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dropQarMin :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    dropQarMax :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    rainStatuses :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    congestionMultiplier :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    congestionPerMinCharge :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PricingSurgeRow where
  hideSecrets = Kernel.Prelude.identity

data PricingSurgeSignals = PricingSurgeSignals
  { qar :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    supplyDemandRatio :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    distanceKm :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    durationMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dropQar :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    rainStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PricingSurgeSignals where
  hideSecrets = Kernel.Prelude.identity

data PricingSurgeStatus
  = DRAFT
  | SHADOW
  | ACTIVE
  | ARCHIVED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PricingSurgeStatus where
  hideSecrets = Kernel.Prelude.identity

data PricingSurgeStatusReq = PricingSurgeStatusReq {status :: PricingSurgeStatus}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PricingSurgeStatusTReq = PricingSurgeStatusTReq {status :: PricingSurgeStatus}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets PricingSurgeStatusReq where
  type ReqWithoutSecrets PricingSurgeStatusReq = PricingSurgeStatusTReq
  hideSecrets (PricingSurgeStatusReq {..}) = PricingSurgeStatusTReq {status = hideSecrets status}

data PricingTierHealth = PricingTierHealth
  { serviceTier :: Dashboard.Common.ServiceTierType,
    totalEstimates :: Kernel.Prelude.Int,
    decidedEstimates :: Kernel.Prelude.Int,
    surgedEstimates :: Kernel.Prelude.Int,
    avgMultiplier :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GetPricingSurgeList = "surge" :> "list" :> QueryParam "serviceTier" Dashboard.Common.ServiceTierType :> Get '[JSON] PricingSurgeConfigListRes

type PostPricingSurgeCreate = "surge" :> "create" :> ReqBody '[JSON] PricingSurgeConfigReq :> Post '[JSON] PricingSurgeConfigRes

type PostPricingSurgeUpdate =
  "surge" :> Capture "surgeConfigId" (Kernel.Types.Id.Id Dashboard.Common.SurgeConfig) :> "update" :> ReqBody '[JSON] PricingSurgeConfigReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostPricingSurgeStatus =
  "surge" :> Capture "surgeConfigId" (Kernel.Types.Id.Id Dashboard.Common.SurgeConfig) :> "status" :> ReqBody '[JSON] PricingSurgeStatusReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostPricingSurgePreview = "surge" :> "preview" :> ReqBody '[JSON] PricingSurgePreviewReq :> Post '[JSON] PricingSurgePreviewRes

type GetPricingObservabilityEstimate = "observability" :> "estimate" :> Capture "estimateId" Kernel.Prelude.Text :> Get '[JSON] PricingEstimateExplainRes

type GetPricingObservabilityCustomer = "observability" :> "customer" :> MandatoryQueryParam "phone" Kernel.Prelude.Text :> Get '[JSON] PricingCustomerSearchRes

type GetPricingObservabilityHealth = "observability" :> "health" :> QueryParam "hours" Kernel.Prelude.Int :> Get '[JSON] PricingHealthRes

data PricingUserActionType
  = GET_PRICING_SURGE_LIST
  | POST_PRICING_SURGE_CREATE
  | POST_PRICING_SURGE_UPDATE
  | POST_PRICING_SURGE_STATUS
  | POST_PRICING_SURGE_PREVIEW
  | GET_PRICING_OBSERVABILITY_ESTIMATE
  | GET_PRICING_OBSERVABILITY_CUSTOMER
  | GET_PRICING_OBSERVABILITY_HEALTH
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''PricingUserActionType])
