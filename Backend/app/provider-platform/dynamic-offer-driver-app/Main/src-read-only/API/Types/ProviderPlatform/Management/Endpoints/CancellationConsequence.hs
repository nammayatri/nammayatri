{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.CancellationConsequence where

import qualified BecknV2.OnDemand.FareBreakup.Tax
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
import Servant

data CancellationConsequenceListItem = CancellationConsequenceListItem {rowId :: Kernel.Types.Id.Id Dashboard.Common.CancellationConsequenceMatrix, row :: CancellationConsequenceRowAPI}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CancellationConsequenceListRes = CancellationConsequenceListRes {rows :: [CancellationConsequenceListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CancellationConsequenceRowAPI = CancellationConsequenceRowAPI
  { faultVerdict :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    faultRule :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancelledBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripCategory :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    scheduledAcceptanceMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    isAutoAccepted :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicleServiceTier :: Kernel.Prelude.Maybe Dashboard.Common.ServiceTierType,
    cohortJourneyMappingId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping),
    area :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentInstrument :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    minDriverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    maxDriverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    timeBounds :: Kernel.Prelude.Maybe Kernel.Types.TimeBound.TimeBound,
    customerDeduction :: Kernel.Prelude.Maybe DeductionAPIEntity,
    customerCommissionAndTax :: Kernel.Prelude.Maybe CommissionAndTaxAPI,
    driverDeduction :: Kernel.Prelude.Maybe DeductionAPIEntity,
    collectionMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    waiveOffAllowed :: Kernel.Prelude.Bool,
    maxWaiveOffsPerPeriod :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    waiveOffPeriodDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    blacklistDriverForRiderSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    countsTowardDriverCancellationRate :: Kernel.Prelude.Bool,
    countsTowardCustomerCancellationStats :: Kernel.Prelude.Bool,
    exemptDashboardBookings :: Kernel.Prelude.Bool,
    driverNotificationKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerNotificationKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    active :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CancellationConsequenceRowAPIT = CancellationConsequenceRowAPIT
  { faultVerdict :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    faultRule :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancelledBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripCategory :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    scheduledAcceptanceMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    isAutoAccepted :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicleServiceTier :: Kernel.Prelude.Maybe Dashboard.Common.ServiceTierType,
    cohortJourneyMappingId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.CohortJourneyMapping),
    area :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentInstrument :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    minDriverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    maxDriverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    timeBounds :: Kernel.Prelude.Maybe Kernel.Types.TimeBound.TimeBound,
    customerDeduction :: Kernel.Prelude.Maybe DeductionAPIEntityT,
    customerCommissionAndTax :: Kernel.Prelude.Maybe CommissionAndTaxAPIT,
    driverDeduction :: Kernel.Prelude.Maybe DeductionAPIEntityT,
    collectionMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    waiveOffAllowed :: Kernel.Prelude.Bool,
    maxWaiveOffsPerPeriod :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    waiveOffPeriodDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    blacklistDriverForRiderSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    countsTowardDriverCancellationRate :: Kernel.Prelude.Bool,
    countsTowardCustomerCancellationStats :: Kernel.Prelude.Bool,
    exemptDashboardBookings :: Kernel.Prelude.Bool,
    driverNotificationKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerNotificationKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    active :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets CancellationConsequenceRowAPI where
  type ReqWithoutSecrets CancellationConsequenceRowAPI = CancellationConsequenceRowAPIT
  hideSecrets (CancellationConsequenceRowAPI {..}) = (CancellationConsequenceRowAPIT {customerDeduction = hideSecrets <$> customerDeduction, customerCommissionAndTax = hideSecrets <$> customerCommissionAndTax, driverDeduction = hideSecrets <$> driverDeduction, ..})

data ChargeRateAPI
  = FixedRateAPIEntity Kernel.Types.Common.HighPrecMoney
  | PercentageRateAPIEntity Kernel.Types.Common.HighPrecMoney
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ChargeRateAPI where
  hideSecrets = Kernel.Prelude.identity

data CoinDeductionAPI = CoinDeductionAPI {coins :: Kernel.Prelude.Int, expirySeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CoinDeductionAPI where
  hideSecrets = Kernel.Prelude.identity

data CommissionAndTaxAPI = CommissionAndTaxAPI
  { taxPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cgstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    sgstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    igstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    commission :: Kernel.Prelude.Maybe ChargeRateAPI,
    amountsInclusiveOfTax :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    commissionTax :: Kernel.Prelude.Maybe BecknV2.OnDemand.FareBreakup.Tax.TaxConfig
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommissionAndTaxAPIT = CommissionAndTaxAPIT
  { taxPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cgstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    sgstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    igstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    commission :: Kernel.Prelude.Maybe ChargeRateAPI,
    amountsInclusiveOfTax :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    commissionTax :: Kernel.Prelude.Maybe BecknV2.OnDemand.FareBreakup.Tax.TaxConfig
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets CommissionAndTaxAPI where
  type ReqWithoutSecrets CommissionAndTaxAPI = CommissionAndTaxAPIT
  hideSecrets (CommissionAndTaxAPI {..}) = (CommissionAndTaxAPIT {commission = hideSecrets <$> commission, ..})

data CreateCancellationConsequenceReq = CreateCancellationConsequenceReq {row :: CancellationConsequenceRowAPI}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateCancellationConsequenceTReq = CreateCancellationConsequenceTReq {row :: CancellationConsequenceRowAPIT}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets CreateCancellationConsequenceReq where
  type ReqWithoutSecrets CreateCancellationConsequenceReq = CreateCancellationConsequenceTReq
  hideSecrets (CreateCancellationConsequenceReq {..}) = CreateCancellationConsequenceTReq {row = hideSecrets row}

data DeductionAPIEntity
  = CoinDeductionAPIEntity CoinDeductionAPI
  | MoneyDeductionAPIEntity MoneyDeductionAPI
  | CoinAdditionAPIEntity CoinDeductionAPI
  | MoneyAdditionAPIEntity MoneyDeductionAPI
  | RideCreditDeductionAPIEntity MoneyDeductionAPI
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DeductionAPIEntityT
  = CoinDeductionAPIEntityT CoinDeductionAPI
  | MoneyDeductionAPIEntityT MoneyDeductionAPIT
  | CoinAdditionAPIEntityT CoinDeductionAPI
  | MoneyAdditionAPIEntityT MoneyDeductionAPIT
  | RideCreditDeductionAPIEntityT MoneyDeductionAPIT
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets DeductionAPIEntity where
  type ReqWithoutSecrets DeductionAPIEntity = DeductionAPIEntityT
  hideSecrets req = case req of
    CoinDeductionAPIEntity inner -> CoinDeductionAPIEntityT (hideSecrets inner)
    MoneyDeductionAPIEntity inner -> MoneyDeductionAPIEntityT (hideSecrets inner)
    CoinAdditionAPIEntity inner -> CoinAdditionAPIEntityT (hideSecrets inner)
    MoneyAdditionAPIEntity inner -> MoneyAdditionAPIEntityT (hideSecrets inner)
    RideCreditDeductionAPIEntity inner -> RideCreditDeductionAPIEntityT (hideSecrets inner)

data FaultRuleRegistryEntryAPI = FaultRuleRegistryEntryAPI {name :: Kernel.Prelude.Text, description :: Kernel.Prelude.Text, active :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FaultRuleRegistryListRes = FaultRuleRegistryListRes {entries :: [FaultRuleRegistryEntryAPI]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FixedMoneyAPI = FixedMoneyAPI {amount :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets FixedMoneyAPI where
  hideSecrets = Kernel.Prelude.identity

data MoneyDeductionAPI
  = FixedMoneyAPIEntity FixedMoneyAPI
  | PercentageMoneyAPIEntity PercentageMoneyAPI
  | MatchBookingDepositAPIEntity
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MoneyDeductionAPIT
  = FixedMoneyAPIEntityT FixedMoneyAPI
  | PercentageMoneyAPIEntityT PercentageMoneyAPI
  | MatchBookingDepositAPIEntityT
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets MoneyDeductionAPI where
  type ReqWithoutSecrets MoneyDeductionAPI = MoneyDeductionAPIT
  hideSecrets req = case req of
    FixedMoneyAPIEntity inner -> FixedMoneyAPIEntityT (hideSecrets inner)
    PercentageMoneyAPIEntity inner -> PercentageMoneyAPIEntityT (hideSecrets inner)
    MatchBookingDepositAPIEntity -> MatchBookingDepositAPIEntityT

data PercentageMoneyAPI = PercentageMoneyAPI
  { percentage :: Kernel.Types.Common.HighPrecMoney,
    minAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    maxAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PercentageMoneyAPI where
  hideSecrets = Kernel.Prelude.identity

data UpdateCancellationConsequenceReq = UpdateCancellationConsequenceReq {rowId :: Kernel.Types.Id.Id Dashboard.Common.CancellationConsequenceMatrix, row :: CancellationConsequenceRowAPI}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateCancellationConsequenceTReq = UpdateCancellationConsequenceTReq {rowId :: Kernel.Types.Id.Id Dashboard.Common.CancellationConsequenceMatrix, row :: CancellationConsequenceRowAPIT}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets UpdateCancellationConsequenceReq where
  type ReqWithoutSecrets UpdateCancellationConsequenceReq = UpdateCancellationConsequenceTReq
  hideSecrets (UpdateCancellationConsequenceReq {..}) = (UpdateCancellationConsequenceTReq {row = hideSecrets row, ..})

data UpsertFaultRuleRegistryReq = UpsertFaultRuleRegistryReq {name :: Kernel.Prelude.Text, description :: Kernel.Prelude.Text, active :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpsertFaultRuleRegistryReq where
  hideSecrets = Kernel.Prelude.identity

type GetCancellationConsequenceList = "list" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int :> Get '[JSON] CancellationConsequenceListRes

type PostCancellationConsequenceCreate = "create" :> ReqBody '[JSON] CreateCancellationConsequenceReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostCancellationConsequenceUpdate = "update" :> ReqBody '[JSON] UpdateCancellationConsequenceReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetCancellationConsequenceRegistryList = "registry" :> "list" :> Get '[JSON] FaultRuleRegistryListRes

type PostCancellationConsequenceRegistryUpsert = "registry" :> "upsert" :> ReqBody '[JSON] UpsertFaultRuleRegistryReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

data CancellationConsequenceUserActionType
  = GET_CANCELLATION_CONSEQUENCE_LIST
  | POST_CANCELLATION_CONSEQUENCE_CREATE
  | POST_CANCELLATION_CONSEQUENCE_UPDATE
  | GET_CANCELLATION_CONSEQUENCE_REGISTRY_LIST
  | POST_CANCELLATION_CONSEQUENCE_REGISTRY_UPSERT
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''CancellationConsequenceUserActionType])
