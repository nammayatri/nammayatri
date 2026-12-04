{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.SubscriptionTransaction
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.SubscriptionTransaction
import qualified API.Types.ProviderPlatform.Fleet.Driver
import qualified API.Types.UI.SubscriptionTransaction
import qualified Control.Lens
import qualified Data.Time
import qualified Domain.Action.Dashboard.AppManagement.SubscriptionTransaction
import qualified Domain.Action.DashboardAuth.AppManagement.SubscriptionTransaction
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.LedgerEntry
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "subscriptionTransaction" :> GetSubscriptionTransactionSubscriptionTransactions

type GetSubscriptionTransactionSubscriptionTransactions =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_APP_MANAGEMENT/SUBSCRIPTION_TRANSACTION/GET_SUBSCRIPTION_TRANSACTION_SUBSCRIPTION_TRANSACTIONS"
    :> API.Types.Dashboard.AppManagement.SubscriptionTransaction.GetSubscriptionTransactionSubscriptionTransactions

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getSubscriptionTransactionSubscriptionTransactions merchantId city

getSubscriptionTransactionSubscriptionTransactions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Data.Time.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Lib.Finance.Domain.Types.LedgerEntry.EntryStatus -> (Kernel.Prelude.Maybe Data.Time.UTCTime -> Environment.FlowHandler API.Types.UI.SubscriptionTransaction.SubscriptionTransactionResponse)))))))))
getSubscriptionTransactionSubscriptionTransactions merchantShortId opCity dashboardUser fromDate limit maxAmount minAmount offset status toDate =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.AppManagement.SubscriptionTransaction.getSubscriptionTransactionSubscriptionTransactions merchantShortId opCity dashboardUser fromDate limit maxAmount minAmount offset status toDate
    )
