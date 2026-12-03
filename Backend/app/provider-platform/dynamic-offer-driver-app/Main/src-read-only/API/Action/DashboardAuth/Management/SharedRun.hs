{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.SharedRun
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.SharedRun
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Management.SharedRun
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "sharedRun" :> (GetSharedRunList :<|> (GetSharedRunDetail :<|> GetSharedRunJobs))

type GetSharedRunList = DashboardUserAuth ('DRIVER_OFFER_BPP_MANAGEMENT) "PROVIDER_MANAGEMENT/SHARED_RUN/GET_SHARED_RUN_LIST" :> API.Types.ProviderPlatform.Management.SharedRun.GetSharedRunList

type GetSharedRunDetail = DashboardUserAuth ('DRIVER_OFFER_BPP_MANAGEMENT) "PROVIDER_MANAGEMENT/SHARED_RUN/GET_SHARED_RUN_DETAIL" :> API.Types.ProviderPlatform.Management.SharedRun.GetSharedRunDetail

type GetSharedRunJobs = DashboardUserAuth ('DRIVER_OFFER_BPP_MANAGEMENT) "PROVIDER_MANAGEMENT/SHARED_RUN/GET_SHARED_RUN_JOBS" :> API.Types.ProviderPlatform.Management.SharedRun.GetSharedRunJobs

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getSharedRunList merchantId city :<|> getSharedRunDetail merchantId city :<|> getSharedRunJobs merchantId city

getSharedRunList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.UTCTime) -> Environment.FlowHandler API.Types.ProviderPlatform.Management.SharedRun.SharedRunListRes))))))
getSharedRunList a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a5 a7 a6
        Tools.ActorInfo.withDashboardUserActorInfo a5 $ Domain.Action.Dashboard.Management.SharedRun.getSharedRunList a7 a6 a4 a3 a2 a1
    )

getSharedRunDetail :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.SharedRun.SharedRunDetailRes)))
getSharedRunDetail a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.Dashboard.Management.SharedRun.getSharedRunDetail a4 a3 a1
    )

getSharedRunJobs :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.SharedRun.SharedRunJobsRes))
getSharedRunJobs a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a1 a3 a2
        Tools.ActorInfo.withDashboardUserActorInfo a1 $ Domain.Action.Dashboard.Management.SharedRun.getSharedRunJobs a3 a2
    )
