{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.FareCalculation
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.FareCalculation
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Management.FareCalculation
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "fareCalculation" :> PostFareCalculationCalculateFare

type PostFareCalculationCalculateFare =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/FARE_CALCULATION/POST_FARE_CALCULATION_CALCULATE_FARE"
    :> API.Types.ProviderPlatform.Management.FareCalculation.PostFareCalculationCalculateFare

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = postFareCalculationCalculateFare merchantId city

postFareCalculationCalculateFare :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Management.FareCalculation.FareCalculationReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.FareCalculation.FareCalculationRes
postFareCalculationCalculateFare merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/FARE_CALCULATION/POST_FARE_CALCULATION_CALCULATE_FARE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.FareCalculation.postFareCalculationCalculateFare merchantShortId opCity req
    )
