{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.Translation
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.Translation
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Management.Translation
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "translation" :> (GetTranslationDomains :<|> GetTranslationKeys :<|> PostTranslationUpsert :<|> GetTranslationSearch :<|> GetTranslationAllKeys)

type GetTranslationDomains =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TRANSLATION/GET_TRANSLATION_DOMAINS"
    :> API.Types.ProviderPlatform.Management.Translation.GetTranslationDomains

type GetTranslationKeys =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TRANSLATION/GET_TRANSLATION_KEYS"
    :> API.Types.ProviderPlatform.Management.Translation.GetTranslationKeys

type PostTranslationUpsert =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TRANSLATION/POST_TRANSLATION_UPSERT"
    :> API.Types.ProviderPlatform.Management.Translation.PostTranslationUpsert

type GetTranslationSearch =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TRANSLATION/GET_TRANSLATION_SEARCH"
    :> API.Types.ProviderPlatform.Management.Translation.GetTranslationSearch

type GetTranslationAllKeys =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/TRANSLATION/GET_TRANSLATION_ALL_KEYS"
    :> API.Types.ProviderPlatform.Management.Translation.GetTranslationAllKeys

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getTranslationDomains merchantId city :<|> getTranslationKeys merchantId city :<|> postTranslationUpsert merchantId city :<|> getTranslationSearch merchantId city :<|> getTranslationAllKeys merchantId city

getTranslationDomains :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Translation.TranslationDomainsResp
getTranslationDomains merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Translation.getTranslationDomains merchantShortId opCity
    )

getTranslationKeys :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Translation.TranslationKeysResp
getTranslationKeys merchantShortId opCity dashboardUser domain =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Translation.getTranslationKeys merchantShortId opCity domain
    )

postTranslationUpsert :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> API.Types.ProviderPlatform.Management.Translation.TranslationUpsertReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Translation.TranslationUpsertRes
postTranslationUpsert merchantShortId opCity dashboardUser domain req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/TRANSLATION/POST_TRANSLATION_UPSERT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Translation.postTranslationUpsert merchantShortId opCity domain req
    )

getTranslationSearch :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.External.Types.Language -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Text -> API.Types.ProviderPlatform.Management.Translation.TranslationSearchType -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Translation.TranslationSearchResp
getTranslationSearch merchantShortId opCity dashboardUser language limit offset searchValue searchType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Translation.getTranslationSearch merchantShortId opCity language limit offset searchValue searchType
    )

getTranslationAllKeys :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Translation.TranslationAllKeysResp
getTranslationAllKeys merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Translation.getTranslationAllKeys merchantShortId opCity
    )
