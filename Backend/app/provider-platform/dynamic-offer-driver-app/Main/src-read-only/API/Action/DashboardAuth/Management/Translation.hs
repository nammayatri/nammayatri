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
import EulerHS.Prelude
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "translation" :> (GetTranslationDomains :<|> (GetTranslationKeys :<|> (PostTranslationUpsert :<|> (GetTranslationSearch :<|> GetTranslationAllKeys))))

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

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getTranslationDomains merchantId city :<|> getTranslationKeys merchantId city :<|> postTranslationUpsert merchantId city :<|> getTranslationSearch merchantId city :<|> getTranslationAllKeys merchantId city

getTranslationDomains :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Translation.TranslationDomainsResp))
getTranslationDomains a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a1 a3 a2
        Tools.ActorInfo.withDashboardUserActorInfo a1 $ Domain.Action.Dashboard.Management.Translation.getTranslationDomains a3 a2
    )

getTranslationKeys :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Translation.TranslationKeysResp)))
getTranslationKeys a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.Dashboard.Management.Translation.getTranslationKeys a4 a3 a1
    )

postTranslationUpsert :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Management.Translation.TranslationUpsertReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Translation.TranslationUpsertRes))))
postTranslationUpsert a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a3 a5 a4
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/TRANSLATION/POST_TRANSLATION_UPSERT" a3 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a3 $ Domain.Action.Dashboard.Management.Translation.postTranslationUpsert a5 a4 a2 a1
    )

getTranslationSearch :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.External.Types.Language -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Management.Translation.TranslationSearchType -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Translation.TranslationSearchResp)))))))
getTranslationSearch a8 a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a6 a8 a7
        Tools.ActorInfo.withDashboardUserActorInfo a6 $ Domain.Action.Dashboard.Management.Translation.getTranslationSearch a8 a7 a5 a4 a3 a2 a1
    )

getTranslationAllKeys :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Translation.TranslationAllKeysResp))
getTranslationAllKeys a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a1 a3 a2
        Tools.ActorInfo.withDashboardUserActorInfo a1 $ Domain.Action.Dashboard.Management.Translation.getTranslationAllKeys a3 a2
    )
