{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.Communication
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.Communication
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Data.Time.Calendar
import qualified Domain.Action.Dashboard.Management.Communication
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "communication" :> (PostCommunicationCreate :<|> GetCommunicationList :<|> GetCommunicationInfo :<|> PostCommunicationSend :<|> PutCommunicationEdit :<|> DeleteCommunicationDelete :<|> GetCommunicationDeliveryStatus :<|> GetCommunicationRecipients :<|> GetCommunicationTemplate)

type PostCommunicationCreate =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/COMMUNICATION/POST_COMMUNICATION_CREATE"
    :> API.Types.ProviderPlatform.Management.Communication.PostCommunicationCreate

type GetCommunicationList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/COMMUNICATION/GET_COMMUNICATION_LIST"
    :> API.Types.ProviderPlatform.Management.Communication.GetCommunicationList

type GetCommunicationInfo =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/COMMUNICATION/GET_COMMUNICATION_INFO"
    :> API.Types.ProviderPlatform.Management.Communication.GetCommunicationInfo

type PostCommunicationSend =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/COMMUNICATION/POST_COMMUNICATION_SEND"
    :> API.Types.ProviderPlatform.Management.Communication.PostCommunicationSend

type PutCommunicationEdit =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/COMMUNICATION/PUT_COMMUNICATION_EDIT"
    :> API.Types.ProviderPlatform.Management.Communication.PutCommunicationEdit

type DeleteCommunicationDelete =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/COMMUNICATION/DELETE_COMMUNICATION_DELETE"
    :> API.Types.ProviderPlatform.Management.Communication.DeleteCommunicationDelete

type GetCommunicationDeliveryStatus =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/COMMUNICATION/GET_COMMUNICATION_DELIVERY_STATUS"
    :> API.Types.ProviderPlatform.Management.Communication.GetCommunicationDeliveryStatus

type GetCommunicationRecipients =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/COMMUNICATION/GET_COMMUNICATION_RECIPIENTS"
    :> API.Types.ProviderPlatform.Management.Communication.GetCommunicationRecipients

type GetCommunicationTemplate =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/COMMUNICATION/GET_COMMUNICATION_TEMPLATE"
    :> API.Types.ProviderPlatform.Management.Communication.GetCommunicationTemplate

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postCommunicationCreate merchantId city :<|> getCommunicationList merchantId city :<|> getCommunicationInfo merchantId city :<|> postCommunicationSend merchantId city :<|> putCommunicationEdit merchantId city :<|> deleteCommunicationDelete merchantId city :<|> getCommunicationDeliveryStatus merchantId city :<|> getCommunicationRecipients merchantId city :<|> getCommunicationTemplate merchantId city

postCommunicationCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Person -> (API.Types.ProviderPlatform.Management.Communication.CreateCommunicationRequest -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Communication.CreateCommunicationResponse))))
postCommunicationCreate merchantShortId opCity dashboardUser personId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/COMMUNICATION/POST_COMMUNICATION_CREATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Communication.postCommunicationCreate merchantShortId opCity personId req
    )

getCommunicationList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.Communication.CommunicationListType -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.Communication.CommunicationChannelType -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.Communication.CommunicationDomainType -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Data.Time.Calendar.Day -> (Kernel.Prelude.Maybe Data.Time.Calendar.Day -> (Kernel.Types.Id.Id Dashboard.Common.Person -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Communication.CommunicationListResponse)))))))))))
getCommunicationList merchantShortId opCity dashboardUser listType channel domain search limit offset fromDate toDate personId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Communication.getCommunicationList merchantShortId opCity listType channel domain search limit offset fromDate toDate personId
    )

getCommunicationInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Communication -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Communication.CommunicationInfoResponse)))
getCommunicationInfo merchantShortId opCity dashboardUser communicationId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Communication.getCommunicationInfo merchantShortId opCity communicationId
    )

postCommunicationSend :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Communication -> (API.Types.ProviderPlatform.Management.Communication.SendCommunicationRequest -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postCommunicationSend merchantShortId opCity dashboardUser communicationId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/COMMUNICATION/POST_COMMUNICATION_SEND" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Communication.postCommunicationSend merchantShortId opCity communicationId req
    )

putCommunicationEdit :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Communication -> (API.Types.ProviderPlatform.Management.Communication.EditCommunicationRequest -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
putCommunicationEdit merchantShortId opCity dashboardUser communicationId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/COMMUNICATION/PUT_COMMUNICATION_EDIT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Communication.putCommunicationEdit merchantShortId opCity communicationId req
    )

deleteCommunicationDelete :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Communication -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
deleteCommunicationDelete merchantShortId opCity dashboardUser communicationId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/COMMUNICATION/DELETE_COMMUNICATION_DELETE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Communication.deleteCommunicationDelete merchantShortId opCity communicationId
    )

getCommunicationDeliveryStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Communication -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.Communication.CommunicationChannelType -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.Communication.CommunicationDeliveryStatusType -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Communication.DeliveryStatusResponse)))))))
getCommunicationDeliveryStatus merchantShortId opCity dashboardUser communicationId channel status limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Communication.getCommunicationDeliveryStatus merchantShortId opCity communicationId channel status limit offset
    )

getCommunicationRecipients :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.Communication.CommunicationRoleType -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Communication.RecipientsResponse)))))))))
getCommunicationRecipients merchantShortId opCity dashboardUser role fleetOwnerId operatorId search selectAll limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Communication.getCommunicationRecipients merchantShortId opCity role fleetOwnerId operatorId search selectAll limit offset
    )

getCommunicationTemplate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.Communication.CommunicationDomainType -> (API.Types.ProviderPlatform.Management.Communication.CommunicationChannelType -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Communication.CommunicationTemplateResponse))))
getCommunicationTemplate merchantShortId opCity dashboardUser domain channel =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Communication.getCommunicationTemplate merchantShortId opCity domain channel
    )
