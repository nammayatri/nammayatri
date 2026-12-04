{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.RadarTickets
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.RadarTickets
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Management.RadarTickets
import qualified Domain.Action.DashboardAuth.Management.RadarTickets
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

type API = "radarTickets" :> (GetRadarTicketsList :<|> GetRadarTicketsSummary :<|> GetRadarTicketsReporters :<|> GetRadarTicketsTicket :<|> GetRadarTicketsTicketConversation :<|> GetRadarTicketsTicketAttachment :<|> PostRadarTicketsTicketReply :<|> PostRadarTicketsUpload :<|> PostRadarTicketsCreate :<|> PostRadarTicketsTicketUpdateStatus :<|> PostRadarTicketsTicketCsat)

type GetRadarTicketsList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/GET_RADAR_TICKETS_LIST"
    :> API.Types.ProviderPlatform.Management.RadarTickets.GetRadarTicketsList

type GetRadarTicketsSummary =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/GET_RADAR_TICKETS_SUMMARY"
    :> API.Types.ProviderPlatform.Management.RadarTickets.GetRadarTicketsSummary

type GetRadarTicketsReporters =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/GET_RADAR_TICKETS_REPORTERS"
    :> API.Types.ProviderPlatform.Management.RadarTickets.GetRadarTicketsReporters

type GetRadarTicketsTicket =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/GET_RADAR_TICKETS_TICKET"
    :> API.Types.ProviderPlatform.Management.RadarTickets.GetRadarTicketsTicket

type GetRadarTicketsTicketConversation =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/GET_RADAR_TICKETS_TICKET_CONVERSATION"
    :> API.Types.ProviderPlatform.Management.RadarTickets.GetRadarTicketsTicketConversation

type GetRadarTicketsTicketAttachment =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/GET_RADAR_TICKETS_TICKET_ATTACHMENT"
    :> API.Types.ProviderPlatform.Management.RadarTickets.GetRadarTicketsTicketAttachment

type PostRadarTicketsTicketReply =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/POST_RADAR_TICKETS_TICKET_REPLY"
    :> API.Types.ProviderPlatform.Management.RadarTickets.PostRadarTicketsTicketReply

type PostRadarTicketsUpload =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/POST_RADAR_TICKETS_UPLOAD"
    :> API.Types.ProviderPlatform.Management.RadarTickets.PostRadarTicketsUpload

type PostRadarTicketsCreate =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/POST_RADAR_TICKETS_CREATE"
    :> API.Types.ProviderPlatform.Management.RadarTickets.PostRadarTicketsCreate

type PostRadarTicketsTicketUpdateStatus =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/POST_RADAR_TICKETS_TICKET_UPDATE_STATUS"
    :> API.Types.ProviderPlatform.Management.RadarTickets.PostRadarTicketsTicketUpdateStatus

type PostRadarTicketsTicketCsat =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/RADAR_TICKETS/POST_RADAR_TICKETS_TICKET_CSAT"
    :> API.Types.ProviderPlatform.Management.RadarTickets.PostRadarTicketsTicketCsat

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getRadarTicketsList merchantId city :<|> getRadarTicketsSummary merchantId city :<|> getRadarTicketsReporters merchantId city :<|> getRadarTicketsTicket merchantId city :<|> getRadarTicketsTicketConversation merchantId city :<|> getRadarTicketsTicketAttachment merchantId city :<|> postRadarTicketsTicketReply merchantId city :<|> postRadarTicketsUpload merchantId city :<|> postRadarTicketsCreate merchantId city :<|> postRadarTicketsTicketUpdateStatus merchantId city :<|> postRadarTicketsTicketCsat merchantId city

getRadarTicketsList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.RadarTickets.RadarTicketListRes)))))))
getRadarTicketsList merchantShortId opCity dashboardUser pageSize cursor priority stageName reporterEmail =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.RadarTickets.getRadarTicketsList merchantShortId opCity dashboardUser pageSize cursor priority stageName reporterEmail
    )

getRadarTicketsSummary :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.RadarTickets.RadarSummaryRes))
getRadarTicketsSummary merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.RadarTickets.getRadarTicketsSummary merchantShortId opCity dashboardUser
    )

getRadarTicketsReporters :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.RadarTickets.RadarReportersRes))
getRadarTicketsReporters merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.RadarTickets.getRadarTicketsReporters merchantShortId opCity dashboardUser
    )

getRadarTicketsTicket :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.RadarTickets.RadarTicketDetailRes)))
getRadarTicketsTicket merchantShortId opCity dashboardUser ticketId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.RadarTickets.getRadarTicketsTicket merchantShortId opCity dashboardUser ticketId
    )

getRadarTicketsTicketConversation :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.RadarTickets.RadarConversationRes)))
getRadarTicketsTicketConversation merchantShortId opCity dashboardUser ticketId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.RadarTickets.getRadarTicketsTicketConversation merchantShortId opCity dashboardUser ticketId
    )

getRadarTicketsTicketAttachment :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.RadarTickets.RadarAttachmentUrlRes))))
getRadarTicketsTicketAttachment merchantShortId opCity dashboardUser ticketId attachmentId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.RadarTickets.getRadarTicketsTicketAttachment merchantShortId opCity dashboardUser ticketId attachmentId
    )

postRadarTicketsTicketReply :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Management.RadarTickets.RadarReplyReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postRadarTicketsTicketReply merchantShortId opCity dashboardUser ticketId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/RADAR_TICKETS/POST_RADAR_TICKETS_TICKET_REPLY" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.RadarTickets.postRadarTicketsTicketReply merchantShortId opCity dashboardUser ticketId req
    )

postRadarTicketsUpload :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.RadarTickets.RadarUploadReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.RadarTickets.RadarUploadRes)))
postRadarTicketsUpload merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/RADAR_TICKETS/POST_RADAR_TICKETS_UPLOAD" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.RadarTickets.postRadarTicketsUpload merchantShortId opCity req
    )

postRadarTicketsCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.RadarTickets.RadarCreateTicketReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.RadarTickets.RadarCreateTicketRes)))
postRadarTicketsCreate merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/RADAR_TICKETS/POST_RADAR_TICKETS_CREATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.RadarTickets.postRadarTicketsCreate merchantShortId opCity dashboardUser req
    )

postRadarTicketsTicketUpdateStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Management.RadarTickets.RadarUpdateStatusReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postRadarTicketsTicketUpdateStatus merchantShortId opCity dashboardUser ticketId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/RADAR_TICKETS/POST_RADAR_TICKETS_TICKET_UPDATE_STATUS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.RadarTickets.postRadarTicketsTicketUpdateStatus merchantShortId opCity dashboardUser ticketId req
    )

postRadarTicketsTicketCsat :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Management.RadarTickets.RadarCsatReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postRadarTicketsTicketCsat merchantShortId opCity dashboardUser ticketId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/RADAR_TICKETS/POST_RADAR_TICKETS_TICKET_CSAT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.RadarTickets.postRadarTicketsTicketCsat merchantShortId opCity dashboardUser ticketId req
    )
