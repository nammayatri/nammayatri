{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.IssueManagement.IssueList
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.IssueManagement.IssueList
import qualified Control.Lens
import qualified Data.Aeson
import qualified Domain.Action.Dashboard.IssueManagement.IssueList
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "issue" :> (GetIssueListV1 :<|> PostIssueListTicketStatusCallBack)

type GetIssueListV1 = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE_LIST/GET_ISSUE_LIST_V1" :> API.Types.RiderPlatform.IssueManagement.IssueList.GetIssueListV1

type PostIssueListTicketStatusCallBack =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_ISSUE_MANAGEMENT/ISSUE_LIST/POST_ISSUE_LIST_TICKET_STATUS_CALL_BACK"
    :> API.Types.RiderPlatform.IssueManagement.IssueList.PostIssueListTicketStatusCallBack

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getIssueListV1 merchantId city :<|> postIssueListTicketStatusCallBack merchantId city

getIssueListV1 :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.RiderPlatform.IssueManagement.IssueList.IssueListRes))))))))
getIssueListV1 merchantShortId opCity dashboardUser limit offset mobileCountryCode mobileNumber from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.IssueList.getIssueListV1 merchantShortId opCity limit offset mobileCountryCode mobileNumber from to
    )

postIssueListTicketStatusCallBack :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Aeson.Value -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postIssueListTicketStatusCallBack merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_ISSUE_MANAGEMENT/ISSUE_LIST/POST_ISSUE_LIST_TICKET_STATUS_CALL_BACK" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.IssueManagement.IssueList.postIssueListTicketStatusCallBack merchantShortId opCity req
    )
