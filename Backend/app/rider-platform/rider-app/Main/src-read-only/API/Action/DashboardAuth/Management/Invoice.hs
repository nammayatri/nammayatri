{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.Invoice
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.Management.Invoice
import qualified Control.Lens
import qualified Data.Text
import qualified Domain.Action.Dashboard.Invoice
import qualified "beckn-spec" Domain.Types.Invoice
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.Invoice
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "invoice" :> (GetInvoiceInvoice :<|> GetInvoiceFinanceList :<|> GetInvoiceFinancePdf)

type GetInvoiceInvoice = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/INVOICE/GET_INVOICE_INVOICE" :> API.Types.RiderPlatform.Management.Invoice.GetInvoiceInvoice

type GetInvoiceFinanceList = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/INVOICE/GET_INVOICE_FINANCE_LIST" :> API.Types.RiderPlatform.Management.Invoice.GetInvoiceFinanceList

type GetInvoiceFinancePdf = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/INVOICE/GET_INVOICE_FINANCE_PDF" :> API.Types.RiderPlatform.Management.Invoice.GetInvoiceFinancePdf

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getInvoiceInvoice merchantId city :<|> getInvoiceFinanceList merchantId city :<|> getInvoiceFinancePdf merchantId city

getInvoiceInvoice :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.UTCTime -> (Data.Text.Text -> (Kernel.Prelude.UTCTime -> Environment.FlowHandler [API.Types.RiderPlatform.Management.Invoice.InvoiceRes])))))
getInvoiceInvoice merchantShortId opCity dashboardUser from phoneNumber to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Invoice.getInvoiceInvoice merchantShortId opCity from phoneNumber to
    )

getInvoiceFinanceList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Data.Text.Text -> (Kernel.Prelude.Maybe Data.Text.Text -> (Kernel.Prelude.Maybe Domain.Types.Invoice.InvoiceType -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Data.Text.Text -> (Kernel.Prelude.Maybe Lib.Finance.Domain.Types.Invoice.InvoiceStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.RiderPlatform.Management.Invoice.FinanceInvoiceListRes)))))))))))
getInvoiceFinanceList merchantShortId opCity dashboardUser from invoiceId invoiceNumber invoiceType limit offset referenceId status to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Invoice.getInvoiceFinanceList merchantShortId opCity from invoiceId invoiceNumber invoiceType limit offset referenceId status to
    )

getInvoiceFinancePdf :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Text.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.Invoice.FinanceInvoicePdfRes)))
getInvoiceFinancePdf merchantShortId opCity dashboardUser invoiceId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Invoice.getInvoiceFinancePdf merchantShortId opCity invoiceId
    )
