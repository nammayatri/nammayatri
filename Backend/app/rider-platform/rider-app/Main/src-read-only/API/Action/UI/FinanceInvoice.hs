{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.FinanceInvoice
  ( API,
    handler,
  )
where

import qualified API.Types.UI.FinanceInvoice
import qualified Control.Lens
import qualified Domain.Action.UI.FinanceInvoice
import qualified Domain.Types.Invoice
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Invoice.PdfService
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  TokenAuth :> "finance" :> "invoice" :> "pdf" :> QueryParam "from" Lib.Finance.Invoice.PdfService.DateOrTime :> QueryParam "invoiceId" Kernel.Prelude.Text
    :> QueryParam
         "invoiceType"
         Domain.Types.Invoice.InvoiceType
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "referenceId"
         Kernel.Prelude.Text
    :> QueryParam
         "to"
         Lib.Finance.Invoice.PdfService.DateOrTime
    :> Get
         '[JSON]
         API.Types.UI.FinanceInvoice.FinanceInvoicePdfResp

handler :: Environment.FlowServer API
handler = getFinanceInvoicePdf

getFinanceInvoicePdf ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Lib.Finance.Invoice.PdfService.DateOrTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Domain.Types.Invoice.InvoiceType ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Lib.Finance.Invoice.PdfService.DateOrTime ->
  Environment.FlowHandler API.Types.UI.FinanceInvoice.FinanceInvoicePdfResp
getFinanceInvoicePdf auth from invoiceId invoiceType limit offset referenceId to = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FinanceInvoice.getFinanceInvoicePdf (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) from invoiceId invoiceType limit offset referenceId to
