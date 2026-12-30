-- | Enqueue the GenerateInvoicePdf allocator job when the city stores invoice PDFs
--   or digitally signs them.
module SharedLogic.Finance.InvoicePdfJob
  ( enqueueInvoicePdfJob,
    enqueueInvoicePdfJobForInvoice,
  )
where

import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.Invoice as FinanceInvoice
import qualified Lib.Finance.Storage.Queries.Invoice as QFInvoice
import Lib.Scheduler (JobCreator, JobFlow)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.Allocator (AllocatorJobType (..), GenerateInvoicePdfJobData (..))
import Storage.Beam.SchedulerJob ()
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))

enqueueInvoicePdfJob ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    JobFlow AllocatorJobType 'GenerateInvoicePdf,
    JobCreator r m
  ) =>
  Id FinanceInvoice.Invoice ->
  m ()
enqueueInvoicePdfJob invoiceId = do
  mbInv <- QFInvoice.findById invoiceId
  whenJust mbInv enqueueInvoicePdfJobForInvoice

enqueueInvoicePdfJobForInvoice ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    JobFlow AllocatorJobType 'GenerateInvoicePdf,
    JobCreator r m
  ) =>
  FinanceInvoice.Invoice ->
  m ()
enqueueInvoicePdfJobForInvoice inv = do
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = inv.merchantOperatingCityId}) Nothing
  let invoiceConfig = mbTransporterConfig >>= DTC.invoiceConfig
      shouldEnqueue =
        fromMaybe False (invoiceConfig >>= DTC.enableInvoicePdfS3Storage)
          || fromMaybe False (invoiceConfig >>= DTC.enableInvoiceDigitalSign)
  when shouldEnqueue $
    createJobIn @_ @'GenerateInvoicePdf (Just (Id inv.merchantId)) (Just (Id inv.merchantOperatingCityId)) 0 $
      GenerateInvoicePdfJobData {invoiceId = inv.id.getId}
