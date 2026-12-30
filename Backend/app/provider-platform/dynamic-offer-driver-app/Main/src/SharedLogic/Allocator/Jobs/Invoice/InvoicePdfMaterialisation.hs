{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Allocator.Jobs.Invoice.InvoicePdfMaterialisation
  ( runGenerateInvoicePdfJob,
  )
where

import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import Lib.Scheduler
import SharedLogic.Allocator (AllocatorJobType (..))
import qualified SharedLogic.Allocator as Fields
import qualified SharedLogic.CallBAP as CallBAP
import SharedLogic.Finance.InvoiceDocument (InvoicePdfFlow, materialiseInvoicePdf)
import qualified SharedLogic.SyncRide as SyncRide

-- | Render + store an invoice PDF in S3 (stamping 'pdfS3Path'). For signing
--   merchants the unsigned PDF is stored in the unverified folder, signed, then
--   published. Scheduled right after the invoice is created and fully stamped
--   (place of supply, QR), so the stored PDF is final. Idempotent — an
--   already-published invoice is skipped. Signing failures retry.
runGenerateInvoicePdfJob ::
  ( InvoicePdfFlow m r,
    CallBAP.StoredInvoiceOnStatusFlow m r c
  ) =>
  Job 'GenerateInvoicePdf ->
  m ExecutionResult
runGenerateInvoicePdfJob Job {id, jobInfo, createdAt} = withLogTag ("JobId-" <> id.getId) $ do
  let invoiceIdText = jobInfo.jobData.invoiceId
  eRes <- withTryCatch "runGenerateInvoicePdfJob" $ materialiseInvoicePdf (Id invoiceIdText)
  case eRes of
    Left err -> do
      logError $ "GenerateInvoicePdf failed for invoice " <> invoiceIdText <> ", retrying: " <> show err
      pure Retry
    Right () -> do
      outcome <-
        withTryCatch "sendStoredInvoiceOnStatus" $
          CallBAP.sendStoredInvoiceOnStatus
            (Id invoiceIdText)
            createdAt
            (\booking ride url -> SyncRide.mkRideCompletedOnStatus booking ride (Just url))
            (\booking mbRide url -> SyncRide.mkBookingCancelledOnStatus booking mbRide (Just url))
      case outcome of
        Left err -> do
          now <- getCurrentTime
          let age = diffUTCTime now createdAt
          if age > invoiceOnStatusGiveUpAfter
            then do
              logError $ "Invoice on_status gave up for " <> invoiceIdText <> ": " <> show err
              -- The PDF is stored; a pulled status still returns it.
              pure Complete
            else do
              logError $ "Invoice on_status failed for " <> invoiceIdText <> ", rescheduling: " <> show err
              -- Roughly doubles: 15s, 30s, 60s, ... capped at 5 min.
              pure $ ReSchedule (addUTCTime (min 300 (max 15 age)) now)
        Right CallBAP.InvoiceOnStatusWaiting -> do
          now <- getCurrentTime
          pure $ ReSchedule (addUTCTime 10 now)
        Right _ -> pure Complete
  where
    invoiceOnStatusGiveUpAfter :: NominalDiffTime
    invoiceOnStatusGiveUpAfter = 900
