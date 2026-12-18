{-# OPTIONS_GHC -Wno-orphans #-}

-- | What the dashboard's transaction log (atlas_dashboard.transaction) keeps of a support refund request.
--
-- The customer's UPI id and email are masked, as everywhere else they are shown; the full values
-- are only in support_refund_request (encrypted), behind Reveal. A proof file is left out: it is
-- in S3, and the log keeps only its type.
module Dashboard.RiderPlatform.Management.SupportRefund where

import API.Types.RiderPlatform.Management.Endpoints.SupportRefund
import Kernel.Prelude
import Kernel.Types.HideSecrets
import qualified Kernel.Utils.Text as KText

instance HideSecrets RefundForm where
  hideSecrets RefundForm {..} =
    RefundForm
      { payeeVpa = KText.maskText <$> payeeVpa,
        payeeEmail = KText.maskText <$> payeeEmail,
        ..
      }

instance HideSecrets SaveDraftReq where
  hideSecrets SaveDraftReq {..} = SaveDraftReq {form = hideSecrets form, ..}

instance HideSecrets SubmitReq where
  hideSecrets SubmitReq {..} = SubmitReq {form = hideSecrets form, ..}

instance HideSecrets ProofUploadReq where
  type ReqWithoutSecrets ProofUploadReq = ProofUploadTReq
  hideSecrets ProofUploadReq {fileType, reqContentType} = ProofUploadTReq {fileType, reqContentType}
