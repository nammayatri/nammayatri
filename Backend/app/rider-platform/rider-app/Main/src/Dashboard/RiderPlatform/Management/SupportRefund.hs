{-# OPTIONS_GHC -Wno-orphans #-}

-- | What the dashboard's transaction log (atlas_dashboard.transaction) keeps of support refund requests:
-- a proof upload without the file (it is in S3), and a refund form without the customer's UPI id.
module Dashboard.RiderPlatform.Management.SupportRefund where

import API.Types.RiderPlatform.Management.Endpoints.SupportRefund
import Kernel.Prelude
import Kernel.Types.HideSecrets

instance HideSecrets ProofUploadReq where
  type ReqWithoutSecrets ProofUploadReq = ProofUploadTReq
  hideSecrets ProofUploadReq {fileType, reqContentType} = ProofUploadTReq {fileType, reqContentType}

instance HideSecrets RefundForm where
  hideSecrets RefundForm {..} = RefundForm {payoutVpa = "***" <$ payoutVpa, ..}

instance HideSecrets SaveDraftReq where
  hideSecrets SaveDraftReq {..} = SaveDraftReq {form = hideSecrets form, ..}

instance HideSecrets SubmitReq where
  hideSecrets SubmitReq {..} = SubmitReq {form = hideSecrets form, ..}
