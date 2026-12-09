{-# OPTIONS_GHC -Wno-orphans #-}

-- | What the dashboard's transaction log (atlas_dashboard.transaction) keeps of a proof upload: the
-- file is in S3, so only its type.
module Dashboard.RiderPlatform.Management.SupportRefund where

import API.Types.RiderPlatform.Management.Endpoints.SupportRefund
import Kernel.Types.HideSecrets

instance HideSecrets ProofUploadReq where
  type ReqWithoutSecrets ProofUploadReq = ProofUploadTReq
  hideSecrets ProofUploadReq {fileType, reqContentType} = ProofUploadTReq {fileType, reqContentType}
