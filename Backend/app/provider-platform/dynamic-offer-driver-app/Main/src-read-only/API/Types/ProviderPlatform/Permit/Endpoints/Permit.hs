{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Permit.Endpoints.Permit where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified Domain.Types.PermitApplication
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Id
import Servant hiding (Summary)
import qualified SharedLogic.Permit.Api.Types
import qualified SharedLogic.Permit.Types

type GetPermitApplicationList =
  "application" :> "list" :> QueryParam "status" Domain.Types.PermitApplication.PermitStatus :> QueryParam "permitDate" Data.Time.Day
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam "offset" Kernel.Prelude.Int
    :> MandatoryQueryParam
         "permitType"
         SharedLogic.Permit.Types.PermitType
    :> Get
         ('[JSON])
         SharedLogic.Permit.Api.Types.PermitApplicationListRes

type GetPermitApplication =
  "application" :> Capture "applicationId" (Kernel.Types.Id.Id Domain.Types.PermitApplication.PermitApplication)
    :> Get
         ('[JSON])
         SharedLogic.Permit.Api.Types.PermitApplicationDetailsRes

type GetPermitApplicationDocument =
  "application" :> Capture "applicationId" (Kernel.Types.Id.Id Domain.Types.PermitApplication.PermitApplication) :> "document"
    :> Capture
         "documentType"
         SharedLogic.Permit.Types.PermitDocumentType
    :> Get
         ('[JSON])
         SharedLogic.Permit.Api.Types.PermitDocumentRes

type PostPermitApplicationDecision =
  "application" :> Capture "applicationId" (Kernel.Types.Id.Id Domain.Types.PermitApplication.PermitApplication) :> "decision"
    :> ReqBody
         ('[JSON])
         SharedLogic.Permit.Api.Types.PermitDecisionReq
    :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess

type PostPermitApplicationDcDecision =
  "application" :> Capture "applicationId" (Kernel.Types.Id.Id Domain.Types.PermitApplication.PermitApplication) :> "dcDecision"
    :> ReqBody
         ('[JSON])
         SharedLogic.Permit.Api.Types.PermitDecisionReq
    :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess

type PostPermitPassVerify = "pass" :> "verify" :> ReqBody ('[JSON]) SharedLogic.Permit.Api.Types.PermitVerifyPassReq :> Post ('[JSON]) SharedLogic.Permit.Api.Types.PermitVerifyPassRes

type PostPermitPassReject = "pass" :> "reject" :> ReqBody ('[JSON]) SharedLogic.Permit.Api.Types.PermitRejectPassReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess

data PermitUserActionType
  = GET_PERMIT_APPLICATION_LIST
  | GET_PERMIT_APPLICATION
  | GET_PERMIT_APPLICATION_DOCUMENT
  | POST_PERMIT_APPLICATION_DECISION
  | POST_PERMIT_APPLICATION_DC_DECISION
  | POST_PERMIT_PASS_VERIFY
  | POST_PERMIT_PASS_REJECT
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [(''PermitUserActionType)])
