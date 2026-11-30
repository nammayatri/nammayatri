module Lib.BmsBackend.API.Inspections where

import qualified EulerHS.Types as ET
import Kernel.Prelude
import Lib.BmsBackend.Types
import Servant

type SubmitInspectionAPI =
  "inspections"
    :> ReqBody '[JSON] SubmitInspectionReq
    :> Post '[JSON] SubmitInspectionResp

submitInspectionAPI :: Proxy SubmitInspectionAPI
submitInspectionAPI = Proxy

submitInspection :: SubmitInspectionReq -> ET.EulerClient SubmitInspectionResp
submitInspection = ET.client submitInspectionAPI
