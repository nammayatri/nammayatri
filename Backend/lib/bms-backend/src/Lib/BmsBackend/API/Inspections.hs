module Lib.BmsBackend.API.Inspections where

import qualified EulerHS.Types as ET
import Kernel.Prelude
import Lib.BmsBackend.Types
import Servant

-- | The shared secret rides as a header, not a body field -- bms-backend's
-- `/inspections` is the one admin_api route with any auth at all (see its
-- `check_ingest_key` doc comment); every other bms-backend call this repo
-- makes has none, by design on both sides.
type SubmitInspectionAPI =
  Header "x-tms-ingest-key" Text
    :> "inspections"
    :> ReqBody '[JSON] SubmitInspectionReq
    :> Post '[JSON] SubmitInspectionResp

submitInspectionAPI :: Proxy SubmitInspectionAPI
submitInspectionAPI = Proxy

submitInspection :: Maybe Text -> SubmitInspectionReq -> ET.EulerClient SubmitInspectionResp
submitInspection = ET.client submitInspectionAPI
