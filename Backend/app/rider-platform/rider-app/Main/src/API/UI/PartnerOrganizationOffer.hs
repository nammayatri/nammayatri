{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.PartnerOrganizationOffer
  ( API,
    handler,
  )
where

import qualified Domain.Action.UI.PartnerOrganizationOffer as DPOO
import qualified Domain.Types.PartnerOrgConfig as DPOC
import Domain.Types.PartnerOrganization
import Environment
import Kernel.Prelude
import Kernel.Types.Id
import qualified Kernel.Types.Logging as Log
import Kernel.Utils.Common hiding (withLogTag)
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Servant hiding (throwError)
import qualified Storage.CachedQueries.PartnerOrgConfig as CQPOC
import Tools.Auth

-- | POST /partnerOrganization/offers/enroll, authenticated by the partner's x-api-key header.
type API =
  "partnerOrganization"
    :> PartnerOrganizationAPIKey
    :> "offers"
    :> "enroll"
    :> ReqBody '[JSON] DPOO.EnrollReq
    :> Post '[JSON] DPOO.EnrollResp

handler :: FlowServer API
handler = enroll

enroll :: PartnerOrganization -> DPOO.EnrollReq -> FlowHandler DPOO.EnrollResp
enroll pOrg req = withFlowHandlerAPI . Log.withLogTag ("PartnerOfferEnroll:" <> pOrg.orgId.getId <> ":" <> req.requestId) $ do
  checkEnrollRateLimit pOrg
  DPOO.enrollCustomers pOrg req

-- | Uses the partner's RATE_LIMIT config when it has one. A partner without that config
-- is not rate limited here.
checkEnrollRateLimit :: PartnerOrganization -> Flow ()
checkEnrollRateLimit pOrg =
  CQPOC.findByIdAndCfgType pOrg.orgId DPOC.RATE_LIMIT >>= \case
    Nothing -> logWarning "No RATE_LIMIT partner config, offer enrollment is not rate limited."
    Just pOrgCfg -> do
      rateLimitCfg <- DPOC.getRateLimitConfig pOrgCfg.config
      checkSlidingWindowLimitWithOptions hitsCountKey rateLimitCfg.rateLimitOptions
  where
    hitsCountKey = "BAP:PartnerOrgId:" <> pOrg.orgId.getId <> ":OfferEnroll:hitsCount"
