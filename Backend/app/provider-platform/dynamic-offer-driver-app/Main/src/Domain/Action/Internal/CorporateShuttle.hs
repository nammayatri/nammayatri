module Domain.Action.Internal.CorporateShuttle (plannedRuns) where

import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.SharedRun.Materialise as Materialise
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC

-- | A confirmed session's trips become runs (SharedLogic.SharedRun.Materialise.materialisePlannedRuns).
plannedRuns :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe Text -> Materialise.PlannedRunsReq -> Flow Materialise.PlannedRunsRes
plannedRuns merchantId cityId apiKey req = do
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  moc <- CQMOC.findById cityId >>= fromMaybeM (MerchantOperatingCityNotFound cityId.getId)
  unless (moc.merchantId == merchant.id) $ throwError (InvalidRequest "the city does not belong to the merchant")
  Materialise.materialisePlannedRuns merchant moc req
