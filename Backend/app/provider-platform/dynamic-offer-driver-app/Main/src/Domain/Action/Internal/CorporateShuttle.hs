module Domain.Action.Internal.CorporateShuttle (plannedRuns, dropRuns) where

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
  (merchant, moc) <- authorise merchantId cityId apiKey
  Materialise.materialisePlannedRuns merchant moc req

-- | A reset session's runs go (SharedLogic.SharedRun.Materialise.dropPlannedRuns).
dropRuns :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe Text -> Materialise.DropRunsReq -> Flow Materialise.DropRunsRes
dropRuns merchantId cityId apiKey req = do
  (merchant, moc) <- authorise merchantId cityId apiKey
  Materialise.dropPlannedRuns merchant moc req

authorise :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe Text -> Flow (DM.Merchant, DMOC.MerchantOperatingCity)
authorise merchantId cityId apiKey = do
  merchant <- QM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unless (Just merchant.internalApiKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  moc <- CQMOC.findById cityId >>= fromMaybeM (MerchantOperatingCityNotFound cityId.getId)
  unless (moc.merchantId == merchant.id) $ throwError (InvalidRequest "the city does not belong to the merchant")
  pure (merchant, moc)
