module Domain.Action.Internal.UpdateCancellationFeeStatus where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.Ride as DRide
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions as B
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common hiding (id)
import qualified Storage.Queries.Ride as QRide

newtype UpdateCancellationFeeStatusReq = UpdateCancellationFeeStatusReq
  { bppRideIds :: [Text]
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

updateCancellationFeeStatus ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["internalAPIKey" ::: Text]
  ) =>
  Maybe Text ->
  UpdateCancellationFeeStatusReq ->
  m APISuccess
updateCancellationFeeStatus apiKey UpdateCancellationFeeStatusReq {..} = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == apiKey) $
    throwError $ AuthBlocked "Invalid BPP internal api key"
  forM_ bppRideIds $ \bppRideId -> do
    -- every ride on the BPP ride: a shared-route run's seats share it
    rides <- B.runInReplica $ QRide.findAllByBPPRideId (Id bppRideId)
    when (null rides) $ logWarning $ "UpdateCancellationFeeStatus: Ride not found for bppRideId: " <> bppRideId
    forM_ rides $ \ride -> QRide.updateCancellationFeeStatus (Just DRide.CLEARED) ride.id
  pure Success
