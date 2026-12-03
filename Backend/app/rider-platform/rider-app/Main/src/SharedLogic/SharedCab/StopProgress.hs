module SharedLogic.SharedCab.StopProgress
  ( dropArrivedRiders,
    isFreshPosition,
  )
where

import qualified Domain.Types.FRFSTicketBooking as DFTB
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Utils.Common
import qualified SharedLogic.SharedCab.Config as Config
import SharedLogic.SharedCab.Keys (dropClockKey)
import SharedLogic.SharedCab.Lts (CabTrack (..), aheadStopCodes, nextStopCode, readRoutePosition)
import SharedLogic.SharedCab.Seats (markDropped)

isFreshPosition :: UTCTime -> Int -> CabTrack -> Bool
isFreshPosition now maxAgeSec cab = let age = diffUTCTime now cab.pingAt in 0 <= age && age <= fromIntegral maxAgeSec

dropArrivedRiders :: (MonadFlow m, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r, CacheFlow m r, EsqDBFlow m r, MonadMask m) => [DFTB.FRFSTicketBooking] -> m ()
dropArrivedRiders bookings =
  whenJust (listToMaybe [(run, routeCode, plate) | run <- bookings, Just routeCode <- [run.routeCode], Just plate <- [run.vehicleNumber]]) $ \(run, routeCode, plate) -> do
    cfg <- Config.getTunables run.merchantOperatingCityId
    now <- getCurrentTime
    mbTrack <- mfilter (isFreshPosition now cfg.ltsMaxAgeSec) <$> readRoutePosition run.integratedBppConfigId routeCode plate
    whenJust mbTrack $ \track -> whenJust (nextStopCode track) $ \nextStop -> do
      let ahead = aheadStopCodes track
          reached stop = stop `notElem` ahead || (stop == nextStop && track.onStop == Just True)
      forM_ (filter (reached . (.toStationCode)) bookings) $ \b -> do
        markDropped b
        Redis.withMasterRedis $ Redis.del (dropClockKey b.id)
