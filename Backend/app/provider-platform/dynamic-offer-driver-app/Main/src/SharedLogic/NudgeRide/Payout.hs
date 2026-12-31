module SharedLogic.NudgeRide.Payout
  ( NudgePayoutConfig (..),
    getPayoutConfigFromCohort,
    nudgeRideTtlSeconds,
    triggerNudgeRidePayout,
  )
where

import qualified Data.Aeson as Ae
import Data.Aeson.Types (parseMaybe)
import qualified Domain.Types.Booking as DBooking
import Domain.Types.Person hiding (DRIVER)
import qualified Domain.Types.Ride as DRide
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Domain.Types.Account (CounterpartyType (DRIVER))
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as DCJM
import qualified Lib.IncentiveJourney.Domain.Types.Common as IJCommon
import qualified Lib.IncentiveJourney.Domain.Types.UserCohortMapping as DUCM
import qualified Lib.IncentiveJourney.Storage.Queries.CohortJourneyMapping as QCJM
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMappingExtra as QUCMExtra
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import SharedLogic.Finance.PostActions (PostActionsEnv)
import qualified SharedLogic.Finance.Wallet as SLFW
import Storage.Beam.Finance ()
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.Payment ()
import qualified Storage.Queries.Ride as QRide

data NudgePayoutConfig = NudgePayoutConfig
  { payoutAmountPerKm :: HighPrecMoney,
    bufferDistanceKm :: Double,
    maxDeadKm :: Maybe Double,
    recentWindowMinutes :: Maybe Int
  }
  deriving (Generic, Show, FromJSON, ToJSON)

nudgeRideTtlSeconds :: Int
nudgeRideTtlSeconds = 2 * 60 * 60

getPayoutConfigFromCohort ::
  (EsqDBFlow m r, CacheFlow m r) =>
  Id Person ->
  m (Maybe NudgePayoutConfig)
getPayoutConfigFromCohort driverId = do
  let personId = cast driverId :: Id IJCommon.Person
  now <- getCurrentTime
  ucms <- QUCMExtra.findActiveByUserId personId now
  mappings <- mapM (\(ucm :: DUCM.UserCohortMapping) -> QCJM.findById ucm.cohortMappingId) ucms
  pure $ listToMaybe $ mapMaybe parseConfig mappings
  where
    parseConfig (Just (m :: DCJM.CohortJourneyMapping)) = do
      v <- m.streakEndRewardMetadata
      parseMaybe
        ( Ae.withObject "NudgePayoutConfig" $ \obj ->
            NudgePayoutConfig
              <$> obj Ae..: "payoutAmountPerKm"
              <*> obj Ae..: "bufferDistanceKm"
              <*> obj Ae..:? "maxDeadKm"
              <*> obj Ae..:? "recentWindowMinutes"
        )
        v
    parseConfig Nothing = Nothing

triggerNudgeRidePayout ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    Finance.HasActorInfo m r,
    FinanceBeamFlow.BeamFlow m r,
    PaymentBeamFlow.BeamFlow m r,
    CoreMetrics m,
    Redis.HedisLTSFlowEnv r,
    PostActionsEnv r
  ) =>
  DBooking.Booking ->
  DRide.Ride ->
  Id Person ->
  m ()
triggerNudgeRidePayout booking ride driverId = do
  mbPayoutCfg <- getPayoutConfigFromCohort driverId
  let traveledMeters = Meters $ round ride.traveledDistance.getHighPrecMeters
      computedFare = booking.estimatedFare
      (payoutAmt, chargeableDist) = case mbPayoutCfg of
        Just cfg ->
          let traveledKm = realToFrac ride.traveledDistance.getHighPrecMeters / 1000.0 :: Double
              chargeableKm = max 0.0 (traveledKm - cfg.bufferDistanceKm)
              rawAmt = realToFrac chargeableKm * cfg.payoutAmountPerKm
           in (min computedFare rawAmt, Meters $ round (chargeableKm * 1000))
        Nothing -> (computedFare, traveledMeters)
  QRide.updateFareAndChargeableDistance payoutAmt chargeableDist ride.id
  when (payoutAmt > 0) $ do
    res <-
      SLFW.createWalletEntryDelta
        DRIVER
        driverId.getId
        payoutAmt
        booking.currency
        booking.providerId.getId
        ride.merchantOperatingCityId.getId
        SLFW.walletReferenceNudgePayout
        ride.id.getId
        Nothing
    case res of
      Right _ -> logInfo $ "NudgeRide payout credited to wallet: " <> ride.id.getId
      Left err -> logError $ "NudgeRide wallet credit failed: " <> show err
