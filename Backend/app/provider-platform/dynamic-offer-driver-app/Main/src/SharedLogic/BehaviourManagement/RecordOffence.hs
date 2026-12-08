{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Writes to the events windows of the judge's behaviours ('Judge.judgeRunOrder': the ride-feedback
-- behaviours and low rating). Cancellation keeps its own writes.
--
-- * '1' (an offence): 'recordOffence', called by every complaint source. At most one per ride per
--   behaviour, whichever source reports it (the once-per-ride key).
-- * '0' (an eligible ride): 'recordZeros', called at ride assign and at ride start for the behaviours
--   whose pack says that is their '0' moment.
-- * A rating: 'recordRating', called by the rider's first rating of a ride, writes '1' (low) or '0'.
--   Ratings have no once-per-ride key: the rating handler counts only a ride's first rating.
--
-- All write nothing until a behaviour's pack has 'Packs.eventsSupport'. None throws; callers fork
-- the first two, the rating handler calls 'recordRating' directly.
--
-- 'rideCountsFor' is here and not in 'Packs' because it needs 'Judge.judgeRunOrder', and 'Judge' imports
-- 'Packs' (which imports 'RideFacts' for the pack's 'isEligibleRide'): defining it in 'Packs' would be an
-- import cycle.
module SharedLogic.BehaviourManagement.RecordOffence
  ( rideCountsFor,
    zeroDomains,
    recordZeros,
    recordOffence,
    recordRating,
    cancelReasonDomain,
  )
where

import Control.Applicative ((<|>))
import qualified Domain.Types.Trip as DTrip
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.BehaviorTracker.Types as BTT
import Lib.Scheduler.Environment (JobCreator)
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.BehaviourManagement.EventsWindow as EventsWindow
import qualified SharedLogic.BehaviourManagement.Judge as Judge
import qualified SharedLogic.BehaviourManagement.Packs as Packs
import SharedLogic.BehaviourManagement.RideFacts

-- | A complaint older than this (counted from the ride's end, else its start, else its creation) is
-- not counted in the events window. Hard-coded on purpose (no config). The old counters are not
-- affected by it.
offenceMaxAge :: NominalDiffTime
offenceMaxAge = 15 * 24 * 60 * 60

-- | Life of the once-per-ride key, counted from the complaint: 'offenceMaxAge' plus a day. It can't
-- be counted from the ride's start: for a complaint before the ride ends, the 15 days later run from
-- the end, so the key would expire first and a second complaint would count the ride twice. The
-- extra day covers the rest of the ride.
offenceKeyTtlSeconds :: Int
offenceKeyTtlSeconds = 16 * 24 * 60 * 60

-- | The code in a behaviour's once-per-ride key, @rfo:<rideId>:<code>@.
-- A code must never change: a renamed code lets a repeat complaint for the same ride through for up
-- to 16 days (the key's life), because the old key would no longer be found.
offenceCode :: LYT.LogicDomain -> Maybe Text
offenceCode = \case
  LYT.AC_RESTRICTION_BEHAVIOR -> Just "AC"
  LYT.TOLL_ISSUE_BEHAVIOR -> Just "TOLL"
  LYT.ISSUE_BREACH_BEHAVIOR -> Just "XFARE"
  LYT.UNHYGIENIC_VEHICLE_BEHAVIOR -> Just "UNHYG"
  LYT.VEHICLE_UNSAFE_BEHAVIOR -> Just "UNSAFE"
  LYT.DRUNK_DRIVE_BEHAVIOR -> Just "DRUNK"
  _ -> Nothing

-- | The behaviour a rider's cancel reason code reports, if any: a cancel with it is a complaint
-- about the driver, recorded with 'recordOffence' like any other. Exact codes only.
cancelReasonDomain :: Text -> Maybe LYT.LogicDomain
cancelReasonDomain = \case
  "DRIVER_DEMANDED_EXTRA" -> Just LYT.ISSUE_BREACH_BEHAVIOR
  _ -> Nothing

-- | Why a ride doesn't count for a behaviour, Nothing if it does: the domain is one of the judge's
-- behaviours with an events window, the ride is not a shared route run (no rider booking, so no
-- complaint can reach it), and the pack's own rule accepts it.
ineligibleReason :: LYT.LogicDomain -> RideFacts -> Maybe Text
ineligibleReason domain facts
  | domain `notElem` Judge.judgeRunOrder = Just $ show domain <> " is not one of the ride-feedback behaviours"
  | otherwise = case Packs.findEventsSupport domain of
    Nothing -> Just $ show domain <> " has no events window"
    Just support
      | DTrip.isSharedRouteTrip facts.tripCategory -> Just "SharedRoute ride"
      | not (support.isEligibleRide facts) -> Just $ "not eligible for " <> show domain
      | otherwise -> Nothing

-- | Whether the ride counts for the behaviour: used by the offence helper and both '0' hooks.
rideCountsFor :: LYT.LogicDomain -> RideFacts -> Bool
rideCountsFor domain = isNothing . ineligibleReason domain

-- | The behaviours that write a '0' for this ride at this moment.
zeroDomains :: ZeroMoment -> RideFacts -> [LYT.LogicDomain]
zeroDomains moment facts =
  [ domain
    | domain <- Judge.judgeRunOrder,
      Just support <- [Packs.findEventsSupport domain],
      support.zeroMoment == moment,
      rideCountsFor domain facts
  ]

-- | Writes the '0' of every behaviour that has this moment and counts the ride. Callers compute
-- 'zeroDomains' first and fork this only if it isn't empty, so nothing runs until a behaviour ships.
-- Never throws (a failure is logged and the other behaviours still write).
recordZeros ::
  (MonadFlow m, Redis.HedisFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  ZeroMoment ->
  RideFacts ->
  m ()
recordZeros moment facts =
  forM_ (zeroDomains moment facts) $ \domain -> do
    result <-
      withTryCatch "RF recordZeros" $
        EventsWindow.recordEventsWindow domain facts.merchantOperatingCityId facts.driverId.getId BTT.ELIGIBLE_COUNT
    case result of
      Right () -> pure ()
      Left err ->
        logError $ "RF zero: the " <> show moment <> " '0' of " <> show domain <> " was not written for ride " <> facts.rideId.getId <> " (driver " <> facts.driverId.getId <> "): " <> show err

-- | Writes the '1' of a complaint for the ride's behaviour, then marks the behaviour pending for the
-- judge ('recordWindowEvent' with the once-per-ride key). Never throws (a failure is logged); callers
-- fork it.
--
-- The once-per-ride key is claimed only after the checks pass and is used only for the window's '1':
-- the old counters keep counting every complaint. It is never deleted, it expires by itself ('offenceKeyTtlSeconds').
recordOffence ::
  (MonadFlow m, Redis.HedisFlow m r, EsqDBFlow m r, CacheFlow m r, JobCreator r m) =>
  LYT.LogicDomain ->
  RideFacts ->
  m ()
recordOffence domain facts = do
  result <- withTryCatch "RF recordOffence" $ recordWindowEvent domain facts BTT.ACTION_COUNT True
  case result of
    Right () -> pure ()
    Left err ->
      logError $ "RF offence: the " <> show domain <> " offence of ride " <> facts.rideId.getId <> " (driver " <> facts.driverId.getId <> ") failed: " <> show err

-- | Records the rider's first rating of a ride in the low-rating window: '1' if @isLow@ (the rating
-- is at or below the city's threshold, TransporterConfig.lowRatingThreshold), then marks the
-- behaviour pending for the judge; '0' otherwise. No once-per-ride key: the caller calls it only
-- for a ride's first rating. Never throws (a failure is logged).
recordRating ::
  (MonadFlow m, Redis.HedisFlow m r, EsqDBFlow m r, CacheFlow m r, JobCreator r m) =>
  RideFacts ->
  Bool ->
  m ()
recordRating facts isLow = do
  result <- withTryCatch "RF recordRating" $ recordWindowEvent LYT.RATING_BEHAVIOR facts counter False
  case result of
    Right () -> pure ()
    Left err ->
      logError $ windowEventText LYT.RATING_BEHAVIOR counter facts <> " (driver " <> facts.driverId.getId <> ") failed: " <> show err
  where
    counter = if isLow then BTT.ACTION_COUNT else BTT.ELIGIBLE_COUNT

-- | How the logs name one write: a '1' keeps the complaints' "RF offence:" text, a rating's '0'
-- has its own.
windowEventText :: LYT.LogicDomain -> BTT.CounterType -> RideFacts -> Text
windowEventText domain counter facts = case counter of
  BTT.ACTION_COUNT -> "RF offence: " <> show domain <> " offence of ride " <> facts.rideId.getId
  BTT.ELIGIBLE_COUNT -> "RF rating: " <> show domain <> " '0' of ride " <> facts.rideId.getId

-- | Writes one event into the ride's behaviour window. Steps: guard (no events window, nothing at
-- all) → checks (the ride reached the behaviour's '0' moment, the event is at most 15 days after
-- the ride, the ride counts) → if @claimKey@, the once-per-ride key (a behaviour with no
-- 'offenceCode' is not counted) → the event ('BTT.ACTION_COUNT' = '1', 'BTT.ELIGIBLE_COUNT' = '0')
-- → for a '1' only, 'Judge.markJudgePending'. Throws on a Redis error; the callers catch it.
recordWindowEvent ::
  (MonadFlow m, Redis.HedisFlow m r, EsqDBFlow m r, CacheFlow m r, JobCreator r m) =>
  LYT.LogicDomain ->
  RideFacts ->
  BTT.CounterType ->
  Bool ->
  m ()
recordWindowEvent domain facts counter claimKey = case (domain `elem` Judge.judgeRunOrder, Packs.findEventsSupport domain) of
  (True, Just support) -> do
    now <- getCurrentTime
    let reference = fromMaybe facts.createdAt (facts.tripEndTime <|> facts.tripStartTime)
        ageSeconds = diffUTCTime now reference
    if support.zeroMoment == AtStart && isNothing facts.tripStartTime
      then skip "the ride had not reached start"
      else
        if ageSeconds > offenceMaxAge
          then skip $ show (floor (ageSeconds / (24 * 60 * 60)) :: Int) <> " days old, over the 15-day limit"
          else case ineligibleReason domain facts of
            Just reason -> skip reason
            Nothing
              | claimKey -> case offenceCode domain of
                Nothing -> logError $ "RF offence: " <> show domain <> " has no offence code, so ride " <> rideText <> " was not counted"
                Just code -> do
                  let key = "rfo:" <> facts.rideId.getId <> ":" <> code
                  claimed <- Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.setNxExpire key offenceKeyTtlSeconds ("1" :: Text)
                  if claimed
                    then writeEvent
                    else skip "already counted for this ride, or the once-per-ride key could not be written"
              | otherwise -> writeEvent
  _ -> logDebug $ "RF offence: " <> show domain <> " is not one of the ride-feedback behaviours with an events window, so ride " <> rideText <> " was not counted"
  where
    rideText = facts.rideId.getId
    skip reason = logInfo $ windowEventText domain counter facts <> " skipped: " <> reason
    writeEvent = do
      EventsWindow.recordEventsWindow domain facts.merchantOperatingCityId facts.driverId.getId counter
      when (counter == BTT.ACTION_COUNT) $
        Judge.markJudgePending facts.driverId facts.merchantOperatingCityId domain
