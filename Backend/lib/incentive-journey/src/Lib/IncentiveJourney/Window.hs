{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

module Lib.IncentiveJourney.Window
  ( PeakWindowKey (..),
    mkPeakWindowKey,
    isJourneyWindowActive,
    isWithinTimeBound,
    nextPeakStart,
    currentPeak,
    onlineMinutesInsideOutsideIntervals,
    mergeTouchingIntervals,
    timeBoundsHourAligned,
  )
where

import Data.List (nub, sort, sortOn)
import qualified Data.Text as T
import Data.Time (Day, DiffTime, TimeOfDay (..), UTCTime (UTCTime), addDays, addUTCTime, diffUTCTime, timeOfDayToTime, utctDay, utctDayTime)
import Data.Time.Calendar.WeekDate (toWeekDate)
import Kernel.Prelude
import qualified Kernel.Types.TimeBound as TB

data PeakWindowKey
  = DayWindow
  | TimeBoundWindow Text
  deriving (Eq, Show, Generic)

-- | Same peak-key shape as driver-app IncentiveMetrics.mkIncentiveWindowKey.
-- Unbounded / no active peak -> DayWindow.
mkPeakWindowKey :: UTCTime -> TB.TimeBound -> PeakWindowKey
mkPeakWindowKey _ TB.Unbounded = DayWindow
mkPeakWindowKey localTime tb =
  case findActivePeak tb localTime of
    Just (startTod, endTod) -> TimeBoundWindow (peakWindowSuffix localTime startTod endTod)
    Nothing -> DayWindow

-- | Journey active check is date-range only. Peak windows are enforced per milestone.
-- endDate is exclusive: active while startDate <= localTime < endDate.
isJourneyWindowActive :: UTCTime -> UTCTime -> UTCTime -> Bool
isJourneyWindowActive localTime startDate endDate =
  localTime >= startDate && localTime < endDate

-- | Milestone filter: Nothing / Unbounded always counts; Bounded only inside an active peak.
isWithinTimeBound :: UTCTime -> Maybe TB.TimeBound -> Bool
isWithinTimeBound _ Nothing = True
isWithinTimeBound _ (Just TB.Unbounded) = True
isWithinTimeBound localTime (Just tb) =
  case mkPeakWindowKey localTime tb of
    TimeBoundWindow _ -> True
    DayWindow -> False

-- | The next peak start after @localTime@; one merely continuing a window (after midnight) counts too, a harmless rerun.
nextPeakStart :: UTCTime -> TB.TimeBound -> Maybe UTCTime
nextPeakStart localTime tb =
  listToMaybe [t | day <- days, t <- sort [UTCTime day (timeOfDayToTime start) | (start, _) <- peaksOnLocalDay tb day], t > localTime]
  where
    today = utctDay localTime
    days = case tb of
      TB.BoundedByDay listed -> sort (nub (filter (>= today) (map fst listed)))
      _ -> [today .. addDays 7 today]

-- | Start and end of the peak @localTime@ is in. A peak that crosses midnight counts as two, one on each side.
currentPeak :: UTCTime -> TB.TimeBound -> Maybe (UTCTime, UTCTime)
currentPeak localTime tb = do
  (startTod, endTod) <- findActivePeak tb localTime
  let onLocalDay = UTCTime (utctDay localTime) . timeOfDayToTime
  pure (onLocalDay startTod, onLocalDay endTod)

-- | Split a credited online window [startLocal, endLocal] into (sampleLocalTime, minutes) credits.
-- Unbounded / missing bounds: one segment per local calendar day (fixes midnight attribution).
-- Bounded peaks: peak overlaps (InsideTimebound sample) + gaps outside peaks (OutsideTimebound sample).
-- sampleLocalTime is the segment midpoint so isWithinTimeBound / periodKey match the credited slice.
onlineMinuteCreditSegments :: Maybe TB.TimeBound -> UTCTime -> UTCTime -> [(UTCTime, Int)]
onlineMinuteCreditSegments mbTb startLocal endLocal
  | endLocal <= startLocal = []
  | otherwise =
    let days = [utctDay startLocal .. utctDay endLocal]
     in concatMap
          (filter (\(_, mins) -> mins > 0) . segmentsForLocalDay mbTb startLocal endLocal)
          days

-- | Classify one credited local window into (insideMinutes, outsideMinutes) via timeBounds.
-- Unbounded / Nothing → all minutes inside (matches Redis daily-key banking).
onlineMinutesInsideOutside :: Maybe TB.TimeBound -> UTCTime -> UTCTime -> (Int, Int)
onlineMinutesInsideOutside mbTb startLocal endLocal =
  foldl'
    ( \(ins, out) (sample, mins) ->
        if isWithinTimeBound sample mbTb
          then (ins + mins, out)
          else (ins, out + mins)
    )
    (0, 0)
    (onlineMinuteCreditSegments mbTb startLocal endLocal)

-- | Sum inside/outside over many credited local intervals (ping gap stream).
-- Ping gaps are seconds long: touching gaps are merged first so minutes are floored per
-- continuous stretch, not per gap.
onlineMinutesInsideOutsideIntervals :: Maybe TB.TimeBound -> [(UTCTime, UTCTime)] -> (Int, Int)
onlineMinutesInsideOutsideIntervals mbTb =
  foldl'
    ( \(ins, out) (s, e) ->
        let (i, o) = onlineMinutesInsideOutside mbTb s e
         in (ins + i, out + o)
    )
    (0, 0)
    . mergeTouchingIntervals

-- | Sort and merge overlapping / touching [start, end) intervals.
mergeTouchingIntervals :: [(UTCTime, UTCTime)] -> [(UTCTime, UTCTime)]
mergeTouchingIntervals ivals =
  let go acc [] = reverse acc
      go [] (x : xs) = go [x] xs
      go ((cs, ce) : acc) ((s, e) : xs)
        | s <= ce = go ((cs, max ce e) : acc) xs
        | otherwise = go ((s, e) : (cs, ce) : acc) xs
   in go [] (sortOn fst (filter (uncurry (<)) ivals))

-- | LTS online hours are stored per local hour, then placed at the top of that hour.
-- A peak that does not start and end on an hour boundary would count the wrong minutes
-- as inside. Missing / Unbounded windows are fine. End of 23:00-00:00 is hour-aligned.
timeBoundsHourAligned :: Maybe TB.TimeBound -> Bool
timeBoundsHourAligned Nothing = True
timeBoundsHourAligned (Just TB.Unbounded) = True
timeBoundsHourAligned (Just (TB.BoundedByDay days)) =
  all (all peakHourAligned . snd) days
timeBoundsHourAligned (Just (TB.BoundedByWeekday peaks)) =
  all
    (all peakHourAligned)
    [ peaks.monday,
      peaks.tuesday,
      peaks.wednesday,
      peaks.thursday,
      peaks.friday,
      peaks.saturday,
      peaks.sunday
    ]

peakHourAligned :: (TimeOfDay, TimeOfDay) -> Bool
peakHourAligned (startTod, endTod) = hourAligned startTod && hourAligned endTod
  where
    hourAligned tod = todMin tod == 0 && todSec tod == 0

segmentsForLocalDay :: Maybe TB.TimeBound -> UTCTime -> UTCTime -> Day -> [(UTCTime, Int)]
segmentsForLocalDay mbTb startLocal endLocal day =
  let dayStart = UTCTime day 0
      dayEnd = UTCTime (addDays 1 day) 0
      overlapStart = max startLocal dayStart
      overlapEnd = min endLocal dayEnd
   in if overlapStart >= overlapEnd
        then []
        else case mbTb of
          Nothing -> [mkSegment overlapStart overlapEnd]
          Just TB.Unbounded -> [mkSegment overlapStart overlapEnd]
          Just tb ->
            let peakIntervals =
                  sortOn fst $
                    mapMaybe
                      ( \(startTod, endTod) ->
                          let winStart = UTCTime day (timeOfDayToTime startTod)
                              winEnd = UTCTime day (timeOfDayToTime endTod)
                              s = max overlapStart winStart
                              e = min overlapEnd winEnd
                           in if s < e then Just (s, e) else Nothing
                      )
                      (peaksOnLocalDay tb day)
                insideSegs = map (uncurry mkSegment) peakIntervals
                outsideSegs = map (uncurry mkSegment) (gapsOutsidePeaks overlapStart overlapEnd peakIntervals)
             in insideSegs <> outsideSegs

-- | Complement of sorted, non-overlapping [peakStart, peakEnd) within [overlapStart, overlapEnd).
gapsOutsidePeaks :: UTCTime -> UTCTime -> [(UTCTime, UTCTime)] -> [(UTCTime, UTCTime)]
gapsOutsidePeaks overlapStart overlapEnd peaks =
  let go cursor []
        | cursor < overlapEnd = [(cursor, overlapEnd)]
        | otherwise = []
      go cursor ((s, e) : rest) =
        [(cursor, s) | cursor < s] <> go (max cursor e) rest
   in go overlapStart peaks

mkSegment :: UTCTime -> UTCTime -> (UTCTime, Int)
mkSegment s e =
  let mins = max 0 (floor (diffUTCTime e s / 60) :: Int)
      -- Midpoint stays strictly inside exclusive peak bounds used by isWithinTimeBound.
      sample = addUTCTime (diffUTCTime e s / 2) s
   in (sample, mins)

peaksOnLocalDay :: TB.TimeBound -> Day -> [(TimeOfDay, TimeOfDay)]
peaksOnLocalDay TB.Unbounded _ = []
peaksOnLocalDay (TB.BoundedByWeekday peaks) day =
  let (_, _, dow) = toWeekDate day
   in handleTwentyFourHourClockCycle (getPeaksForCurrentDay dow peaks)
peaksOnLocalDay (TB.BoundedByDay days) day =
  maybe [] (handleTwentyFourHourClockCycle . snd) (find (\(d, _) -> d == day) days)

peakWindowSuffix :: UTCTime -> TimeOfDay -> TimeOfDay -> Text
peakWindowSuffix localTime startTod endTod =
  localDayName localTime <> ":" <> T.pack (show startTod) <> "-" <> T.pack (show endTod)

localDayName :: UTCTime -> Text
localDayName localTime =
  let (_, _, dow) = toWeekDate (utctDay localTime)
   in case dow of
        1 -> "Monday"
        2 -> "Tuesday"
        3 -> "Wednesday"
        4 -> "Thursday"
        5 -> "Friday"
        6 -> "Saturday"
        7 -> "Sunday"
        _ -> "Monday"

findActivePeak :: TB.TimeBound -> UTCTime -> Maybe (TimeOfDay, TimeOfDay)
findActivePeak TB.Unbounded _ = Nothing
findActivePeak (TB.BoundedByWeekday peaks) localTime =
  let (_, _, dow) = toWeekDate (utctDay localTime)
      dayPeaks = getPeaksForCurrentDay dow peaks
   in findPeakContaining (utctDayTime localTime) (handleTwentyFourHourClockCycle dayPeaks)
findActivePeak (TB.BoundedByDay days) localTime =
  case lookup (utctDay localTime) days of
    Nothing -> Nothing
    Just dayPeaks -> findPeakContaining (utctDayTime localTime) (handleTwentyFourHourClockCycle dayPeaks)

findPeakContaining :: DiffTime -> [(TimeOfDay, TimeOfDay)] -> Maybe (TimeOfDay, TimeOfDay)
findPeakContaining currTime = find (\(startTod, endTod) -> currTime > timeOfDayToTime startTod && currTime < timeOfDayToTime endTod)

handleTwentyFourHourClockCycle :: [(TimeOfDay, TimeOfDay)] -> [(TimeOfDay, TimeOfDay)]
handleTwentyFourHourClockCycle =
  foldl'
    ( \timeBounds (startTime, endTime) ->
        if endTime < startTime
          then timeBounds <> [(startTime, TimeOfDay 23 59 59), (TimeOfDay 00 00 00, endTime)]
          else timeBounds <> [(startTime, endTime)]
    )
    []

getPeaksForCurrentDay :: Int -> TB.BoundedPeaks -> [(TimeOfDay, TimeOfDay)]
getPeaksForCurrentDay currentDayOfWeek peaks =
  case currentDayOfWeek of
    1 -> peaks.monday
    2 -> peaks.tuesday
    3 -> peaks.wednesday
    4 -> peaks.thursday
    5 -> peaks.friday
    6 -> peaks.saturday
    7 -> peaks.sunday
    _ -> peaks.monday
