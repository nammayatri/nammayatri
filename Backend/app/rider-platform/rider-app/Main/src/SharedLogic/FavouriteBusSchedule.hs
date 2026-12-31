{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.FavouriteBusSchedule
  ( mkScheduleKey,
    nextStartTime,
    isDayChosen,
    isInWindow,
    windowSecondsFrom,
    isOnceRunOver,
  )
where

import qualified Data.Text as T
import qualified Data.Time as Time
import Kernel.Prelude

-- | A start job whose key no longer matches the favourite drops itself.
mkScheduleKey :: Text -> [Int] -> Text -> Text
mkScheduleKey reminderTime days stopCode = T.intercalate "|" [reminderTime, T.intercalate "," (map show days), stopCode]

-- | `days` are 1 (Monday) to 7 (Sunday); `offset` is the city's difference from UTC.
nextStartTime :: Time.NominalDiffTime -> UTCTime -> Text -> [Int] -> Maybe UTCTime
nextStartTime offset now reminderTime days = do
  secondsOfDay <- parseSecondsOfDay reminderTime
  let today = Time.utctDay (Time.addUTCTime offset now)
      localCandidates = [Time.UTCTime day secondsOfDay | n <- [0 .. 7], let day = Time.addDays n today, weekday day `elem` days]
  listToMaybe [utc | candidate <- localCandidates, let utc = Time.addUTCTime (negate offset) candidate, utc > now]
  where
    weekday = fromEnum . Time.dayOfWeek

isInWindow :: Time.NominalDiffTime -> UTCTime -> Text -> Int -> Bool -> [Int] -> Bool
isInWindow offset now reminderTime windowMins once days = maybe False inWindow (parseSecondsOfDay reminderTime)
  where
    today = Time.utctDay (Time.addUTCTime offset now)
    inWindow secondsOfDay = any (openOn secondsOfDay) [today, Time.addDays (-1) today]
    openOn secondsOfDay day =
      let start = Time.addUTCTime (negate offset) (Time.UTCTime day secondsOfDay)
       in start <= now && now < Time.addUTCTime (fromIntegral (60 * windowMins)) start && ((once && null days) || weekday day `elem` days)
    weekday = fromEnum . Time.dayOfWeek

windowSecondsFrom :: Time.NominalDiffTime -> Text -> Int -> UTCTime -> Int
windowSecondsFrom offset reminderTime windowMins startedAt = fromMaybe full $ do
  secondsOfDay <- parseSecondsOfDay reminderTime
  let today = Time.utctDay (Time.addUTCTime offset startedAt)
      starts = [Time.addUTCTime (negate offset) (Time.UTCTime day secondsOfDay) | day <- [today, Time.addDays (-1) today]]
  start <- find (<= startedAt) starts
  pure $ max 0 (full - floor (Time.diffUTCTime startedAt start))
  where
    full = 60 * windowMins

-- | A one-time reminder's single run is over once the window of its run date has closed.
isOnceRunOver :: Time.NominalDiffTime -> UTCTime -> Text -> Int -> UTCTime -> Bool
isOnceRunOver offset now reminderTime windowMins runDate =
  Time.addUTCTime (fromIntegral (windowSecondsFrom offset reminderTime windowMins runDate)) runDate <= now

isDayChosen :: Time.NominalDiffTime -> UTCTime -> [Int] -> Bool
isDayChosen offset now days = (fromEnum . Time.dayOfWeek . Time.utctDay $ Time.addUTCTime offset now) `elem` days

parseSecondsOfDay :: Text -> Maybe Time.DiffTime
parseSecondsOfDay reminderTime = case T.splitOn ":" reminderTime of
  [hourText, minuteText] -> do
    hour <- readMaybe (T.unpack hourText) :: Maybe Int
    minute <- readMaybe (T.unpack minuteText) :: Maybe Int
    guard (hour >= 0 && hour < 24 && minute >= 0 && minute < 60)
    pure $ fromIntegral (hour * 3600 + minute * 60)
  _ -> Nothing
