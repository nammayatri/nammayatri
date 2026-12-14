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
