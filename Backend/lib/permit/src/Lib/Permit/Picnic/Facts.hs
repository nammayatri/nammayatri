-- | The facts picnic rules can test, computed from an application and, at a checkpoint, the scan.
module Lib.Permit.Picnic.Facts
  ( tripFacts,
    scanFacts,
    knownLicenceClasses,
  )
where

import Data.Aeson ((.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Text as T
import Data.Time (Day, TimeOfDay (..), UTCTime (..), addGregorianMonthsClip, addUTCTime, diffDays, diffUTCTime, timeOfDayToTime, timeToTimeOfDay)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Kernel.Prelude
import Lib.Permit.Domain.Types.PermitApplication (PermitStatus (..))
import Lib.Permit.Picnic.Types

-- | Licence classes under the Motor Vehicles Act, offered as choices in the form.
knownLicenceClasses :: [Text]
knownLicenceClasses = ["LMV", "LMV-NT", "LMV-TR", "TRANS", "MPV", "HPMV", "HMV", "MCWG", "MCWOG", "MGV", "HGMV", "HTV", "PSV BUS"]

istOffset :: Int
istOffset = 19800

istParts :: UTCTime -> (Day, TimeOfDay)
istParts instant =
  let shifted = addUTCTime (fromIntegral istOffset) instant
   in (utctDay shifted, timeToTimeOfDay (utctDayTime shifted))

clockMinutes :: Text -> Int
clockMinutes text = maybe 0 minutesOf (parseTimeM False defaultTimeLocale "%H:%M" (T.unpack text))

minutesOf :: TimeOfDay -> Int
minutesOf (TimeOfDay hour minute _) = hour * 60 + minute

-- | Whole months from 'today' until 'day': the smallest count whose date, clipped to the
-- month's end, is on or after 'day'.
monthsUntil :: Day -> Day -> Int
monthsUntil today day = fromMaybe 1200 (find (\months -> addGregorianMonthsClip (fromIntegral months) today >= day) [0 .. 1200])

-- | Notice is counted from 'appliedAt'; every other time is measured from 'now'.
tripPairs :: UTCTime -> UTCTime -> PicnicDetails -> [(Text, A.Value)]
tripPairs appliedAt now details =
  [ "trip"
      .=? [ "daysAhead" .= diffDays details.travelDate (fst (istParts appliedAt)),
            "monthsAhead" .= monthsUntil today details.travelDate,
            "days" .= tripDays,
            "departureMinutes" .= departure,
            "returnMinutes" .= comeBack,
            "driveMinutes" .= details.driveMinutes,
            "minutesAtSpot" .= (comeBack - departure - 2 * details.driveMinutes),
            "minutesToDeparture" .= minutesToDeparture,
            "destinationDistrict" .= details.destinationDistrict
          ],
    "group"
      .=? [ "passengers" .= passengers,
            "crew" .= crew,
            "peopleOnBoard" .= (passengers + crew)
          ],
    "vehicle"
      .=? [ "category" .= details.vehicle.category,
            "usage" .= details.vehicle.usage,
            "seatingCapacity" .= details.vehicle.seatingCapacity,
            "fitnessRequired" .= details.vehicle.fitnessRequired,
            "permitRequired" .= details.vehicle.permitRequired,
            "speedLimiterRequired" .= details.vehicle.speedLimiterRequired
          ],
    "driver"
      .=? [ "licenceClass" .= licenceClass,
            "licenceClassKnown" .= (licenceClass `elem` knownLicenceClasses),
            "licenceClassCovers" .= details.driver.licenceClassCovers,
            "suspended" .= details.driver.suspended,
            "recentConviction" .= details.driver.recentConviction,
            "medicallyFit" .= details.driver.medicallyFit,
            "knowsRoute" .= details.driver.knowsRoute
          ],
    "challans"
      .=? [ "onRecord" .= details.challans.onRecord,
            "unpaid" .= details.challans.unpaid,
            "unpaidAmount" .= details.challans.unpaidAmount
          ]
  ]
  where
    today = fst (istParts now)
    departure = clockMinutes details.departureTime
    comeBack = clockMinutes details.returnTime
    -- Counting the first and the last day.
    tripDays = fromIntegral (diffDays (lastDay details) details.travelDate) + 1 :: Int
    departureAt = addUTCTime (negate (fromIntegral istOffset)) (UTCTime details.travelDate (timeOfDayToTime (TimeOfDay (departure `div` 60) (departure `mod` 60) 0)))
    minutesToDeparture = ceiling (diffUTCTime departureAt now / 60) :: Int
    passengers = details.adults + details.children
    crew = 1 + maybe 0 (const 1) details.handyman
    licenceClass = T.unwords (T.words details.driver.licenceClass)

(.=?) :: Text -> [(AK.Key, A.Value)] -> (Text, A.Value)
group' .=? pairs = (group', A.object pairs)

tripFacts :: UTCTime -> UTCTime -> PicnicDetails -> A.Value
tripFacts appliedAt now details = A.object [(AK.fromText key, value) | (key, value) <- tripPairs appliedAt now details]

-- | The trip's facts, plus the application's status and the moment of the scan.
scanFacts :: UTCTime -> PermitStatus -> Bool -> PicnicDetails -> A.Value
scanFacts now status fromQr details =
  A.object $
    [(AK.fromText key, value) | (key, value) <- tripPairs now now details]
      <> [ "application" .= A.object ["status" .= status],
           "scan"
             .= A.object
               [ "minutes" .= minutesOf clock,
                 -- Any day of the trip.
                 "isTravelDate" .= (today >= details.travelDate && today <= lastDay details),
                 "fromQr" .= fromQr
               ]
         ]
  where
    (today, clock) = istParts now
