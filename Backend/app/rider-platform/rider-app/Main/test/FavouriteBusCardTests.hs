{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module FavouriteBusCardTests (tests) where

import qualified Data.Aeson as A
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime (..), fromGregorian, secondsToDiffTime)
import "rider-app" Domain.Action.UI.FavouriteBus (isValidGeoHash)
import qualified Kernel.External.Notification.FCM.Types as FCMType
import "rider-app" SharedLogic.FavouriteBusCard
import "rider-app" SharedLogic.FavouriteBusCardSender
import "rider-app" SharedLogic.FavouriteBusSchedule
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

now :: Integer
now = 1000

-- A live bus whose remaining stops are given in route order: (stop, etaSeconds, arrivalUnix).
bus :: Text -> [(Text, Maybe Integer, Integer)] -> CandidateBus
bus v stops = CandidateBus v False [StopEta s e a | (s, e, a) <- stops]

-- A scheduled trip: running or not, with (stop, arrivalUnix).
scheduled :: Text -> Bool -> [(Text, Integer)] -> CandidateBus
scheduled v active stops = CandidateBus v active [StopEta s Nothing a | (s, a) <- stops]

-- The route's stops in order; "S" is the rider's.
route :: [Text]
route = ["X", "S", "T"]

liveRow :: Text -> Integer -> CardBus
liveRow v eta = CardBus v (Just eta) Nothing

schedRow :: Text -> Integer -> CardBus
schedRow v at = CardBus v Nothing (Just at)

tests :: TestTree
tests =
  testGroup
    "FavouriteBusCard"
    [ testGroup
        "isValidGeoHash"
        [ testCase "a geohash of the app's length is valid" $ isValidGeoHash "tdr1w6qk" @?= True,
          testCase "a coarser prefix is valid" $ isValidGeoHash "tdr1w" @?= True,
          testCase "empty, too long, or letters outside the alphabet are not" $
            map isValidGeoHash ["", "tdr1w6qkabcde", "tdr1a6qk", "TDR1W6QK", "tdr1 6qk"] @?= [False, False, False, False, False]
        ],
      testGroup
        "nearestFirst"
        [ testCase "keeps the nearest, nearest first" $
            nearestFirst 2 [(Just 900, "far"), (Just 10, "near"), (Just 200, "mid")] @?= ["near", "mid" :: Text],
          testCase "keeps the given order when distances are unknown" $
            nearestFirst 2 [(Nothing :: Maybe Integer, "a"), (Nothing, "b"), (Nothing, "c")] @?= ["a", "b" :: Text]
        ],
      testGroup
        "pickLiveBuses"
        [ testCase "nearest bus first, at most two" $
            pickLiveBuses now "S" 3600 route [bus "A" [("S", Just 600, 1600)], bus "B" [("S", Just 120, 1120)], bus "C" [("S", Just 300, 1300)]]
              @?= [liveRow "B" 120, liveRow "C" 300],
          testCase "a bus that has passed the stop is dropped" $
            pickLiveBuses now "S" 3600 route [bus "A" [("T", Just 60, 1060)]] @?= [],
          testCase "fewer stops to go wins over a smaller eta" $
            pickLiveBuses now "S" 3600 route [bus "A" [("X", Just 10, 1010), ("S", Just 500, 1500)], bus "B" [("S", Just 900, 1900)]]
              @?= [liveRow "B" 900, liveRow "A" 500],
          testCase "eta at the threshold is out, just under is in" $
            pickLiveBuses now "S" 600 route [bus "A" [("S", Just 600, 1600)], bus "B" [("S", Just 599, 1599)]]
              @?= [liveRow "B" 599],
          testCase "zero eta_seconds falls back to the arrival time" $
            pickLiveBuses now "S" 3600 route [bus "A" [("S", Just 0, 1250)]] @?= [liveRow "A" 250],
          testCase "arrival already past gives zero, the bus stays (due now)" $
            pickLiveBuses now "S" 3600 route [bus "A" [("S", Nothing, 900)]] @?= [liveRow "A" 0],
          testCase "equal stops and eta break on vehicle number" $
            pickLiveBuses now "S" 3600 route [bus "B" [("S", Just 100, 1100)], bus "A" [("S", Just 100, 1100)]]
              @?= [liveRow "A" 100, liveRow "B" 100],
          testCase "a bus whose next stop is after the rider's on the route has passed it" $
            pickLiveBuses now "S" 3600 route [bus "A" [("T", Just 10, 1010), ("S", Just 500, 1500)]] @?= [],
          testCase "one row for a vehicle listed twice" $
            pickLiveBuses now "S" 3600 route [bus "A" [("S", Just 100, 1100)], bus "A" [("S", Just 200, 1200)]]
              @?= [liveRow "A" 100],
          testCase "no buses gives nothing" $ pickLiveBuses now "S" 3600 route [] @?= []
        ],
      testGroup
        "pickScheduledBuses"
        [ testCase "soonest first, at most two" $
            pickScheduledBuses now "S" 7200 route [scheduled "A" False [("S", 5000)], scheduled "B" False [("S", 2000)], scheduled "C" False [("S", 3000)]]
              @?= [schedRow "B" 2000, schedRow "C" 3000],
          testCase "a trip already running is dropped" $
            pickScheduledBuses now "S" 7200 route [scheduled "A" True [("S", 2000)]] @?= [],
          testCase "an arrival in the past is dropped" $
            pickScheduledBuses now "S" 7200 route [scheduled "A" False [("S", 900)]] @?= [],
          testCase "an arrival beyond the threshold is dropped" $
            pickScheduledBuses now "S" 1000 route [scheduled "A" False [("S", 2000)], scheduled "B" False [("S", 1999)]]
              @?= [schedRow "B" 1999],
          testCase "a trip starting after the rider's stop is dropped" $
            pickScheduledBuses now "S" 7200 route [scheduled "A" False [("T", 2000), ("S", 3000)]] @?= [],
          testCase "one row for a vehicle with two trips, the next vehicle fills the second row" $
            pickScheduledBuses now "S" 7200 route [scheduled "A" False [("S", 2000)], scheduled "A" False [("S", 3000)], scheduled "B" False [("S", 4000)]]
              @?= [schedRow "A" 2000, schedRow "B" 4000],
          testCase "only the first three trips are considered, as on the screen" $
            pickScheduledBuses now "S" 7200 route [scheduled "A" False [("S", 2000)], scheduled "A" False [("S", 3000)], scheduled "A" False [("S", 3500)], scheduled "B" False [("S", 4000)]]
              @?= [schedRow "A" 2000],
          testCase "a bus with no vehicle number is not listed" $
            pickScheduledBuses now "S" 7200 route [scheduled "" False [("S", 2000)]] @?= [],
          testCase "a trip without the stop is dropped" $
            pickScheduledBuses now "S" 7200 route [scheduled "A" False [("T", 2000)]] @?= []
        ],
      testGroup
        "card state"
        [ testCase "live buses win over a schedule" $
            mkCardState [liveRow "A" 120] [schedRow "B" 2000] @?= CardState LIVE [liveRow "A" 120],
          testCase "no live bus falls back to the schedule" $
            mkCardState [] [schedRow "B" 2000] @?= CardState SCHEDULED [schedRow "B" 2000],
          testCase "nothing at all is NONE" $
            mkCardState [] [] @?= CardState NONE [],
          testCase "LIVE json keys the app reads" $
            A.toJSON (CardState LIVE [liveRow "A" 120])
              @?= A.object ["mode" A..= ("LIVE" :: Text), "buses" A..= [A.object ["vehicleNumber" A..= ("A" :: Text), "etaSeconds" A..= (120 :: Integer)]]],
          testCase "SCHEDULED json has arrivalUnix and no etaSeconds" $
            A.toJSON (CardState SCHEDULED [schedRow "B" 2000])
              @?= A.object ["mode" A..= ("SCHEDULED" :: Text), "buses" A..= [A.object ["vehicleNumber" A..= ("B" :: Text), "arrivalUnix" A..= (2000 :: Integer)]]],
          testCase "NONE json has an empty bus list" $
            A.toJSON (CardState NONE [])
              @?= A.object ["mode" A..= ("NONE" :: Text), "buses" A..= ([] :: [CardBus])]
        ],
      testGroup
        "push decisions"
        [ testCase "the first card is always pushed" $
            shouldPush Nothing (CardState LIVE [liveRow "A" 300]) @?= True,
          testCase "the same minutes shown means no push" $
            shouldPush (Just (CardState LIVE [liveRow "A" 370])) (CardState LIVE [liveRow "A" 340]) @?= False,
          testCase "a new rounded minute is pushed" $
            shouldPush (Just (CardState LIVE [liveRow "A" 340])) (CardState LIVE [liveRow "A" 280]) @?= True,
          testCase "a different bus order is pushed" $
            shouldPush (Just (CardState LIVE [liveRow "A" 300, liveRow "B" 600])) (CardState LIVE [liveRow "B" 600, liveRow "A" 300]) @?= True,
          testCase "a mode change is pushed" $
            shouldPush (Just (CardState NONE [])) (CardState LIVE [liveRow "A" 300]) @?= True,
          testCase "an unchanged NONE card is not pushed again" $
            shouldPush (Just (CardState NONE [])) (CardState NONE []) @?= False,
          testCase "an unchanged scheduled card is not pushed again" $
            shouldPush (Just (CardState SCHEDULED [schedRow "B" 2000])) (CardState SCHEDULED [schedRow "B" 2000]) @?= False,
          testCase "urgent only for a live first bus under two minutes" $
            map isUrgent [CardState LIVE [liveRow "A" 119], CardState LIVE [liveRow "A" 120], CardState SCHEDULED [schedRow "B" 100], CardState NONE []]
              @?= [True, False, False, False]
        ],
      testGroup
        "iOS push request"
        [ testCase "start carries the attributes and their type, with the run end as stale and dismissal date" $ do
            let req = mkRequest "startTok" "start" (Just attrs) (CardState LIVE [liveRow "A" 300]) "10" 5000
            FCMType.liveActivityToken req @?= "startTok"
            FCMType.liveActivityReqType req @?= "start"
            FCMType.liveActivityAttributesType req @?= Just "BusReminderAttributes"
            FCMType.liveActivityAttributes req @?= Just (A.toJSON attrs)
            FCMType.liveActivityStaleDate req @?= Just 5000
            FCMType.liveActivityDismissalDate req @?= Just 5000
            FCMType.liveActivityApnsPriority req @?= "10",
          testCase "update has no attributes and no alert" $ do
            let req = mkRequest "cardTok" "update" Nothing (CardState NONE []) "5" 5000
            FCMType.liveActivityReqType req @?= "update"
            FCMType.liveActivityAttributesType req @?= Nothing
            FCMType.liveActivityAttributes req @?= Nothing
            FCMType.liveActivityAlertTitle req @?= Nothing
            FCMType.liveActivityContentState req @?= Just (A.toJSON (CardState NONE [])),
          testCase "the content state is the card state JSON the widget decodes" $
            FCMType.liveActivityContentState (mkRequest "t" "update" Nothing (CardState LIVE [liveRow "A" 120]) "5" 5000)
              @?= Just (A.object ["mode" A..= ("LIVE" :: Text), "buses" A..= [A.object ["vehicleNumber" A..= ("A" :: Text), "etaSeconds" A..= (120 :: Integer)]]])
        ],
      testGroup
        "Android data message"
        [ testCase "start and update carry the keys the app parses" $
            A.toJSON (androidEntity "START" 1700003600000 attrs (CardState SCHEDULED [schedRow "B" 2000]))
              @?= A.object
                [ "event" A..= ("START" :: Text),
                  "routeCode" A..= ("R12X" :: Text),
                  "routeShortName" A..= ("12X" :: Text),
                  "stopCode" A..= ("S1" :: Text),
                  "stopName" A..= ("Boarding stop" :: Text),
                  "mode" A..= ("SCHEDULED" :: Text),
                  "buses" A..= [A.object ["vehicleNumber" A..= ("B" :: Text), "arrivalUnix" A..= (2000 :: Integer)]],
                  "expiresAtMs" A..= (1700003600000 :: Integer)
                ],
          testCase "the run ends an hour after it started, in milliseconds" $
            expiryMs (UTCTime (fromGregorian 2026 11 23) (secondsToDiffTime 0)) @?= (1795392000 + 3600) * 1000
        ],
      testGroup
        "next start time"
        [ testCase "later today when the reminder has not come yet" $
            nextStartTime ist (utc 23 2 0) "08:00" weekdays @?= Just (utc 23 2 30),
          testCase "tomorrow once today's time has passed" $
            nextStartTime ist (utc 23 3 0) "08:00" weekdays @?= Just (utc 24 2 30),
          testCase "the exact reminder moment counts as passed" $
            nextStartTime ist (utc 23 2 30) "08:00" weekdays @?= Just (utc 24 2 30),
          testCase "skips the weekend" $
            nextStartTime ist (utc 27 3 0) "08:00" weekdays @?= Just (utc 30 2 30),
          testCase "a single chosen day" $
            nextStartTime ist (utc 23 3 0) "08:00" [3] @?= Just (utc 25 2 30),
          testCase "uses the city's local date, not UTC" $
            nextStartTime ist (utcAt 23 20 0) "00:30" [2] @?= Just (utcAt 30 19 0),
          testCase "a malformed time or no days gives nothing" $
            map (\(time, days) -> nextStartTime ist (utc 23 2 0) time days) [("8am", weekdays), ("24:00", weekdays), ("08:60", weekdays), ("08:00", [])]
              @?= [Nothing, Nothing, Nothing, Nothing],
          testCase "today is a chosen day only when its local weekday is in the list" $
            map (\days -> isDayChosen ist (utc 23 3 0) days) [[1], [2], [1, 2, 3], []] @?= [True, False, True, False],
          testCase "the local date decides, not UTC" $
            -- Monday 20:00 UTC is already Tuesday 01:30 in IST
            map (\days -> isDayChosen ist (utcAt 23 20 0) days) [[1], [2]] @?= [False, True],
          testCase "the schedule key changes with the time, the days and the stop" $ do
            mkScheduleKey "08:00" [1, 2] "S1" @?= mkScheduleKey "08:00" [1, 2] "S1"
            length (nub' [mkScheduleKey "08:00" [1, 2] "S1", mkScheduleKey "08:15" [1, 2] "S1", mkScheduleKey "08:00" [1] "S1", mkScheduleKey "08:00" [1, 2] "S2"]) @?= 4
        ],
      testGroup
        "pushContent"
        [ testCase "LIVE fills in the minutes, rounded up, at least one" $
            pushContent 19800 attrs (CardState LIVE [liveRow "A" 180, liveRow "B" 301, liveRow "C" 20])
              @?= (PushLive, [("routeName", "12X"), ("stopName", "Boarding stop"), ("etaText", "3 mins, 6 mins, 1 min"), ("etaMinutes", "3, 6, 1")]),
          testCase "SCHEDULED fills in the local times of day" $
            pushContent 19800 attrs (CardState SCHEDULED [schedRow "A" 0, schedRow "B" 3600])
              @?= (PushScheduled, [("routeName", "12X"), ("stopName", "Boarding stop"), ("timeText", "5:30 AM, 6:30 AM")]),
          testCase "NONE, or a mode with nothing to show, is the no-buses sentence" $
            map (fst . pushContent 19800 attrs) [CardState NONE [], CardState LIVE [], CardState SCHEDULED []] @?= [PushNoBus, PushNoBus, PushNoBus]
        ]
    ]

attrs :: CardAttributes
attrs = CardAttributes "R12X" "12X" "S1" "Boarding stop"

-- 2026-11-23 is a Monday. IST is five and a half hours ahead of UTC.
ist :: NominalDiffTime
ist = 19800

weekdays :: [Int]
weekdays = [1, 2, 3, 4, 5]

utc :: Integer -> Int -> Int -> UTCTime
utc = utcAt

-- | November 2026, day, hour and minute in UTC.
utcAt :: Integer -> Int -> Int -> UTCTime
utcAt day hour minute = UTCTime (fromGregorian 2026 11 (fromInteger day)) (secondsToDiffTime (fromIntegral (hour * 3600 + minute * 60)))

nub' :: Eq a => [a] -> [a]
nub' = foldr (\x acc -> x : filter (/= x) acc) []
