{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module ParkingDutyTests (tests) where

import qualified "rider-app" API.Types.Dashboard.AppManagement.Tickets as API
import Data.List (sort)
import Data.Maybe (fromJust)
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import qualified Domain.Types.Alert.AlertRequestData as DARD
import qualified Domain.Types.Alert.AlertRequestStatus as DARS
import "rider-app" SharedLogic.ParkingDuty (assignZones, attendanceOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

t :: String -> UTCTime
t = fromJust . iso8601ParseM

start :: UTCTime
start = t "2026-12-22T03:30:00Z"

duty :: Maybe UTCTime -> DARD.ParkingDutyData
duty checkIn = DARD.ParkingDutyData "zone" start (addUTCTime (8 * 3600) start) checkIn Nothing Nothing Nothing Nothing

tests :: TestTree
tests =
  testGroup
    "ParkingDuty"
    [ testCase "unassigned marshals are spread evenly over the zones" $
        sort (map snd (assignZones ["a", "b", "c"] [(m, Nothing) | m <- [1 .. 6 :: Int]])) @?= ["a", "a", "b", "b", "c", "c" :: String],
      testCase "a named zone is kept and counted" $
        assignZones ["a", "b"] [(1 :: Int, Just "a"), (2, Nothing), (3, Nothing)] @?= [(1, "a"), (2, "b"), (3, "a" :: String)],
      testCase "attendance" $
        map
          (\(now, status, checkIn) -> attendanceOf now status (duty checkIn))
          [ (addUTCTime (-60) start, DARS.TRIGGERED, Nothing),
            (addUTCTime (16 * 60) start, DARS.TRIGGERED, Nothing),
            (addUTCTime (16 * 60) start, DARS.TRIGGERED, Just (addUTCTime (10 * 60) start)),
            (addUTCTime (60 * 60) start, DARS.TRIGGERED, Just (addUTCTime (20 * 60) start)),
            (addUTCTime (16 * 60) start, DARS.REVOKED, Nothing)
          ]
          @?= [API.Upcoming, API.NotFilled, API.Present, API.Late, API.Leave]
    ]
