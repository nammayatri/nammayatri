{-# LANGUAGE PackageImports #-}

module SharedRouteStopTests (tests) where

import Data.Time (UTCTime (..), fromGregorian)
import qualified "rider-app" Domain.Types.Location as DL
import "mobility-core" Kernel.External.Maps.Types (LatLong (..))
import "mobility-core" Kernel.Prelude hiding (UTCTime)
import "mobility-core" Kernel.Types.Id (Id (..))
import "rider-app" SharedLogic.SharedRoute.Passengers (matchesStop, placeCode, sameStop)
import qualified "rider-app" SharedLogic.SharedRoute.Seats as Seats
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "SharedRouteStop"
    [ testCase "stops with codes of their own match by code, not by place" $ do
        sameStop (stopAt here (Just "S1")) (stopAt far (Just "S1")) @?= True
        sameStop (stopAt here (Just "S1")) (stopAt here (Just "S2")) @?= False,
      testCase "a stop without a code matches by place" $ do
        sameStop (stopAt here Nothing) (stopAt near (Just "S1")) @?= True
        sameStop (stopAt here Nothing) (stopAt far (Just "S1")) @?= False,
      testCase "an on-demand stop matches a rider by place, whatever address text they typed" $ do
        sameStop (onDemandStop here) (stopAt near (Just "Flat 12")) @?= True
        sameStop (stopAt near (Just "Flat 12")) (onDemandStop here) @?= True
        sameStop (onDemandStop here) (stopAt far (Just "Flat 12")) @?= False
        matchesStop Nothing here (stopAt near (Just "Flat 12")) @?= True,
      testCase "on-demand stops a few metres apart are one place" $ do
        sameStop (onDemandStop here) (onDemandStop near) @?= True
        sameStop (onDemandStop here) (onDemandStop far) @?= False
    ]
  where
    here = LatLong 12.9352 77.6245
    near = LatLong 12.93525 77.6245
    far = LatLong 12.9452 77.6245
    onDemandStop point = stopAt point (Just (placeCode point))

stopAt :: LatLong -> Maybe Text -> DL.Location
stopAt point code =
  DL.Location
    { id = Id "stop",
      lat = point.lat,
      lon = point.lon,
      address = Seats.pointAddress code Nothing,
      createdAt = now,
      updatedAt = now,
      merchantId = Nothing,
      merchantOperatingCityId = Nothing
    }
  where
    now = UTCTime (fromGregorian 2026 12 29) 0
