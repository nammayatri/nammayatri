{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module TripCategoryBlockTests (tests) where

import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import "beckn-spec" Domain.Types.Trip (OneWayMode (..), TripCategory (..), TripMode (..))
import qualified "yudhishthira" Lib.Yudhishthira.Types as LYT
import "dynamic-offer-driver-app" Storage.Queries.Person.GetNearestDrivers (isTripCategoryBlocked)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

now :: UTCTime
now = UTCTime (fromGregorian 2026 12 10) 0

blocked :: [Text] -> Bool -> TripCategory -> Bool
blocked tagTexts = isTripCategoryBlocked now (Just (map LYT.TagNameValueExpiry tagTexts))

onDemand :: Bool
onDemand = False

scheduled :: Bool
scheduled = True

oneWay :: TripCategory
oneWay = OneWay OneWayOnDemandDynamicOffer

oneWayOtp :: TripCategory
oneWayOtp = OneWay OneWayRideOtp

rental :: TripCategory
rental = Rental OnDemandStaticOffer

rentalOtp :: TripCategory
rentalOtp = Rental RideOtp

interCity :: TripCategory
interCity = InterCity OneWayOnDemandStaticOffer Nothing

interCityToMysuru :: TripCategory
interCityToMysuru = InterCity OneWayOnDemandDynamicOffer (Just "Mysuru")

interCityOtp :: TripCategory
interCityOtp = InterCity OneWayRideOtp Nothing

intercityRental :: TripCategory
intercityRental = IntercityRental OnDemandStaticOffer Nothing

tests :: TestTree
tests =
  testGroup
    "trip category block"
    [ testCase "no tags block nothing" $
        isTripCategoryBlocked now Nothing onDemand interCity @?= False,
      testCase "a kind blocks every mode of it, scheduled and on demand" $
        [ blocked ["TripBlock_Cancellation#InterCity"] scheduled interCity,
          blocked ["TripBlock_Cancellation#InterCity"] onDemand interCityToMysuru,
          blocked ["TripBlock_Cancellation#InterCity"] onDemand interCityOtp
        ]
          @?= [True, True, True],
      testCase "a kind blocks no other kind" $
        map (blocked ["TripBlock_Cancellation#InterCity"] onDemand) [oneWay, rental, intercityRental]
          @?= [False, False, False],
      testCase "a kind with its mode blocks only that mode" $
        map (blocked ["TripBlock_Ops#OneWay_OneWayRideOtp"] onDemand) [oneWayOtp, oneWay]
          @?= [True, False],
      testCase "RideOtp blocks every OTP ride and nothing else" $
        map (blocked ["TripBlock_Rating#RideOtp"] onDemand) [oneWayOtp, rentalOtp, interCityOtp, oneWay, rental]
          @?= [True, True, True, False, False],
      testCase "Scheduled blocks only scheduled rides" $
        map (\isScheduled -> blocked ["TripBlock_Ops#InterCity:Scheduled"] isScheduled interCity) [scheduled, onDemand]
          @?= [True, False],
      testCase "OnDemand blocks only on-demand rides" $
        map (\isScheduled -> blocked ["TripBlock_Ops#OneWay:OnDemand"] isScheduled oneWay) [onDemand, scheduled]
          @?= [True, False],
      testCase "entries joined by & each block, with their own scope" $
        [ blocked ["TripBlock_Cancellation#InterCity&OneWay:OnDemand"] scheduled interCity,
          blocked ["TripBlock_Cancellation#InterCity&OneWay:OnDemand"] onDemand oneWay,
          blocked ["TripBlock_Cancellation#InterCity&OneWay:OnDemand"] scheduled oneWay,
          blocked ["TripBlock_Cancellation#InterCity&OneWay:OnDemand"] onDemand rental
        ]
          @?= [True, True, False, False],
      testCase "spaces around entries are ignored" $
        map (blocked ["TripBlock_Cancellation#InterCity & Rental"] onDemand) [interCity, rental]
          @?= [True, True],
      testCase "two tags block the types of both" $
        map (blocked ["TripBlock_Cancellation#InterCity", "TripBlock_Rating#RideOtp"] onDemand) [interCity, rentalOtp, oneWay]
          @?= [True, True, False],
      testCase "an expired tag blocks nothing, a live one does" $
        [ blocked ["TripBlock_Cancellation#InterCity#2026-12-09T00:00:00"] onDemand interCity,
          blocked ["TripBlock_Cancellation#InterCity#2026-12-11T00:00:00"] onDemand interCity
        ]
          @?= [False, True],
      testCase "only TripBlock and TripBlock_<source> tags count" $
        [ blocked ["TripBlock#InterCity"] onDemand interCity,
          blocked ["TripBlocked#InterCity"] onDemand interCity,
          blocked ["SafetyCohort#InterCity"] onDemand interCity
        ]
          @?= [True, False, False],
      testCase "an entry it can't read blocks nothing" $
        [ blocked ["TripBlock_Ops#Intercity"] onDemand interCity,
          blocked ["TripBlock_Ops#InterCity:Weekly"] onDemand interCity,
          blocked ["TripBlock_Ops#InterCity:Scheduled:OnDemand"] scheduled interCity,
          blocked ["TripBlock_Ops"] onDemand interCity
        ]
          @?= [False, False, False, False]
    ]
