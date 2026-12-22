{-# LANGUAGE PackageImports #-}

-- | Which rides' support tickets go to the special ride channel.
module SpecialRideTests (tests) where

import Domain.Types.Trip
import "rider-app" SharedLogic.SpecialRide (isSpecialRide)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "special ride"
    [ testCase "a plain one way ride is not special" $
        isSpecialRide oneWay Nothing False @?= False,
      testCase "rental and intercity trips are special" $
        map
          (\trip -> isSpecialRide trip Nothing False)
          [ Rental OnDemandStaticOffer,
            IntercityRental OnDemandStaticOffer Nothing,
            InterCity OneWayOnDemandStaticOffer Nothing,
            CrossCity OneWayOnDemandStaticOffer Nothing
          ]
          @?= replicate 4 True,
      testCase "a one way airport ride is special" $
        isSpecialRide oneWay (Just "Airport Pickup") False @?= True,
      testCase "a one way scheduled ride is special" $
        isSpecialRide oneWay Nothing True @?= True,
      testCase "delivery and ambulance trips are not special" $
        map
          (\trip -> isSpecialRide trip Nothing False)
          [Delivery OneWayOnDemandDynamicOffer, Ambulance OneWayOnDemandDynamicOffer]
          @?= [False, False]
    ]
  where
    oneWay = OneWay OneWayOnDemandDynamicOffer
