{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Which vehicle takes a corporate-shuttle run: only one with a seat for every rider, and among the city's free
-- NYOwned drivers the smallest vehicle that fits first, then the most pickups at the run's stops (distance aside).
module SharedRunAssignTests (tests) where

import Kernel.Types.Id (Id (..))
import qualified Lib.Yudhishthira.Types as LYT
import "dynamic-offer-driver-app" SharedLogic.PassengerLuggage (seatsFit)
import "dynamic-offer-driver-app" SharedLogic.SharedRun.Assign (NyOwnedCandidate (..), rankNyOwnedCandidates)
import "dynamic-offer-driver-app" Storage.CachedQueries.NyOwnedDrivers (hasNyOwnedTag)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "shared run assign"
    [seatsFitting, ranking, nyOwnedSetMembership]

seatsFitting :: TestTree
seatsFitting =
  testGroup
    "seats fit"
    [ testCase "a run with no seat count fits any vehicle" $
        seatsFit Nothing (Just 4) @?= True,
      testCase "a run with no seat count fits a vehicle of unknown seats" $
        seatsFit Nothing Nothing @?= True,
      testCase "6 riders do not fit a 4-seat car" $
        seatsFit (Just 6) (Just 4) @?= False,
      testCase "6 riders fit a 6-seat van exactly" $
        seatsFit (Just 6) (Just 6) @?= True,
      testCase "6 riders fit a 12-seat tempo" $
        seatsFit (Just 6) (Just 12) @?= True,
      testCase "a counted run does not go to a vehicle whose seats are unknown" $
        seatsFit (Just 2) Nothing @?= False
    ]

ranking :: TestTree
ranking =
  testGroup
    "NYOwned ranking"
    [ testCase "the smallest vehicle that fits comes first, whatever the pickups" $
        order (Just 2) [car "big" 12 50, car "small" 4 0, car "mid" 6 10] @?= ["small", "mid", "big"],
      testCase "vehicles too small for the run are left out" $
        order (Just 6) [car "sedan" 4 99, car "van" 6 0, car "tempo" 12 0] @?= ["van", "tempo"],
      testCase "on the same seats, the most pickups at the run's stops comes first" $
        order (Just 4) [car "a" 6 3, car "b" 6 7, car "c" 6 0] @?= ["b", "a", "c"],
      testCase "on the same seats and pickups, the driver id keeps the order stable" $
        order (Just 4) [car "z" 6 1, car "y" 6 1] @?= ["y", "z"],
      testCase "a vehicle with unknown seats is left out of a counted run" $
        order (Just 2) [unknown "u" 9, car "s" 4 0] @?= ["s"],
      testCase "a run with no seat count goes by pickups alone" $
        order Nothing [car "big" 12 1, car "small" 4 0, unknown "u" 5] @?= ["u", "big", "small"],
      testCase "nobody fits: no candidate" $
        order (Just 20) [car "a" 6 1, car "b" 12 1] @?= []
    ]
  where
    car name s score = NyOwnedCandidate {driverId = Id name, seats = Just s, stopScore = score}
    unknown name score = NyOwnedCandidate {driverId = Id name, seats = Nothing, stopScore = score}
    order needed = map (getId . (.driverId)) . rankNyOwnedCandidates needed

nyOwnedSetMembership :: TestTree
nyOwnedSetMembership =
  testGroup
    "NY-fleet set membership"
    [ testCase "NYOwned#true is in the set" $
        has ["DCO#true", "NYOwned#true"] @?= True,
      testCase "an NYOwned tag with an expiry is in the set (the reader checks the expiry)" $
        has ["NYOwned#true#2026-12-31T00:00:00Z"] @?= True,
      testCase "NYOwned#false is in the set (the reader checks the value)" $
        has ["NYOwned#false"] @?= True,
      testCase "a tag that only starts with NYOwned is not" $
        has ["NYOwnedFleet#true"] @?= False,
      testCase "other tags are not" $
        has ["DCO#true"] @?= False,
      testCase "no tags are not" $
        hasNyOwnedTag Nothing @?= False
    ]
  where
    has = hasNyOwnedTag . Just . map LYT.TagNameValueExpiry
