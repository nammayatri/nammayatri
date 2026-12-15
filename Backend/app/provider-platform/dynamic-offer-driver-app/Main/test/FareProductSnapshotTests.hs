{-# LANGUAGE PackageImports #-}

-- | The fare-product lookups over a city's snapshot: the filters the DB queries run (trip category, area,
-- search source, bounded or not, tier) and the city-agnostic fallback. No Redis, no DB: the snapshot is handed in.
module FareProductSnapshotTests (tests) where

import Data.Text (Text)
import Data.Time (TimeOfDay (..), fromGregorian)
import "dynamic-offer-driver-app" Domain.Types.Common (ServiceTierType (..))
import "dynamic-offer-driver-app" Domain.Types.FareProduct (FareProduct (..), SearchSource (..))
import "beckn-spec" Domain.Types.Trip (OneWayMode (..), TripCategory (..))
import "mobility-core" Kernel.Types.Id (Id (..))
import qualified "mobility-core" Kernel.Types.TimeBound as TB
import qualified "special-zone-a" Lib.Types.SpecialLocation as SL
import "dynamic-offer-driver-app" Storage.CachedQueries.FareProductSnapshot
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests = testGroup "fare product snapshot" [scoping, cityAgnosticFallback]

oneWay :: TripCategory
oneWay = OneWay OneWayOnDemandDynamicOffer

interCityIn :: Maybe Text -> TripCategory
interCityIn = InterCity OneWayOnDemandDynamicOffer

unbounded :: TB.TimeBound
unbounded = TB.Unbounded

peak :: TB.TimeBound
peak = TB.BoundedByDay [(fromGregorian 2026 11 24, [(TimeOfDay 8 0 0, TimeOfDay 10 0 0)])]

fareProduct :: Text -> SL.Area -> TripCategory -> ServiceTierType -> SearchSource -> TB.TimeBound -> FareProduct
fareProduct fpId area' tripCategory' tier source bounds =
  FareProduct
    { area = area',
      disableDownwardRecompute = Nothing,
      disableRecompute = Nothing,
      enabled = True,
      farePolicyId = Id ("policy-" <> fpId),
      id = Id fpId,
      merchantId = Id "merchant",
      merchantOperatingCityId = Id "city",
      searchSource = source,
      timeBounds = bounds,
      tripCategory = tripCategory',
      vehicleServiceTier = tier
    }

snapshotOf :: [FareProduct] -> FareProductSnapshot
snapshotOf = FareProductSnapshot

idsOf :: [FareProduct] -> [Text]
idsOf = map (\fp -> getId fp.id)

drop' :: SL.Area
drop' = SL.Drop (Id "airport")

scoping :: TestTree
scoping =
  testGroup
    "scoping"
    [ testCase "unbounded variants: the trip category, the area and the search sources, unbounded only" $
        idsOf (unboundedForVariants [ALL, MOBILE_APP] oneWay SL.Default snapshot) @?= ["sedan", "suv"],
      testCase "unbounded variants of another area" $
        idsOf (unboundedForVariants [ALL, MOBILE_APP] oneWay drop' snapshot) @?= ["airport-sedan"],
      testCase "unbounded for the area spans the trip categories" $
        idsOf (unboundedForArea [ALL, MOBILE_APP] SL.Default snapshot) @?= ["sedan", "suv", "inter-city"],
      testCase "one unbounded fare product of a tier" $
        (getId . (.id) <$> unboundedByVariantArea [ALL, MOBILE_APP] oneWay SUV SL.Default snapshot) @?= Just "suv",
      testCase "no unbounded fare product of a tier that has none" $
        (getId . (.id) <$> unboundedByVariantArea [ALL, MOBILE_APP] oneWay HATCHBACK SL.Default snapshot) @?= Nothing,
      testCase "bounded: only the bounded fare products of the tier" $
        idsOf (boundedByVariantArea [ALL, MOBILE_APP] oneWay SEDAN SL.Default snapshot) @?= ["sedan-peak"],
      testCase "a search source out of scope is left out" $
        idsOf (unboundedForVariants [ALL, DASHBOARD] oneWay SL.Default snapshot) @?= ["sedan"]
    ]
  where
    snapshot =
      snapshotOf
        [ fareProduct "sedan" SL.Default oneWay SEDAN ALL unbounded,
          fareProduct "suv" SL.Default oneWay SUV MOBILE_APP unbounded,
          fareProduct "sedan-peak" SL.Default oneWay SEDAN ALL peak,
          fareProduct "airport-sedan" drop' oneWay SEDAN ALL unbounded,
          fareProduct "inter-city" SL.Default (interCityIn Nothing) SEDAN ALL unbounded
        ]

cityAgnosticFallback :: TestTree
cityAgnosticFallback =
  testGroup
    "city-agnostic fallback"
    [ testCase "a trip category with a city that has no fare product falls back to the one without a city" $
        idsOf (unboundedForVariants [ALL] (interCityIn (Just "blr")) SL.Default snapshot) @?= ["generic"],
      testCase "a fare product of the city is not mixed with the generic one" $
        idsOf (unboundedForVariants [ALL] (interCityIn (Just "mys")) SL.Default snapshot) @?= ["mysuru"],
      testCase "the same fallback for one tier" $
        (getId . (.id) <$> unboundedByVariantArea [ALL] (interCityIn (Just "blr")) SEDAN SL.Default snapshot) @?= Just "generic",
      testCase "the same fallback for the bounded ones" $
        idsOf (boundedByVariantArea [ALL] (interCityIn (Just "blr")) SEDAN SL.Default snapshot) @?= ["generic-peak"],
      testCase "a trip category without a city has nothing to fall back to" $
        idsOf (unboundedForVariants [ALL] oneWay SL.Default snapshot) @?= []
    ]
  where
    snapshot =
      snapshotOf
        [ fareProduct "generic" SL.Default (interCityIn Nothing) SEDAN ALL unbounded,
          fareProduct "generic-peak" SL.Default (interCityIn Nothing) SEDAN ALL peak,
          fareProduct "mysuru" SL.Default (interCityIn (Just "mys")) SEDAN ALL unbounded
        ]
