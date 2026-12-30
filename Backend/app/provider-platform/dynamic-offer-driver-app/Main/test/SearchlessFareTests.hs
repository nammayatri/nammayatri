{-# LANGUAGE PackageImports #-}

-- | Pricing without a search (fare calculator): which spikes it applies, and the
-- traffic-free duration ATC (TrafficDelayDuration per-min sections) is charged against.
module SearchlessFareTests (tests) where

import qualified Data.Aeson as A
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import "dynamic-offer-driver-app" Domain.Action.UI.FareCalculator (CalculateFareReq (..), RouteLookup (..), SearchlessInputs (..), candidateTripCategories, noSearchlessInputs, priceLikeSearchAsked, routeLookup, searchTollRouteAllows, trafficFreeDuration, withFetchedRoute)
import qualified "beckn-spec" Domain.Types as DTC
import "dynamic-offer-driver-app" Domain.Types.Common (ServiceTierType (..))
import "dynamic-offer-driver-app" Domain.Types.FareAdjustment (FareAdjustment (..), FareAdjustmentMode (..), FareAdjustmentStatus (..))
import "mobility-core" Kernel.Types.Common (HighPrecMoney (..), Meters (..), Seconds (..))
import "mobility-core" Kernel.Types.Id (Id (..))
import "dynamic-offer-driver-app" SharedLogic.FareAdjustment (FareAdjustmentArm (..), PinnedFareAdjustment (..), liveSpikePins, scaleMoney)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Prelude hiding (id)

tests :: TestTree
tests = testGroup "searchless fare" [spikeTests, trafficFreeTests, negativeScaleTests, requestTests, routeLookupTests, fetchedRouteTests, tollRuleTests, categoryTests]

spikeTests :: TestTree
spikeTests =
  testGroup
    "live spikes"
    [ testCase "an active spike inside its window applies, as treatment" $
        pins [adj "s1" SPIKE ACTIVE (Just hourAgo) (Just inHour)] @?= [("s1", Treatment)],
      testCase "an active spike with no window applies" $
        pins [adj "s1" SPIKE ACTIVE Nothing Nothing] @?= [("s1", Treatment)],
      testCase "a spike that has not started does not apply" $
        pins [adj "s1" SPIKE ACTIVE (Just inHour) Nothing] @?= [],
      testCase "a spike past its end does not apply, even if still ACTIVE" $
        pins [adj "s1" SPIKE ACTIVE (Just (addUTCTime (-7200) now)) (Just hourAgo)] @?= [],
      testCase "a spike ending exactly now does not apply" $
        pins [adj "s1" SPIKE ACTIVE (Just hourAgo) (Just now)] @?= [],
      testCase "a spike starting exactly now applies" $
        pins [adj "s1" SPIKE ACTIVE (Just now) (Just inHour)] @?= [("s1", Treatment)],
      testCase "draft, ended and expired spikes do not apply" $
        pins [adj "d" SPIKE DRAFT Nothing Nothing, adj "e" SPIKE ENDED Nothing Nothing, adj "x" SPIKE EXPIRED Nothing Nothing] @?= [],
      testCase "a live experiment is left out (no phone: control, unscaled)" $
        pins [adj "x1" EXPERIMENT ACTIVE (Just hourAgo) (Just inHour)] @?= [],
      testCase "only the live spikes of a mixed list, in order" $
        pins
          [ adj "s1" SPIKE ACTIVE Nothing Nothing,
            adj "x1" EXPERIMENT ACTIVE Nothing Nothing,
            adj "s2" SPIKE ACTIVE (Just inHour) Nothing,
            adj "s3" SPIKE ACTIVE (Just hourAgo) (Just inHour)
          ]
          @?= [("s1", Treatment), ("s3", Treatment)],
      testCase "no adjustments, no pins" $
        pins [] @?= []
    ]
  where
    pins = map (\(PinnedFareAdjustment pinId pinArm) -> (pinId, pinArm)) . liveSpikePins now

trafficFreeTests :: TestTree
trafficFreeTests =
  testGroup
    "traffic-free duration"
    [ testCase "no caller duration: the route's own static duration" $
        -- runFareCalculation passes the route duration as the estimate then
        trafficFreeDuration (s 1500) (s 1500) (s 1200) @?= s 1200,
      testCase "caller duration: keeps the route's traffic delay (5 min) on it" $
        trafficFreeDuration (s 1800) (s 1500) (s 1200) @?= s 1500,
      testCase "no traffic on the route: no delay" $
        trafficFreeDuration (s 1800) (s 1200) (s 1200) @?= s 1800,
      testCase "route faster than its static: no negative delay" $
        trafficFreeDuration (s 1800) (s 1100) (s 1200) @?= s 1800,
      testCase "delay longer than the caller's duration: never below zero" $
        trafficFreeDuration (s 300) (s 1500) (s 600) @?= s 0,
      testCase "no route static duration: none (ATC charges nothing, as before)" $
        trafficFreeDuration (s 1800) (s 1500) Nothing @?= Nothing,
      testCase "no route duration: none" $
        trafficFreeDuration (s 1800) Nothing (s 1200) @?= Nothing,
      testCase "no estimate: none" $
        trafficFreeDuration Nothing (s 1500) (s 1200) @?= Nothing
    ]
  where
    s = Just . Seconds

negativeScaleTests :: TestTree
negativeScaleTests =
  testGroup
    "negative spike scales"
    [ testCase "-20% lowers 100 to 80" $ approx (scaleMoney (Just (-20)) 100) 80,
      testCase "-50% (the cap) halves" $ approx (scaleMoney (Just (-50)) 240) 120,
      testCase "+20% raises 100 to 120" $ approx (scaleMoney (Just 20) 100) 120,
      testCase "no scale leaves it" $ scaleMoney Nothing 100 @?= 100
    ]
  where
    approx :: HighPrecMoney -> Double -> IO ()
    approx (HighPrecMoney got) want =
      assertBool ("got " <> show (fromRational got :: Double) <> ", want " <> show want) (abs (fromRational got - want) < 1e-6)

now, hourAgo, inHour :: UTCTime
now = posixSecondsToUTCTime 1798740000
hourAgo = addUTCTime (-3600) now
inHour = addUTCTime 3600 now

adj :: Text -> FareAdjustmentMode -> FareAdjustmentStatus -> Maybe UTCTime -> Maybe UTCTime -> FareAdjustment
adj adjustmentId mode status validFrom validTill =
  FareAdjustment
    { areas = Nothing,
      baseFareScalePct = Just 10,
      congestionScalePct = Nothing,
      createdBy = "test",
      id = Id adjustmentId,
      merchantId = Id "merchant",
      merchantOperatingCityId = Id "city",
      mode,
      perKmRateScalePct = Nothing,
      perMinRateScalePct = Nothing,
      reason = "test",
      rolloutPercentage = if mode == EXPERIMENT then Just 50 else Nothing,
      status,
      validFrom,
      validTill,
      vehicleServiceTiers = [AUTO_RICKSHAW],
      createdAt = now,
      updatedAt = now
    }

-- | The internal calculateFare request: callers that predate mbPriceLikeSearch must still parse,
-- and get no route lookup; ride recomputes keep pricing unversioned and without spikes.
requestTests :: TestTree
requestTests =
  testGroup
    "calculateFare request"
    [ testCase "a request without mbPriceLikeSearch parses, as not opted in" $
        fmap (priceLikeSearchAsked . (.mbPriceLikeSearch)) (A.decode body :: Maybe CalculateFareReq) @?= Just False,
      testCase "only true opts in: absent and false are priced as before" $
        map priceLikeSearchAsked [Nothing, Just False, Just True] @?= [False, False, True],
      testCase "mbPriceLikeSearch false is read as not opted in" $
        fmap (.mbPriceLikeSearch) (A.decode bodyNotOptedIn :: Maybe CalculateFareReq) @?= Just (Just False),
      testCase "mbPriceLikeSearch true is read" $
        fmap (.mbPriceLikeSearch) (A.decode bodyPriceLikeSearch :: Maybe CalculateFareReq) @?= Just (Just True),
      testCase "ride recomputes carry no pricing-logic version, no spikes, no traffic-free duration" $
        (noSearchlessInputs.mbPricingLogicVersion, fmap length noSearchlessInputs.mbSpikePins, noSearchlessInputs.mbStaticDuration, noSearchlessInputs.searchTollRule) @?= (Nothing, Nothing, Nothing, False)
    ]
  where
    body = "{\"pickupLatLong\":{\"lat\":12.97,\"lon\":77.59},\"dropLatLong\":{\"lat\":12.99,\"lon\":77.62},\"mbDistance\":4458,\"mbDuration\":535,\"mbTripCategory\":null}"
    bodyNotOptedIn = "{\"pickupLatLong\":{\"lat\":12.97,\"lon\":77.59},\"dropLatLong\":null,\"mbDistance\":null,\"mbDuration\":null,\"mbTripCategory\":null,\"mbPriceLikeSearch\":false}"
    bodyPriceLikeSearch = "{\"pickupLatLong\":{\"lat\":12.97,\"lon\":77.59},\"dropLatLong\":null,\"mbDistance\":null,\"mbDuration\":null,\"mbTripCategory\":null,\"mbPriceLikeSearch\":true}"

-- | When calculateFare calls the maps provider.
routeLookupTests :: TestTree
routeLookupTests =
  testGroup
    "route lookup"
    [ testCase "distance and duration sent, route not asked: no lookup" $
        routeLookup True dist dur False @?= NoRouteLookup,
      testCase "distance and duration sent, route asked: best effort" $
        routeLookup True dist dur True @?= RouteLookupBestEffort,
      testCase "only distance sent: required" $
        routeLookup True dist Nothing False @?= RouteLookupRequired,
      testCase "only duration sent, route asked: still required" $
        routeLookup True Nothing dur True @?= RouteLookupRequired,
      testCase "nothing sent: required" $
        routeLookup True Nothing Nothing False @?= RouteLookupRequired,
      testCase "no drop: no lookup, whatever was asked" $
        map (\(d, t, w) -> routeLookup False d t w) [(dist, dur, True), (Nothing, Nothing, False), (Nothing, Nothing, True)] @?= replicate 3 NoRouteLookup,
      testCase "not opted in: the maps call happens exactly when it did before the branch" $
        [routeLookup hasDrop d t False | (hasDrop, d, t) <- allCases] @?= [beforeBranch hasDrop d t | (hasDrop, d, t) <- allCases]
    ]
  where
    dist = Just (Meters 4458)
    dur = Just (Seconds 535)
    allCases = [(hasDrop, d, t) | hasDrop <- [False, True], d <- [Nothing, dist], t <- [Nothing, dur]]
    -- the rule as it stood on the base commit: look up only with a drop and something missing
    beforeBranch hasDrop d t = if hasDrop && not (isJust d && isJust t) then RouteLookupRequired else NoRouteLookup

-- | Merging what the caller sent with a fetched route.
fetchedRouteTests :: TestTree
fetchedRouteTests =
  testGroup
    "fetched route"
    [ testCase "no lookup: the caller's distance and duration, no route" $
        withFetchedRoute dist dur (Nothing :: Maybe (Maybe Meters, Maybe Seconds, Maybe ())) @?= (dist, dur, Nothing),
      testCase "fetched: the caller's distance and duration still win, the route is kept" $
        withFetchedRoute dist dur (Just (Just (Meters 9000), Just (Seconds 900), Just ())) @?= (dist, dur, Just ()),
      testCase "fetched: what the caller left out comes from the route" $
        withFetchedRoute Nothing Nothing (Just (Just (Meters 9000), Just (Seconds 900), Just ())) @?= (Just (Meters 9000), Just (Seconds 900), Just ())
    ]
  where
    dist = Just (Meters 4458)
    dur = Just (Seconds 535)

-- | Tolls that bar vehicles, as a search applies them when pricing like a search.
tollRuleTests :: TestTree
tollRuleTests =
  testGroup
    "toll route rule"
    [ testCase "autos and Auto Plus are dropped when the toll bars autos" $
        map (searchTollRouteAllows (Just False) Nothing) [AUTO_RICKSHAW, AUTO_PLUS] @?= [False, False],
      testCase "bikes are dropped when the toll bars two-wheelers" $
        searchTollRouteAllows Nothing (Just False) BIKE @?= False,
      testCase "a bar on autos leaves bikes and cabs alone" $
        map (searchTollRouteAllows (Just False) Nothing) [BIKE, SEDAN] @?= [True, True],
      testCase "no toll information: every tier allowed" $
        map (searchTollRouteAllows Nothing Nothing) [AUTO_RICKSHAW, AUTO_PLUS, BIKE, SEDAN] @?= replicate 4 True
    ]

-- | The trip categories one request prices; all of them share one resolved SearchlessInputs
-- (one pricing-logic version, one set of spikes), built once by resolveSearchlessInputs.
categoryTests :: TestTree
categoryTests =
  testGroup
    "trip categories"
    [ testCase "a city ride prices RideOtp and the dynamic offer" $
        candidateTripCategories Nothing False False Nothing @?= [DTC.OneWay DTC.OneWayRideOtp, DTC.OneWay DTC.OneWayOnDemandDynamicOffer],
      testCase "a caller's category is the only one" $
        candidateTripCategories (Just (DTC.OneWay DTC.OneWayOnDemandDynamicOffer)) True True (Just "Mysore") @?= [DTC.OneWay DTC.OneWayOnDemandDynamicOffer],
      testCase "intercity: three sub-variants to the destination" $
        candidateTripCategories Nothing True False (Just "Mysore")
          @?= [DTC.InterCity DTC.OneWayOnDemandStaticOffer (Just "Mysore"), DTC.InterCity DTC.OneWayRideOtp (Just "Mysore"), DTC.InterCity DTC.OneWayOnDemandDynamicOffer (Just "Mysore")],
      testCase "cross-city: three cross-city sub-variants" $
        candidateTripCategories Nothing True True (Just "Mysore")
          @?= [DTC.CrossCity DTC.OneWayOnDemandStaticOffer (Just "Mysore"), DTC.CrossCity DTC.OneWayRideOtp (Just "Mysore"), DTC.CrossCity DTC.OneWayOnDemandDynamicOffer (Just "Mysore")]
    ]
