{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | AC upgrade on a non-AC ride: the fee (flat, or a slab on the distance left, capped by maxCharge), the fee after
-- an edit, the checks on a config row's AC rule, and the order in which a booking is refused.
module AcUpgradeTests (tests) where

import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import "dynamic-offer-driver-app" Domain.Types.BookingUpdateRequest (BookingUpdateRequestChangeType (..), BookingUpdateRequestStatus (..))
import qualified "dynamic-offer-driver-app" Domain.Types.DriverInformation as DI
import qualified "dynamic-offer-driver-app" Domain.Types.Ride as DRide
import "dynamic-offer-driver-app" Domain.Types.RideEditChargeConfig (AcUpgradeChargeRule (..), AcUpgradeChargeSlab (..), AcUpgradeChargeType (..))
import "mobility-core" Kernel.Types.Common (HighPrecMoney, Meters (..))
import "mobility-core" Kernel.Types.Id (Id (..))
import "dynamic-offer-driver-app" SharedLogic.AcUpgrade
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "AC upgrade"
    [ testGroup
        "driver's accept"
        [ testCase "the booking still has the fare the preview priced: the preview's fare is applied" $
            planAccept acceptFacts DRide.NEW @?= ApplyPreviewFare,
          testCase "an edit was accepted since the preview: the fee goes on the edit's fare" $
            planAccept acceptFacts {bookingFareParamsId = Id "edit"} DRide.INPROGRESS @?= RebaseOnEdit,
          testCase "an earlier accept stopped part way: it is done again" $
            planAccept acceptFacts {bookingFareParamsId = Id "request", bookingHasAcFee = True, bookingIsAc = True} DRide.NEW @?= ResumeAccept,
          testCase "an accept whose callback was lost, then an edit carried the fee over: the booking is kept, the rider is told" $
            planAccept acceptFacts {bookingFareParamsId = Id "edit-with-fee", bookingHasAcFee = True, bookingIsAc = True} DRide.NEW @?= FinishAfterEdit,
          testCase "the fee of another accepted AC request: refused" $
            planAccept acceptFacts {bookingFareParamsId = Id "other", bookingHasAcFee = True, bookingIsAc = True, otherAcRequestAccepted = True} DRide.NEW @?= RefuseAccept ALREADY_UPGRADED,
          testCase "an AC booking without a fee: refused" $
            planAccept acceptFacts {bookingIsAc = True} DRide.NEW @?= RefuseAccept ALREADY_UPGRADED,
          testCase "a ride no longer live: refused" $
            planAccept acceptFacts DRide.COMPLETED @?= RefuseAccept RIDE_STATUS_NOT_ALLOWED,
          testCase "an AC request accepted earlier on this ride counts" $
            otherAcAcceptedOnRide (at 100) (Id "now") [(Id "earlier", Just AC_UPGRADE, DRIVER_ACCEPTED, at 150)] @?= True,
          testCase "an earlier driver's accepted AC request (before the reallocation) doesn't count" $
            otherAcAcceptedOnRide (at 100) (Id "now") [(Id "earlier", Just AC_UPGRADE, DRIVER_ACCEPTED, at 50)] @?= False,
          testCase "the answered request itself, an edit, or an unaccepted AC request doesn't count" $
            otherAcAcceptedOnRide
              (at 100)
              (Id "now")
              [ (Id "now", Just AC_UPGRADE, DRIVER_ACCEPTED, at 150),
                (Id "edit", Just DESTINATION, DRIVER_ACCEPTED, at 150),
                (Id "declined", Just AC_UPGRADE, DRIVER_REJECTED, at 150)
              ]
              @?= False,
          testCase "an applied accept counts as answered, so a late answer finishes it" $
            acceptApplied acceptFacts {bookingFareParamsId = Id "edit-with-fee", bookingHasAcFee = True} @?= True,
          testCase "an open request without the fee is not applied" $
            acceptApplied acceptFacts @?= False
        ],
      testGroup
        "sending an accept again"
        [ testCase "the ride is live with the fee: sent again" $
            resendStep (Just DRide.INPROGRESS) True False @?= ResendAccept,
          testCase "a later answer got it through: stop" $
            resendStep (Just DRide.INPROGRESS) True True @?= StopDelivered,
          testCase "the fee was dropped (cancelled or reallocated): stop" $
            resendStep (Just DRide.NEW) False False @?= StopRideCancelled,
          testCase "the ride was cancelled: stop" $
            resendStep (Just DRide.CANCELLED) True False @?= StopRideCancelled,
          testCase "the ride completed with the fee, never told: the undelivered alert" $
            resendStep (Just DRide.COMPLETED) True False @?= StopRideCompleted
        ],
      testGroup
        "fee"
        [ testCase "a flat fee" $
            acUpgradeChargeFor flatRule (Meters 5000) @?= Just 50,
          testCase "maxCharge caps the fee" $
            acUpgradeChargeFor flatRule {maxCharge = Just 30} (Meters 5000) @?= Just 30,
          testCase "a flat rule with no flat charge gives no fee" $
            acUpgradeChargeFor flatRule {flatCharge = Nothing} (Meters 5000) @?= Nothing,
          testCase "a slab fee on a short distance left" $
            acUpgradeChargeFor slabRule (Meters 2000) @?= Just 20,
          testCase "a slab includes its start: exactly 3 km left is in the 3 km+ slab" $
            acUpgradeChargeFor slabRule (Meters 3000) @?= Just 40,
          testCase "no slab for the distance gives no fee" $
            acUpgradeChargeFor slabRule {slabs = [AcUpgradeChargeSlab {minDistanceMeters = 1000, maxDistanceMeters = Nothing, charge = 40}]} (Meters 500) @?= Nothing,
          testCase "a fee of 0 is no fee" $
            acUpgradeChargeFor flatRule {flatCharge = Just 0} (Meters 5000) @?= Nothing,
          testCase "the distance left is never below 0" $
            distanceLeft (Meters 3000) (Meters 4000) @?= Meters 0
        ],
      testGroup
        "fee after an edit"
        [ testCase "a flat fee stays as agreed" $
            acUpgradeChargeAfterEdit (Just flatRule) (Just 50) (Meters 1000) (Meters 20000) @?= Just 50,
          testCase "a slab fee follows the new distance left" $
            acUpgradeChargeAfterEdit (Just slabRule) (Just 40) (Meters 1000) (Meters 3500) @?= Just 20,
          testCase "no slab for the new distance keeps the fee" $
            acUpgradeChargeAfterEdit (Just slabRule {slabs = [AcUpgradeChargeSlab {minDistanceMeters = 3000, maxDistanceMeters = Nothing, charge = 40}]}) (Just 40) (Meters 1000) (Meters 2000) @?= Just 40,
          testCase "a switched-off rule keeps the fee" $
            acUpgradeChargeAfterEdit (Just slabRule {enabled = False}) (Just 40) (Meters 1000) (Meters 2000) @?= Just 40,
          testCase "no fee stays no fee" $
            acUpgradeChargeAfterEdit (Just slabRule) Nothing (Meters 1000) (Meters 2000) @?= Nothing
        ],
      testGroup
        "rule checks"
        [ testCase "a valid flat rule" $
            acUpgradeRuleErrors flatRule @?= [],
          testCase "a valid slab rule" $
            acUpgradeRuleErrors slabRule @?= [],
          testCase "a flat rule needs a flat charge above 0" $
            length (acUpgradeRuleErrors flatRule {flatCharge = Just 0}) @?= 1,
          testCase "a slab rule needs slabs" $
            length (acUpgradeRuleErrors slabRule {slabs = []}) @?= 1,
          testCase "a slab with no charge" $
            length (acUpgradeRuleErrors slabRule {slabs = [slab 0 (Just 3000) 0, slab 3000 Nothing 40]}) @?= 1,
          testCase "a cap of 0" $
            length (acUpgradeRuleErrors flatRule {maxCharge = Just 0}) @?= 1,
          testCase "slabs with a gap" $
            length (acUpgradeRuleErrors slabRule {slabs = [slab 0 (Just 2000) 20, slab 3000 Nothing 40]}) @?= 1,
          testCase "slabs that overlap" $
            length (acUpgradeRuleErrors slabRule {slabs = [slab 0 (Just 4000) 20, slab 3000 Nothing 40]}) @?= 1,
          testCase "a slab that ends where it starts" $
            length (acUpgradeRuleErrors slabRule {slabs = [slab 0 (Just 3000) 20, slab 3000 (Just 3000) 40]}) @?= 1,
          testCase "at least one attempt per ride" $
            length (acUpgradeRuleErrors flatRule {maxAttemptsPerRide = 0}) @?= 1,
          testCase "no negative cap, threshold or timeout" $
            length (acUpgradeRuleErrors flatRule {maxCharge = Just (-1), acScoreThreshold = -1, requestTimeoutSeconds = Just 0}) @?= 3,
          testCase "a rule without NEW never offers AC" $
            length (acUpgradeRuleErrors flatRule {allowedRideStatuses = [DRide.INPROGRESS]}) @?= 1,
          testCase "a slab rule can't allow a ride in progress" $
            length (acUpgradeRuleErrors slabRule {allowedRideStatuses = [DRide.NEW, DRide.INPROGRESS]}) @?= 1,
          testCase "an unknown trip category" $
            length (acUpgradeRuleErrors flatRule {tripCategories = ["OneWay_OneWayOnDemandDynamicOffer", "OneWay_Nonsense"]}) @?= 1
        ],
      testGroup
        "eligibility"
        [ testCase "an eligible booking gets the fee" $
            acUpgradeEligibility facts @?= Right 50,
          testCase "no rule" $
            acUpgradeEligibility facts {rule = Nothing} @?= Left NOT_ENABLED,
          testCase "a switched-off rule" $
            acUpgradeEligibility facts {rule = Just flatRule {enabled = False}} @?= Left NOT_ENABLED,
          testCase "an AC tier, or a tier whose AC is unknown" $
            map (\ac -> acUpgradeEligibility facts {tierIsAirConditioned = ac}) [Just True, Nothing] @?= [Left TIER_ALREADY_AC_OR_UNKNOWN, Left TIER_ALREADY_AC_OR_UNKNOWN],
          testCase "AC already added" $
            acUpgradeEligibility facts {bookingAcUpgradeCharge = Just 50} @?= Left ALREADY_UPGRADED,
          testCase "a trip category the rule doesn't cover" $
            acUpgradeEligibility facts {tripCategory = "Rental_OnDemandStaticOffer"} @?= Left TRIP_NOT_SUPPORTED,
          testCase "a completed ride" $
            acUpgradeEligibility facts {rideStatus = DRide.COMPLETED} @?= Left RIDE_STATUS_NOT_ALLOWED,
          testCase "a car with no working AC" $
            acUpgradeEligibility facts {vehicleAirConditioned = Just False} @?= Left VEHICLE_HAS_NO_AC,
          testCase "an AC score above the threshold" $
            acUpgradeEligibility facts {airConditionScore = Just 3} @?= Left AC_RESTRICTED,
          testCase "a driver not allowed to turn the AC on" $
            acUpgradeEligibility facts {acUsageRestrictionType = DI.ToggleNotAllowed} @?= Left AC_RESTRICTED,
          testCase "a driver app without AC_UPGRADE" $
            acUpgradeEligibility facts {driverAppSupportsAcUpgrade = False} @?= Left DRIVER_APP_NOT_SUPPORTED,
          testCase "another request waiting for the driver" $
            acUpgradeEligibility facts {otherUpdatePending = True} @?= Left UPDATE_PENDING,
          testCase "no attempts left" $
            acUpgradeEligibility facts {attemptsSoFar = 2} @?= Left NO_ATTEMPTS_LEFT,
          testCase "a payment not collected at the end of the ride" $
            acUpgradeEligibility facts {paymentCollectedAtEnd = False} @?= Left PAYMENT_NOT_SUPPORTED,
          testCase "no slab for the distance left" $
            acUpgradeEligibility facts {rule = Just slabRule {slabs = [slab 5000 Nothing 40]}, distanceLeftToTravel = Meters 1000} @?= Left NO_FEE_FOR_DISTANCE,
          testCase "a slab fee mid-ride, from a rule saved before the check" $
            acUpgradeEligibility facts {rule = Just slabRule {allowedRideStatuses = [DRide.NEW, DRide.INPROGRESS]}, rideStatus = DRide.INPROGRESS} @?= Left RIDE_STATUS_NOT_ALLOWED,
          testCase "the first failing check is the one reported" $
            acUpgradeEligibility facts {vehicleAirConditioned = Just False, attemptsSoFar = 2} @?= Left VEHICLE_HAS_NO_AC
        ]
    ]

flatRule :: AcUpgradeChargeRule
flatRule =
  AcUpgradeChargeRule
    { enabled = True,
      tripCategories = ["OneWay_OneWayOnDemandDynamicOffer"],
      allowedRideStatuses = [DRide.NEW, DRide.INPROGRESS],
      chargeType = FLAT,
      flatCharge = Just 50,
      slabs = [],
      maxCharge = Just 100,
      acScoreThreshold = 2,
      maxAttemptsPerRide = 2,
      requestTimeoutSeconds = Just 120
    }

slabRule :: AcUpgradeChargeRule
slabRule = flatRule {chargeType = SLAB, flatCharge = Nothing, slabs = [slab 0 (Just 3000) 20, slab 3000 Nothing 40], allowedRideStatuses = [DRide.NEW]}

slab :: Int -> Maybe Int -> HighPrecMoney -> AcUpgradeChargeSlab
slab minDistanceMeters maxDistanceMeters charge = AcUpgradeChargeSlab {..}

facts :: AcUpgradeFacts
facts =
  AcUpgradeFacts
    { rule = Just flatRule,
      tierIsAirConditioned = Just False,
      bookingIsAirConditioned = Nothing,
      bookingAcUpgradeCharge = Nothing,
      tripCategory = "OneWay_OneWayOnDemandDynamicOffer",
      rideStatus = DRide.NEW,
      vehicleAirConditioned = Just True,
      airConditionScore = Just 1,
      acUsageRestrictionType = DI.NoRestriction,
      driverAppSupportsAcUpgrade = True,
      otherUpdatePending = False,
      attemptsSoFar = 1,
      paymentCollectedAtEnd = True,
      distanceLeftToTravel = Meters 5000
    }

-- | A request priced against "base" with the preview's fare "request"; the booking still has "base".
acceptFacts :: AcceptFacts
acceptFacts =
  AcceptFacts
    { bookingFareParamsId = Id "base",
      requestFareParamsId = Id "request",
      requestOldFareParamsId = Id "base",
      bookingHasAcFee = False,
      bookingIsAc = False,
      otherAcRequestAccepted = False
    }

at :: Integer -> UTCTime
at seconds = UTCTime (fromGregorian 2026 1 1) (secondsToDiffTime seconds)
