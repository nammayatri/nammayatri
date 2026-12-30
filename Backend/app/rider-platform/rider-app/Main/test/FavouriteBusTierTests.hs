{-# LANGUAGE PackageImports #-}

-- | The bus type filter of favourite bus reminders, and when a one-time reminder is over.
module FavouriteBusTierTests (tests) where

import BecknV2.FRFS.Enums (ServiceTierType (..))
import Data.Aeson (Result (..), Value (Object), fromJSON, toJSON)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time (addUTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import "mobility-core" Kernel.Prelude
import "mobility-core" Kernel.Types.Id
import "mobility-core" Kernel.Types.Version (DeviceType (..))
import qualified "rider-app" SharedLogic.FavouriteBusCard as C
import qualified "rider-app" SharedLogic.FavouriteBusLive.Plan as P
import qualified "rider-app" SharedLogic.FavouriteBusLive.Types as L
import qualified "rider-app" SharedLogic.FavouriteBusSchedule as S
import Test.Tasty
import Test.Tasty.HUnit

bus :: Text -> Maybe ServiceTierType -> C.CandidateBus
bus number tier = C.CandidateBus {vehicleNumber = number, isActiveTrip = False, stopEtas = [], serviceTierType = tier, serviceTierName = Nothing}

keptBuses :: [ServiceTierType] -> [Text]
keptBuses = keptBusesExcluding []

keptBusesExcluding :: [ServiceTierType] -> [ServiceTierType] -> [Text]
keptBusesExcluding excluded tiers = map number $ C.allowedBuses excluded tiers identity [bus "O1" (Just ORDINARY), bus "D1" (Just EXECUTIVE), bus "A1" (Just AC), bus "U1" Nothing]
  where
    number :: C.CandidateBus -> Text
    number b = b.vehicleNumber

rider :: UTCTime -> Text -> [ServiceTierType] -> L.LiveRider
rider now reminder tiers =
  L.LiveRider
    { reminderId = Id reminder,
      riderId = Id reminder,
      merchantId = Id "merchant",
      cityId = Id "city",
      stopCode = "S1",
      serviceTiers = Just tiers,
      platform = ANDROID,
      deviceToken = Just "token",
      notificationToken = Nothing,
      activityToken = Nothing,
      hasPushToStart = False,
      startedAt = now,
      windowEnd = addUTCTime 3600 now,
      startMode = Just C.NONE
    }

planConfig :: P.PlanConfig
planConfig = P.PlanConfig {arrivalAlertSecs = 0, arrivalAlertMinSecs = 0, maxArrivalAlerts = 0, arrivalAlertGapSecs = 0, secondPushDelaySecs = 600, urgentEtaSecs = 120, highPriorityEverySecs = 90}

tests :: TestTree
tests =
  testGroup
    "FavouriteBusTier"
    [ testCase "no choice keeps every bus" $
        keptBuses [] @?= ["O1", "D1", "A1", "U1"],
      testCase "a choice keeps only buses of those types" $ do
        keptBuses [EXECUTIVE] @?= ["D1"]
        keptBuses [EXECUTIVE, AC] @?= ["D1", "A1"]
        keptBuses [EXPRESS] @?= [],
      testCase "an excluded type is left out, chosen or not" $ do
        keptBusesExcluding [AC] [] @?= ["O1", "D1", "U1"]
        keptBusesExcluding [AC] [EXECUTIVE, AC] @?= ["D1"]
        keptBusesExcluding [AC] [AC] @?= [],
      testCase "the same choice in any order is stored the same way" $ do
        C.tiersToStored [EXECUTIVE, AC, EXECUTIVE] @?= C.tiersToStored [AC, EXECUTIVE]
        C.tiersFromStored (C.tiersToStored [EXECUTIVE, AC]) @?= C.sortUniqueTiers [AC, EXECUTIVE]
        C.tiersToStored [] @?= Nothing
        C.tiersFromStored Nothing @?= [],
      testCase "the text slot is empty or ends with a space" $ do
        C.tierText [] @?= ""
        C.tierText ["Deluxe"] @?= "Deluxe "
        C.tierText ["Deluxe", "AC"] @?= "Deluxe / AC "
        C.tierText ["Ordinary", "Deluxe", "AC"] @?= "",
      testCase "a type without a name leaves all names out" $ do
        C.chosenTierNames [(EXECUTIVE, "Deluxe"), (AC, "AC")] [AC, EXECUTIVE] @?= ["AC", "Deluxe"]
        C.chosenTierNames [(EXECUTIVE, "Deluxe")] [AC, EXECUTIVE] @?= [],
      testCase "riders at one stop get the card of their own choice" $ do
        now <- getCurrentTime
        let deluxe = C.CardState C.LIVE []
            anyType = C.CardState C.SCHEDULED []
            cards = Map.fromList [(("S1", [EXECUTIVE]), deluxe), (("S1", []), anyType)]
            snaps = [P.RiderSnap r (L.emptyRunState now r.startMode) | r <- [rider now "a" [EXECUTIVE], rider now "b" []]]
        map (.card) (P.planRoute planConfig now cards snaps).actions @?= [deluxe, anyType],
      testCase "a rider stored without the tier field still loads, as all types" $ do
        now <- getCurrentTime
        let stored = case toJSON (rider now "a" [EXECUTIVE]) of
              Object fields -> Object (KM.delete "serviceTiers" fields)
              other -> other
        L.cardGroup <$> fromJSON stored @?= Success ("S1", []),
      testCase "a one-time reminder is over once its window closes" $ do
        now <- getCurrentTime
        -- Saved for a start 30 minutes ago, with a 60 minute window, in UTC.
        let start = addUTCTime (-1800) now
            reminderTime = T.pack (formatTime defaultTimeLocale "%H:%M" start)
            over at = S.isOnceRunOver 0 at reminderTime 60 start
        over now @?= False
        over (addUTCTime 3600 now) @?= True
        S.isOnceRunOver 0 now reminderTime 60 (addUTCTime 86400 start) @?= False
    ]
