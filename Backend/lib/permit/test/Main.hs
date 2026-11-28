-- | Tests of the picnic rules, the rule engine and the form checks. They are pure and need no services.
module Main (main) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time (Day, TimeOfDay (..), UTCTime (..), addUTCTime, fromGregorian, timeOfDayToTime)
import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Lib.Permit.Config (DocumentFact (..), PermitSettings (..), latestValidUntil)
import Lib.Permit.Domain.Types.PermitApplication (ApprovalLevel (..), PermitStatus (..))
import Lib.Permit.Domain.Types.PermitApplicationDocument (PermitDocumentType (..))
import Lib.Permit.Domain.Types.PermitConfig (PermitConfig (..))
import Lib.Permit.Domain.Types.PermitDocumentConfig (PermitDocumentConfig (..))
import qualified Lib.Permit.Domain.Types.PermitDocumentConfig as DDC
import Lib.Permit.Domain.Types.PermitRule (PermitRule (..))
import qualified Lib.Permit.Domain.Types.PermitRule as DR
import Lib.Permit.Picnic.Facts (catalogue, scanFacts)
import Lib.Permit.Picnic.Rules
import Lib.Permit.Picnic.Sunset (sunsetIST)
import Lib.Permit.Picnic.Types
import qualified Lib.Permit.Rules as Engine
import Lib.Permit.Types (EmergencyContact (EmergencyContact), PermitRuleOutcome (..), PermitRuleStage (..), PermitType (..), RuleFinding, ScanResult (..), isMobileNumber, isOtpCode)
import qualified Lib.Permit.Types as Fields
import Test.Hspec

-- A winter date, when sunset comes before 6:00 PM, and a summer date, when it does not.
winterDay, summerDay :: Day
winterDay = fromGregorian 2026 12 4
summerDay = fromGregorian 2027 6 21

ist :: Day -> Int -> Int -> UTCTime
ist day hour minute = addUTCTime (negate 19800) (UTCTime day (timeOfDayToTime (TimeOfDay hour minute 0)))

minutes :: TimeOfDay -> Int
minutes (TimeOfDay hour minute _) = hour * 60 + minute

epoch :: UTCTime
epoch = UTCTime (fromGregorian 2026 1 1) 0

-- Conditions in the form the rules are stored in.

var :: Text -> A.Value
var path = A.object ["var" A..= path]

operation :: Text -> [A.Value] -> A.Value
operation op arguments = A.object [AK.fromText op A..= arguments]

compares :: Text -> Text -> A.Value -> A.Value
compares op path value = operation op [var path, value]

int :: Int -> A.Value
int = A.toJSON

flagged :: Text -> Bool -> A.Value
flagged path value = compares "==" path (A.Bool value)

allOf :: [A.Value] -> A.Value
allOf = operation "and"

notIn :: Text -> [Text] -> A.Value
notIn path values = operation "!" [operation "in" [var path, A.toJSON values]]

-- Guwahati's settings: the same rows as dev/feature-migrations/0093-permit-config-guwahati.sql.

rule :: Text -> [PermitRuleStage] -> A.Value -> PermitRuleOutcome -> Maybe Text -> Maybe Text -> Int -> PermitRule
rule code stages conditions outcome outcomeValue clause priority =
  PermitRule
    { id = Id ("rule-" <> code),
      merchantId = Id "merchant",
      merchantOperatingCityId = Id "guwahati",
      permitType = PICNIC,
      code,
      stages,
      conditions,
      outcome,
      outcomeValue,
      clause,
      priority,
      enabled = True,
      createdAt = epoch,
      updatedAt = epoch
    }

dcRoute :: Int -> PermitRule
dcRoute driveLimit = rule "DC_ROUTE" [SUBMIT] (compares ">" "trip.driveMinutes" (int driveLimit)) ESCALATE (Just "DC") (Just "§3.7") 235

guwahatiRules :: [PermitRule]
guwahatiRules =
  zipWith
    (\priority build -> build priority)
    [10, 20 ..]
    [ rule "LEAD_TIME" [SUBMIT] (compares "<" "trip.daysAhead" (int 7)) BLOCK Nothing (Just "§3.1"),
      rule "TOO_FAR_AHEAD" [SUBMIT] (compares ">" "trip.monthsAhead" (int 6)) BLOCK Nothing (Just "§3.1"),
      rule "EARLY_DEPARTURE" both (compares "<" "trip.departureMinutes" (int 420)) BLOCK Nothing (Just "§2"),
      rule "LATE_RETURN" both (compares ">" "trip.returnMinutes" (int 1080)) BLOCK Nothing (Just "§2"),
      rule "RETURN_TOO_SOON" both (compares "<" "trip.minutesAtSpot" (int 0)) BLOCK Nothing (Just "§2"),
      rule "TOO_MANY_PASSENGERS" [SUBMIT] (compares ">" "group.passengers" (int 80)) BLOCK Nothing (Just "§2"),
      rule "EXCLUDED_VEHICLE" both (operation "in" [var "vehicle.category", A.toJSON ["GOODS", "TRUCK", "TRACTOR", "TRAILER" :: Text]]) BLOCK Nothing (Just "§1"),
      rule "OVER_CAPACITY" both (operation ">" [var "group.peopleOnBoard", var "vehicle.seatingCapacity"]) BLOCK Nothing (Just "§2"),
      rule "UNPAID_CHALLAN" both (compares ">" "challans.unpaid" (int 0)) BLOCK Nothing (Just "§3.2"),
      rule "CHALLAN_COUNT" both (compares ">=" "challans.onRecord" (int 3)) BLOCK Nothing (Just "§3.2"),
      licenceRule "CAR" ["LMV", "LMV-NT", "LMV-TR", "TRANS"],
      licenceRule "SUV_VAN" ["LMV", "LMV-NT", "LMV-TR", "TRANS"],
      licenceRule "TRAVELLER" ["LMV-TR", "TRANS", "MPV", "PSV BUS"],
      licenceRule "BUS" ["TRANS", "HPMV", "HMV", "PSV BUS"],
      rule "LICENCE_NOT_COVERED" both (allOf [flagged "driver.licenceClassKnown" False, flagged "driver.licenceClassCovers" False]) BLOCK Nothing (Just "§3.3"),
      rule "LICENCE_SUSPENDED" both (flagged "driver.suspended" True) BLOCK Nothing (Just "§3.3"),
      rule "DRIVER_CONVICTION" both (flagged "driver.recentConviction" True) BLOCK Nothing (Just "§3.3"),
      rule "DRIVER_UNFIT" both (flagged "driver.medicallyFit" False) BLOCK Nothing (Just "§3.3"),
      rule "ROUTE_UNFAMILIAR" both (flagged "driver.knowsRoute" False) BLOCK Nothing (Just "§3.3"),
      rule "NEEDS_FITNESS" both (flagged "vehicle.fitnessRequired" True) REQUIRE_DOCUMENT (Just "FITNESS") (Just "§3.2"),
      rule "NEEDS_VEHICLE_PERMIT" both (flagged "vehicle.permitRequired" True) REQUIRE_DOCUMENT (Just "VEHICLE_PERMIT") (Just "§3.2"),
      rule "NEEDS_SPEED_LIMITER" both (flagged "vehicle.speedLimiterRequired" True) REQUIRE_DOCUMENT (Just "SPEED_LIMITER") (Just "§3.2"),
      rule "LONG_DRIVE" [SUBMIT] (compares ">" "trip.driveMinutes" (int 90)) WARN Nothing (Just "§2"),
      rule "DEPARTURE_PASSED" [REVIEW] (compares "<=" "trip.minutesToDeparture" (int 0)) BLOCK Nothing (Just "§2"),
      rule "NOT_APPROVED" [SCAN] (compares "!=" "application.status" (A.String "APPROVED")) BLOCK Nothing Nothing,
      rule "WRONG_DATE" [SCAN] (flagged "scan.isTravelDate" False) BLOCK Nothing Nothing,
      rule "SCAN_EARLY_DEPARTURE" [SCAN] (allOf [onTheDay, compares "<" "scan.minutes" (int 420)]) BLOCK Nothing (Just "§2"),
      rule "SCAN_LATE_RETURN" [SCAN] (allOf [onTheDay, compares ">" "scan.minutes" (int 1080)]) BLOCK Nothing (Just "§2"),
      rule "MANUAL_LOOKUP" [SCAN] (flagged "scan.fromQr" False) WARN Nothing Nothing,
      rule "BEFORE_DEPARTURE" [SCAN] (allOf (inWindow <> [operation "<" [var "scan.minutes", var "trip.departureMinutes"]])) WARN Nothing Nothing,
      rule "AFTER_PLANNED_RETURN" [SCAN] (allOf (inWindow <> [operation ">" [var "scan.minutes", var "trip.returnMinutes"]])) WARN Nothing Nothing,
      rule "NEAR_DEADLINE" [SCAN] (allOf [onTheDay, compares ">=" "scan.minutes" (int 1050), compares "<=" "scan.minutes" (int 1080)]) WARN Nothing (Just "§2"),
      rule "INTENSIFIED_CHECK" [SCAN] (allOf [compares ">=" "scan.minutes" (int 900), compares "<=" "scan.minutes" (int 1260)]) FLAG Nothing (Just "§3.6")
    ]
  where
    both = [SUBMIT, REVIEW]
    onTheDay = flagged "scan.isTravelDate" True
    inWindow = [onTheDay, compares ">=" "scan.minutes" (int 420), compares "<=" "scan.minutes" (int 1080)]
    licenceRule vehicle classes =
      rule
        ("LICENCE_CLASS_" <> vehicle)
        both
        (allOf [compares "==" "vehicle.category" (A.String vehicle), flagged "driver.licenceClassKnown" True, notIn "driver.licenceClass" classes])
        BLOCK
        Nothing
        (Just "§3.3")

documentSetting :: Int -> PermitDocumentType -> Bool -> Bool -> Bool -> PermitDocumentConfig
documentSetting displayOrder documentType isMandatory checkExpiry lifetimeAllowed =
  PermitDocumentConfig
    { merchantId = Id "merchant",
      merchantOperatingCityId = Id "guwahati",
      permitType = PICNIC,
      documentType,
      isMandatory,
      checkExpiry,
      lifetimeAllowed,
      displayOrder,
      createdAt = epoch,
      updatedAt = epoch
    }

guwahatiDocuments :: [PermitDocumentConfig]
guwahatiDocuments =
  zipWith
    (\displayOrder build -> build displayOrder)
    [1 ..]
    [ \o -> documentSetting o RC True True False,
      \o -> documentSetting o INSURANCE True True False,
      \o -> documentSetting o PUC True True False,
      \o -> documentSetting o ROAD_TAX True True True,
      \o -> documentSetting o DRIVING_LICENCE True True False,
      \o -> documentSetting o CHALLAN_STATUS True False False,
      \o -> documentSetting o APPLICANT_AADHAAR True False False,
      \o -> documentSetting o DRIVER_AADHAAR True False False,
      \o -> documentSetting o FITNESS False True False,
      \o -> documentSetting o VEHICLE_PERMIT False True False,
      \o -> documentSetting o SPEED_LIMITER False True False
    ]

guwahati :: PermitSettings
guwahati =
  PermitSettings
    { config =
        PermitConfig
          { merchantId = Id "merchant",
            merchantOperatingCityId = Id "guwahati",
            permitType = PICNIC,
            enabled = True,
            referencePrefix = "PMT",
            rejectionReasons = ["Other"],
            emergencyContacts = [EmergencyContact "Police" "112", EmergencyContact "Ambulance" "108"],
            maxResubmissions = 0,
            createdAt = epoch,
            updatedAt = epoch
          },
      documents = guwahatiDocuments,
      rules = guwahatiRules
    }

withRules :: ([PermitRule] -> [PermitRule]) -> PermitSettings -> PermitSettings
withRules change settings = PermitSettings {config = settings.config, documents = settings.documents, rules = change settings.rules}

changeRule :: Text -> (PermitRule -> PermitRule) -> PermitSettings -> PermitSettings
changeRule wanted change = withRules (map (\r -> if r.code == wanted then change r else r))

withConditions :: Text -> A.Value -> PermitSettings -> PermitSettings
withConditions wanted conditions = changeRule wanted (\r -> r {DR.conditions = conditions})

switchedOff :: Text -> PermitSettings -> PermitSettings
switchedOff wanted = changeRule wanted (\r -> r {DR.enabled = False})

withDocuments :: ([PermitDocumentConfig] -> [PermitDocumentConfig]) -> PermitSettings -> PermitSettings
withDocuments change settings = PermitSettings {config = settings.config, documents = change settings.documents, rules = settings.rules}

-- A trip that breaks no rule.

trip :: PicnicDetails
trip =
  PicnicDetails
    { leaderName = "Leader",
      travelDate = winterDay,
      departureTime = "08:00",
      returnTime = "15:00",
      startPoint = "Start",
      destinationDistrict = "Kamrup",
      spot = "Spot",
      routeOut = "Guwahati - Boko - Chandubi",
      routeBack = "Chandubi - Boko - Guwahati",
      driveMinutes = 40,
      vehicle =
        PicnicVehicle
          { registrationNo = "AS01AB1234",
            category = SUV_VAN,
            usage = PRIVATE_USE,
            seatingCapacity = 7,
            ownerName = "Owner",
            ownerMobileNumber = "9000000001",
            fitnessRequired = False,
            permitRequired = False,
            speedLimiterRequired = False
          },
      challans = PicnicChallans {onRecord = 0, unpaid = 0, unpaidAmount = 0},
      driver = goodDriver,
      handymanName = Nothing,
      passengerNames = ["Leader", "Second", "Third"],
      startLocation = Nothing,
      spotLocation = Nothing
    }

goodDriver :: PicnicDriver
goodDriver =
  PicnicDriver
    { name = "Driver",
      mobileNumber = "9000000002",
      licenceNo = "AS0120200001234",
      licenceClass = "LMV",
      licenceClassCovers = True,
      suspended = False,
      recentConviction = False,
      medicallyFit = True,
      knowsRoute = True
    }

fact :: PermitDocumentType -> Maybe Day -> DocumentFact
fact kind expiry = DocumentFact {documentType = kind, validUntil = expiry, lifetime = False}

-- Twenty days before the winter trip.
longBefore :: UTCTime
longBefore = ist (fromGregorian 2026 11 14) 9 0

allDocumentsWith :: PermitSettings -> PicnicDetails -> [DocumentFact]
allDocumentsWith settings details = map (\kind -> fact kind (Just details.travelDate)) (requiredDocuments settings longBefore details)

allDocuments :: PicnicDetails -> [DocumentFact]
allDocuments = allDocumentsWith guwahati

codes :: [RuleFinding] -> [Text]
codes = map (.code)

submissionCodesWith :: PermitSettings -> PicnicDetails -> [Text]
submissionCodesWith settings details = codes (checkSubmission settings longBefore details (allDocumentsWith settings details))

submissionCodes :: PicnicDetails -> [Text]
submissionCodes = submissionCodesWith guwahati

withVehicle :: (PicnicVehicle -> PicnicVehicle) -> PicnicDetails
withVehicle change = trip {vehicle = change trip.vehicle}

withDriver :: PicnicDriver -> PicnicDetails
withDriver changed = trip {driver = changed}

people :: Int -> [Text]
people count = take count ("Leader" : map (\n -> "Person " <> spelled n) [1 ..])
  where
    spelled :: Int -> Text
    spelled n = (if n >= 26 then spelled (n `div` 26) else "") <> T.singleton (toEnum (fromEnum 'a' + n `mod` 26))

formMessagesAt :: UTCTime -> PicnicDetails -> [Text]
formMessagesAt instant details = mapMaybe (.message) (checkForm instant details)

formMessages :: PicnicDetails -> [Text]
formMessages = formMessagesAt longBefore

scanWith :: PermitSettings -> UTCTime -> PermitStatus -> Bool -> (ScanResult, [Text], Bool)
scanWith settings instant permitStatus fromQr =
  let (colour, reasons, intensified) = evaluateScan settings instant permitStatus trip fromQr
   in (colour, codes reasons, intensified)

scanAt :: UTCTime -> PermitStatus -> Bool -> (ScanResult, [Text], Bool)
scanAt = scanWith guwahati

-- The value at a dotted path, as a rule's "var" reads it.
lookupPath :: Text -> A.Value -> Maybe A.Value
lookupPath path value = foldM step value (T.splitOn "." path)
  where
    step (A.Object o) key = KM.lookup (AK.fromText key) o
    step _ _ = Nothing

classesByCategory :: PermitSettings -> Map.Map PicnicVehicleCategory [Text]
classesByCategory settings = let limits = picnicLimits settings longBefore Nothing in limits.licenceClassesByCategory

validate :: PermitRule -> [Text]
validate = Engine.validateRule catalogue (map (.documentType) guwahatiDocuments)

main :: IO ()
main = hspec $ do
  describe "sunset in the pilot district" $ do
    -- Reference: api.sunrise-sunset.org for 26.1445 N, 91.7362 E, converted to IST.
    let reference =
          [ (fromGregorian 2026 12 1, TimeOfDay 16 30 51),
            (fromGregorian 2026 12 4, TimeOfDay 16 31 1),
            (fromGregorian 2026 12 15, TimeOfDay 16 33 33),
            (fromGregorian 2026 12 21, TimeOfDay 16 36 5),
            (fromGregorian 2027 1 1, TimeOfDay 16 42 28),
            (fromGregorian 2027 1 15, TimeOfDay 16 52 37),
            (fromGregorian 2027 2 14, TimeOfDay 17 14 55),
            (fromGregorian 2027 6 21, TimeOfDay 18 18 7)
          ]
    forM_ reference $ \(day, published) ->
      -- The SOP says "before sunset", so the calculated minute must never be later.
      it ("is not after the reference, and at most two minutes before it, on " <> show day) $
        (minutes (sunsetIST 26.1445 91.7362 day) - minutes published) `shouldSatisfy` (\late -> late <= 0 && late >= -2)

  describe "a complete, lawful trip" $
    it "passes every submission rule" $
      submissionCodes trip `shouldBe` []

  describe "timing (SOP 2)" $ do
    it "refuses departure at 06:59" $
      submissionCodes trip {departureTime = "06:59"} `shouldBe` ["EARLY_DEPARTURE"]
    it "allows departure at 07:00" $
      submissionCodes trip {departureTime = "07:00"} `shouldBe` []
    it "allows 18:00 and refuses 18:01, in winter and summer" $ do
      submissionCodes trip {returnTime = "18:00"} `shouldBe` []
      submissionCodes trip {returnTime = "18:01"} `shouldBe` ["LATE_RETURN"]
      let summer = trip {travelDate = summerDay}
          summerCodes details = codes (checkSubmission guwahati (ist (fromGregorian 2027 6 1) 9 0) details (allDocuments details))
      summerCodes summer {returnTime = "18:00"} `shouldBe` []
      summerCodes summer {returnTime = "18:01"} `shouldBe` ["LATE_RETURN"]
    it "refuses a return that leaves no time to drive both ways" $ do
      submissionCodes trip {returnTime = "09:19"} `shouldBe` ["RETURN_TOO_SOON"]
      submissionCodes trip {returnTime = "09:20"} `shouldBe` []
    it "follows the district's hours" $
      submissionCodesWith (withConditions "LATE_RETURN" (compares ">" "trip.returnMinutes" (int 1020)) guwahati) trip {returnTime = "17:01"} `shouldBe` ["LATE_RETURN"]

  describe "seven days' notice (SOP 3.1), counted in dates" $ do
    let early = trip {departureTime = "07:00"}
        submittedAt day hour minute = codes (checkSubmission guwahati (ist day hour minute) early (allDocuments early))
    it "allows a 07:00 departure exactly seven days ahead, late in the day" $
      submittedAt (fromGregorian 2026 11 27) 23 59 `shouldBe` []
    it "refuses six days ahead" $
      submittedAt (fromGregorian 2026 11 28) 9 0 `shouldBe` ["LEAD_TIME"]
    it "counts today in IST" $
      submittedAt (fromGregorian 2026 11 28) 0 1 `shouldBe` ["LEAD_TIME"]
    it "follows the district's notice" $
      codes (checkSubmission (withConditions "LEAD_TIME" (compares "<" "trip.daysAhead" (int 3)) guwahati) (ist (fromGregorian 2026 12 1) 12 0) trip (allDocuments trip)) `shouldBe` []
    it "reports the rule with its outcome, clause and conditions, and no message" $
      case checkSubmission guwahati (ist (fromGregorian 2026 11 28) 9 0) early (allDocuments early) of
        [found] -> (found.code, found.outcome, found.clause, found.conditions, found.message) `shouldBe` ("LEAD_TIME", BLOCK, Just "§3.1", Just (compares "<" "trip.daysAhead" (int 7)), Nothing)
        other -> expectationFailure (show other)

  describe "driving time (SOP 2 and 3.7)" $ do
    let levelFor settings drive = approvalLevelFor settings longBefore trip {driveMinutes = drive}
    it "sends every trip to the District Transport Officer, whatever the drive" $
      map (levelFor guwahati) [60, 61, 90, 91, 180] `shouldBe` replicate 5 STANDARD
    it "sends longer drives to the DC only where the district adds that rule" $ do
      map (levelFor (withRules (<> [dcRoute 60]) guwahati)) [60, 61, 91] `shouldBe` [STANDARD, DC, DC]
      map (levelFor (withRules (<> [dcRoute 90]) guwahati)) [90, 91] `shouldBe` [STANDARD, DC]
    it "stops escalating when the district switches the DC rule off" $
      levelFor (switchedOff "DC_ROUTE" (withRules (<> [dcRoute 60]) guwahati)) 120 `shouldBe` STANDARD
    it "only warns beyond 90 minutes" $
      map (\m -> submissionCodes trip {driveMinutes = m, returnTime = "17:00"}) [90, 91] `shouldBe` [[], []]

  describe "seating (SOP 2)" $ do
    it "allows passengers plus driver to fill the seats" $
      submissionCodes trip {passengerNames = people 6} `shouldBe` []
    it "refuses one person over" $
      submissionCodes trip {passengerNames = people 7} `shouldBe` ["OVER_CAPACITY"]
    it "counts the handyman" $
      submissionCodes trip {passengerNames = people 6, handymanName = Just "Helper"} `shouldBe` ["OVER_CAPACITY"]
    it "leaves the crew out where the district's rule counts passengers only" $
      submissionCodesWith (withConditions "OVER_CAPACITY" (operation ">" [var "group.passengers", var "vehicle.seatingCapacity"]) guwahati) trip {passengerNames = people 7} `shouldBe` []
    it "refuses more passengers than the district allows" $
      submissionCodesWith (withConditions "TOO_MANY_PASSENGERS" (compares ">" "group.passengers" (int 2)) guwahati) trip `shouldBe` ["TOO_MANY_PASSENGERS"]

  describe "excluded vehicles (SOP 1)" $ do
    forM_ [GOODS, TRUCK, TRACTOR, TRAILER] $ \kind ->
      it ("refuses " <> show kind) $
        submissionCodes (withVehicle (\v -> v {category = kind})) `shouldBe` ["EXCLUDED_VEHICLE"]
    it "follows the district's list" $
      submissionCodesWith (withConditions "EXCLUDED_VEHICLE" (operation "in" [var "vehicle.category", A.toJSON ["SUV_VAN" :: Text]]) guwahati) trip `shouldBe` ["EXCLUDED_VEHICLE"]

  describe "challans (SOP 3.2, both conditions apply)" $ do
    it "refuses a single unpaid challan" $
      submissionCodes trip {challans = PicnicChallans 1 1 500} `shouldBe` ["UNPAID_CHALLAN"]
    it "allows two paid challans on record" $
      submissionCodes trip {challans = PicnicChallans 2 0 0} `shouldBe` []
    it "refuses three on record even when all are paid" $
      submissionCodes trip {challans = PicnicChallans 3 0 0} `shouldBe` ["CHALLAN_COUNT"]
    it "allows an unpaid challan where the district has switched that rule off" $
      submissionCodesWith (switchedOff "UNPAID_CHALLAN" guwahati) trip {challans = PicnicChallans 1 1 500} `shouldBe` []

  describe "driver (SOP 3.3)" $ do
    let cases =
          [ ("LICENCE_NOT_COVERED", goodDriver {licenceClass = "Transport (HMV)", licenceClassCovers = False}),
            ("LICENCE_SUSPENDED", goodDriver {suspended = True}),
            ("DRIVER_CONVICTION", goodDriver {recentConviction = True}),
            ("DRIVER_UNFIT", goodDriver {medicallyFit = False}),
            ("ROUTE_UNFAMILIAR", goodDriver {knowsRoute = False})
          ]
    forM_ cases $ \(expected, changed) ->
      it ("reports " <> T.unpack expected) $
        submissionCodes (withDriver changed) `shouldBe` [expected]

  describe "licence class for the vehicle type (SOP 3.3)" $ do
    let drivenWith settings kind cls covers =
          codes (checkSubmission settings longBefore (withVehicle (\v -> v {category = kind})) {driver = goodDriver {licenceClass = cls, licenceClassCovers = covers}} (allDocuments trip))
        codesFor = drivenWith guwahati
        byCategory = classesByCategory guwahati
    it "maps the passenger vehicle types to their licence classes" $
      byCategory
        `shouldBe` Map.fromList
          [ (CAR, ["LMV", "LMV-NT", "LMV-TR", "TRANS"]),
            (SUV_VAN, ["LMV", "LMV-NT", "LMV-TR", "TRANS"]),
            (TRAVELLER, ["LMV-TR", "TRANS", "MPV", "PSV BUS"]),
            (BUS, ["TRANS", "HPMV", "HMV", "PSV BUS"])
          ]
    it "refuses a known class that the vehicle type does not take, even when declared as covering" $ do
      codesFor SUV_VAN "HMV" True `shouldBe` ["LICENCE_CLASS_SUV_VAN"]
      codesFor CAR "PSV BUS" True `shouldBe` ["LICENCE_CLASS_CAR"]
      codesFor TRAVELLER "LMV" True `shouldBe` ["LICENCE_CLASS_TRAVELLER"]
      codesFor BUS "LMV-NT" True `shouldBe` ["LICENCE_CLASS_BUS"]
    it "reads the class ignoring extra spaces" $
      codesFor SUV_VAN "  PSV   BUS " True `shouldBe` ["LICENCE_CLASS_SUV_VAN"]
    forM_ (Map.toList byCategory) $ \(kind, covering) ->
      it ("takes every mapped class for " <> show kind <> ", whatever the declaration") $
        map (\cls -> (codesFor kind cls True, codesFor kind cls False)) covering `shouldBe` map (const ([], [])) covering
    it "follows the declaration for a class typed under Other" $ do
      codesFor SUV_VAN "Transport (HMV)" True `shouldBe` []
      codesFor SUV_VAN "Transport (HMV)" False `shouldBe` ["LICENCE_NOT_COVERED"]
      codesFor BUS "lmv" False `shouldBe` ["LICENCE_NOT_COVERED"]
    it "follows the district's mapping" $ do
      let ownMapping =
            withConditions
              "LICENCE_CLASS_SUV_VAN"
              (allOf [compares "==" "vehicle.category" (A.String "SUV_VAN"), flagged "driver.licenceClassKnown" True, notIn "driver.licenceClass" ["HMV"]])
              guwahati
      drivenWith ownMapping SUV_VAN "HMV" False `shouldBe` []
      drivenWith ownMapping SUV_VAN "LMV" True `shouldBe` ["LICENCE_CLASS_SUV_VAN"]
      classesByCategory ownMapping `shouldBe` Map.insert SUV_VAN ["HMV"] byCategory
    it "is checked again before approval" $
      codes (checkApproval guwahati longBefore (withDriver goodDriver {licenceClass = "HMV"}) (allDocuments trip)) `shouldBe` ["LICENCE_CLASS_SUV_VAN"]

  describe "taking a submitted application back to change it" $ do
    let opened = "An official has started reviewing this application, so it can no longer be changed. You can still withdraw it."
        tooClose = "Your trip is too close to change this application now. You can still withdraw it."
    it "is allowed until an official opens it" $ do
      reopenRefusal guwahati longBefore trip False `shouldBe` Nothing
      reopenRefusal guwahati longBefore trip True `shouldBe` Just opened
    it "is allowed while the trip is still seven days away, late in the day" $
      reopenRefusal guwahati (ist (fromGregorian 2026 11 27) 23 59) trip False `shouldBe` Nothing
    it "is refused once the trip is less than seven days away, opened or not" $ do
      reopenRefusal guwahati (ist (fromGregorian 2026 11 28) 0 1) trip False `shouldBe` Just tooClose
      reopenRefusal guwahati (ist (fromGregorian 2026 11 28) 9 0) trip True `shouldBe` Just tooClose
    it "follows the district's notice" $
      reopenRefusal (withConditions "LEAD_TIME" (compares "<" "trip.daysAhead" (int 3)) guwahati) (ist (fromGregorian 2026 12 1) 12 0) trip False `shouldBe` Nothing

  describe "documents (SOP 3.2)" $ do
    let everything = withVehicle (\v -> v {fitnessRequired = True, permitRequired = True, speedLimiterRequired = True})
        others kind = filter (\f -> f.documentType /= kind) (allDocuments everything)
        check facts = codes (checkSubmission guwahati longBefore everything facts)
        required = requiredDocuments guwahati longBefore everything
    it "asks for every certificate that applies, in display order" $
      required `shouldBe` [RC, INSURANCE, PUC, ROAD_TAX, DRIVING_LICENCE, CHALLAN_STATUS, APPLICANT_AADHAAR, DRIVER_AADHAAR, FITNESS, VEHICLE_PERMIT, SPEED_LIMITER]
    it "asks for a certificate only when a rule says it applies" $
      requiredDocuments guwahati longBefore trip `shouldBe` [RC, INSURANCE, PUC, ROAD_TAX, DRIVING_LICENCE, CHALLAN_STATUS, APPLICANT_AADHAAR, DRIVER_AADHAAR]
    it "follows the district's document settings" $ do
      let onlyRcAndFitness = withDocuments (map (\d -> d {DDC.isMandatory = d.documentType `elem` [RC, FITNESS]})) guwahati
      requiredDocuments onlyRcAndFitness longBefore everything `shouldBe` [RC, FITNESS, VEHICLE_PERMIT, SPEED_LIMITER]
      requiredDocuments onlyRcAndFitness longBefore trip `shouldBe` [RC, FITNESS]
    forM_ required $ \kind ->
      it ("needs a photo of " <> show kind) $
        check (others kind) `shouldBe` ["DOCUMENT_MISSING"]
    forM_ (filter (`notElem` [CHALLAN_STATUS, APPLICANT_AADHAAR, DRIVER_AADHAAR]) required) $ \kind ->
      it ("refuses " <> show kind <> " expiring the day before travel") $
        check (fact kind (Just (fromGregorian 2026 12 3)) : others kind) `shouldBe` ["DOCUMENT_EXPIRED"]
    forM_ [CHALLAN_STATUS, APPLICANT_AADHAAR, DRIVER_AADHAAR] $ \kind ->
      it ("takes " <> show kind <> " without a valid-until date") $ do
        check (fact kind Nothing : others kind) `shouldBe` []
        check (fact kind (Just (fromGregorian 2026 12 3)) : others kind) `shouldBe` []
    it "accepts lifetime road tax" $
      check (DocumentFact ROAD_TAX Nothing True : others ROAD_TAX) `shouldBe` []
    it "does not accept lifetime in place of another expiry date" $
      check (DocumentFact INSURANCE Nothing True : others INSURANCE) `shouldBe` ["DOCUMENT_EXPIRED"]
    it "keeps the message of a document finding" $
      mapMaybe (.message) (checkSubmission guwahati longBefore everything (others PUC)) `shouldBe` ["PUC: photo is missing."]

  describe "limits sent to the form" $ do
    let evening = ist (fromGregorian 2026 11 27) 20 30
        limits = picnicLimits guwahati evening (Just winterDay)
        firstDateFrom hour minute = let found = picnicLimits guwahati (ist (fromGregorian 2026 11 27) hour minute) Nothing in found.earliestTravelDate
    it "gives the date seven days after today in IST, at any time of day" $
      map (uncurry firstDateFrom) [(0, 5), (9, 0), (20, 30), (23, 59)] `shouldBe` replicate 4 (fromGregorian 2026 12 4)
    it "gives the earliest departure on that date" $
      limits.earliestDepartureAt `shouldBe` ist (fromGregorian 2026 12 4) 7 0
    it "gives the last date six calendar months after today in IST" $ do
      limits.maxAdvanceMonths `shouldBe` 6
      limits.latestTravelDate `shouldBe` fromGregorian 2027 5 27
      let fromAugust = picnicLimits guwahati (ist (fromGregorian 2026 8 31) 9 0) Nothing
      fromAugust.latestTravelDate `shouldBe` fromGregorian 2027 2 28
    it "gives a return time only once a date is chosen" $ do
      limits.latestReturnTime `shouldBe` Just "18:00"
      let undated = picnicLimits guwahati longBefore Nothing
      undated.latestReturnTime `shouldBe` Nothing
    it "reads every value from the district's rules and settings" $ do
      (limits.leadTimeDays, limits.earliestDepartureTime, limits.returnByTime, limits.returnBySunset) `shouldBe` (7, "07:00", "18:00", False)
      (limits.standardDriveMinutes, limits.maxDriveMinutes, limits.dcApprovalRequired) `shouldBe` (90, 90, False)
      (limits.maxPassengers, limits.crewTakesSeats, limits.blockingChallanCount, limits.requireZeroUnpaidChallans) `shouldBe` (80, True, 3, True)
      limits.excludedVehicleCategories `shouldBe` [GOODS, TRUCK, TRACTOR, TRAILER]
      limits.emergencyContacts `shouldBe` [EmergencyContactInfo "Police" "112", EmergencyContactInfo "Ambulance" "108"]
      length limits.rules `shouldBe` 33
    it "follows changed rules" $ do
      let changed =
            withConditions "LEAD_TIME" (compares "<=" "trip.daysAhead" (int 2)) $
              withConditions "TOO_FAR_AHEAD" (compares ">" "trip.monthsAhead" (int 1)) $
                withRules (<> [dcRoute 60]) $
                  switchedOff "UNPAID_CHALLAN" guwahati
          other = picnicLimits changed evening Nothing
      (other.leadTimeDays, other.maxAdvanceMonths, other.latestTravelDate) `shouldBe` (3, 1, fromGregorian 2026 12 27)
      (other.dcApprovalRequired, other.standardDriveMinutes, other.requireZeroUnpaidChallans, length other.rules) `shouldBe` (True, 60, False, 33)
    it "sends the licence classes as an object keyed by vehicle type, and reads them back" $ do
      let classes = case A.toJSON limits of
            A.Object fields -> KM.lookup "licenceClassesByCategory" fields
            _ -> Nothing
      classes
        `shouldBe` Just
          ( A.object
              [ "CAR" A..= ["LMV", "LMV-NT", "LMV-TR", "TRANS" :: Text],
                "SUV_VAN" A..= ["LMV", "LMV-NT", "LMV-TR", "TRANS" :: Text],
                "TRAVELLER" A..= ["LMV-TR", "TRANS", "MPV", "PSV BUS" :: Text],
                "BUS" A..= ["TRANS", "HPMV", "HMV", "PSV BUS" :: Text]
              ]
          )
      A.decode (A.encode limits) `shouldBe` Just limits

  describe "form checks" $ do
    it "refuses a time that is not HH:MM" $
      codes (checkForm longBefore trip {departureTime = "7:30"}) `shouldBe` ["FORM_INVALID"]
    it "refuses a mobile number that is not 10 digits" $
      codes (checkForm longBefore (withVehicle (\v -> v {ownerMobileNumber = "12345"}))) `shouldBe` ["FORM_INVALID"]
    it "needs at least one passenger" $
      codes (checkForm longBefore trip {passengerNames = []}) `shouldBe` ["FORM_INVALID"]
    it "takes at most 200 names, whatever the district's limit" $ do
      codes (checkForm longBefore trip {passengerNames = people 200}) `shouldBe` []
      codes (checkForm longBefore trip {passengerNames = people 201}) `shouldBe` ["FORM_INVALID"]
    it "compares registration numbers without spaces, punctuation or case" $
      normaliseIdentifier " as-01 ab 1234 " `shouldBe` "AS01AB1234"

  describe "approval" $ do
    it "does not apply the seven days' notice again" $
      codes (checkApproval guwahati (ist (fromGregorian 2026 12 3) 12 0) trip (allDocuments trip)) `shouldBe` []
    it "is refused once departure has passed" $
      codes (checkApproval guwahati (ist winterDay 8 0) trip (allDocuments trip)) `shouldBe` ["DEPARTURE_PASSED"]

  describe "scan result" $ do
    let today = ist winterDay
    it "is green on the day, between departure and planned return" $
      scanAt (today 10 0) APPROVED True `shouldBe` (GREEN, [], False)
    it "is green at the departure and planned return times" $ do
      scanAt (today 8 0) APPROVED True `shouldBe` (GREEN, [], False)
      scanAt (today 15 0) APPROVED True `shouldBe` (GREEN, [], True)
    it "is amber before the planned departure" $
      scanAt (today 7 0) APPROVED True `shouldBe` (AMBER, ["BEFORE_DEPARTURE"], False)
    it "is red before 07:00" $
      scanAt (today 6 59) APPROVED True `shouldBe` (RED, ["SCAN_EARLY_DEPARTURE"], False)
    it "is amber after the planned return" $
      scanAt (today 15 1) APPROVED True `shouldBe` (AMBER, ["AFTER_PLANNED_RETURN"], True)
    it "adds a warning in the last 30 minutes before the deadline" $
      scanAt (today 17 30) APPROVED True `shouldBe` (AMBER, ["AFTER_PLANNED_RETURN", "NEAR_DEADLINE"], True)
    it "is still amber at the deadline" $
      scanAt (today 18 0) APPROVED True `shouldBe` (AMBER, ["AFTER_PLANNED_RETURN", "NEAR_DEADLINE"], True)
    it "is red one minute after the deadline" $
      scanAt (today 18 1) APPROVED True `shouldBe` (RED, ["SCAN_LATE_RETURN"], True)
    it "intensifies checks from 15:00 to 21:00" $
      map (\(h, m) -> let (_, _, intensified) = scanAt (today h m) APPROVED True in intensified) [(14, 59), (15, 0), (21, 0), (21, 1)]
        `shouldBe` [False, True, True, False]
    it "intensifies checks across midnight with two flag rules" $ do
      let overnight =
            withRules
              ( \rules ->
                  filter (\r -> r.code /= "INTENSIFIED_CHECK") rules
                    <> [ rule "INTENSIFIED_EVENING" [SCAN] (compares ">=" "scan.minutes" (int 1260)) FLAG Nothing Nothing 400,
                         rule "INTENSIFIED_NIGHT" [SCAN] (compares "<=" "scan.minutes" (int 180)) FLAG Nothing Nothing 410
                       ]
              )
              guwahati
      map (\(h, m) -> let (_, _, intensified) = scanWith overnight (today h m) APPROVED True in intensified) [(2, 59), (3, 0), (3, 1), (20, 59), (21, 0), (23, 30)]
        `shouldBe` [True, True, False, False, True, True]
    it "is red on another date" $
      scanAt (ist (fromGregorian 2026 12 3) 10 0) APPROVED True `shouldBe` (RED, ["WRONG_DATE"], False)
    forM_ [SUBMITTED, REJECTED, WITHDRAWN] $ \permitStatus ->
      it ("is red when the application is " <> show permitStatus) $
        scanAt (today 10 0) permitStatus True `shouldBe` (RED, ["NOT_APPROVED"], False)
    it "is amber when found by reference number instead of the QR code" $
      scanAt (today 10 0) APPROVED False `shouldBe` (AMBER, ["MANUAL_LOOKUP"], False)
    it "gives the time to be home by on the pass" $
      homeByTime guwahati `shouldBe` "18:00"

  describe "rule engine" $ do
    let facts = scanFacts (ist winterDay 10 0) APPROVED True trip
        verdictFor stage rules = Engine.evaluateRules stage rules facts
    it "gives every catalogue fact a value, so no rule reads a missing one" $
      [entry.name | entry <- catalogue, isNothing (lookupPath entry.name facts)] `shouldBe` []
    it "runs only the enabled rules of the stage" $ do
      let blocking = rule "ALWAYS" [SUBMIT] (compares ">=" "trip.driveMinutes" (int 0)) BLOCK Nothing Nothing 1
      codes (verdictFor SUBMIT [blocking]).blocks `shouldBe` ["ALWAYS"]
      codes (verdictFor REVIEW [blocking]).blocks `shouldBe` []
      codes (verdictFor SUBMIT [blocking {DR.enabled = False}]).blocks `shouldBe` []
    it "sorts findings by priority" $ do
      let first' = rule "FIRST" [SUBMIT] (compares ">=" "trip.driveMinutes" (int 0)) WARN Nothing Nothing 1
          second' = rule "SECOND" [SUBMIT] (compares ">=" "trip.driveMinutes" (int 0)) WARN Nothing Nothing 2
      codes (verdictFor SUBMIT [second', first']).warnings `shouldBe` ["FIRST", "SECOND"]
    it "takes the highest escalation and every document asked for" $ do
      let escalate level = rule ("TO_" <> level) [SUBMIT] (compares ">=" "trip.driveMinutes" (int 0)) ESCALATE (Just level) Nothing 1
          askFor document = rule ("ASK_" <> document) [SUBMIT] (compares ">=" "trip.driveMinutes" (int 0)) REQUIRE_DOCUMENT (Just document) Nothing 2
          verdict = verdictFor SUBMIT [escalate "STANDARD", escalate "DC", askFor "FITNESS", askFor "PUC"]
      (verdict.escalateTo, verdict.extraDocuments) `shouldBe` (Just DC, [FITNESS, PUC])
    it "reports a rule that cannot be evaluated, and does not apply it" $ do
      let broken = rule "BROKEN" [SUBMIT] (operation "in" [var "vehicle.category", int 5]) BLOCK Nothing Nothing 1
          verdict = verdictFor SUBMIT [broken]
      (codes verdict.blocks, length verdict.errors) `shouldBe` ([], 1)
    it "does not fire a rule on a fact that does not exist" $
      codes (verdictFor SUBMIT [rule "TYPO" [SUBMIT] (compares "<" "trip.daysAhaed" (int 7)) BLOCK Nothing Nothing 1]).blocks `shouldBe` []

  describe "checking a rule before it is saved" $ do
    let submitRule conditions = rule "CHECKED" [SUBMIT] conditions BLOCK Nothing Nothing 1
        problems = validate
    it "accepts every Guwahati rule" $
      filter (not . null) (map problems guwahatiRules) `shouldBe` []
    it "refuses a fact that does not exist" $
      problems (submitRule (compares "<" "trip.daysAhaed" (int 7))) `shouldBe` ["CHECKED: There is no fact called trip.daysAhaed."]
    it "refuses a value of the wrong kind" $
      problems (submitRule (compares "<" "trip.daysAhead" (A.String "7"))) `shouldBe` ["CHECKED: The value \"7\" does not fit trip.daysAhead."]
    it "refuses an order comparison on text" $
      problems (submitRule (compares ">" "vehicle.category" (A.String "CAR"))) `shouldBe` ["CHECKED: Only numbers can be compared with >: vehicle.category."]
    it "refuses a choice the fact cannot take" $
      length (problems (submitRule (compares "==" "vehicle.category" (A.String "CARR")))) `shouldBe` 1
    it "refuses comparing facts of different kinds" $
      length (problems (submitRule (operation ">" [var "group.passengers", var "vehicle.category"]))) `shouldBe` 1
    it "refuses operators outside the allowed shapes" $ do
      length (problems (submitRule (operation "or" [compares "<" "trip.daysAhead" (int 7)]))) `shouldBe` 1
      length (problems (submitRule (operation "!" [compares "<" "trip.daysAhead" (int 7)]))) `shouldBe` 1
      length (problems (submitRule (operation "<" [int 7, var "trip.daysAhead"]))) `shouldBe` 1
    it "refuses a checkpoint fact outside a checkpoint rule" $
      length (problems (submitRule (flagged "scan.fromQr" False))) `shouldBe` 1
    it "checks what the outcome needs" $ do
      let base = submitRule (compares ">" "trip.driveMinutes" (int 60))
      length (problems base {DR.outcome = ESCALATE}) `shouldBe` 1
      problems base {DR.outcome = ESCALATE, DR.outcomeValue = Just "DC"} `shouldBe` []
      length (problems base {DR.outcome = REQUIRE_DOCUMENT, DR.outcomeValue = Just "FITNESS", DR.stages = [SCAN]}) `shouldSatisfy` (>= 1)
      length (problems base {DR.outcome = FLAG}) `shouldBe` 1
      length (problems base {DR.stages = []}) `shouldBe` 1
    it "refuses asking for a document the district has no settings for" $ do
      let asking = (submitRule (flagged "vehicle.fitnessRequired" True)) {DR.outcome = REQUIRE_DOCUMENT, DR.outcomeValue = Just "FITNESS"}
      Engine.validateRule catalogue [RC] asking `shouldBe` ["CHECKED: Add settings for FITNESS to the document settings first."]

  describe "settings cached as JSON" $
    it "read back what they write" $
      fmap A.encode (A.decode (A.encode guwahati) :: Maybe PermitSettings) `shouldBe` Just (A.encode guwahati)

  describe "replacing the vehicle or driver in a draft" $ do
    it "keeps every photo when neither changes" $
      documentsInvalidatedBy False False `shouldBe` []
    it "drops only the licence and the driver's Aadhaar for a new driver" $
      documentsInvalidatedBy False True `shouldBe` [DRIVING_LICENCE, DRIVER_AADHAAR]
    it "drops every vehicle photo, and keeps the driver's photos, for a new vehicle" $ do
      let dropped = documentsInvalidatedBy True False
      map (`elem` dropped) [DRIVING_LICENCE, DRIVER_AADHAAR, APPLICANT_AADHAAR] `shouldBe` [False, False, False]
      length dropped `shouldBe` 8
    it "keeps only the applicant's Aadhaar when both change" $ do
      let dropped = documentsInvalidatedBy True True
      dropped `shouldNotContain` [APPLICANT_AADHAAR]
      length dropped `shouldBe` 10

  describe "field rules shared with the portal" $ do
    let registrationMessage = "Enter the registration number as on the RC, like AS01BC1234."
        withRegistration number = withVehicle (\v -> v {registrationNo = number})
        withLicence number = withDriver goodDriver {licenceNo = number}
        licenceMessage = "Enter the licence number as on the licence, like AS0120150012345."
        yearMessage = "Check the year in the licence number."
        nameMessage label = label <> ": Enter a name using letters only, like Ananya Das."
        mobileMessage label = label <> ": Enter a 10-digit mobile number starting with 6, 7, 8 or 9."
        withChallans onRecord unpaid amount = trip {challans = PicnicChallans onRecord unpaid amount}
    it "accepts state and BH series registration numbers" $
      map (formMessages . withRegistration) ["AS01BC1234", "AS1A1234", "22BH1234AB", "AS 01 BC 1234", "as-01-bc-1234", "AS12345"] `shouldBe` replicate 6 []
    it "saves a registration number with spaces as the normalised value" $
      normaliseIdentifier "AS 01 BC 1234" `shouldBe` "AS01BC1234"
    it "refuses registration numbers in neither series" $
      map (formMessages . withRegistration) ["ASBC1234", "AS01BC123", "AS01BCDE1234", "22BH1234", "22BH12345ABC", "A01BC1234"] `shouldBe` replicate 6 [registrationMessage]
    it "still asks for a missing registration number" $
      formMessages (withRegistration " - ") `shouldBe` ["Vehicle registration number is required."]
    it "accepts licence numbers in the modern and older forms" $
      map (formMessages . withLicence) ["AS0120150012345", "AS01 20150012345", "as-01-2015-0012345", "AS01R2015001234", "WB1234567890"] `shouldBe` replicate 5 []
    it "refuses licence numbers of the wrong shape" $
      map (formMessages . withLicence) ["0120150012345", "AS0120", "AS012015001234567890X"] `shouldBe` replicate 3 [licenceMessage]
    it "checks the year of a modern licence number against today in IST" $ do
      map (formMessages . withLicence) ["AS0118900012345", "AS0119490012345", "AS0120270012345", "AS0120280012345"] `shouldBe` replicate 4 [yearMessage]
      map (formMessages . withLicence) ["AS0119500012345", "AS0120260012345"] `shouldBe` [[], []]
      formMessagesAt (ist (fromGregorian 2027 1 1) 0 30) (withLicence "AS0120270012345" & \d -> d {travelDate = fromGregorian 2027 6 1}) `shouldBe` []
    it "reads curly apostrophes as straight ones, as iPhones type them" $ do
      cleanText "D\x2019Souza" `shouldBe` "D'Souza"
      formMessages trip {leaderName = "Anil D\x2019Souza", passengerNames = ["Anil D'Souza", "Second"]} `shouldBe` []
    it "accepts owner names with digits in any script, like the portal" $
      formMessages (withVehicle (\v -> v {ownerName = "Das Travels \x09E8"})) `shouldBe` []
    it "refuses identifiers padded far past the input limit" $
      formMessages (withRegistration ("AS01BC1234" <> T.replicate 40 "-")) `shouldBe` ["Vehicle registration number is too long."]
    it "stores cleaned text, so the length limits hold for what is saved" $ do
      let cleaned = normaliseDetails trip {leaderName = "  Ananya \x200B  Das ", passengerNames = [" Ananya   Das", "Bina\x200B Roy "], handymanName = Just "   "}
      (cleaned.leaderName, cleaned.passengerNames, cleaned.handymanName) `shouldBe` ("Ananya Das", ["Ananya Das", "Bina Roy"], Nothing)
    it "refuses at submission a document dated more than 30 years after the trip" $
      codes (checkSubmission guwahati longBefore trip (DocumentFact RC (Just (fromGregorian 2057 1 1)) False : filter ((/= RC) . (.documentType)) (allDocuments trip)))
        `shouldBe` ["DOCUMENT_EXPIRED"]
    it "accepts names in any script, with spaces, dots, apostrophes and hyphens" $
      map (\person -> formMessages trip {leaderName = person, passengerNames = [person, "Second"]}) ["অনন্যা দাস", "ৰাজীৱ বৰুৱা", "Ananya Das", "D'Souza", "Mary-Ann", "A. K. Das", "  Ananya   Das  ", "Ananya\x200B Das"]
        `shouldBe` replicate 8 []
    it "refuses names with digits or no letters" $
      map (\person -> formMessages (withDriver goodDriver {name = person})) ["Ananya 2", "R2D2", "--", "A"] `shouldBe` replicate 4 [nameMessage "Driver name"]
    it "refuses a name over 80 characters" $
      formMessages trip {handymanName = Just (T.replicate 81 "a")} `shouldBe` ["Handyman name: Name must be 80 characters or fewer."]
    it "treats a name of only spaces and zero-width characters as missing" $
      formMessages (withDriver goodDriver {name = " \x200B\x200D "}) `shouldBe` ["Driver name is required."]
    it "checks text trimmed, with single spaces and without control or zero-width characters" $
      cleanText " Ananya\t\x200B  Das\x2028\x0007 " `shouldBe` "Ananya Das"
    it "names the passenger whose name is wrong" $
      formMessages trip {passengerNames = ["Leader", "Second", "Third 3"]} `shouldBe` [nameMessage "Passenger 3 name"]
    it "accepts firm names for the vehicle owner" $
      map (\owner -> formMessages (withVehicle (\v -> v {ownerName = owner}))) ["Purbanchal Bus Service Pvt. Ltd.", "M/s Das & Sons (Guwahati), No. 2", "দাস ট্ৰেভেলছ"] `shouldBe` replicate 3 []
    it "refuses owner names with other characters or no letters" $
      map (\owner -> formMessages (withVehicle (\v -> v {ownerName = owner}))) ["1234", "Das @ Home", "A"] `shouldBe` replicate 3 ["Enter the owner's name as on the RC."]
    it "needs mobile numbers of 10 digits starting with 6 to 9" $ do
      map (\number -> formMessages (withVehicle (\v -> v {ownerMobileNumber = number}))) ["6000000000", "7000000000", "8000000000", "9876543210"] `shouldBe` replicate 4 []
      map (\number -> formMessages (withVehicle (\v -> v {ownerMobileNumber = number}))) ["5123456789", "0987654321", "98765 43210", "+919876543210", "987654321"]
        `shouldBe` replicate 5 [mobileMessage "Vehicle owner mobile"]
      formMessages (withDriver goodDriver {mobileNumber = "5123456789"}) `shouldBe` [mobileMessage "Driver mobile"]
    it "checks sign-in mobile numbers the same way" $
      map isMobileNumber ["9876543210", "6000000000", "5123456789", "98765432101", "98765-4321"] `shouldBe` [True, True, False, False, False]
    it "accepts only 4-digit OTP codes" $
      map isOtpCode ["1234", "0000", "123", "12345", "12a4", " 1234", "\x0661\x0662\x0663\x0664"] `shouldBe` [True, True, False, False, False, False, False]
    it "accepts a listed licence class, or another written with letters, digits, spaces and - ( ) /" $
      map (\cls -> formMessages (withDriver goodDriver {licenceClass = cls})) ["LMV", "PSV BUS", "Transport (HMV)", "LMV-NT/TR"] `shouldBe` replicate 4 []
    it "refuses another licence class with other characters or the wrong length" $
      map (\cls -> formMessages (withDriver goodDriver {licenceClass = cls})) ["X", "LMV#1", T.replicate 41 "A"] `shouldBe` replicate 3 ["Type the licence class as written on the licence."]
    it "needs a seating capacity from 1 to 100" $ do
      map (\seats -> formMessages (withVehicle (\v -> v {seatingCapacity = seats}))) [0, 101] `shouldBe` replicate 2 ["Enter the registered seating capacity, from 1 to 100."]
      map (\seats -> formMessages (withVehicle (\v -> v {seatingCapacity = seats}))) [1, 100] `shouldBe` [[], []]
    it "needs challan counts from 0 to 999, with unpaid no more than on record" $ do
      formMessages (withChallans 999 0 0) `shouldBe` []
      formMessages (withChallans 1000 0 0) `shouldBe` ["Challans on record: Enter a number from 0 to 999."]
      formMessages (withChallans (-1) 0 0) `shouldBe` ["Challans on record: Enter a number from 0 to 999."]
      formMessages (withChallans 2 3 500) `shouldBe` ["Unpaid challans cannot be more than challans on record."]
    it "needs an unpaid amount in whole rupees that agrees with the unpaid challans" $ do
      formMessages (withChallans 1 1 1000000) `shouldBe` []
      formMessages (withChallans 1 1 1000001) `shouldBe` ["Enter the amount in whole rupees, with no commas."]
      formMessages (withChallans 0 0 (-5)) `shouldBe` ["Enter the amount in whole rupees, with no commas."]
      formMessages (withChallans 0 0 500) `shouldBe` ["The unpaid amount must be 0 when there are no unpaid challans."]
      formMessages (withChallans 1 1 0) `shouldBe` ["Enter the total amount of the unpaid challans."]
    it "accepts a travel date up to six calendar months after today in IST" $ do
      formMessages trip {travelDate = fromGregorian 2027 5 14} `shouldBe` []
      formMessagesAt (ist (fromGregorian 2026 11 14) 0 30) trip {travelDate = fromGregorian 2027 5 14} `shouldBe` []
      formMessagesAt (ist (fromGregorian 2026 8 31) 9 0) trip {travelDate = fromGregorian 2027 2 28} `shouldBe` []
    it "leaves the six-month window to the rules, so a draft can be saved" $ do
      let farOff = trip {travelDate = fromGregorian 2027 5 15}
      formMessages farOff `shouldBe` []
      submissionCodes farOff `shouldBe` ["TOO_FAR_AHEAD"]
      codes (checkSubmission guwahati (ist (fromGregorian 2026 8 31) 9 0) trip {travelDate = fromGregorian 2027 3 1} (allDocuments trip)) `shouldContain` ["TOO_FAR_AHEAD"]
    it "follows the district's window" $ do
      let oneMonth = withConditions "TOO_FAR_AHEAD" (compares ">" "trip.monthsAhead" (int 1)) guwahati
      submissionCodesWith oneMonth trip {travelDate = fromGregorian 2026 12 15} `shouldBe` ["TOO_FAR_AHEAD"]
      submissionCodesWith oneMonth trip {travelDate = fromGregorian 2026 12 14} `shouldBe` []
    it "needs 24-hour times" $
      map (\time -> formMessages trip {departureTime = time}) ["24:00", "07:60", "7:30"] `shouldBe` replicate 3 ["Departure time: Enter a time like 07:30, on the 24-hour clock."]
    it "needs the return later than the departure" $ do
      formMessages trip {departureTime = "10:00", returnTime = "09:00"} `shouldBe` ["The return time must be later than the departure time."]
      formMessages trip {departureTime = "10:00", returnTime = "10:00"} `shouldBe` ["The return time must be later than the departure time."]
      submissionCodes trip {departureTime = "10:00", returnTime = "09:00"} `shouldBe` ["FORM_INVALID", "RETURN_TOO_SOON"]
    it "needs place names of 3 to 200 characters with a letter" $ do
      map (\place -> formMessages trip {startPoint = place}) ["Ganeshguri, Guwahati", "Boko", "গুৱাহাটী"] `shouldBe` replicate 3 []
      map (\place -> formMessages trip {startPoint = place}) ["Ab", "123", T.replicate 201 "a"] `shouldBe` replicate 3 ["Starting point: Enter the place name, like Ganeshguri, Guwahati."]
      formMessages trip {spot = "12"} `shouldBe` ["Picnic spot: Enter the place name, like Ganeshguri, Guwahati."]
    it "needs a district name of letters, spaces, dots and hyphens" $ do
      map (\district -> formMessages trip {destinationDistrict = district}) ["Kamrup Metropolitan", "South Salmara-Mankachar", "কামৰূপ"] `shouldBe` replicate 3 []
      map (\district -> formMessages trip {destinationDistrict = district}) ["Kamrup 1", "Ka", "Kamrup (M)"] `shouldBe` replicate 3 ["Enter the district name, like Kamrup Metropolitan."]
    it "needs routes of 5 to 600 characters with a letter" $ do
      formMessages trip {routeOut = "NH 17"} `shouldBe` []
      formMessages trip {routeOut = "Boko"} `shouldBe` ["Route to the spot: Describe the route, like Guwahati - Boko - Chandubi."]
      formMessages trip {routeBack = "12345"} `shouldBe` ["Return route: Describe the route, like Guwahati - Boko - Chandubi."]
    it "needs the group leader among the passengers, ignoring case and spacing" $ do
      formMessages trip {leaderName = "Ananya Das"} `shouldBe` ["List the group leader, Ananya Das, as a passenger, or change the leader's name."]
      formMessages trip {leaderName = " ANANYA  DAS", passengerNames = ["ananya das", "Second"]} `shouldBe` []
    it "takes document dates up to 30 years after the travel date" $ do
      latestValidUntil winterDay `shouldBe` fromGregorian 2056 12 4
      latestValidUntil (fromGregorian 2028 2 29) `shouldBe` fromGregorian 2058 2 28

  describe "stored picnic details" $ do
    it "reads details saved before map locations existed" $ do
      let stored = case A.toJSON trip of
            A.Object fields -> A.Object (KM.delete "startLocation" (KM.delete "spotLocation" fields))
            other -> other
      A.fromJSON stored `shouldBe` A.Success trip
    it "keeps map locations" $ do
      let placed = trip {startLocation = Just PicnicPlace {lat = 26.18, lon = 91.75}, spotLocation = Just PicnicPlace {lat = 26.2, lon = 91.8}}
      A.decode (A.encode placed) `shouldBe` Just placed
