-- | Tests of the picnic rules, the rule engine and the form checks. They are pure and need no services.
module Main (main) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time (Day, TimeOfDay (..), UTCTime (..), addUTCTime, fromGregorian, timeOfDayToTime)
import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Lib.Permit.Config (DocumentFact (..), PermitSettings (..), latestValidUntil)
import Lib.Permit.Domain.Types.PermitApplication (ApprovalLevel (..), PermitStatus (..))
import Lib.Permit.Domain.Types.PermitApplicationDocument (PermitDocumentType (..))
import Lib.Permit.Domain.Types.PermitApplicationEvent (PermitActorType (APPLICANT), PermitApplicationEvent (PermitApplicationEvent))
import qualified Lib.Permit.Domain.Types.PermitApplicationEvent as DE
import Lib.Permit.Domain.Types.PermitConfig (PermitConfig (..))
import Lib.Permit.Domain.Types.PermitDocumentConfig (PermitDocumentConfig (..))
import qualified Lib.Permit.Domain.Types.PermitDocumentConfig as DDC
import Lib.Permit.Domain.Types.PermitRule (PermitRule (..))
import qualified Lib.Permit.Domain.Types.PermitRule as DR
import qualified Lib.Permit.History as History
import Lib.Permit.Picnic.Facts (scanFacts)
import Lib.Permit.Picnic.Rules
import Lib.Permit.Picnic.Types
import Lib.Permit.Review (checkpointRejectionRefusal, decisionRefusal)
import qualified Lib.Permit.Rules as Engine
import Lib.Permit.Types (EmergencyContact (EmergencyContact), PermitRuleOutcome (..), PermitRuleStage (..), PermitType (..), RuleFinding, ScanResult (..), documentFileType, isMobileNumber, isOtpCode)
import qualified Lib.Permit.Types as Fields
import Test.Hspec

-- A winter date and a summer date.
winterDay, summerDay :: Day
winterDay = fromGregorian 2026 12 4
summerDay = fromGregorian 2027 6 21

ist :: Day -> Int -> Int -> UTCTime
ist day hour minute = addUTCTime (negate 19800) (UTCTime day (timeOfDayToTime (TimeOfDay hour minute 0)))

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
      rule "TOO_LONG_TRIP" [SUBMIT] (compares ">" "trip.days" (int 3)) BLOCK Nothing Nothing,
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
      rule "LONG_DRIVE" [SUBMIT] (compares ">" "trip.driveMinutes" (int 90)) BLOCK Nothing (Just "§2"),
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
    <> [dcRoute 60]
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
    { leaderFirstName = "Leader",
      leaderLastName = Just "Das",
      travelDate = winterDay,
      endDate = Just winterDay,
      departureTime = "08:00",
      returnTime = "15:00",
      startPoint = "Start",
      destinationDistrict = "Kamrup",
      spot = "Spot",
      routeOut = Just "Guwahati - Boko - Chandubi",
      routeBack = Just "Chandubi - Boko - Guwahati",
      driveMinutes = 40,
      vehicle =
        PicnicVehicle
          { registrationNo = "AS01AB1234",
            category = SUV_VAN,
            usage = PRIVATE_USE,
            seatingCapacity = 7,
            ownerFirstName = "Owner",
            ownerLastName = Just "Bora",
            ownerMobileNumber = "9000000001",
            fitnessRequired = False,
            permitRequired = False,
            speedLimiterRequired = False
          },
      challans = PicnicChallans {onRecord = 0, unpaid = 0, unpaidAmount = Nothing},
      driver = goodDriver,
      handyman = Nothing,
      passengers = map person ["Leader", "Second", "Third"],
      emergencyContact = Just PicnicEmergencyContact {name = "Mitali Das", mobileNumber = "9800000009"},
      startLocation = Nothing,
      spotLocation = Nothing
    }

person :: Text -> PicnicPerson
person given = personNamed given (Just "Das")

personNamed :: Text -> Maybe Text -> PicnicPerson
personNamed given family = PicnicPerson {firstName = given, lastName = family, age = Just 30, gender = Just FEMALE}

goodDriver :: PicnicDriver
goodDriver = driverNamed "Driver" (Just "Bora")

driverNamed :: Text -> Maybe Text -> PicnicDriver
driverNamed given family =
  PicnicDriver
    { firstName = given,
      lastName = family,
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
allDocumentsWith settings details = map (\kind -> fact kind (Just (lastDay details))) (requiredDocuments settings longBefore details)

allDocuments :: PicnicDetails -> [DocumentFact]
allDocuments = allDocumentsWith guwahati

codes :: [RuleFinding] -> [Text]
codes = map (.code)

submissionCodesWith :: PermitSettings -> PicnicDetails -> [Text]
submissionCodesWith settings details = codes (checkNew settings longBefore details (allDocumentsWith settings details))

submissionCodes :: PicnicDetails -> [Text]
submissionCodes = submissionCodesWith guwahati

withVehicle :: (PicnicVehicle -> PicnicVehicle) -> PicnicDetails
withVehicle change = trip {vehicle = change trip.vehicle}

withDriver :: PicnicDriver -> PicnicDetails
withDriver changed = trip {driver = changed}

people :: Int -> [PicnicPerson]
people count = take count (person "Leader" : map (personNamed "Person" . Just . spelled) [1 ..])
  where
    spelled :: Int -> Text
    spelled n = (if n >= 26 then spelled (n `div` 26) else "") <> T.singleton (toEnum (fromEnum 'a' + n `mod` 26))

formMessagesAt :: UTCTime -> PicnicDetails -> [Text]
formMessagesAt instant details = mapMaybe (.message) (checkForm instant details)

formMessages :: PicnicDetails -> [Text]
formMessages = formMessagesAt longBefore

scanWithTrip :: PicnicDetails -> UTCTime -> ScanResult
scanWithTrip details now = (\(colour, _, _) -> colour) (evaluateScan guwahati now APPROVED details True)

scanWith :: PermitSettings -> UTCTime -> PermitStatus -> Bool -> (ScanResult, [Text], Bool)
scanWith settings instant permitStatus fromQr =
  let (colour, reasons, intensified) = evaluateScan settings instant permitStatus trip fromQr
   in (colour, codes reasons, intensified)

scanAt :: UTCTime -> PermitStatus -> Bool -> (ScanResult, [Text], Bool)
scanAt = scanWith guwahati

classesByCategory :: PermitSettings -> Map.Map PicnicVehicleCategory [Text]
classesByCategory settings = let limits = picnicLimits settings longBefore Nothing in limits.licenceClassesByCategory

-- | A first submission, where notice is counted from now.
checkNew :: PermitSettings -> UTCTime -> PicnicDetails -> [DocumentFact] -> [RuleFinding]
checkNew settings now = checkSubmission settings now now

-- | A history with one event an hour, starting at noon on the day before the seven days' notice begins.
historyOf :: [Text] -> [PermitApplicationEvent]
historyOf actions =
  [ PermitApplicationEvent
      { DE.action = action,
        DE.actorId = "actor",
        DE.actorName = Nothing,
        DE.actorType = APPLICANT,
        DE.applicationId = Id "application",
        DE.createdAt = historyTime index,
        DE.id = Id "event",
        DE.reason = Just (action <> " reason"),
        DE.updatedAt = historyTime index
      }
    | (index, action) <- zip [0 ..] actions
  ]

historyTime :: Int -> UTCTime
historyTime index = addUTCTime (fromIntegral (index * 3600)) (ist (fromGregorian 2026 11 27) 12 0)

main :: IO ()
main = hspec $ do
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
      let summer = trip {travelDate = summerDay, endDate = Just (summerDay)}
          summerCodes details = codes (checkNew guwahati (ist (fromGregorian 2027 6 1) 9 0) details (allDocuments details))
      summerCodes summer {returnTime = "18:00"} `shouldBe` []
      summerCodes summer {returnTime = "18:01"} `shouldBe` ["LATE_RETURN"]
    it "refuses a return that leaves no time to drive both ways" $ do
      submissionCodes trip {returnTime = "09:19"} `shouldBe` ["RETURN_TOO_SOON"]
      submissionCodes trip {returnTime = "09:20"} `shouldBe` []
    it "follows the district's hours" $
      submissionCodesWith (withConditions "LATE_RETURN" (compares ">" "trip.returnMinutes" (int 1020)) guwahati) trip {returnTime = "17:01"} `shouldBe` ["LATE_RETURN"]

  describe "seven days' notice (SOP 3.1), counted in dates" $ do
    let early = trip {departureTime = "07:00"}
        submittedAt day hour minute = codes (checkNew guwahati (ist day hour minute) early (allDocuments early))
    it "allows a 07:00 departure exactly seven days ahead, late in the day" $
      submittedAt (fromGregorian 2026 11 27) 23 59 `shouldBe` []
    it "refuses six days ahead" $
      submittedAt (fromGregorian 2026 11 28) 9 0 `shouldBe` ["LEAD_TIME"]
    it "counts today in IST" $
      submittedAt (fromGregorian 2026 11 28) 0 1 `shouldBe` ["LEAD_TIME"]
    it "follows the district's notice" $
      codes (checkNew (withConditions "LEAD_TIME" (compares "<" "trip.daysAhead" (int 3)) guwahati) (ist (fromGregorian 2026 12 1) 12 0) trip (allDocuments trip)) `shouldBe` []
    it "reports the rule with its outcome, clause and conditions, and no message" $
      case checkNew guwahati (ist (fromGregorian 2026 11 28) 9 0) early (allDocuments early) of
        [found] -> (found.code, found.outcome, found.clause, found.conditions, found.message) `shouldBe` ("LEAD_TIME", BLOCK, Just "§3.1", Just (compares "<" "trip.daysAhead" (int 7)), Nothing)
        other -> expectationFailure (show other)

  describe "driving time (SOP 2 and 3.7)" $ do
    let levelFor settings drive = approvalLevelFor settings longBefore trip {driveMinutes = drive}
    it "needs the DC as well for drives over 60 minutes" $
      map (levelFor guwahati) [40, 60, 61, 90] `shouldBe` [STANDARD, STANDARD, DC, DC]
    it "follows the district's DC limit" $
      map (levelFor (withConditions "DC_ROUTE" (compares ">" "trip.driveMinutes" (int 45)) guwahati)) [45, 46] `shouldBe` [STANDARD, DC]
    it "needs only the DTO when the district switches the DC rule off" $
      map (levelFor (switchedOff "DC_ROUTE" guwahati)) [61, 90] `shouldBe` [STANDARD, STANDARD]
    it "refuses drives over 90 minutes" $
      map (\m -> submissionCodes trip {driveMinutes = m, returnTime = "17:00"}) [61, 90, 91] `shouldBe` [[], [], ["LONG_DRIVE"]]

  describe "emergency contact" $ do
    let contact name mobile = trip {emergencyContact = Just PicnicEmergencyContact {name, mobileNumber = mobile}}
    it "is required" $
      formMessages trip {emergencyContact = Nothing} `shouldBe` ["Emergency contact is required."]
    it "needs a name and a mobile number" $
      formMessages (contact "  " "12345")
        `shouldBe` ["Emergency contact name is required.", "Emergency contact mobile: Enter a 10-digit mobile number starting with 6, 7, 8 or 9."]
    it "cannot be the driver" $
      formMessages (contact "Mitali Das" goodDriver.mobileNumber)
        `shouldBe` ["Emergency contact: Choose someone who is not travelling. The driver's number cannot be used."]
    it "trims what was typed" $
      (normaliseDetails (contact "  Mitali   Das " " 9800000009 ")).emergencyContact
        `shouldBe` Just PicnicEmergencyContact {name = "Mitali Das", mobileNumber = "9800000009"}

  describe "who decides" $ do
    it "lets the DTO decide every submitted trip, and the DC only after the DTO approved" $ do
      map (\l -> isNothing (decisionRefusal STANDARD l SUBMITTED)) [STANDARD, DC] `shouldBe` [True, True]
      isNothing (decisionRefusal DC DC AWAITING_DC) `shouldBe` True
    it "refuses the DC before the DTO, and on trips that need only the DTO" $ do
      decisionRefusal DC DC SUBMITTED `shouldBe` Just "The District Transport Officer decides this trip first."
      map (decisionRefusal DC STANDARD) [SUBMITTED, APPROVED] `shouldBe` replicate 2 (Just "This trip does not need the District Commissioner's decision.")
    it "refuses the DTO once the trip waits for the DC" $
      decisionRefusal STANDARD DC AWAITING_DC `shouldBe` Just "This trip is already approved and is waiting for the District Commissioner's decision."
    it "refuses decided, withdrawn and draft applications" $
      [isJust (decisionRefusal level DC status) | level <- [STANDARD, DC], status <- [DRAFT, APPROVED, REJECTED, CHECKPOINT_REJECTED, WITHDRAWN]] `shouldBe` replicate 10 True

  describe "rejection at a checkpoint" $ do
    it "cancels only an approved pass" $ do
      checkpointRejectionRefusal APPROVED `shouldBe` Nothing
      checkpointRejectionRefusal CHECKPOINT_REJECTED `shouldBe` Just "This pass was already rejected at a checkpoint."
      map (isJust . checkpointRejectionRefusal) [DRAFT, SUBMITTED, AWAITING_DC, REJECTED, WITHDRAWN] `shouldBe` replicate 5 True

  describe "seating (SOP 2)" $ do
    it "allows passengers plus driver to fill the seats" $
      submissionCodes trip {passengers = people 6} `shouldBe` []
    it "refuses one person over" $
      submissionCodes trip {passengers = people 7} `shouldBe` ["OVER_CAPACITY"]
    it "counts the handyman" $
      submissionCodes trip {passengers = people 6, handyman = Just (person "Helper")} `shouldBe` ["OVER_CAPACITY"]
    it "leaves the crew out where the district's rule counts passengers only" $
      submissionCodesWith (withConditions "OVER_CAPACITY" (operation ">" [var "group.passengers", var "vehicle.seatingCapacity"]) guwahati) trip {passengers = people 7} `shouldBe` []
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
      submissionCodes trip {challans = PicnicChallans 1 1 (Just 500)} `shouldBe` ["UNPAID_CHALLAN"]
    it "allows two paid challans on record" $
      submissionCodes trip {challans = PicnicChallans 2 0 (Just 0)} `shouldBe` []
    it "refuses three on record even when all are paid" $
      submissionCodes trip {challans = PicnicChallans 3 0 (Just 0)} `shouldBe` ["CHALLAN_COUNT"]
    it "allows an unpaid challan where the district has switched that rule off" $
      submissionCodesWith (switchedOff "UNPAID_CHALLAN" guwahati) trip {challans = PicnicChallans 1 1 (Just 500)} `shouldBe` []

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
          codes (checkNew settings longBefore (withVehicle (\v -> v {category = kind})) {driver = goodDriver {licenceClass = cls, licenceClassCovers = covers}} (allDocuments trip))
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

  describe "time to departure" $
    it "counts a departure seconds away as still ahead" $ do
      codes (checkApproval guwahati (addUTCTime 30 (ist winterDay 7 59)) trip (allDocuments trip)) `shouldNotContain` ["DEPARTURE_PASSED"]
      codes (checkApproval guwahati (ist winterDay 8 0) trip (allDocuments trip)) `shouldContain` ["DEPARTURE_PASSED"]
      codes (checkApproval guwahati (addUTCTime 30 (ist winterDay 8 0)) trip (allDocuments trip)) `shouldContain` ["DEPARTURE_PASSED"]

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

  describe "submitting again after a rejection" $ do
    let departure = ist winterDay 8 0
        threeDaysAhead = ist (fromGregorian 2026 12 1) 12 0
        refusal allowed now actions = History.resubmissionRefusal allowed now departure (historyOf actions)
        rejectedOnce = ["DRAFT_CREATED", "SUBMITTED", "REVIEW_OPENED", "REJECTED"]
        rejectedTwice = rejectedOnce <> ["RESUBMITTED", "REJECTED"]
        rejectedThrice = rejectedTwice <> ["RESUBMITTED", "REJECTED"]
        tooMany = Just "This application has been rejected too many times to submit again. Start a new application."
        departed = Just "The departure time has passed, so this application cannot be submitted again."
    it "is off where the district allows none" $
      refusal 0 threeDaysAhead rejectedOnce `shouldBe` Just "A rejected application cannot be changed. Start a new application."
    it "is allowed after each of the first two rejections when two are allowed, and the third is final" $ do
      refusal 2 threeDaysAhead rejectedOnce `shouldBe` Nothing
      refusal 2 threeDaysAhead rejectedTwice `shouldBe` Nothing
      refusal 2 threeDaysAhead rejectedThrice `shouldBe` tooMany
    it "makes the second rejection final when one is allowed" $ do
      refusal 1 threeDaysAhead rejectedOnce `shouldBe` Nothing
      refusal 1 threeDaysAhead rejectedTwice `shouldBe` tooMany
    it "is refused from the departure time on" $ do
      refusal 2 (addUTCTime (-1) departure) rejectedOnce `shouldBe` Nothing
      refusal 2 departure rejectedOnce `shouldBe` departed
    it "counts what is left, and never below nothing" $ do
      map (History.resubmissionsLeft 2 . historyOf) [["SUBMITTED"], rejectedOnce, rejectedTwice, rejectedThrice] `shouldBe` [2, 2, 1, 0]
      History.resubmissionsLeft 0 (historyOf rejectedThrice) `shouldBe` 0
    it "does not count taking a submitted application back" $
      History.resubmissionsLeft 2 (historyOf ["SUBMITTED", "REOPENED_BY_APPLICANT", "SUBMITTED", "REJECTED"]) `shouldBe` 2
    it "keeps every reason in order" $
      map (.reason) (History.rejections (zipWith (\number event -> event {DE.reason = Just number}) ["a", "b", "c", "d", "e", "f"] (historyOf rejectedTwice))) `shouldBe` [Just "d", Just "f"]
    it "counts notice from the submission the date was accepted at, not from a resubmission" $ do
      History.acceptedAt (historyOf rejectedThrice) `shouldBe` Just (historyTime 1)
      History.acceptedAt (historyOf ["SUBMITTED", "REOPENED_BY_APPLICANT", "SUBMITTED", "REJECTED", "RESUBMITTED"]) `shouldBe` Just (historyTime 2)
      History.acceptedAt (historyOf ["DRAFT_CREATED"]) `shouldBe` Nothing
    it "passes the notice rule on the same date, which a new application no longer does" $ do
      let late = ist (fromGregorian 2026 11 30) 12 0
      codes (checkNew guwahati late trip (allDocuments trip)) `shouldBe` ["LEAD_TIME"]
      codes (checkSubmission guwahati (historyTime 1) late trip (allDocuments trip)) `shouldBe` []
    it "lets the date stay or move later, never earlier" $ do
      History.dateRefusal winterDay winterDay `shouldBe` Nothing
      History.dateRefusal winterDay (fromGregorian 2026 12 5) `shouldBe` Nothing
      History.dateRefusal winterDay (fromGregorian 2026 12 3) `shouldBe` Just "After a rejection, the travel date can only stay the same or move later. Choose 2026-12-04 or a later date."
    it "passes the notice rule on a later date" $ do
      let moved = trip {travelDate = fromGregorian 2026 12 5, endDate = Just (fromGregorian 2026 12 5)}
      codes (checkSubmission guwahati (historyTime 1) (ist (fromGregorian 2026 12 2) 12 0) moved (allDocuments moved)) `shouldBe` []
    it "measures how far ahead a later date is from today" $ do
      let distant = trip {travelDate = fromGregorian 2027 5 30, endDate = Just (fromGregorian 2027 5 30)}
      codes (checkSubmission guwahati (historyTime 1) (ist (fromGregorian 2026 11 30) 12 0) distant []) `shouldNotContain` ["TOO_FAR_AHEAD"]
      codes (checkSubmission guwahati (historyTime 1) (ist (fromGregorian 2026 11 30) 12 0) distant {travelDate = fromGregorian 2027 5 31, endDate = Just (fromGregorian 2027 5 31)} []) `shouldContain` ["TOO_FAR_AHEAD"]
    it "still applies every other rule" $
      codes (checkSubmission guwahati (historyTime 1) threeDaysAhead trip {challans = trip.challans {onRecord = 3}} []) `shouldContain` ["CHALLAN_COUNT"]
    it "still needs the documents" $
      codes (checkSubmission guwahati (historyTime 1) threeDaysAhead trip []) `shouldContain` ["DOCUMENT_MISSING"]
    it "still measures time to departure from now" $
      codes (checkSubmission (changeRule "DEPARTURE_PASSED" (\r -> r {DR.stages = [SUBMIT]}) guwahati) (historyTime 1) (addUTCTime 86400 departure) trip (allDocuments trip)) `shouldBe` ["DEPARTURE_PASSED"]
    it "records an edit once for each rejection" $ do
      let edited = rejectedOnce <> ["EDITED_AFTER_REJECTION"]
      map (History.editedSinceRejection . historyOf) [rejectedOnce, edited, edited <> ["DOCUMENT_UPLOADED"], edited <> ["RESUBMITTED", "REJECTED"]]
        `shouldBe` [False, True, True, False]
    it "sees only an opening of the latest submission" $ do
      History.openedSinceSubmission (historyOf rejectedOnce) `shouldBe` True
      History.openedSinceSubmission (historyOf (rejectedOnce <> ["RESUBMITTED"])) `shouldBe` False
      History.openedSinceSubmission (historyOf (rejectedOnce <> ["RESUBMITTED", "REVIEW_OPENED"])) `shouldBe` True

  describe "trips over several days" $ do
    let threeDays = trip {endDate = Just (fromGregorian 2026 12 6)}
        tripDays = [winterDay, fromGregorian 2026 12 5, fromGregorian 2026 12 6]
    it "needs an end date on or after the travel date" $ do
      formMessages trip {endDate = Nothing} `shouldBe` ["End date is required."]
      formMessages trip {endDate = Just (fromGregorian 2026 12 3)} `shouldBe` ["The end date cannot be before the travel date."]
      formMessages threeDays `shouldBe` []
    it "needs the return later than the departure, because both times apply on every day" $
      formMessages threeDays {departureTime = "10:00", returnTime = "09:00"} `shouldBe` ["The return time must be later than the departure time."]
    it "allows three days and refuses four, by the district's rule" $ do
      submissionCodes threeDays `shouldBe` []
      submissionCodes trip {endDate = Just (fromGregorian 2026 12 7)} `shouldBe` ["TOO_LONG_TRIP"]
      submissionCodesWith (switchedOff "TOO_LONG_TRIP" guwahati) trip {endDate = Just (fromGregorian 2026 12 7)} `shouldBe` []
    it "tells the form the longest trip" $ do
      (picnicLimits guwahati longBefore Nothing).maxTripDays `shouldBe` Just 3
      (picnicLimits (switchedOff "TOO_LONG_TRIP" guwahati) longBefore Nothing).maxTripDays `shouldBe` Nothing
    it "needs time for the drive both ways within each day" $
      submissionCodes threeDays {departureTime = "08:00", returnTime = "09:00"} `shouldBe` ["RETURN_TOO_SOON"]
    it "ends the trip at the return time on the last day" $
      returnInstant threeDays `shouldBe` Just (ist (fromGregorian 2026 12 6) 15 0)
    it "needs documents valid until the last day" $
      codes (checkNew guwahati longBefore threeDays (fact INSURANCE (Just (fromGregorian 2026 12 5)) : filter ((/= INSURANCE) . (.documentType)) (allDocuments threeDays)))
        `shouldBe` ["DOCUMENT_EXPIRED"]
    it "accepts the pass on every day of the trip and no other" $
      map (\day -> scanWithTrip threeDays (ist day 10 0)) [fromGregorian 2026 12 3, winterDay, fromGregorian 2026 12 5, fromGregorian 2026 12 6, fromGregorian 2026 12 7]
        `shouldBe` [RED, GREEN, GREEN, GREEN, RED]
    it "applies the departure and return times on every day of the trip" $ do
      let reasonsOn day hour = (\(_, reasons, _) -> map (.code) reasons) (evaluateScan guwahati (ist day hour 0) APPROVED threeDays True)
      map (\day -> reasonsOn day 7) tripDays `shouldBe` replicate 3 ["BEFORE_DEPARTURE"]
      map (\day -> reasonsOn day 10) tripDays `shouldBe` replicate 3 []
      map (\day -> reasonsOn day 16) tripDays `shouldBe` replicate 3 ["AFTER_PLANNED_RETURN"]
      map (\day -> reasonsOn day 19) tripDays `shouldBe` replicate 3 ["SCAN_LATE_RETURN"]

  describe "uploaded file types" $ do
    let bytesOf = BS.pack . map (fromIntegral . fromEnum)
    it "accepts JPG and PNG photos, and PDFs, by their first bytes" $
      map documentFileType [BS.pack [0xFF, 0xD8, 0xFF, 0xE0], BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A], bytesOf "%PDF-1.7\n%..."]
        `shouldBe` [Just ("image/jpeg", "jpg"), Just ("image/png", "png"), Just ("application/pdf", "pdf")]
    it "refuses anything else, whatever it is called" $
      map documentFileType [bytesOf "%PD", bytesOf "%PDF", bytesOf "hello.pdf", bytesOf "GIF89a", BS.empty, bytesOf "<html>%PDF-1.7"]
        `shouldBe` replicate 6 Nothing

  describe "documents (SOP 3.2)" $ do
    let everything = withVehicle (\v -> v {fitnessRequired = True, permitRequired = True, speedLimiterRequired = True})
        others kind = filter (\f -> f.documentType /= kind) (allDocuments everything)
        check facts = codes (checkNew guwahati longBefore everything facts)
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
      mapMaybe (.message) (checkNew guwahati longBefore everything (others PUC)) `shouldBe` ["PUC: photo is missing."]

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
      (limits.leadTimeDays, limits.earliestDepartureTime, limits.returnByTime) `shouldBe` (7, "07:00", "18:00")
      (limits.standardDriveMinutes, limits.maxDriveMinutes) `shouldBe` (60, 90)
      (limits.maxPassengers, limits.crewTakesSeats, limits.blockingChallanCount, limits.requireZeroUnpaidChallans) `shouldBe` (80, True, 3, True)
      limits.excludedVehicleCategories `shouldBe` [GOODS, TRUCK, TRACTOR, TRAILER]
      limits.emergencyContacts `shouldBe` [EmergencyContactInfo "Police" "112", EmergencyContactInfo "Ambulance" "108"]
    it "follows changed rules" $ do
      let changed =
            withConditions "LEAD_TIME" (compares "<=" "trip.daysAhead" (int 2)) $
              withConditions "TOO_FAR_AHEAD" (compares ">" "trip.monthsAhead" (int 1)) $
                switchedOff "DC_ROUTE" $
                  switchedOff "UNPAID_CHALLAN" guwahati
          other = picnicLimits changed evening Nothing
      (other.leadTimeDays, other.maxAdvanceMonths, other.latestTravelDate) `shouldBe` (3, 1, fromGregorian 2026 12 27)
      (other.standardDriveMinutes, other.requireZeroUnpaidChallans) `shouldBe` (90, False)
    it "reads the longest drive from a rule that only warns, where the district has no refusal" $
      (picnicLimits (changeRule "LONG_DRIVE" (\r -> r {DR.outcome = WARN}) guwahati) evening Nothing).maxDriveMinutes `shouldBe` 90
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
      codes (checkForm longBefore trip {passengers = []}) `shouldBe` ["FORM_INVALID"]
    it "takes at most 200 names, whatever the district's limit" $ do
      codes (checkForm longBefore trip {passengers = people 200}) `shouldBe` []
      codes (checkForm longBefore trip {passengers = people 201}) `shouldBe` ["FORM_INVALID"]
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
    it "does not apply a rule that cannot be evaluated" $
      codes (verdictFor SUBMIT [rule "BROKEN" [SUBMIT] (operation "in" [var "vehicle.category", int 5]) BLOCK Nothing Nothing 1]).blocks `shouldBe` []
    it "does not fire a rule on a fact that does not exist" $
      codes (verdictFor SUBMIT [rule "TYPO" [SUBMIT] (compares "<" "trip.daysAhaed" (int 7)) BLOCK Nothing Nothing 1]).blocks `shouldBe` []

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
        firstNameMessage label = label <> ": Enter the first name using letters only, like Ananya."
        lastNameMessage label = label <> ": Enter the last name using letters only, like Das."
        ageMessage label = label <> ": Enter the age in whole years, from 0 to 120."
        genderMessage label = label <> ": Choose the gender."
        withSecond other = trip {passengers = [person "Leader", other]}
        mobileMessage label = label <> ": Enter a 10-digit mobile number starting with 6, 7, 8 or 9."
        withChallans onRecord unpaid amount = trip {challans = PicnicChallans onRecord unpaid (Just amount)}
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
      formMessagesAt (ist (fromGregorian 2027 1 1) 0 30) (withLicence "AS0120270012345" & \d -> d {travelDate = fromGregorian 2027 6 1, endDate = Just (fromGregorian 2027 6 1)}) `shouldBe` []
    it "reads curly apostrophes as straight ones, as iPhones type them" $ do
      cleanText "D\x2019Souza" `shouldBe` "D'Souza"
      formMessages trip {leaderFirstName = "Anil", leaderLastName = Just "D\x2019Souza", passengers = [personNamed "Anil" (Just "D'Souza"), person "Second"]} `shouldBe` []
    it "accepts owner names with digits in any script, like the portal" $
      formMessages (withVehicle (\v -> v {ownerFirstName = "Das Travels", ownerLastName = Just "\x09E8"})) `shouldBe` []
    it "refuses identifiers padded far past the input limit" $
      formMessages (withRegistration ("AS01BC1234" <> T.replicate 40 "-")) `shouldBe` ["Vehicle registration number is too long."]
    it "stores cleaned text, so the length limits hold for what is saved" $ do
      let cleaned =
            normaliseDetails
              trip
                { leaderFirstName = "  Ananya \x200B ",
                  leaderLastName = Just " Das ",
                  vehicle = trip.vehicle {ownerFirstName = " Das   Travels ", ownerLastName = Just " "},
                  driver = driverNamed " Ravi " (Just "\x200B"),
                  passengers = [personNamed " Ananya " (Just "  Das"), personNamed "Bina\x200B" (Just "  ")]
                }
      (cleaned.leaderFirstName, cleaned.leaderLastName) `shouldBe` ("Ananya", Just "Das")
      (cleaned.vehicle.ownerFirstName, cleaned.vehicle.ownerLastName) `shouldBe` ("Das Travels", Nothing)
      (cleaned.driver.firstName, cleaned.driver.lastName) `shouldBe` ("Ravi", Nothing)
      cleaned.passengers `shouldBe` [personNamed "Ananya" (Just "Das"), personNamed "Bina" Nothing]
    it "drops a handyman only when every field is empty" $ do
      let saved family years choice = normaliseDetails trip {handyman = Just (PicnicPerson " " family years choice)} & (.handyman)
      saved (Just "\x200B") Nothing Nothing `shouldBe` Nothing
      saved (Just " Das") Nothing Nothing `shouldBe` Just (PicnicPerson "" (Just "Das") Nothing Nothing)
      saved Nothing (Just 0) Nothing `shouldBe` Just (PicnicPerson "" Nothing (Just 0) Nothing)
      saved Nothing Nothing (Just OTHER) `shouldBe` Just (PicnicPerson "" Nothing Nothing (Just OTHER))
    it "refuses at submission a document dated more than 30 years after the trip" $
      codes (checkNew guwahati longBefore trip (DocumentFact RC (Just (fromGregorian 2057 1 1)) False : filter ((/= RC) . (.documentType)) (allDocuments trip)))
        `shouldBe` ["DOCUMENT_EXPIRED"]
    it "accepts names in any script, with spaces, dots, apostrophes and hyphens" $ do
      map (\given -> formMessages trip {leaderFirstName = given, passengers = [person given, person "Second"]}) ["অনন্যা", "ৰাজীৱ", "Ananya Das", "D'Souza", "Mary-Ann", "A. K.", "  Ananya   Das  ", "Ananya\x200B Das", "A"]
        `shouldBe` replicate 9 []
      map (formMessages . withDriver . driverNamed "Driver" . Just) ["দাস", "D'Souza", "B.", "Das Bora"] `shouldBe` replicate 4 []
    it "refuses names with digits or no letters" $ do
      map (\given -> formMessages (withDriver (driverNamed given (Just "Bora")))) ["Ananya 2", "R2D2", "--"] `shouldBe` replicate 3 [firstNameMessage "Driver"]
      map (formMessages . withDriver . driverNamed "Driver" . Just) ["Das 2", "--"] `shouldBe` replicate 2 [lastNameMessage "Driver"]
    it "takes names of up to 80 characters" $ do
      let long count = Just (personNamed (T.replicate count "a") (Just (T.replicate count "b")))
          tooLong = "Handyman: Name must be 80 characters or fewer."
      formMessages trip {handyman = long 80} `shouldBe` []
      formMessages trip {handyman = long 81} `shouldBe` [tooLong, tooLong]
    it "treats a name of only spaces and zero-width characters as missing" $ do
      formMessages (withDriver (driverNamed " \x200B\x200D " (Just "Bora"))) `shouldBe` [firstNameMessage "Driver"]
      formMessages (withDriver (driverNamed "Driver" (Just " \x200B\x200D "))) `shouldBe` ["Driver last name is required."]
      formMessages trip {leaderFirstName = "", leaderLastName = Nothing} `shouldBe` [firstNameMessage "Group leader", "Group leader last name is required."]
    it "checks text trimmed, with single spaces and without control or zero-width characters" $
      cleanText " Ananya\t\x200B  Das\x2028\x0007 " `shouldBe` "Ananya Das"
    it "names the passenger whose name is wrong" $ do
      formMessages trip {passengers = [person "Leader", person "Second", person "Third 3"]} `shouldBe` [firstNameMessage "Passenger 3"]
      formMessages (withSecond (personNamed "Second" (Just "2"))) `shouldBe` [lastNameMessage "Passenger 2"]
    it "needs a last name for the leader, the owner, the driver, each passenger and the handyman" $
      forM_ [Nothing, Just "", Just " \x200B "] $ \missing -> do
        formMessages trip {leaderLastName = missing, passengers = [personNamed "Leader" missing, person "Second"]}
          `shouldBe` ["Group leader last name is required.", "Passenger 1 last name is required."]
        formMessages (withVehicle (\v -> v {ownerLastName = missing})) `shouldBe` ["Vehicle owner last name is required."]
        formMessages (withDriver (driverNamed "Driver" missing)) `shouldBe` ["Driver last name is required."]
        formMessages (withSecond (personNamed "Second" missing)) `shouldBe` ["Passenger 2 last name is required."]
        formMessages trip {handyman = Just (personNamed "Helper" missing)} `shouldBe` ["Handyman last name is required."]
    it "does not need a handyman, but needs all four answers about one" $ do
      formMessages trip {handyman = Nothing} `shouldBe` []
      formMessages trip {handyman = Just (PicnicPerson "" Nothing Nothing Nothing)}
        `shouldBe` [firstNameMessage "Handyman", "Handyman last name is required.", ageMessage "Handyman", genderMessage "Handyman"]
    it "needs ages from 0 to 120" $ do
      map (\years -> formMessages (withSecond (person "Second") {age = Just years})) [0, 120] `shouldBe` [[], []]
      map (\years -> formMessages (withSecond (person "Second") {age = years})) [Just (-1), Just 121, Nothing] `shouldBe` replicate 3 [ageMessage "Passenger 2"]
      map (\years -> formMessages trip {handyman = Just (person "Helper") {age = years}}) [Just 0, Just 120] `shouldBe` [[], []]
      map (\years -> formMessages trip {handyman = Just (person "Helper") {age = years}}) [Just (-1), Just 121, Nothing] `shouldBe` replicate 3 [ageMessage "Handyman"]
    it "needs a gender" $ do
      map (\choice -> formMessages (withSecond (person "Second") {gender = Just choice})) [MALE, FEMALE, OTHER] `shouldBe` replicate 3 []
      formMessages (withSecond (person "Second") {gender = Nothing}) `shouldBe` [genderMessage "Passenger 2"]
      formMessages trip {handyman = Just (person "Helper") {gender = Nothing}} `shouldBe` [genderMessage "Handyman"]
    it "accepts firm names for the vehicle owner" $
      map (\owner -> formMessages (withVehicle (\v -> v {ownerFirstName = owner}))) ["Purbanchal Bus Service Pvt. Ltd.", "M/s Das & Sons (Guwahati), No. 2", "দাস ট্ৰেভেলছ", "A"] `shouldBe` replicate 4 []
    it "refuses owner names with other characters, no letters or over 80 characters" $
      map (\owner -> formMessages (withVehicle (\v -> v {ownerFirstName = owner}))) ["", "1234", "Das @ Home", T.replicate 81 "a"] `shouldBe` replicate 4 ["Enter the owner's name as on the RC."]
    it "does not need a letter in the owner's last name" $ do
      map (\family -> formMessages (withVehicle (\v -> v {ownerLastName = family}))) [Just "Bora", Just "& Co.", Just "2"] `shouldBe` replicate 3 []
      map (\family -> formMessages (withVehicle (\v -> v {ownerLastName = Just family}))) ["@ Home", T.replicate 81 "a"] `shouldBe` replicate 2 ["Enter the owner's name as on the RC."]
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
      formMessages (withChallans 1 1 0) `shouldBe` ["Enter the total amount of the unpaid challans, or leave it empty."]
    it "lets the unpaid amount be left out" $
      map (\(onRecord, unpaid) -> formMessages trip {challans = PicnicChallans onRecord unpaid Nothing}) [(0, 0), (1, 1)] `shouldBe` [[], []]
    it "accepts a travel date up to six calendar months after today in IST" $ do
      formMessages trip {travelDate = fromGregorian 2027 5 14, endDate = Just (fromGregorian 2027 5 14)} `shouldBe` []
      formMessagesAt (ist (fromGregorian 2026 11 14) 0 30) trip {travelDate = fromGregorian 2027 5 14, endDate = Just (fromGregorian 2027 5 14)} `shouldBe` []
      formMessagesAt (ist (fromGregorian 2026 8 31) 9 0) trip {travelDate = fromGregorian 2027 2 28, endDate = Just (fromGregorian 2027 2 28)} `shouldBe` []
    it "leaves the six-month window to the rules, so a draft can be saved" $ do
      let farOff = trip {travelDate = fromGregorian 2027 5 15, endDate = Just (fromGregorian 2027 5 15)}
      formMessages farOff `shouldBe` []
      submissionCodes farOff `shouldBe` ["TOO_FAR_AHEAD"]
      codes (checkNew guwahati (ist (fromGregorian 2026 8 31) 9 0) trip {travelDate = fromGregorian 2027 3 1, endDate = Just (fromGregorian 2027 3 1)} (allDocuments trip)) `shouldContain` ["TOO_FAR_AHEAD"]
    it "follows the district's window" $ do
      let oneMonth = withConditions "TOO_FAR_AHEAD" (compares ">" "trip.monthsAhead" (int 1)) guwahati
      submissionCodesWith oneMonth trip {travelDate = fromGregorian 2026 12 15, endDate = Just (fromGregorian 2026 12 15)} `shouldBe` ["TOO_FAR_AHEAD"]
      submissionCodesWith oneMonth trip {travelDate = fromGregorian 2026 12 14, endDate = Just (fromGregorian 2026 12 14)} `shouldBe` []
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
      formMessages trip {routeOut = Just "NH 17"} `shouldBe` []
      formMessages trip {routeOut = Just "Boko"} `shouldBe` ["Route to the spot: Describe the route, like Guwahati - Boko - Chandubi."]
      formMessages trip {routeBack = Just "12345"} `shouldBe` ["Return route: Describe the route, like Guwahati - Boko - Chandubi."]
    it "lets either route be left out, blank or not" $
      map (\route -> formMessages trip {routeOut = route, routeBack = route}) [Nothing, Just "", Just "   "] `shouldBe` [[], [], []]
    it "stores a blank route as no route" $
      let cleaned = normaliseDetails trip {routeOut = Just "  ", routeBack = Just " Boko  -  Chandubi "}
       in (cleaned.routeOut, cleaned.routeBack) `shouldBe` (Nothing, Just "Boko - Chandubi")
    it "needs the group leader among the passengers, ignoring case and spacing" $ do
      let ananya = trip {leaderFirstName = "Ananya", leaderLastName = Just "Das"}
          missing = ["List the group leader, Ananya Das, as a passenger, or change the leader's name."]
      formMessages ananya `shouldBe` missing
      formMessages ananya {passengers = [personNamed "Ananya" (Just "Bora")]} `shouldBe` missing
      formMessages ananya {leaderFirstName = " ANANYA ", leaderLastName = Just " DAS", passengers = [personNamed "ananya" (Just "das "), person "Second"]} `shouldBe` []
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
    it "reads details saved before names were split" $ do
      A.fromJSON oldShape `shouldBe` A.Success oldTrip
    it "treats a trip saved before end dates existed as one day" $
      fmap (\stored -> (lastDay stored, stored.routeOut)) (A.fromJSON oldShape :: A.Result PicnicDetails) `shouldBe` A.Success (winterDay, Just "Guwahati - Boko - Chandubi")
    it "does not read a trip with neither shape of the names" $
      (A.fromJSON (withoutKeys ["leaderFirstName"] (A.toJSON trip)) :: A.Result PicnicDetails) `shouldSatisfy` \case
        A.Error _ -> True
        A.Success _ -> False
    it "reads back what it writes" $ do
      let full =
            trip
              { driver = driverNamed "Ravi" (Just "Kalita"),
                passengers = [(personNamed "Leader" (Just "Das")) {age = Just 0, gender = Just OTHER}, person "Second"],
                handyman = Just (person "Helper") {gender = Just MALE}
              }
      map (A.decode . A.encode) [trip, full, oldTrip] `shouldBe` [Just trip, Just full, Just oldTrip]
    it "reads the new shape by its JSON names" $ do
      A.decode "{\"firstName\":\"Ananya\",\"lastName\":\"Das\",\"age\":30,\"gender\":\"FEMALE\"}" `shouldBe` Just (personNamed "Ananya" (Just "Das"))
      A.decode "{\"firstName\":\"Ananya\"}" `shouldBe` Just (unaged "Ananya" Nothing)
    it "writes only the new shape" $ do
      let written = A.toJSON oldTrip
      filter (`elem` ["leaderName", "passengerNames", "handymanName"]) (keysOf written) `shouldBe` []
      filter (`elem` ["leaderFirstName", "leaderLastName", "passengers", "handyman"]) (keysOf written) `shouldMatchList` ["leaderFirstName", "leaderLastName", "passengers", "handyman"]
      filter (`elem` ["ownerName", "ownerFirstName", "ownerLastName"]) (keysOf (A.toJSON oldTrip.vehicle)) `shouldMatchList` ["ownerFirstName", "ownerLastName"]
      filter (`elem` ["name", "firstName", "lastName"]) (keysOf (A.toJSON oldTrip.driver)) `shouldMatchList` ["firstName", "lastName"]
      keysOf (A.toJSON (person "Ananya")) `shouldMatchList` ["firstName", "lastName", "age", "gender"]
    it "still approves an application submitted before names were split, one-word names included" $
      codes (checkApproval guwahati longBefore oldTrip (allDocuments oldTrip)) `shouldBe` []
    it "asks for what is missing from a draft saved before names were split" $
      formMessages oldTrip
        `shouldBe` ( ["End date is required.", "Vehicle owner last name is required.", "Driver last name is required."]
                       <> unanswered "Passenger 1"
                       <> ["Passenger 2 last name is required."]
                       <> unanswered "Passenger 2"
                       <> ["Handyman last name is required."]
                       <> unanswered "Handyman"
                       <> ["Emergency contact is required."]
                   )
    it "splits whole names at the last space, the owner's included" $ do
      splitName "Ananya Rani Das" `shouldBe` ("Ananya Rani", Just "Das")
      splitName "Purbanchal Bus Service Pvt. Ltd." `shouldBe` ("Purbanchal Bus Service Pvt.", Just "Ltd.")
      splitName " Ananya  Das " `shouldBe` ("Ananya", Just "Das")
      map splitName ["Ananya", " Ananya ", ""] `shouldBe` [("Ananya", Nothing), ("Ananya", Nothing), ("", Nothing)]
      let firm = A.object ["registrationNo" A..= ("AS01AB1234" :: Text), "category" A..= BUS, "usage" A..= HIRED, "seatingCapacity" A..= (40 :: Int), "ownerName" A..= ("Purbanchal Bus Service Pvt. Ltd." :: Text), "ownerMobileNumber" A..= ("9000000001" :: Text), "fitnessRequired" A..= True, "permitRequired" A..= True, "speedLimiterRequired" A..= True]
      fmap (\vehicle -> (vehicle.ownerFirstName, vehicle.ownerLastName)) (A.fromJSON firm :: A.Result PicnicVehicle) `shouldBe` A.Success ("Purbanchal Bus Service Pvt.", Just "Ltd.")
  where
    withoutKeys :: [A.Key] -> A.Value -> A.Value
    withoutKeys unwanted = \case
      A.Object fields -> A.Object (foldr KM.delete fields unwanted)
      other -> other
    keysOf :: A.Value -> [A.Key]
    keysOf = \case
      A.Object fields -> KM.keys fields
      _ -> []
    unanswered :: Text -> [Text]
    unanswered label = [label <> ": Enter the age in whole years, from 0 to 120.", label <> ": Choose the gender."]
    unaged :: Text -> Maybe Text -> PicnicPerson
    unaged given family = PicnicPerson {firstName = given, lastName = family, age = Nothing, gender = Nothing}
    oldTrip =
      trip
        { leaderFirstName = "Ananya Rani",
          leaderLastName = Just "Das",
          emergencyContact = Nothing,
          -- Saved before end dates existed: a one-day trip.
          endDate = Nothing,
          challans = trip.challans {unpaidAmount = Just 0},
          vehicle = trip.vehicle {ownerFirstName = "Purbanchal", ownerLastName = Nothing},
          driver = driverNamed "Ravi" Nothing,
          passengers = [unaged "Ananya Rani" (Just "Das"), unaged "Bina" Nothing],
          handyman = Just (unaged "Helper" Nothing)
        }
    -- As stored before names were split: written out, so it cannot follow the types as they change.
    oldShape =
      A.object
        [ "leaderName" A..= ("Ananya Rani Das" :: Text),
          "travelDate" A..= winterDay,
          "departureTime" A..= ("08:00" :: Text),
          "returnTime" A..= ("15:00" :: Text),
          "startPoint" A..= ("Start" :: Text),
          "destinationDistrict" A..= ("Kamrup" :: Text),
          "spot" A..= ("Spot" :: Text),
          "routeOut" A..= ("Guwahati - Boko - Chandubi" :: Text),
          "routeBack" A..= ("Chandubi - Boko - Guwahati" :: Text),
          "driveMinutes" A..= (40 :: Int),
          "vehicle"
            A..= A.object
              [ "registrationNo" A..= ("AS01AB1234" :: Text),
                "category" A..= ("SUV_VAN" :: Text),
                "usage" A..= ("PRIVATE_USE" :: Text),
                "seatingCapacity" A..= (7 :: Int),
                "ownerName" A..= ("Purbanchal" :: Text),
                "ownerMobileNumber" A..= ("9000000001" :: Text),
                "fitnessRequired" A..= False,
                "permitRequired" A..= False,
                "speedLimiterRequired" A..= False
              ],
          "challans" A..= A.object ["onRecord" A..= (0 :: Int), "unpaid" A..= (0 :: Int), "unpaidAmount" A..= (0 :: Int)],
          "driver"
            A..= A.object
              [ "name" A..= ("Ravi" :: Text),
                "mobileNumber" A..= ("9000000002" :: Text),
                "licenceNo" A..= ("AS0120200001234" :: Text),
                "licenceClass" A..= ("LMV" :: Text),
                "licenceClassCovers" A..= True,
                "suspended" A..= False,
                "recentConviction" A..= False,
                "medicallyFit" A..= True,
                "knowsRoute" A..= True
              ],
          "handymanName" A..= ("Helper" :: Text),
          "passengerNames" A..= (["Ananya Rani Das", "Bina"] :: [Text]),
          "startLocation" A..= A.Null,
          "spotLocation" A..= A.Null
        ]
