-- | Picnic journeys (Assam SOP "Picnic Journeys by Road: Picnic Season"). Form checks and
-- normalisation are written here; everything a district can change is a rule in its
-- settings, evaluated over the facts in "Lib.Permit.Picnic.Facts". Everything here is pure.
module Lib.Permit.Picnic.Rules
  ( approvalLevelFor,
    requiredDocuments,
    documentsInvalidatedBy,
    picnicLimits,
    homeByTime,
    departureInstant,
    returnInstant,
    checkForm,
    checkSubmission,
    checkApproval,
    evaluateScan,
    reopenRefusal,
    normaliseIdentifier,
    cleanText,
    normaliseDetails,
  )
where

import qualified Data.Aeson as A
import qualified Data.Char as Char
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time (Day, TimeOfDay (..), UTCTime (..), addDays, addGregorianMonthsClip, addUTCTime, timeOfDayToTime, timeToTimeOfDay, toGregorian)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import qualified Data.Vector as V
import Kernel.Prelude
import Lib.Permit.Config (DocumentFact, PermitSettings)
import qualified Lib.Permit.Config as Config
import Lib.Permit.Domain.Types.PermitApplication (ApprovalLevel (..), PermitStatus)
import Lib.Permit.Domain.Types.PermitApplicationDocument (PermitDocumentType (..))
import qualified Lib.Permit.Domain.Types.PermitConfig as Fields
import qualified Lib.Permit.Domain.Types.PermitRule as Fields
import Lib.Permit.Picnic.Facts (knownLicenceClasses, scanFacts, tripFacts)
import Lib.Permit.Picnic.Types
import Lib.Permit.Rules (Verdict (..), comparisonWith, conjuncts, evaluateRules, factsUsed, numberValue, singleComparison)
import Lib.Permit.Types

istOffsetSeconds :: Int
istOffsetSeconds = 19800

istInstant :: Day -> TimeOfDay -> UTCTime
istInstant day time = addUTCTime (negate (fromIntegral istOffsetSeconds)) (UTCTime day (timeOfDayToTime time))

istParts :: UTCTime -> (Day, TimeOfDay)
istParts instant =
  let shifted = addUTCTime (fromIntegral istOffsetSeconds) instant
   in (utctDay shifted, timeToTimeOfDay (utctDayTime shifted))

istDay :: UTCTime -> Day
istDay = fst . istParts

parseClock :: Text -> Maybe TimeOfDay
parseClock text
  | T.length text == 5 = parseTimeM False defaultTimeLocale "%H:%M" (T.unpack text)
  | otherwise = Nothing

formatClock :: TimeOfDay -> Text
formatClock = T.pack . formatTime defaultTimeLocale "%H:%M"

departureInstant :: PicnicDetails -> Maybe UTCTime
departureInstant details = istInstant details.travelDate <$> parseClock details.departureTime

returnInstant :: PicnicDetails -> Maybe UTCTime
returnInstant details = istInstant (lastDay details) <$> parseClock details.returnTime

-- | Photos that no longer describe the trip once the vehicle or the driver is replaced.
documentsInvalidatedBy :: Bool -> Bool -> [PermitDocumentType]
documentsInvalidatedBy vehicleChanged driverChanged =
  (if vehicleChanged then [RC, INSURANCE, PUC, ROAD_TAX, FITNESS, VEHICLE_PERMIT, SPEED_LIMITER, CHALLAN_STATUS] else [])
    <> (if driverChanged then [DRIVING_LICENCE, DRIVER_AADHAAR] else [])

-- | Vehicle registration and licence numbers compare without spaces, punctuation or case.
normaliseIdentifier :: Text -> Text
normaliseIdentifier = T.toUpper . T.filter Char.isAlphaNum

cleanText :: Text -> Text
cleanText = T.unwords . T.words . T.map (straight . spaced) . T.filter visible
  where
    spaced c = if Char.isSpace c || Char.isSeparator c then ' ' else c
    straight c = if c `elem` ['\x2019', '\x2018', '\x02BC'] then '\'' else c
    visible c = Char.isSpace c || not (Char.isControl c || Char.generalCategory c == Char.Format)

-- | Cleaned text, or Nothing when nothing is left of it.
cleanOptional :: Maybe Text -> Maybe Text
cleanOptional = mfilter (not . T.null) . fmap cleanText

-- | First and last name as one cleaned text.
fullName :: Text -> Maybe Text -> Text
fullName given mbLast = cleanText (T.unwords (given : maybeToList mbLast))

data Run = Run (Char -> Bool) Int Int

matchesRuns :: [Run] -> Text -> Bool
matchesRuns runs = go runs . T.unpack
  where
    go [] rest = null rest
    go (Run allowed least most : others) rest =
      let available = length (takeWhile allowed (take most rest))
       in any (\count -> go others (drop count rest)) [least .. available]

upper, digit, upperOrDigit :: Char -> Bool
upper = Char.isAsciiUpper
digit = Char.isDigit
upperOrDigit c = upper c || digit c

isRegistrationNo :: Text -> Bool
isRegistrationNo value =
  matchesRuns [Run upper 2 2, Run digit 1 2, Run upper 0 3, Run digit 4 4] value
    || matchesRuns [Run digit 2 2, Run (== 'B') 1 1, Run (== 'H') 1 1, Run digit 4 4, Run upper 1 2] value

licenceProblem :: Integer -> Text -> Maybe Text
licenceProblem currentYear value
  | not (matchesRuns [Run upper 2 2, Run upperOrDigit 8 18] value) = Just "Enter the licence number as on the licence, like AS0120150012345."
  | matchesRuns [Run upper 2 2, Run digit 13 13] value,
    Just issued <- readMaybe (T.unpack (T.take 4 (T.drop 4 value))),
    issued < 1950 || issued > currentYear =
    Just "Check the year in the licence number."
  | otherwise = Nothing

isLetterOrMark :: Char -> Bool
isLetterOrMark c = Char.isLetter c || Char.isMark c

hasLetter :: Text -> Bool
hasLetter = T.any Char.isLetter

madeOf :: Int -> (Char -> Bool) -> Text -> Bool
madeOf shortest allowed value = T.length value >= shortest && T.all allowed value

withLetter :: Int -> (Char -> Bool) -> Text -> Bool
withLetter shortest allowed value = madeOf shortest allowed value && hasLetter value

-- | Fields that must be well formed before any rule, or even a draft, makes sense.
checkForm :: UTCTime -> PicnicDetails -> [RuleFinding]
checkForm now details =
  concat
    [ personName "Group leader" details.leaderFirstName details.leaderLastName,
      [ invalid ("List the group leader, " <> leader <> ", as a passenger, or change the leader's name.")
        | not (T.null leader),
          not (null details.passengers),
          T.toCaseFold leader `notElem` map (\person -> T.toCaseFold (fullName person.firstName person.lastName)) details.passengers
      ],
      place "Starting point" details.startPoint,
      textField "Destination district" 80 (madeOf 3 districtChar) "Enter the district name, like Kamrup Metropolitan." details.destinationDistrict,
      place "Picnic spot" details.spot,
      optionalRoute "Route to the spot" details.routeOut,
      optionalRoute "Return route" details.routeBack,
      case details.endDate of
        Nothing -> required "End date"
        Just end -> [invalid "The end date cannot be before the travel date." | end < details.travelDate],
      identifier "Vehicle registration number" registrationProblem details.vehicle.registrationNo,
      ownerName (withLetter 1 ownerChar) details.vehicle.ownerFirstName,
      maybe (required "Vehicle owner last name") (ownerName (madeOf 1 ownerChar)) (cleanOptional details.vehicle.ownerLastName),
      personName "Driver" details.driver.firstName details.driver.lastName,
      identifier "Driving licence number" (licenceProblem currentYear) details.driver.licenceNo,
      licenceClass,
      mobile "Vehicle owner mobile" details.vehicle.ownerMobileNumber,
      mobile "Driver mobile" details.driver.mobileNumber,
      clock "Departure time" details.departureTime,
      clock "Return time" details.returnTime,
      [ invalid "The return time must be later than the departure time."
        | Just departure <- [parseClock details.departureTime],
          Just comeBack <- [parseClock details.returnTime],
          comeBack <= departure
      ],
      [invalid "Driving time must be between 1 and 600 minutes." | details.driveMinutes < 1 || details.driveMinutes > 600],
      [invalid "Enter the registered seating capacity, from 1 to 100." | details.vehicle.seatingCapacity < 1 || details.vehicle.seatingCapacity > 100],
      [invalid "Challans on record: Enter a number from 0 to 999." | outside 0 999 details.challans.onRecord],
      [invalid "Unpaid challans: Enter a number from 0 to 999." | outside 0 999 details.challans.unpaid],
      [ invalid "Unpaid challans cannot be more than challans on record."
        | not (outside 0 999 details.challans.onRecord || outside 0 999 details.challans.unpaid),
          details.challans.unpaid > details.challans.onRecord
      ],
      unpaidAmount,
      [invalid "List every passenger, including the group leader." | null details.passengers],
      [ invalid ("Remove " <> show (length details.passengers - maxListedPassengers) <> " names: you can list up to " <> show maxListedPassengers <> " passengers.")
        | length details.passengers > maxListedPassengers
      ],
      concat (zipWith (\index -> traveller ("Passenger " <> show index)) [1 :: Int ..] (take maxListedPassengers details.passengers)),
      maybe [] (traveller "Handyman") details.handyman,
      emergencyContact
    ]
  where
    invalid = codeFinding "FORM_INVALID" "FORM"
    today = istDay now
    (currentYear, _, _) = toGregorian today
    leader = fullName details.leaderFirstName details.leaderLastName
    outside low high value = value < low || value > high
    oneOf :: String -> Char -> Bool
    oneOf = flip elem
    nameChar c = isLetterOrMark c || oneOf " .'-" c
    ownerChar c = isLetterOrMark c || anyDigit c || oneOf " .'-&()/," c
    districtChar c = isLetterOrMark c || oneOf " .-" c
    classChar c = isLetterOrMark c || anyDigit c || oneOf " -()/" c
    anyDigit c = Char.generalCategory c == Char.DecimalNumber
    required label = [invalid (label <> " is required.")]
    textField label longest wellFormed message raw
      | T.null value = required label
      | T.length value > longest || not (wellFormed value) = [invalid message]
      | otherwise = []
      where
        value = cleanText raw
    personName label given mbLast =
      namePart label "Enter the first name using letters only, like Ananya." given
        <> maybe (required (label <> " last name")) (namePart label "Enter the last name using letters only, like Das.") (cleanOptional mbLast)
    namePart label message raw
      | T.length value > 80 = [invalid (label <> ": Name must be 80 characters or fewer.")]
      | not (withLetter 1 nameChar value) = [invalid (label <> ": " <> message)]
      | otherwise = []
      where
        value = cleanText raw
    ownerName wellFormed raw = [invalid "Enter the owner's name as on the RC." | T.length value > 80 || not (wellFormed value)]
      where
        value = cleanText raw
    traveller :: Text -> PicnicPerson -> [RuleFinding]
    traveller label person =
      concat
        [ personName label person.firstName person.lastName,
          [invalid (label <> ": Enter the age in whole years, from 0 to 120.") | maybe True (outside 0 120) person.age],
          [invalid (label <> ": Choose the gender.") | isNothing person.gender]
        ]
    place label = textField label 200 (withLetter 3 (const True)) (label <> ": Enter the place name, like Ganeshguri, Guwahati.")
    -- A route can be left out; one that is given must make sense.
    optionalRoute label =
      maybe [] (\given -> [invalid (label <> ": Describe the route, like Guwahati - Boko - Chandubi.") | T.length given > 600 || not (withLetter 5 (const True) given)]) . cleanOptional
    registrationProblem value
      | isRegistrationNo value = Nothing
      | otherwise = Just "Enter the registration number as on the RC, like AS01BC1234."
    identifier label problem raw
      | T.null value = required label
      | T.length (cleanText raw) > 30 = [invalid (label <> " is too long.")]
      | otherwise = maybe [] (pure . invalid) (problem value)
      where
        value = normaliseIdentifier raw
    licenceClass
      | T.null chosen = required "Licence class"
      | chosen `elem` knownLicenceClasses = []
      | T.length chosen > 40 || not (madeOf 2 classChar chosen) = [invalid "Type the licence class as written on the licence."]
      | otherwise = []
      where
        chosen = cleanText details.driver.licenceClass
    -- Optional; an amount that is given must agree with the unpaid challans.
    unpaidAmount = case details.challans.unpaidAmount of
      Nothing -> []
      Just amount
        | outside 0 1000000 amount -> [invalid "Enter the amount in whole rupees, with no commas."]
        | details.challans.unpaid == 0 && amount /= 0 -> [invalid "The unpaid amount must be 0 when there are no unpaid challans."]
        | details.challans.unpaid > 0 && amount == 0 -> [invalid "Enter the total amount of the unpaid challans, or leave it empty."]
        | otherwise -> []
    mobile label value = [invalid (label <> ": Enter a 10-digit mobile number starting with 6, 7, 8 or 9.") | not (isMobileNumber value)]
    emergencyContact = case details.emergencyContact of
      Nothing -> required "Emergency contact"
      Just contact ->
        textField "Emergency contact name" 80 (withLetter 1 nameChar) "Emergency contact: Enter the name using letters only, like Ananya Das." contact.name
          <> mobile "Emergency contact mobile" contact.mobileNumber
          <> [ invalid "Emergency contact: Choose someone who is not travelling. The driver's number cannot be used."
               | contact.mobileNumber == details.driver.mobileNumber
             ]
    clock label value = [invalid (label <> ": Enter a time like 07:30, on the 24-hour clock.") | isNothing (parseClock value)]

normaliseDetails :: PicnicDetails -> PicnicDetails
normaliseDetails PicnicDetails {..} =
  PicnicDetails
    { leaderFirstName = cleanText leaderFirstName,
      leaderLastName = cleanOptional leaderLastName,
      startPoint = cleanText startPoint,
      destinationDistrict = cleanText destinationDistrict,
      spot = cleanText spot,
      routeOut = cleanOptional routeOut,
      routeBack = cleanOptional routeBack,
      vehicle = normaliseVehicle vehicle,
      driver = normaliseDriver driver,
      handyman = mfilter isFilledIn (normalisePerson <$> handyman),
      passengers = map normalisePerson passengers,
      emergencyContact = (\contact -> contact {name = cleanText contact.name, mobileNumber = T.strip contact.mobileNumber}) <$> emergencyContact,
      ..
    }
  where
    normalisePerson PicnicPerson {firstName = given, lastName = mbLast, ..} =
      PicnicPerson {firstName = cleanText given, lastName = cleanOptional mbLast, ..}
    isFilledIn :: PicnicPerson -> Bool
    isFilledIn person = not (T.null person.firstName) || isJust person.lastName || isJust person.age || isJust person.gender
    normaliseVehicle PicnicVehicle {registrationNo = vehicleNo, ownerFirstName = given, ownerLastName = mbLast, ..} =
      PicnicVehicle {registrationNo = cleanText vehicleNo, ownerFirstName = cleanText given, ownerLastName = cleanOptional mbLast, ..}
    normaliseDriver PicnicDriver {firstName = given, lastName = mbLast, licenceNo = licence, licenceClass = chosenClass, ..} =
      PicnicDriver {firstName = cleanText given, lastName = cleanOptional mbLast, licenceNo = cleanText licence, licenceClass = cleanText chosenClass, ..}

-- | The most names a form can carry. The district's own limit is a rule.
maxListedPassengers :: Int
maxListedPassengers = 200

verdictAt :: PermitRuleStage -> PermitSettings -> UTCTime -> UTCTime -> PicnicDetails -> Verdict
verdictAt stage settings appliedAt now details = evaluateRules stage settings.rules (tripFacts appliedAt now details)

-- | The level a matching ESCALATE rule names, else STANDARD.
approvalLevelFor :: PermitSettings -> UTCTime -> PicnicDetails -> ApprovalLevel
approvalLevelFor settings now details = fromMaybe STANDARD (verdictAt SUBMIT settings now now details).escalateTo

requiredDocuments :: PermitSettings -> UTCTime -> PicnicDetails -> [PermitDocumentType]
requiredDocuments settings now details = Config.requiredDocuments settings (verdictAt SUBMIT settings now now details).extraDocuments

findingsAt :: PermitRuleStage -> PermitSettings -> UTCTime -> UTCTime -> PicnicDetails -> [DocumentFact] -> [RuleFinding]
findingsAt stage settings appliedAt now details facts =
  verdict.blocks <> Config.checkDocuments settings (Config.requiredDocuments settings verdict.extraDocuments) (lastDay details) facts
  where
    verdict = verdictAt stage settings appliedAt now details

-- | Notice is counted from 'appliedAt': now, or after a rejection, when the travel date was
-- first accepted. Everything else is checked as it stands now.
checkSubmission :: PermitSettings -> UTCTime -> UTCTime -> PicnicDetails -> [DocumentFact] -> [RuleFinding]
checkSubmission settings appliedAt now details facts = checkForm now details <> findingsAt SUBMIT settings appliedAt now details facts

-- | Checked again before approval, at the time of the decision.
checkApproval :: PermitSettings -> UTCTime -> PicnicDetails -> [DocumentFact] -> [RuleFinding]
checkApproval settings now = findingsAt REVIEW settings now now

-- | Returns the colour, the reasons, and whether checks are intensified.
evaluateScan :: PermitSettings -> UTCTime -> PermitStatus -> PicnicDetails -> Bool -> (ScanResult, [RuleFinding], Bool)
evaluateScan settings now status details fromQr = (colour, verdict.blocks <> verdict.warnings, not (null verdict.flags))
  where
    verdict = evaluateRules SCAN settings.rules (scanFacts now status fromQr details)
    colour
      | not (null verdict.blocks) = RED
      | not (null verdict.warnings) = AMBER
      | otherwise = GREEN

-- | The value an enabled rule compares a fact with, when that comparison is its whole condition.
boundOf :: PermitSettings -> PermitRuleStage -> PermitRuleOutcome -> Text -> Maybe (Text, A.Value)
boundOf settings stage outcome fact =
  listToMaybe
    [ comparison
      | rule <- settings.rules,
        rule.enabled,
        stage `elem` rule.stages,
        rule.outcome == outcome,
        Just comparison <- [singleComparison fact rule]
    ]

-- | The lowest allowed value, from a rule that blocks anything below it.
lowest :: PermitSettings -> Text -> Maybe Int
lowest settings fact = case boundOf settings SUBMIT BLOCK fact of
  Just ("<", value) -> numberValue value
  Just ("<=", value) -> (+ 1) <$> numberValue value
  _ -> Nothing

-- | The highest allowed value, from a rule that acts on anything above it.
highest :: PermitSettings -> PermitRuleOutcome -> Text -> Maybe Int
highest settings outcome fact = case boundOf settings SUBMIT outcome fact of
  Just (">", value) -> numberValue value
  Just (">=", value) -> subtract 1 <$> numberValue value
  _ -> Nothing

clockOf :: Int -> TimeOfDay
clockOf minutes = TimeOfDay (minutes `div` 60) (minutes `mod` 60) 0

noticeDays :: PermitSettings -> Int
noticeDays settings = fromMaybe 0 (lowest settings "trip.daysAhead")

earliestTravelDay :: PermitSettings -> UTCTime -> Day
earliestTravelDay settings now = addDays (fromIntegral (noticeDays settings)) (istDay now)

latestReturn :: PermitSettings -> TimeOfDay
latestReturn settings = clockOf (fromMaybe 1439 (highest settings BLOCK "trip.returnMinutes"))

-- | The time the group must be home by.
homeByTime :: PermitSettings -> Text
homeByTime = formatClock . latestReturn

-- | What the form needs to point out a broken rule while it is filled in, read from the
-- district's rules. The server still applies the rules themselves.
picnicLimits :: PermitSettings -> UTCTime -> Maybe Day -> PicnicLimits
picnicLimits settings now mbTravelDate =
  PicnicLimits
    { earliestTravelDate = firstDate,
      latestTravelDate = addGregorianMonthsClip (fromIntegral maxAdvanceMonths) (istDay now),
      earliestDepartureAt = istInstant firstDate earliest,
      earliestDepartureTime = formatClock earliest,
      latestReturnTime = homeByTime settings <$ mbTravelDate,
      standardDriveMinutes = fromMaybe maxDriveMinutes standardDriveMinutes,
      maxDriveMinutes,
      blockingChallanCount = fromMaybe 1000 $ case boundOf settings SUBMIT BLOCK "challans.onRecord" of
        Just (">=", value) -> numberValue value
        Just (">", value) -> (+ 1) <$> numberValue value
        _ -> Nothing,
      excludedVehicleCategories = case boundOf settings SUBMIT BLOCK "vehicle.category" of
        Just ("in", A.Array categories) -> mapMaybe category (V.toList categories)
        _ -> [],
      crewTakesSeats = any (\rule -> active rule && "group.peopleOnBoard" `elem` factsUsed rule.conditions) settings.rules,
      leadTimeDays = noticeDays settings,
      maxAdvanceMonths,
      returnByTime = homeByTime settings,
      maxPassengers = fromMaybe maxListedPassengers (highest settings BLOCK "group.passengers"),
      maxTripDays = highest settings BLOCK "trip.days",
      requireZeroUnpaidChallans = isJust (highest settings BLOCK "challans.unpaid"),
      licenceClasses = knownLicenceClasses,
      licenceClassesByCategory = Map.fromList (mapMaybe licenceClassesFor (filter active settings.rules)),
      emergencyContacts = map (\contact -> EmergencyContactInfo {label = contact.name, number = contact.number}) settings.config.emergencyContacts
    }
  where
    firstDate = earliestTravelDay settings now
    earliest = clockOf (fromMaybe 0 (lowest settings "trip.departureMinutes"))
    maxAdvanceMonths = fromMaybe 12 (highest settings BLOCK "trip.monthsAhead")
    standardDriveMinutes = highest settings ESCALATE "trip.driveMinutes"
    maxDriveMinutes = fromMaybe 600 (asum [highest settings outcome "trip.driveMinutes" | outcome <- [BLOCK, WARN]])
    active rule = rule.enabled && SUBMIT `elem` rule.stages && rule.outcome == BLOCK
    category = \case
      A.String name -> readMaybe (T.unpack name)
      _ -> Nothing
    licenceClassesFor rule = do
      let parts = conjuncts rule.conditions
      vehicle <- listToMaybe [name | Just ("==", A.String name) <- map (comparisonWith "vehicle.category") parts] >>= readMaybe . T.unpack
      classes <- listToMaybe [V.toList list | Just ("!in", A.Array list) <- map (comparisonWith "driver.licenceClass") parts]
      pure (vehicle, [name | A.String name <- classes])

reopenRefusal :: PermitSettings -> UTCTime -> PicnicDetails -> Bool -> Maybe Text
reopenRefusal settings now details openedForReview
  | details.travelDate < earliestTravelDay settings now = Just "Your trip is too close to change this application now. You can still withdraw it."
  | openedForReview = Just "An official has started reviewing this application, so it can no longer be changed. You can still withdraw it."
  | otherwise = Nothing
