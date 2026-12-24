{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Which contacts in a saved emergency contact list get the "added as emergency contact" push or SMS: the ones whose
-- number was not saved before, each number once, at most 3 per save.
module EmergencyContactAddedTests (tests) where

import Data.Text (Text)
import qualified Data.Text as T
import Domain.Types.TranslationKey (keyName, legacyOrKeyName, parseKey)
import "dynamic-offer-driver-app" Domain.Types.TranslationKeys (DriverPushKey (DriverPush_Safety_EmergencyContactAdded), pushNotificationType)
import qualified Kernel.External.Notification.FCM.Types as FCM
import "dynamic-offer-driver-app" SharedLogic.PersonDefaultEmergencyNumber (DriverEmergencyContactEntity (..), capAddedAsEmergencyContactNotifications, selectNewlyAddedContacts)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

contact :: Text -> Text -> DriverEmergencyContactEntity
contact name mobileNumber =
  DriverEmergencyContactEntity
    { name = name,
      mobileCountryCode = "+91",
      mobileNumber = mobileNumber,
      contactPersonId = Nothing
    }

tests :: TestTree
tests =
  testGroup
    "emergency contact added"
    [ testCase "no contacts saved before: every contact is new" $
        selectNewlyAddedContacts [] [contact "A" "9000000001", contact "B" "9000000002"]
          @?= [contact "A" "9000000001", contact "B" "9000000002"],
      testCase "a contact saved before is not new" $
        selectNewlyAddedContacts ["9000000001"] [contact "A" "9000000001", contact "B" "9000000002"]
          @?= [contact "B" "9000000002"],
      testCase "the same list saved again has no new contacts" $
        selectNewlyAddedContacts ["9000000001", "9000000002"] [contact "A" "9000000001", contact "B" "9000000002"]
          @?= [],
      testCase "a renamed contact with a saved number is not new" $
        selectNewlyAddedContacts ["9000000001"] [contact "Renamed" "9000000001"]
          @?= [],
      testCase "removing a contact sends nothing" $
        selectNewlyAddedContacts ["9000000001", "9000000002"] [contact "A" "9000000001"]
          @?= [],
      testCase "a number listed twice is new once, the first entry kept" $
        selectNewlyAddedContacts [] [contact "A" "9000000001", contact "A again" "9000000001"]
          @?= [contact "A" "9000000001"],
      testCase "an empty list has no new contacts" $
        selectNewlyAddedContacts ["9000000001"] []
          @?= [],
      testCase "cap: 5 new contacts -> the first 3 in request order, 2 skipped" $
        capAddedAsEmergencyContactNotifications (selectNewlyAddedContacts [] (numbered <$> [1 .. 5]))
          @?= (numbered <$> [1 .. 3], 2),
      testCase "cap: 2 new contacts -> both, none skipped" $
        capAddedAsEmergencyContactNotifications (selectNewlyAddedContacts [] (numbered <$> [1, 2]))
          @?= (numbered <$> [1, 2], 0),
      testCase "cap: exactly 3 new contacts -> all 3, none skipped" $
        capAddedAsEmergencyContactNotifications (numbered <$> [1 .. 3])
          @?= (numbered <$> [1 .. 3], 0),
      testCase "cap: counts only new contacts, saved ones do not use it up" $
        capAddedAsEmergencyContactNotifications (selectNewlyAddedContacts ["9000000001", "9000000002"] (numbered <$> [1 .. 5]))
          @?= (numbered <$> [3 .. 5], 0),
      testCase "cap: no new contacts -> nothing sent, none skipped" $
        capAddedAsEmergencyContactNotifications []
          @?= ([], 0),
      testCase "push key: stored and sent as DriverPush.Safety.EmergencyContactAdded, no legacy name" $
        (keyName DriverPush_Safety_EmergencyContactAdded, legacyOrKeyName DriverPush_Safety_EmergencyContactAdded)
          @?= ("DriverPush.Safety.EmergencyContactAdded", "DriverPush.Safety.EmergencyContactAdded"),
      testCase "push key: parses back from its stored name" $
        (keyName <$> (parseKey "DriverPush.Safety.EmergencyContactAdded" :: Maybe DriverPushKey))
          @?= Just "DriverPush.Safety.EmergencyContactAdded",
      testCase "push key: FCM type EMERGENCY_CONTACT_ADDED" $
        pushNotificationType DriverPush_Safety_EmergencyContactAdded
          @?= Just FCM.EMERGENCY_CONTACT_ADDED
    ]
  where
    numbered :: Int -> DriverEmergencyContactEntity
    numbered n = contact ("C" <> T.pack (show n)) ("900000000" <> T.pack (show n))
