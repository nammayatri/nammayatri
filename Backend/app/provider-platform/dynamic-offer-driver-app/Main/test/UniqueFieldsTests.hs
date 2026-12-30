{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Which values of a submitted common document are checked for uniqueness: the fields marked `isUnique`.
module UniqueFieldsTests (tests) where

import Data.Text (Text)
import "dynamic-offer-driver-app" Domain.Types.DocumentVerificationConfig (FieldInfo (..), FieldType (..))
import "dynamic-offer-driver-app" SharedLogic.DriverOnboarding.UniqueFields (UniqueValue (..), uniqueFieldValues)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

field :: Text -> Maybe Text -> Maybe Bool -> FieldInfo
field fieldName key unique =
  FieldInfo
    { name = fieldName,
      _type = FieldText,
      isMandatory = True,
      isUnique = unique,
      regexValidation = Nothing,
      description = Nothing,
      descriptionUrl = Nothing,
      placeholder = Nothing,
      hint = Nothing,
      dropdownValues = Nothing,
      fieldConstraints = Nothing,
      requestKey = key,
      fields = Nothing,
      images = Nothing
    }

plainValues :: [FieldInfo] -> Text -> [(Text, Text)]
plainValues fields documentData = map (fmap shown) (uniqueFieldValues fields documentData)
  where
    shown (PlainValue value) = value
    shown (HashedValue _) = "<hashed>"

nationalNumber :: FieldInfo
nationalNumber = field "National number" (Just "nationalNumber") (Just True)

tests :: TestTree
tests =
  testGroup
    "unique document fields"
    [ testCase "a unique field's value is read by its request key" $
        plainValues [nationalNumber] "{\"nationalNumber\":\"9901234567\"}" @?= [("nationalNumber", "9901234567")],
      testCase "the value is trimmed and keeps its case" $
        plainValues [nationalNumber] "{\"nationalNumber\":\" ab12 \"}" @?= [("nationalNumber", "ab12")],
      testCase "a number is read as its digits" $
        plainValues [nationalNumber] "{\"nationalNumber\":9901234567}" @?= [("nationalNumber", "9901234567")],
      testCase "a field not marked unique is skipped" $
        plainValues [field "Name" (Just "name") Nothing, field "City" (Just "city") (Just False)] "{\"name\":\"A\",\"city\":\"B\"}" @?= [],
      testCase "a unique field with no request key is skipped" $
        plainValues [field "National number" Nothing (Just True)] "{\"nationalNumber\":\"9901234567\"}" @?= [],
      testCase "an empty or missing value is skipped" $
        plainValues [nationalNumber, field "Permit" (Just "permit") (Just True)] "{\"nationalNumber\":\"  \"}" @?= [],
      testCase "a field listed twice gives one value" $
        plainValues [nationalNumber, nationalNumber] "{\"nationalNumber\":\"1\"}" @?= [("nationalNumber", "1")],
      testCase "data that is not a JSON object has no unique values" $
        plainValues [nationalNumber] "9901234567" @?= []
    ]
