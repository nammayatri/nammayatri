{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module DisplayTagTests (tests) where

import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import "rider-app" Domain.Action.UI.Pass (passRuleKey)
import qualified "rider-app" Domain.Types.DisplayTag as DDT
import qualified "rider-app" Domain.Types.Pass as DPass
import Kernel.Types.Id (Id (..))
import "rider-app" SharedLogic.DisplayTag
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

epoch :: UTCTime
epoch = UTCTime (fromGregorian 2026 1 1) 0

colors :: DDT.DisplayTagColors
colors = DDT.DisplayTagColors {backgroundColor = Just "#1A7433", textColor = Just "#FFFFFFCC", borderColor = Nothing}

style :: DDT.DisplayTagStyle
style = DDT.DisplayTagStyle {light = colors, dark = Nothing, borderRadius = Just 8, borderWidth = Nothing, paddingHorizontal = Just 0, paddingVertical = Just 48}

displayTag :: DDT.DisplayTag
displayTag =
  DDT.DisplayTag
    { entityType = DDT.PassEntity,
      id = Id "tag-1",
      label = "Student pass",
      merchantId = Id "merchant",
      merchantOperatingCityId = Id "city",
      style = Just style,
      tag = "STUDENT_PASS",
      createdAt = epoch,
      updatedAt = epoch
    }

rule :: Maybe Text -> Text -> DPass.PassRule
rule key title = DPass.PassRule {key, title, description = "d"}

tests :: TestTree
tests =
  testGroup
    "Display tags"
    [ testCase "a valid tag has no errors" $
        displayTagErrors displayTag @?= [],
      testCase "a tag with no style has no errors" $
        displayTagErrors displayTag {DDT.style = Nothing} @?= [],
      testCase "a tag must be upper snake case" $
        displayTagErrors displayTag {DDT.tag = "student pass"} @?= ["Tag student pass must be upper case words joined by _, like STUDENT_PASS"],
      testCase "a tag can only have letters, digits and _" $
        displayTagErrors displayTag {DDT.tag = "FLASH!"} @?= ["Tag FLASH! can only have the letters A to Z, digits and _"],
      testCase "a tag longer than 20 characters is rejected" $
        displayTagErrors displayTag {DDT.tag = "VERY_LONG_STUDENT_PASS"} @?= ["Tag VERY_LONG_STUDENT_PASS is longer than 20 characters"],
      testCase "a blank label is rejected" $
        displayTagErrors displayTag {DDT.label = "   "} @?= ["Tag label cannot be empty"],
      testCase "a label longer than 30 characters is rejected" $
        length (displayTagErrors displayTag {DDT.label = "Monthly student pass for colleges"}) @?= 1,
      testCase "colours must be hex with 6 or 8 digits" $
        displayTagStyleErrors style {DDT.light = colors {DDT.backgroundColor = Just "green", DDT.borderColor = Just "#12345"}}
          @?= ["light.backgroundColor must be a hex colour like #1A7433 or #1A7433CC", "light.borderColor must be a hex colour like #1A7433 or #1A7433CC"],
      testCase "dark colours are checked too" $
        displayTagStyleErrors style {DDT.dark = Just colors {DDT.textColor = Just "#GGGGGG"}} @?= ["dark.textColor must be a hex colour like #1A7433 or #1A7433CC"],
      testCase "dimensions must be between 0 and 48" $
        displayTagStyleErrors style {DDT.borderWidth = Just (-1), DDT.paddingHorizontal = Just 49}
          @?= ["borderWidth must be between 0 and 48", "paddingHorizontal must be between 0 and 48"],
      testCase "a change can restyle a tag" $
        displayTagChangeErrors displayTag displayTag {DDT.label = "Student", DDT.style = Nothing} @?= [],
      testCase "a change cannot rename a tag or move it to another entity" $
        displayTagChangeErrors displayTag displayTag {DDT.tag = "COLLEGE_PASS", DDT.entityType = DDT.RouteEntity}
          @?= ["tag cannot change, create a new display tag instead", "entityType cannot change, create a new display tag instead"],
      testCase "a change cannot move a tag to another row, merchant or city" $
        displayTagChangeErrors displayTag displayTag {DDT.id = Id "tag-2", DDT.merchantId = Id "other", DDT.merchantOperatingCityId = Id "other-city"}
          @?= ["id cannot change", "merchantId cannot change", "merchantOperatingCityId cannot change"],
      testCase "a change is also checked against the tag rules" $
        displayTagChangeErrors displayTag displayTag {DDT.label = ""} @?= ["Tag label cannot be empty"],
      testCase "a pass rule key is the slug of its key, else of its title" $
        map passRuleKey [rule (Just "No Refunds!") "Anything", rule Nothing "Valid for 30 days", rule (Just "  ") "Show ID"]
          @?= ["no-refunds", "valid-for-30-days", "show-id"]
    ]
