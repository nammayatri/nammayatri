{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module CancellationReasonTemplateTests (tests) where

import qualified Data.Text as T
import Data.Time (UTCTime (..), fromGregorian)
import "rider-app" Domain.Types.CancellationReasonTemplate (CancellationReasonTemplate (..))
import "rider-app" Domain.Types.Extra.CancellationReasonTemplate
import Domain.Types.ServiceTierType (ServiceTierType (..))
import Kernel.Types.Id (Id (..))
import "rider-app" SharedLogic.CancellationReasonTemplate
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Prelude

epoch :: UTCTime
epoch = UTCTime (fromGregorian 2026 1 1) 0

item :: T.Text -> [T.Text] -> CancellationReasonItem
item c fs = CancellationReasonItem {code = c, iconUrl = "https://cdn/" <> c <> ".png", fixes = fs}

row :: T.Text -> ServiceTierType -> [CancellationReasonItem] -> CancellationReasonTemplate
row rowId vehicle rs =
  CancellationReasonTemplate
    { id = Id rowId,
      merchantId = Id "m1",
      merchantOperatingCityId = Id "city1",
      vehicleServiceTier = vehicle,
      reasons = rs,
      createdAt = epoch,
      updatedAt = epoch
    }

validReasons :: [CancellationReasonItem]
validReasons = [item "WAIT_TIME_TOO_LONG" ["MESSAGE_DRIVER"], item "OTHER" []]

hasError :: [T.Text] -> Bool
hasError = not . null

tests :: TestTree
tests =
  testGroup
    "CancellationReasonTemplate"
    [ testGroup
        "cancellationReasonTemplateErrors"
        [ testCase "validRowHasNoErrors" $
            cancellationReasonTemplateErrors [] (row "r1" HATCHBACK validReasons) @?= [],
          testCase "emptyReasonsRejected" $
            assertBool "empty list must be rejected" (hasError (cancellationReasonTemplateErrors [] (row "r1" HATCHBACK []))),
          testCase "missingOtherRejected" $
            assertBool "OTHER is required" (hasError (cancellationReasonTemplateErrors [] (row "r1" HATCHBACK [item "WAIT_TIME_TOO_LONG" []]))),
          testCase "lowercaseOtherDoesNotCount" $
            assertBool "only the exact code OTHER counts" (hasError (cancellationReasonTemplateErrors [] (row "r1" HATCHBACK [item "other" []]))),
          testCase "duplicateCodeRejected" $
            assertBool "duplicate code" (hasError (cancellationReasonTemplateErrors [] (row "r1" HATCHBACK (validReasons <> [item "OTHER" []])))),
          testCase "blankCodeRejected" $
            assertBool "blank code" (hasError (cancellationReasonTemplateErrors [] (row "r1" HATCHBACK (item "  " [] : validReasons)))),
          testCase "blankIconRejected" $
            assertBool "blank icon" (hasError (cancellationReasonTemplateErrors [] (row "r1" HATCHBACK ((item "DRIVER_WAS_RUDE" []) {iconUrl = " "} : validReasons)))),
          testCase "duplicateFixInReasonRejected" $
            assertBool "duplicate fix" (hasError (cancellationReasonTemplateErrors [] (row "r1" HATCHBACK (item "DRIVER_WAS_RUDE" ["CALL_DRIVER", "CALL_DRIVER"] : validReasons)))),
          testCase "duplicateRowForSameVehicleRejected" $
            assertBool "same city and vehicle" (hasError (cancellationReasonTemplateErrors [row "r0" HATCHBACK validReasons] (row "r1" HATCHBACK validReasons))),
          testCase "sameRowIsNotItsOwnDuplicate" $
            cancellationReasonTemplateErrors [row "r1" HATCHBACK validReasons] (row "r1" HATCHBACK validReasons) @?= [],
          testCase "otherVehicleRowIsNotADuplicate" $
            cancellationReasonTemplateErrors [row "r0" SEDAN validReasons] (row "r1" HATCHBACK validReasons) @?= [],
          testCase "codeContainingWordsLikeExtraOrPickupAccepted" $
            cancellationReasonTemplateErrors [] (row "r1" HATCHBACK [item "DRIVER_ASKED_EXTRA_STOP" ["CALL_DRIVER"], item "PICKUP_POINT_UNSAFE" [], item "OTHER" []]) @?= [],
          testCase "blankFixNameRejected" $
            assertBool "blank fix" (hasError (cancellationReasonTemplateErrors [] (row "r1" HATCHBACK (item "DRIVER_WAS_RUDE" [" "] : validReasons)))),
          testCase "fixNameTheAppDoesNotKnowIsAccepted" $
            cancellationReasonTemplateErrors [] (row "r1" HATCHBACK (item "DRIVER_WAS_RUDE" ["REPORT_TO_SUPPORT"] : validReasons)) @?= [],
          testCase "newCodeWithoutKeywordAccepted" $
            cancellationReasonTemplateErrors [] (row "r1" HATCHBACK (item "DRIVER_WAS_RUDE" ["SAFETY_HELP", "FIND_ANOTHER_DRIVER"] : validReasons)) @?= []
        ],
      testGroup
        "cancellationReasonTemplateWarnings"
        [ testCase "knownFixesGiveNoWarning" $
            cancellationReasonTemplateWarnings (row "r1" HATCHBACK [item "DRIVER_NOT_MOVING" ["CALL_DRIVER", "FIND_ANOTHER_DRIVER"], item "OTHER" []]) @?= [],
          testCase "unknownFixGivesAWarningNamingIt" $
            assertBool
              "warning names the fix"
              (any (T.isInfixOf "REPORT_TO_SUPPORT") (cancellationReasonTemplateWarnings (row "r1" HATCHBACK [item "DRIVER_WAS_RUDE" ["REPORT_TO_SUPPORT"], item "OTHER" []])))
        ],
      testGroup
        "pickTemplate"
        [ testCase "pickExactVehicle" $
            fmap (.id) (pickTemplate HATCHBACK [row "r0" SEDAN validReasons, row "r1" HATCHBACK validReasons]) @?= Just (Id "r1"),
          testCase "pickNothingWhenNoRowForVehicle" $
            fmap (.id) (pickTemplate AUTO_RICKSHAW [row "r0" SEDAN validReasons]) @?= Nothing,
          testCase "pickNothingWhenNoRows" $
            fmap (.id) (pickTemplate SEDAN []) @?= Nothing
        ]
    ]
