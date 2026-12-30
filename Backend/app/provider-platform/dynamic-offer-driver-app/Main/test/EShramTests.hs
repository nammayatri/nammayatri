{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | The UAN registration on eShram: the occupation sent for a vehicle, how long a launch link and a
-- pending registration last, and the escaping of the web pages.
module EShramTests (tests) where

import qualified Data.Text as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import "dynamic-offer-driver-app" Domain.Types.EShramRegistration (RegistrationStatus (..))
import "beckn-spec" Domain.Types.VehicleCategory (VehicleCategory (..))
import "dynamic-offer-driver-app" SharedLogic.EShram.Page (PageButton (..), formPostPage, messagePage)
import "dynamic-offer-driver-app" SharedLogic.EShram.Registration (isLaunchLinkValid, occupationCode, registrationStatusAt)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "eshram"
    [ testCase "an auto driver's occupation" $
        occupationCode AUTO_CATEGORY @?= Just "8321.0101",
      testCase "an e-rickshaw has no occupation code" $
        occupationCode TOTO @?= Nothing,
      testCase "a new launch link opens" $
        isLaunchLinkValid (after 9) start Nothing @?= True,
      testCase "a launch link expires after 10 minutes" $
        isLaunchLinkValid (after 10) start Nothing @?= False,
      testCase "a launch link opens once" $
        isLaunchLinkValid (after 1) start (Just start) @?= False,
      testCase "a registration waits 30 minutes for its result" $
        registrationStatusAt (after 29) start PENDING @?= PENDING,
      testCase "then it is shown as failed" $
        registrationStatusAt (after 30) start PENDING @?= FAILED,
      testCase "a registered one stays registered" $
        registrationStatusAt (after 60) start REGISTERED @?= REGISTERED,
      testCase "form values are escaped" $ do
        let html = formPostPage "t" "b" (PageButton "go" "https://example.com/?a=1&b=2") [("state", "\"><script>x</script>")]
        assertBool "no raw markup from a value" $ not ("<script>x" `T.isInfixOf` html)
        assertBool "the escaped value is there" $ "value=\"&quot;&gt;&lt;script&gt;x&lt;/script&gt;\"" `T.isInfixOf` html
        assertBool "the escaped url is there" $ "action=\"https://example.com/?a=1&amp;b=2\"" `T.isInfixOf` html,
      testCase "a message page without a button has no link" $
        assertBool "no link" $ not ("<a " `T.isInfixOf` messagePage "t" "b" Nothing)
    ]
  where
    start = UTCTime (fromGregorian 2026 1 1) 0
    after minutes = addUTCTime (minutes * 60) start
