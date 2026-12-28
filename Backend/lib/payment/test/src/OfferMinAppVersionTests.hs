module OfferMinAppVersionTests (offerMinAppVersionTests) where

import Kernel.Prelude
import Kernel.Types.Version (DeviceType (..), Version (..))
import Lib.Payment.Domain.Action (RiderAppVersion (..), isVersionText, passesMinAppVersion)
import Lib.Payment.Domain.Types.Offer (MinAppVersions (..))
import Test.Tasty
import Test.Tasty.HUnit

offerMinAppVersionTests :: TestTree
offerMinAppVersionTests =
  testGroup
    "Offer minimum app version (Lib.Payment.Domain.Action)"
    [ ruleTests,
      osTests,
      malformedCutoffTests,
      versionTextTests
    ]

version :: Int -> Int -> Int -> Version
version major minor maintenance = Version {major, minor, maintenance, preRelease = Nothing, build = Nothing}

android :: Maybe (Int, Int, Int) -> Maybe (Int, Int, Int) -> RiderAppVersion
android = rider (Just ANDROID)

ios :: Maybe (Int, Int, Int) -> Maybe (Int, Int, Int) -> RiderAppVersion
ios = rider (Just IOS)

rider :: Maybe DeviceType -> Maybe (Int, Int, Int) -> Maybe (Int, Int, Int) -> RiderAppVersion
rider osType sdk bundle =
  RiderAppVersion
    { osType,
      sdkVersion = (\(a, b, c) -> version a b c) <$> sdk,
      bundleVersion = (\(a, b, c) -> version a b c) <$> bundle
    }

noCutoff :: MinAppVersions
noCutoff = MinAppVersions Nothing Nothing Nothing Nothing

androidCutoff :: MinAppVersions
androidCutoff = noCutoff {androidSdkVersion = Just "3.3.32", androidBundleVersion = Just "2.0.100"}

bothCutoff :: MinAppVersions
bothCutoff = androidCutoff {iosSdkVersion = Just "3.3.155", iosBundleVersion = Just "2.0.86"}

ruleTests :: TestTree
ruleTests =
  testGroup
    "SDK decides first, the bundle breaks a tie"
    [ testCase "equal passes" $ passesMinAppVersion (android (Just (3, 3, 32)) (Just (2, 0, 100))) androidCutoff @?= True,
      testCase "same SDK, newer bundle passes" $ passesMinAppVersion (android (Just (3, 3, 32)) (Just (2, 0, 101))) androidCutoff @?= True,
      testCase "same SDK, older bundle fails" $ passesMinAppVersion (android (Just (3, 3, 32)) (Just (2, 0, 98))) androidCutoff @?= False,
      testCase "same SDK, bundle 0.0.0 fails" $ passesMinAppVersion (android (Just (3, 3, 32)) (Just (0, 0, 0))) androidCutoff @?= False,
      testCase "newer SDK passes with any bundle" $ passesMinAppVersion (android (Just (3, 3, 33)) (Just (0, 0, 0))) androidCutoff @?= True,
      testCase "newer SDK major passes" $ passesMinAppVersion (android (Just (4, 0, 0)) (Just (0, 0, 0))) androidCutoff @?= True,
      testCase "older SDK fails with any bundle" $ passesMinAppVersion (android (Just (3, 3, 31)) (Just (9, 9, 999))) androidCutoff @?= False,
      testCase "missing bundle fails" $ passesMinAppVersion (android (Just (3, 3, 32)) Nothing) androidCutoff @?= False,
      testCase "missing SDK fails" $ passesMinAppVersion (android Nothing (Just (2, 0, 100))) androidCutoff @?= False,
      testCase "no cutoff passes" $ passesMinAppVersion (android Nothing Nothing) noCutoff @?= True
    ]

osTests :: TestTree
osTests =
  testGroup
    "Each OS has its own cutoff"
    [ testCase "iOS rider passes an Android-only cutoff" $ passesMinAppVersion (ios (Just (1, 0, 0)) (Just (0, 0, 0))) androidCutoff @?= True,
      testCase "iOS equal passes" $ passesMinAppVersion (ios (Just (3, 3, 155)) (Just (2, 0, 86))) bothCutoff @?= True,
      testCase "iOS older bundle fails" $ passesMinAppVersion (ios (Just (3, 3, 155)) (Just (2, 0, 85))) bothCutoff @?= False,
      testCase "Android uses the Android cutoff when both are set" $ passesMinAppVersion (android (Just (3, 3, 32)) (Just (2, 0, 100))) bothCutoff @?= True,
      testCase "unknown OS fails when a cutoff is set" $ passesMinAppVersion (rider Nothing (Just (9, 9, 9)) (Just (9, 9, 9))) androidCutoff @?= False,
      testCase "unknown OS passes when no cutoff is set" $ passesMinAppVersion (rider Nothing Nothing Nothing) noCutoff @?= True
    ]

malformedCutoffTests :: TestTree
malformedCutoffTests =
  testGroup
    "A malformed cutoff withholds the offer"
    [ testCase "half-filled pair" $ passesMinAppVersion (android (Just (9, 9, 9)) (Just (9, 9, 9))) noCutoff {androidSdkVersion = Just "3.3.32"} @?= False,
      testCase "not x.y.z" $ passesMinAppVersion (android (Just (9, 9, 9)) (Just (9, 9, 9))) noCutoff {androidSdkVersion = Just "3.3", androidBundleVersion = Just "2.0.100"} @?= False,
      testCase "part that overflows Int" $
        passesMinAppVersion (android (Just (1, 0, 0)) (Just (1, 0, 0))) noCutoff {androidSdkVersion = Just "18446744073709551616.0.0", androidBundleVersion = Just "0.0.0"} @?= False
    ]

versionTextTests :: TestTree
versionTextTests =
  testGroup
    "isVersionText"
    [ testCase "accepts x.y.z" $ map isVersionText ["3.3.32", "0.0.0", "2.0.100", "999999999.0.0"] @?= [True, True, True, True],
      testCase "rejects other shapes" $
        map isVersionText ["3", "3.3", "3.3.32.1", "v3.3.32", "3.3.a", "3.3.32-beta", "3..32", "", "1234567890.0.0"] @?= replicate 9 False
    ]
