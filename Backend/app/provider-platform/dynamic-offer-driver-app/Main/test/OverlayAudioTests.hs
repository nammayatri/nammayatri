{-# LANGUAGE PackageImports #-}

-- | Which spoken lines and audio links an overlay can be saved with, and what its push carries for the app to play.
module OverlayAudioTests (tests) where

import qualified "dynamic-offer-driver-app" API.Types.Dashboard.AppManagement.Overlay as DAO
import Data.Aeson (Value (Null), object, toJSON, (.=))
import Data.Text (Text)
import qualified Data.Text as T
import "dynamic-offer-driver-app" Domain.Action.Dashboard.AppManagement.Overlay (overlayAudioErrors)
import qualified "dynamic-offer-driver-app" Domain.Types.Overlay as DOverlay
import Kernel.External.Types (Language (KANNADA))
import Kernel.Types.Id (Id (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import "dynamic-offer-driver-app" Tools.Notifications (OverlayAudioEntityData (..), mkOverlayAudioEntityData)
import Prelude

tests :: TestTree
tests = testGroup "overlay audio" [savedAudio, overlayPush]

savedAudio :: TestTree
savedAudio =
  testGroup
    "what can be saved"
    [ testCase "no audio" $
        errorsFor Nothing Nothing @?= [],
      testCase "a line without audio yet" $
        errorsFor (Just spokenLine) Nothing @?= [],
      testCase "a line with its audio" $
        errorsFor (Just spokenLine) (Just audioLink) @?= [],
      testCase "audio without the line it was generated from" $
        errorsFor Nothing (Just audioLink) @?= ["KANNADA: audioUrl needs the audioText it was generated from"],
      testCase "a link that isn't https" $
        errorsFor (Just spokenLine) (Just "http://assets.example.com/a.mp3") @?= ["KANNADA: audioUrl must be an https link"],
      testCase "a blank line" $
        errorsFor (Just "  ") Nothing @?= ["KANNADA: audioText is empty"],
      testCase "a line with a placeholder" $
        errorsFor (Just "You cancelled {#actionCount#} rides") Nothing @?= ["KANNADA: audioText can't have a {#placeholder#}"],
      testCase "the longest line" $
        errorsFor (Just (T.replicate 200 "ಕ")) Nothing @?= [],
      testCase "a line one character too long" $
        errorsFor (Just (T.replicate 201 "ಕ")) Nothing @?= ["KANNADA: audioText is longer than 200 characters"]
    ]
  where
    errorsFor audioText audioUrl =
      overlayAudioErrors
        DAO.OverlayContent
          { language = KANNADA,
            title = Just "Title",
            description = Nothing,
            okButtonText = Nothing,
            cancelButtonText = Nothing,
            audioText = audioText,
            audioUrl = audioUrl
          }

overlayPush :: TestTree
overlayPush =
  testGroup
    "overlay push"
    [ testCase "no audio saved: nothing to play" $
        mkOverlayAudioEntityData (overlayWith Nothing Nothing) @?= Nothing,
      testCase "only a line saved: nothing to play" $
        mkOverlayAudioEntityData (overlayWith (Just spokenLine) Nothing) @?= Nothing,
      testCase "audio saved: the link and its line" $
        (toJSON <$> mkOverlayAudioEntityData (overlayWith (Just spokenLine) (Just audioLink)))
          @?= Just (object ["audioUrl" .= audioLink, "audioText" .= spokenLine]),
      testCase "a missing line is left out, not sent as null" $
        toJSON OverlayAudioEntityData {audioUrl = audioLink, audioText = Nothing} @?= object ["audioUrl" .= audioLink]
    ]

spokenLine, audioLink :: Text
spokenLine = "You are cancelling too many rides"
audioLink = "https://assets.example.com/behaviour-audio/KANNADA/a.mp3"

overlayWith :: Maybe Text -> Maybe Text -> DOverlay.Overlay
overlayWith audioText audioUrl =
  DOverlay.Overlay
    { id = Id "overlay-1",
      merchantId = Id "merchant-1",
      merchantOperatingCityId = Id "city-1",
      overlayKey = "EXTRA_FARE_NUDGE",
      language = KANNADA,
      udf1 = Nothing,
      title = Just "Title",
      description = Nothing,
      secondaryActions2 = Nothing,
      imageUrl = Nothing,
      okButtonText = Nothing,
      cancelButtonText = Nothing,
      actions = [],
      actions2 = [],
      link = Nothing,
      method = Nothing,
      reqBody = Null,
      endPoint = Nothing,
      delay = Nothing,
      contactSupportNumber = Nothing,
      toastMessage = Nothing,
      secondaryActions = Nothing,
      socialMediaLinks = Nothing,
      vehicleCategory = Nothing,
      showPushNotification = Nothing,
      audioText = audioText,
      audioUrl = audioUrl
    }
