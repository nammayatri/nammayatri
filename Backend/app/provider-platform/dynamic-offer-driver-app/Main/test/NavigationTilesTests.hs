{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | The navigation map tiles endpoint: Cloud CDN prefix signatures, and the tiles file URL built from
-- Disha's @latest.json@.
module NavigationTilesTests (tests) where

import qualified Data.Aeson as A
import Data.Text (Text)
import qualified Data.Text as T
import "dynamic-offer-driver-app" Domain.Action.UI.Route (TilesFetchFailure (..), TilesRelease (..), cdnPrefixSignature, tilesFailureForStatus, tilesFileUrl)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "navigation tiles"
    [ testCase "the signature matches Google's reference algorithm for the same key, prefix and expiry" $
        -- expected value computed with the Python code in Cloud CDN's signed URL docs
        -- (urlsafe_b64encode of the prefix, HMAC-SHA1 with the decoded key, urlsafe_b64encode of the digest)
        cdnPrefixSignature prefix "test-key" testKey 1797161040
          @?= Right "URLPrefix=aHR0cHM6Ly90aWxlcy5leGFtcGxlLmNvbS9iYXNlbWFwL3NvdXRoZXJuLWluZGlhLw==&Expires=1797161040&KeyName=test-key&Signature=0aXpT4_x_H5TQRvZvydVmOcDvno=",
      testCase "a different expiry gives a different signature" $
        assertBool "signatures for two expiries are equal" $
          cdnPrefixSignature prefix "test-key" testKey 1797161040 /= cdnPrefixSignature prefix "test-key" testKey 1797161041,
      testCase "a key that is not base64url is refused, not used" $
        assertBool "a bad key was accepted" $ isLeft' (cdnPrefixSignature prefix "test-key" "not a key!" 1797161040),
      testCase "the signature never contains the key itself" $
        case cdnPrefixSignature prefix "test-key" testKey 1797161040 of
          Left err -> fail (T.unpack err)
          Right sig -> assertBool "the key appears in the signature" $ not (testKey `T.isInfixOf` sig),
      testCase "latest.json gives the file name and version; its other fields are ignored" $
        A.fromJSON latestJson @?= A.Success (TilesRelease {name = "southern-india", version = "20261130T080840Z"}),
      testCase "the tiles file URL is the version folder under the base URL" $
        tilesFileUrl prefix (TilesRelease {name = "southern-india", version = "20261130T080840Z"})
          @?= "https://tiles.example.com/basemap/southern-india/20261130T080840Z/southern-india.pmtiles",
      testCase "a 401 or 403 on latest.json is the CDN refusing the key, not an outage" $ do
        tilesFailureForStatus 403 @?= TilesKeyRefused "HTTP 403"
        tilesFailureForStatus 401 @?= TilesKeyRefused "HTTP 401",
      testCase "other failed answers on latest.json are passing, so the last known version is used" $ do
        tilesFailureForStatus 404 @?= TilesUnavailable "HTTP 404"
        tilesFailureForStatus 500 @?= TilesUnavailable "HTTP 500"
        tilesFailureForStatus 503 @?= TilesUnavailable "HTTP 503"
    ]
  where
    isLeft' = either (const True) (const False)

prefix :: Text
prefix = "https://tiles.example.com/basemap/southern-india/"

-- | A made-up 16-byte key, base64url as Cloud CDN issues them; not a real key, hence the gitleaks allow.
testKey :: Text
testKey = "nZtRohdNF9m3cKM24IcK4w==" -- gitleaks:allow

-- | The shape Disha's tiles build writes.
latestJson :: A.Value
latestJson =
  A.object
    [ "name" A..= ("southern-india" :: Text),
      "version" A..= ("20261130T080840Z" :: Text),
      "url" A..= ("https://storage.googleapis.com/disha-tiles-prod/basemap/southern-india/20261130T080840Z/southern-india.pmtiles" :: Text),
      "bytes" A..= (629780000 :: Int),
      "format" A..= ("pmtiles" :: Text)
    ]
