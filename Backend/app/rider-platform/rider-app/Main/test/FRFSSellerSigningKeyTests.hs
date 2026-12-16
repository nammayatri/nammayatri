{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module FRFSSellerSigningKeyTests (tests) where

import qualified "cryptonite" Crypto.Error as Crypto
import qualified "cryptonite" Crypto.PubKey.Ed25519 as Ed25519
import qualified Data.ByteString as BS
import qualified "base64-bytestring" Data.ByteString.Base64 as B64
import qualified Data.Text.Encoding as TE
import Kernel.Types.Base64 (Base64 (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import "rider-app" Tools.OndcOnboarding (signRequestId, signingSeed)
import Prelude

tests :: TestTree
tests =
  testGroup
    "FRFS seller signing key"
    [ testCase "a base64 32-byte seed is taken, whitespace around it ignored" $
        signingSeed (" " <> b64 seed <> "\n") @?= Just (Base64 seed),
      testCase "Go's 64-byte key and non-base64 text are refused" $
        (signingSeed (b64 (seed <> seed)), signingSeed "not base64!") @?= (Nothing, Nothing),
      testCase "what the seed signs verifies under its own public key, not another's" $ do
        let Just key = signingSeed (b64 seed)
            Right sig = TE.encodeUtf8 <$> signRequestId key "metrobox.example/kmrl"
            verifies s = Ed25519.verify (Ed25519.toPublic (secret s)) ("metrobox.example/kmrl" :: BS.ByteString) (signature sig)
        assertBool "own key" (verifies seed)
        assertBool "other key" (not (verifies (BS.replicate 32 9)))
    ]
  where
    seed = BS.pack [1 .. 32]
    b64 = TE.decodeUtf8 . B64.encode
    secret = Crypto.throwCryptoError . Ed25519.secretKey
    signature = Crypto.throwCryptoError . Ed25519.signature . B64.decodeLenient
