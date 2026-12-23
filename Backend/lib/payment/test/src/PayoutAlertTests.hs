module PayoutAlertTests (payoutAlertTests) where

import qualified Kernel.External.Payout.Juspay.Types.Payout as Juspay
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InternalError, InvalidRequest), PayoutNotSentError (..))
import qualified Lib.Payment.Domain.Types.Common as DCommon
import Lib.Payment.Payout.Alert
import Test.Tasty
import Test.Tasty.HUnit

payoutAlertTests :: TestTree
payoutAlertTests =
  testGroup
    "Payout failure alert counters (Lib.Payment.Payout.Alert)"
    [ testGroup
        "codeLabel keeps the label set small"
        [ testCase "a short partner code stays" $ codeLabel (Just "E07") @?= "E07",
          testCase "an underscore code stays" $ codeLabel (Just "NOT_SENT") @?= "NOT_SENT",
          testCase "no code is OTHER" $ codeLabel Nothing @?= "OTHER",
          testCase "an empty code is OTHER" $ codeLabel (Just "") @?= "OTHER",
          testCase "free text is OTHER" $ codeLabel (Just "Invalid account") @?= "OTHER",
          testCase "a longer word code stays" $ codeLabel (Just "REQUEST_NOT_FOUND") @?= "REQUEST_NOT_FOUND",
          testCase "a code of 24 characters stays" $ codeLabel (Just "ABCDEFGHIJKLMNOPQRSTUVWX") @?= "ABCDEFGHIJKLMNOPQRSTUVWX",
          testCase "a code of 25 characters is OTHER" $ codeLabel (Just "ABCDEFGHIJKLMNOPQRSTUVWXY") @?= "OTHER",
          testCase "three digits stay" $ codeLabel (Just "E123") @?= "E123",
          testCase "a reference number is OTHER" $ codeLabel (Just "TXN12345") @?= "OTHER"
        ],
      testGroup
        "partnerErrorCode finds the Juspay code in an error text"
        [ testCase "code in a JSON body" $
            partnerErrorCode "statusCode = 401, body = {\"error_code\":\"E07\",\"error_message\":\"Unauthorized\"}" @?= Just "E07",
          testCase "three digit code" $ partnerErrorCode "failed with E123 today" @?= Just "E123",
          testCase "no code" $ partnerErrorCode "connection timeout" @?= Nothing,
          testCase "E inside a word is not a code" $ partnerErrorCode "ERROR07 and EXE12" @?= Nothing,
          testCase "four digits is not a code" $ partnerErrorCode "E1234" @?= Nothing
        ],
      testGroup
        "classifyCreateError"
        [ testCase "not sent" $
            classifyCreateError (toException (PayoutNotSent "no access")) @?= (NotSent, Nothing),
          testCase "an internal error carries its code" $
            classifyCreateError (toException (InternalError "statusCode = 404, E09 order not found")) @?= (CreateError, Just "E09"),
          testCase "an unrelated error is a create error" $
            classifyCreateError (toException (InvalidRequest "VPA missing")) @?= (CreateError, Nothing)
        ],
      testGroup
        "statusChangeEvent counts only a change"
        [ testCase "initiated to success" $ statusChangeEvent Juspay.INITIATED Juspay.SUCCESS @?= BecameSuccess,
          testCase "initiated to failure" $ statusChangeEvent Juspay.INITIATED Juspay.FAILURE @?= BecameFailed,
          testCase "pending to fulfillment failure" $ statusChangeEvent Juspay.INITIATED Juspay.FULFILLMENTS_FAILURE @?= BecameFailed,
          testCase "repeated failure webhook" $ statusChangeEvent Juspay.FAILURE Juspay.FAILURE @?= NoEvent,
          testCase "failure to another failed status" $ statusChangeEvent Juspay.FAILURE Juspay.FULFILLMENTS_FAILURE @?= NoEvent,
          testCase "repeated success webhook" $ statusChangeEvent Juspay.SUCCESS Juspay.FULFILLMENTS_SUCCESSFUL @?= NoEvent,
          testCase "still initiated" $ statusChangeEvent Juspay.INITIATED Juspay.INITIATED @?= NoEvent,
          testCase "failure later reported as success" $ statusChangeEvent Juspay.FAILURE Juspay.SUCCESS @?= BecameSuccess
        ],
      testGroup
        "labels"
        [ testCase "stage names" $ map stageText [CreateRejected, NotSent, CreateError, OrderFailed] @?= ["create_rejected", "not_sent", "create_error", "order_failed"],
          testCase "merchant, city and payout type" $ payoutLabel "m1" (Just "c1") (Just DCommon.RIDE_OFFER_CASHBACK) @?= "m1|c1|RIDE_OFFER_CASHBACK",
          testCase "no city and no payout type" $ payoutLabel "m1" Nothing Nothing @?= "m1|UNKNOWN|UNKNOWN"
        ],
      testGroup
        "settingState tells a missing setting from a switched-off one"
        [ testCase "no row" $ settingState [] @?= Just SettingMissing,
          testCase "every row disabled" $ settingState [False, False] @?= Just SettingSwitchedOff,
          testCase "one row enabled" $ settingState [False, True] @?= Nothing
        ]
    ]
