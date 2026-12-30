{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.WalletHelp where

import qualified API.Types.UI.DriverWallet
import Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Time
import qualified Domain.Types.TranslationKey
import qualified Domain.Types.WalletHelpRequest
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Utils.TH
import Servant
import Tools.Auth

data WalletHelpAction
  = ADD_MONEY
  | CHECK_AGAIN
  | OPEN_HISTORY
  | SEND_TO_SUPPORT
  | SEE_REQUEST
  | WITHDRAW
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpAnswerRes = WalletHelpAnswerRes
  { balance :: Kernel.Prelude.Maybe WalletHelpBalance,
    body :: [Domain.Types.TranslationKey.TranslatedText],
    currency :: Kernel.Types.Common.Currency,
    details :: [WalletHelpDetail],
    headline :: Domain.Types.TranslationKey.TranslatedText,
    nextStep :: Kernel.Prelude.Maybe WalletHelpNextStep,
    question :: WalletHelpQuestion,
    questionText :: Domain.Types.TranslationKey.TranslatedText,
    related :: [API.Types.UI.DriverWallet.WalletTransactionHistoryItem],
    relatedTitle :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    request :: Kernel.Prelude.Maybe WalletHelpRequestItem,
    unsure :: Kernel.Prelude.Bool,
    unsureText :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpBalance = WalletHelpBalance
  { after :: Kernel.Types.Common.HighPrecMoney,
    amount :: Kernel.Types.Common.HighPrecMoney,
    before :: Kernel.Types.Common.HighPrecMoney,
    change :: WalletHelpChange,
    note :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpChange
  = WENT_OUT
  | CAME_IN
  | WAITING
  | FAILED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpDetail = WalletHelpDetail
  { amount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    isTotal :: Kernel.Prelude.Bool,
    label :: Domain.Types.TranslationKey.TranslatedText,
    value :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpGeneralRes = WalletHelpGeneralRes {questions :: [WalletHelpQuestionItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpLineRes = WalletHelpLineRes
  { balanceAfter :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Types.Common.Currency,
    line :: API.Types.UI.DriverWallet.WalletTransactionHistoryItem,
    questions :: [WalletHelpQuestionItem],
    reason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpNextStep = WalletHelpNextStep {action :: WalletHelpAction, amount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney, text :: Domain.Types.TranslationKey.TranslatedText}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpQuestion
  = DEDUCTED_WHY
  | DEDUCTED_MORE_THAN_ONCE
  | DONT_RECOGNISE
  | DEBITED_DUES_STILL_SHOWING
  | AMOUNT_DIFFERENT
  | TOWARDS_SUBSCRIPTION_DUES
  | BALANCE_NEGATIVE
  | REDUCED_AFTER_LAUNCH
  | CREDITED_WHY
  | PAYMENT_NOT_UPDATED
  | LESS_CREDIT_THAN_PAID
  | REFUND_TO_WALLET
  | CREDIT_DUES_NOT_REDUCED
  | CREDITED_MORE_THAN_ONCE
  | MONEY_NOT_REACHED_UPI
  | WHEN_WILL_MONEY_COME
  | WHY_PAYMENT_FAILED
  | REQUEST_STATUS
  | NOT_IN_LIST
  | HOW_BALANCE_CALCULATED
  | HOW_ADD_MONEY
  | HOW_WITHDRAW
  | HOW_DUES_ADJUSTED
  | WALLET_PAYS_DUES
  | BALANCE_INSUFFICIENT
  | WHAT_IF_NEGATIVE
  | HOW_CHECK_TRANSACTIONS
  | PARTIAL_PAYMENT
  | HOW_AUTOPAY_WORKS
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data WalletHelpQuestionItem = WalletHelpQuestionItem {question :: WalletHelpQuestion, text :: Domain.Types.TranslationKey.TranslatedText}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpRequestItem = WalletHelpRequestItem
  { lineRef :: Kernel.Prelude.Text,
    note :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    problem :: Domain.Types.WalletHelpRequest.WalletHelpProblem,
    question :: WalletHelpQuestion,
    questionText :: Domain.Types.TranslationKey.TranslatedText,
    replyChannel :: Domain.Types.WalletHelpRequest.WalletHelpReplyChannel,
    replyDueAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    requestId :: Kernel.Prelude.Text,
    requestNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    sentAt :: Data.Time.UTCTime,
    stage :: WalletHelpRequestStage
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpRequestStage
  = SENT
  | CHECKING
  | REPLIED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpRequestsRes = WalletHelpRequestsRes {requests :: [WalletHelpRequestItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpSupportReq = WalletHelpSupportReq
  { lineRef :: Kernel.Prelude.Text,
    note :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    problem :: Domain.Types.WalletHelpRequest.WalletHelpProblem,
    question :: WalletHelpQuestion,
    replyChannel :: Domain.Types.WalletHelpRequest.WalletHelpReplyChannel
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletHelpSupportRes = WalletHelpSupportRes {alreadySent :: Kernel.Prelude.Bool, request :: WalletHelpRequestItem}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum (''WalletHelpQuestion))
