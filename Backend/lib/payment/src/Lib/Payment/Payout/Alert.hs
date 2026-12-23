-- | Counters that alert rules watch to find payout failures early.
--
--   Every count goes to the shared @generic_counter@, whose one label is a @|@-separated name:
--
--   * @payout_attempt|<merchantId>|<cityId>|<entity>@: a create call to the payout partner starts
--   * @payout_success|<merchantId>|<cityId>|<entity>@: an order changes to a success status
--   * @payout_failed|<stage>|<merchantId>|<cityId>|<entity>|<code>@: an order fails at that stage
--
--   Payouts that never start have no count here: an alert finds them because successes stop.
--   "Lib.Finance.PayoutSettingAlert" (re-exported) counts the likely reason.
--
--   Each part comes from a small fixed set (merchant and city ids, 'EntityName' constructors, the
--   stages below, short partner codes or OTHER), so the number of series stays small.
--   Every failure is also logged under the PAYOUT_FAILED tag with the order id, for a Kibana search.
module Lib.Payment.Payout.Alert
  ( FailureStage (..),
    stageText,
    codeLabel,
    partnerErrorCode,
    classifyCreateError,
    payoutLabel,
    orderLabel,
    statusChangeEvent,
    StatusChangeEvent (..),
    reportPayoutAttempt,
    reportPayoutFailure,
    reportPayoutCallError,
    reportPayoutStatusChange,
    module Reexport,
  )
where

import qualified Data.Char as C
import qualified Data.Text as T
import qualified Kernel.External.Payout.Interface.Types as IPayout
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics, incrementGenericMetrics)
import Kernel.Types.Error (ExternalAPICallError (..), PayoutNotSentError (..))
import Kernel.Utils.Common (Log, logTagError)
import Lib.Finance.PayoutSettingAlert as Reexport
import Lib.Payment.Domain.Types.Common (EntityName)
import Lib.Payment.Domain.Types.PayoutOrder (PayoutOrder, PayoutOrderE (..))
import Lib.Payment.Payout.StatusCheck (isPayoutOrderFailed, isPayoutOrderSuccess)
import Network.HTTP.Types.Status (statusCode)
import Servant.Client (ClientError (..), ResponseF (..))

data FailureStage
  = -- | The partner refused the create call with a client error: nothing was paid.
    CreateRejected
  | -- | The payout interface reports that the call failed before any money moved.
    NotSent
  | -- | The create call failed in another way (timeout, 5xx, our own error): the outcome is unknown.
    CreateError
  | -- | The order reached a failed final status (create answer, webhook, status check or bulk file).
    OrderFailed
  deriving (Show, Eq)

stageText :: FailureStage -> Text
stageText = \case
  CreateRejected -> "create_rejected"
  NotSent -> "not_sent"
  CreateError -> "create_error"
  OrderFailed -> "order_failed"

-- | A plain code (letters, digits, underscore, at most 24 characters) stays, for example U17 or
--   REQUEST_NOT_FOUND; anything else is OTHER. More than three digits is OTHER too: that looks like a
--   reference number, and each new one would add a new series.
codeLabel :: Maybe Text -> Text
codeLabel = \case
  Just c | not (T.null c), T.length c <= 24, T.all (\x -> C.isAlphaNum x || x == '_') c, T.length (T.filter C.isDigit c) <= 3 -> c
  _ -> "OTHER"

-- | The first Juspay-style code (E and two or three digits, for example E07) in an error text.
partnerErrorCode :: Text -> Maybe Text
partnerErrorCode = find isCode . T.split (not . C.isAlphaNum)
  where
    isCode t = case T.uncons t of
      Just ('E', digits) -> T.length digits `elem` [2, 3] && T.all C.isDigit digits
      _ -> False

-- | Stage and partner code of an exception thrown by the partner create call.
classifyCreateError :: SomeException -> (FailureStage, Maybe Text)
classifyCreateError e
  | Just (PayoutNotSent _) <- fromException e = (NotSent, code)
  | Just (extErr :: ExternalAPICallError) <- fromException e, isClientRefusal extErr.clientError = (CreateRejected, code)
  | otherwise = (CreateError, code)
  where
    code = partnerErrorCode (show e)
    isClientRefusal = \case
      FailureResponse _ resp ->
        let status = statusCode (responseStatusCode resp)
         in status >= 400 && status < 500 && status `notElem` [408, 409]
      _ -> False

-- | The part of a name that says whose payout it is: @<merchantId>|<merchantOperatingCityId>|<entity>@.
payoutLabel :: Text -> Maybe Text -> Maybe EntityName -> Text
payoutLabel merchantId mbCityId mbEntityName = key [merchantId, fromMaybe "UNKNOWN" mbCityId, maybe "UNKNOWN" show mbEntityName]

orderLabel :: PayoutOrder -> Text
orderLabel order = payoutLabel order.merchantId order.merchantOperatingCityId order.entityName

key :: [Text] -> Text
key = T.intercalate "|"

reportPayoutAttempt :: (CoreMetrics m) => Text -> m ()
reportPayoutAttempt label = incrementGenericMetrics $ key ["payout_attempt", label]

-- | Count one failure and log it with its order id. Never throws: an error here would replace the
--   payout's own error, or stop the payout steps that follow. A plain catch, because 'withTryCatch'
--   logs what it catches and so would throw again when logging is what failed.
reportPayoutFailure :: (MonadCatch m, CoreMetrics m, Log m) => FailureStage -> Text -> Maybe Text -> Text -> m ()
reportPayoutFailure stage label mbCode orderId = handleAny (const $ pure ()) $ do
  let code = codeLabel mbCode
  incrementGenericMetrics $ key ["payout_failed", stageText stage, label, code]
  logTagError "PAYOUT_FAILED" $ key [stageText stage, label, code, orderId]

-- | Count a failed partner create call.
reportPayoutCallError :: (MonadCatch m, CoreMetrics m, Log m) => Text -> Text -> SomeException -> m ()
reportPayoutCallError label orderId err = do
  let (stage, mbCode) = classifyCreateError err
  reportPayoutFailure stage label mbCode orderId

data StatusChangeEvent = BecameSuccess | BecameFailed | NoEvent
  deriving (Show, Eq)

-- | Only a change counts, so a repeated webhook with the same status does not count twice.
statusChangeEvent :: IPayout.PayoutOrderStatus -> IPayout.PayoutOrderStatus -> StatusChangeEvent
statusChangeEvent old new
  | isPayoutOrderSuccess new && not (isPayoutOrderSuccess old) = BecameSuccess
  | isPayoutOrderFailed new && not (isPayoutOrderFailed old) = BecameFailed
  | otherwise = NoEvent

reportPayoutStatusChange ::
  (MonadCatch m, CoreMetrics m, Log m) =>
  Text -> -- payoutLabel
  Maybe Text -> -- partner code
  Text -> -- order id
  IPayout.PayoutOrderStatus -> -- old
  IPayout.PayoutOrderStatus -> -- new
  m ()
reportPayoutStatusChange label mbCode orderId old new = case statusChangeEvent old new of
  BecameSuccess -> incrementGenericMetrics $ key ["payout_success", label]
  BecameFailed -> reportPayoutFailure OrderFailed label mbCode orderId
  NoEvent -> pure ()
