{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The request of a driver's partial-payment dispute: the customer paid less than the fare, and the
--   screenshot shows the payment. Like the RC takeover photo, the screenshot is base64 in the JSON body.
module Domain.Types.PaymentDispute
  ( PaymentDisputeReq (..),
    parseAmount,
  )
where

import Data.Aeson (withObject, (.:), (.:?))
import qualified Data.Scientific as Sci
import qualified Data.Text as T
import IssueManagement.Domain.Types.Issue.IssueOption (IssueOption)
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney (..))
import Kernel.Types.Id (Id)
import qualified Text.Show

data PaymentDisputeReq = PaymentDisputeReq
  { -- | base64 JPEG, PNG or WebP; a data: URI prefix is allowed. Its type is read from its bytes.
    image :: Text,
    amountReceived :: HighPrecMoney,
    note :: Maybe Text,
    -- | The option the driver came from (Help → Fare → customer paid less): the ticket is filed under it. Must be
    --   an active option of the ride's city.
    optionId :: Id IssueOption
  }
  deriving stock (Eq, Generic)
  deriving anyclass (ToJSON, ToSchema)

-- | Never shows the image: it is a base64 screenshot of a payment.
instance Show PaymentDisputeReq where
  show req = "PaymentDisputeReq {amountReceived = " <> show req.amountReceived <> ", note = " <> show req.note <> ", optionId = " <> show req.optionId <> "}"

instance FromJSON PaymentDisputeReq where
  parseJSON = withObject "PaymentDisputeReq" $ \o -> do
    image <- o .: "image"
    rawAmount <- o .: "amountReceived"
    amountReceived <- maybe (fail "amountReceived must be a number with at most two decimal places") pure (parseAmount rawAmount)
    note <- (>>= nonBlank) <$> o .:? "note"
    optionId <- o .: "optionId"
    pure PaymentDisputeReq {..}
    where
      nonBlank t = let s = T.strip t in if T.null s then Nothing else Just s

-- | An amount with at most two decimal places, read exactly. Not through Double, as HighPrecMoney's own
--   FromJSON does: 80.1 as a Double is 80.0999..., which is what the ticket would show. Read as a bounded
--   count of paise, so a number like 1e1000000 is refused without being expanded.
parseAmount :: Sci.Scientific -> Maybe HighPrecMoney
parseAmount raw = do
  paise <- Sci.toBoundedInteger @Int (raw * 100)
  pure . HighPrecMoney $ toRational paise / 100
