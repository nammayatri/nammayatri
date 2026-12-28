module IssueManagement.Common.XyneFormField
  ( XyneFormField (..),
    xyneFormFields,
  )
where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Kernel.Prelude

-- | A field on the Xyne ticket form that we fill when a ticket is created.
data XyneFormField
  = -- | Support-bot label (CREATE_TICKET, CLOSED, FEEDBACK_TICKET, RIDE_END_FEEDBACK).
    BotLabel Text
  | CustomerRating Int
  | AirportType Text
  | IsScheduled Bool
  | -- | The booking a ticket is about when it has no ride yet.
    BookingId Text
  deriving (Show, Eq)

-- | The field's label on the Xyne form and its value.
toLabelAndValue :: XyneFormField -> (Text, Text)
toLabelAndValue = \case
  BotLabel label -> ("Bot Label", label)
  CustomerRating rating -> ("Customer Rating", T.pack $ show rating)
  AirportType airportType -> ("Airport Type", airportType)
  IsScheduled scheduled -> ("Is Scheduled", if scheduled then "true" else "false")
  BookingId bookingId -> ("Booking ID", bookingId)

-- | Fields in the shape 'Kernel.External.Ticket.Interface.Types.CreateTicketReq' takes them.
xyneFormFields :: [XyneFormField] -> Maybe (Map.Map Text Text)
xyneFormFields fields
  | null fields = Nothing
  | otherwise = Just . Map.fromList $ map toLabelAndValue fields
