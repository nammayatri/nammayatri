module SharedLogic.FRFSPassInstantBook where

import qualified Domain.Types.FRFSSearch as DFRFSSearch
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBookingStatus
import qualified Domain.Types.PurchasedPassPayment as DPPP
import Kernel.Prelude
import Kernel.Types.Id

data InProgress = InProgress
  { searchId :: Maybe (Id DFRFSSearch.FRFSSearch),
    startedAt :: UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON)

data RecentBooking = RecentBooking
  { status :: DFRFSTicketBookingStatus.FRFSTicketBookingStatus,
    searchId :: Id DFRFSSearch.FRFSSearch,
    createdAt :: UTCTime,
    -- | The leg this booking was for. The duplicate-booking warning means "you already booked THIS
    -- leg", so it has to be keyed by the leg and not just by the pass: a One Pass journey books
    -- several legs in a row on one pass, and a route pass that allows round trips legitimately books
    -- A->B then B->A inside the same window. Absent on an entry written before this field existed,
    -- which keeps the old pass-wide behaviour for anything already in Redis.
    fromStopCode :: Maybe Text,
    toStopCode :: Maybe Text
  }
  deriving (Generic, Show, ToJSON, FromJSON)

-- | Whether a recorded booking is for the same leg as the one being attempted. An entry with no
-- stops recorded matches anything, so a pre-existing entry still warns as it used to.
isSameLeg :: Text -> Text -> RecentBooking -> Bool
isSameLeg fromStopCode toStopCode entry =
  case (entry.fromStopCode, entry.toStopCode) of
    (Just recordedFrom, Just recordedTo) -> recordedFrom == fromStopCode && recordedTo == toStopCode
    _ -> True

inProgressKey :: Id DPPP.PurchasedPassPayment -> Text
inProgressKey purchasedPassPaymentId = "FRFS:PassInstantBook:InProgress:" <> purchasedPassPaymentId.getId

bookingsKey :: Id DPPP.PurchasedPassPayment -> Text
bookingsKey purchasedPassPaymentId = "FRFS:PassInstantBook:Bookings:" <> purchasedPassPaymentId.getId

lockKey :: Id DPPP.PurchasedPassPayment -> Text
lockKey purchasedPassPaymentId = "FRFS:PassInstantBook:Lock:" <> purchasedPassPaymentId.getId
