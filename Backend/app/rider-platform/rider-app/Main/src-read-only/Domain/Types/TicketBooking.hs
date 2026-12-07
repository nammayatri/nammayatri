{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.TicketBooking (module Domain.Types.TicketBooking, module ReExport) where

import Data.Aeson
import qualified Data.Time
import Domain.Types.Extra.TicketBooking as ReExport
import qualified Domain.Types.Extra.TicketBooking
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.TicketPlace
import qualified Domain.Types.TicketSubPlace
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH
import qualified Tools.Payment

data TicketBooking = TicketBooking
  { amount :: Kernel.Types.Common.Price,
    blockExpirationTime :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    bookedSeats :: Kernel.Prelude.Int,
    cancelledSeats :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    createdAt :: Kernel.Prelude.UTCTime,
    id :: Kernel.Types.Id.Id Domain.Types.TicketBooking.TicketBooking,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    paymentMethod :: Kernel.Prelude.Maybe Domain.Types.Extra.TicketBooking.PaymentMethod,
    peopleTicketQuantity :: Kernel.Prelude.Maybe [Domain.Types.TicketBooking.PeopleTicketQuantity],
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    shortId :: Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking,
    status :: Domain.Types.Extra.TicketBooking.BookingStatus,
    ticketBookedBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    ticketPlaceId :: Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace,
    ticketSubPlaceId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace),
    updatedAt :: Kernel.Prelude.UTCTime,
    vendorBookingId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vendorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vendorPaymentMethod :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vendorSplitDetails :: Kernel.Prelude.Maybe [Tools.Payment.VendorSplitDetails],
    vendorTransactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    visitDate :: Data.Time.Day,
    merchantId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant)
  }
  deriving (Generic, Show)

data PeopleTicketQuantity = PeopleTicketQuantity {bookedSeats :: Kernel.Prelude.Int, name :: Kernel.Prelude.Text} deriving (Generic, Show, ToJSON, FromJSON, ToSchema)
