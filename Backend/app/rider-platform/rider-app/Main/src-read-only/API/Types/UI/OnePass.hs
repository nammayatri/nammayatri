{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.OnePass where

import qualified API.Types.UI.FRFSTicketService
import qualified BecknV2.FRFS.Enums
import qualified Data.Maybe
import Data.OpenApi (ToSchema)
import qualified Data.Text
import qualified Data.Time.Calendar
import qualified Domain.Types.IntegratedBPPConfig
import qualified Domain.Types.PurchasedPass
import qualified Domain.Types.PurchasedPassPayment
import qualified Domain.Types.Seat
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id)
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Servant
import Tools.Auth

data OnePassAPIEntity = OnePassAPIEntity
  { applicableVehicleTypes :: [BecknV2.FRFS.Enums.VehicleCategory],
    availablePoints :: Kernel.Types.Common.HighPrecMoney,
    grantedPoints :: Kernel.Types.Common.HighPrecMoney,
    maxFarePerTicket :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney,
    maxLegsPerJourney :: Kernel.Prelude.Int,
    maxSavedJourneys :: Kernel.Prelude.Int,
    maxTicketsPerBooking :: Data.Maybe.Maybe Kernel.Prelude.Int,
    savedJourneys :: [SavedJourneyAPIEntity]
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnePassLegReq = OnePassLegReq
  { crisSdkResponse :: Data.Maybe.Maybe API.Types.UI.FRFSTicketService.CrisSdkResponse,
    destinationStopCode :: Data.Text.Text,
    quantity :: Data.Maybe.Maybe Kernel.Prelude.Int,
    seatIds :: Data.Maybe.Maybe [Kernel.Types.Id.Id Domain.Types.Seat.Seat],
    sequenceNumber :: Kernel.Prelude.Int,
    serviceTier :: Data.Maybe.Maybe BecknV2.FRFS.Enums.ServiceTierType,
    sourceStopCode :: Data.Text.Text,
    tripId :: Data.Maybe.Maybe Data.Text.Text,
    vehicleNumber :: Data.Maybe.Maybe Data.Text.Text,
    vehicleType :: BecknV2.FRFS.Enums.VehicleCategory
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnePassMultiLegBookReq = OnePassMultiLegBookReq
  { deviceId :: Data.Maybe.Maybe Data.Text.Text,
    imeiNumber :: Data.Maybe.Maybe Data.Text.Text,
    legs :: [OnePassLegReq],
    platformType :: Data.Maybe.Maybe Domain.Types.IntegratedBPPConfig.PlatformType,
    purchasedPassPaymentId :: Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnePassMultiLegBookResp = OnePassMultiLegBookResp {bookings :: [API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes], refusal :: Data.Maybe.Maybe OnePassSelectionRefusal}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnePassPurseAPIEntity = OnePassPurseAPIEntity
  { availablePoints :: Kernel.Types.Common.HighPrecMoney,
    deviceMismatch :: Kernel.Prelude.Bool,
    deviceSwitchAllowed :: Kernel.Prelude.Bool,
    expiryDate :: Data.Time.Calendar.Day,
    grantedPoints :: Kernel.Types.Common.HighPrecMoney,
    purchasedPassId :: Kernel.Types.Id.Id Domain.Types.PurchasedPass.PurchasedPass,
    purchasedPassPaymentId :: Kernel.Types.Id.Id Domain.Types.PurchasedPassPayment.PurchasedPassPayment,
    startDate :: Data.Time.Calendar.Day,
    status :: Domain.Types.PurchasedPass.StatusType
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnePassRefusalReason
  = InsufficientPoints
  | VehicleNumberRequired
  | FareCapExceeded
  | TicketCapExceeded
  | PassNotUsable
  | LegNotServiceable
  | BookingFailed
  | DeviceMismatch
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnePassSelectionRefusal = OnePassSelectionRefusal
  { availablePoints :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney,
    legSequenceNumbers :: [Kernel.Prelude.Int],
    message :: Domain.Types.TranslationKey.TranslatedText,
    reason :: OnePassRefusalReason,
    requiredPoints :: Data.Maybe.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SavedJourneyAPIEntity = SavedJourneyAPIEntity {id :: Data.Text.Text, label :: Data.Text.Text, legs :: [SavedJourneyLegAPIEntity]}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SavedJourneyLegAPIEntity = SavedJourneyLegAPIEntity
  { fromStopCode :: Data.Text.Text,
    fromStopName :: Data.Maybe.Maybe Data.Text.Text,
    sequenceNumber :: Kernel.Prelude.Int,
    toStopCode :: Data.Text.Text,
    toStopName :: Data.Maybe.Maybe Data.Text.Text,
    vehicleType :: BecknV2.FRFS.Enums.VehicleCategory
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SavedJourneyLegReq = SavedJourneyLegReq {fromStopCode :: Data.Text.Text, sequenceNumber :: Kernel.Prelude.Int, toStopCode :: Data.Text.Text, vehicleType :: BecknV2.FRFS.Enums.VehicleCategory}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SavedJourneyReq = SavedJourneyReq {id :: Data.Text.Text, label :: Data.Text.Text, legs :: [SavedJourneyLegReq]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SetSavedJourneysReq = SetSavedJourneysReq {journeys :: [SavedJourneyReq]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
