{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.FRFSTicketBooking where

import qualified API.Types.UI.RiderLocation
import qualified BecknV2.FRFS.Enums
import Data.Aeson
import qualified Domain.Types.BoardingOtp
import qualified Domain.Types.FRFSQuote
import qualified Domain.Types.FRFSSearch
import qualified Domain.Types.FRFSTicketBookingStatus
import qualified Domain.Types.IntegratedBPPConfig
import qualified Domain.Types.JourneyLeg
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.PartnerOrganization
import qualified Domain.Types.Person
import qualified Domain.Types.RecentLocation
import qualified Domain.Types.VehicleSeatLayoutMapping
import qualified Kernel.Beam.Lib.UtilsTH
import qualified Kernel.External.Maps.Types
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Kernel.Types.Version
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data FRFSTicketBooking = FRFSTicketBooking
  { _type :: Domain.Types.FRFSQuote.FRFSQuoteType,
    boardingOtp :: Kernel.Prelude.Maybe Domain.Types.BoardingOtp.BoardingOtp,
    bookingAuthCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bppBankAccountNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bppBankCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bppDelayedInterest :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    bppItemId :: Kernel.Prelude.Text,
    bppOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bppPaymentId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bppSubscriberId :: Kernel.Prelude.Text,
    bppSubscriberUrl :: Kernel.Prelude.Text,
    busLocationData :: [API.Types.UI.RiderLocation.BusLocation],
    cancellationCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cancellationOperationId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancellationReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cashbackPayoutOrderId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cashbackStatus :: Kernel.Prelude.Maybe Domain.Types.FRFSTicketBooking.CashbackStatus,
    clientBundleVersion :: Kernel.Prelude.Maybe Kernel.Types.Version.Version,
    clientSdkVersion :: Kernel.Prelude.Maybe Kernel.Types.Version.Version,
    cloudType :: Kernel.Prelude.Maybe Kernel.Types.Version.CloudType,
    conductorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    customerCancelled :: Kernel.Prelude.Bool,
    discountedTickets :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    driverId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverMobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eventDiscountAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    failureReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    finalBoardedDepotNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    finalBoardedScheduleNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    finalBoardedVehicleNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    finalBoardedVehicleNumberSource :: Kernel.Prelude.Maybe Domain.Types.JourneyLeg.BusBoardingMethod,
    finalBoardedVehicleServiceTierType :: Kernel.Prelude.Maybe BecknV2.FRFS.Enums.ServiceTierType,
    finalBoardedWaybillId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    frfsTicketBookingPaymentIdForTicketGeneration :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromStationAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromStationCode :: Kernel.Prelude.Text,
    fromStationName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fromStationPoint :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    fromStopIdx :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    googleWalletJWTUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    holdId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking,
    integratedBppConfigId :: Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig,
    isBookingCancellable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isFareChanged :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isMockPayment :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isSingleMode :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isSpotBooking :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    journeyOnInitDone :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    multimodalSearchRequestId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    ondcOnInitReceived :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    ondcOnInitReceivedAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    osBuildVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    osType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    overriddenAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    overrideAppliedEntityId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    overrideType :: Kernel.Prelude.Maybe Domain.Types.FRFSTicketBooking.OverrideType,
    parentBookingId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking),
    partnerOrgId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PartnerOrganization.PartnerOrganization),
    partnerOrgTransactionId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.PartnerOrganization.PartnerOrgTransaction),
    payerVpa :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    paymentTxnId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    providerDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    providerId :: Kernel.Prelude.Text,
    providerName :: Kernel.Prelude.Text,
    quoteId :: Kernel.Types.Id.Id Domain.Types.FRFSQuote.FRFSQuote,
    recentLocationId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.RecentLocation.RecentLocation),
    refundAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    rescheduleCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    rideId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riderId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    routeCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routeStationsJson :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    searchId :: Kernel.Types.Id.Id Domain.Types.FRFSSearch.FRFSSearch,
    seatSelectionType :: Kernel.Prelude.Maybe Domain.Types.VehicleSeatLayoutMapping.SeatSelectionType,
    serviceTierType :: Kernel.Prelude.Maybe BecknV2.FRFS.Enums.ServiceTierType,
    settleableAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    sharedCabNoShows :: Kernel.Prelude.Int,
    startTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    stationsJson :: Kernel.Prelude.Text,
    status :: Domain.Types.FRFSTicketBookingStatus.FRFSTicketBookingStatus,
    toStationAddress :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    toStationCode :: Kernel.Prelude.Text,
    toStationName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    toStationPoint :: Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong,
    toStopIdx :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    totalPrice :: Kernel.Types.Common.Price,
    tripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    validTill :: Kernel.Prelude.UTCTime,
    vehicleNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleTripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleType :: BecknV2.FRFS.Enums.VehicleCategory,
    waybillNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show)

data CashbackStatus
  = PENDING
  | PROCESSING
  | SUCCESSFUL
  | CASHBACK_FAILED
  | MANUAL_VERIFICATION
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data OverrideType
  = PassOverride
  | OtherOverride
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''CashbackStatus)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList ''OverrideType)

$(Kernel.Utils.TH.mkHttpInstancesForEnum ''OverrideType)
