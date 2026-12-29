{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.OnConfirm
  ( onConfirm,
    onConfirmLockScope,
    validateRequest,
    OnConfirmReq (..),
    RideAssignedInfo (..),
    BookingConfirmedInfo (..),
    BPPInvoiceProviderInfo (..),
    ValidatedOnConfirmReq (..),
    ValidatedBookingConfirmedReq (..),
    DCommon.RideAssignedReq (..),
  )
where

import qualified Data.HashMap.Strict as HM
import qualified Domain.Action.Beckn.Common as DCommon
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Ride as DRide
import Domain.Types.SharedRoute (perSeatKey)
import qualified Domain.Types.Trip as Trip
import qualified Domain.Types.VehicleVariant as DVeh
import Environment
import EulerHS.Prelude hiding (id, whenJust)
import Kernel.Beam.Functions
import qualified Kernel.Beam.Functions as B
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps (LatLong (..))
import Kernel.External.Payment.Interface.Types as Payment
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Types.Common hiding (id)
import qualified Kernel.Types.Flow
import Kernel.Types.Id
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.SessionizerMetrics.Types.Event
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.Reschedule as SReschedule
import qualified SharedLogic.SharedRoute.Passengers as Passengers
import qualified Storage.CachedQueries.Merchant as CQM
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingExtra as QRBE
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Metrics (HasBAPMetrics)
import qualified Tools.Notifications as Notify
import qualified Tools.SMS as Sms
import TransactionLogs.Types
import qualified UrlShortner.Common as UrlShortner

data OnConfirmReq
  = RideAssigned RideAssignedInfo
  | BookingConfirmed BookingConfirmedInfo

-- | Provider/supplier metadata that the BPP propagates via on_confirm Order
--   Tags so that BAP-side invoices can attribute the issuer (BPP merchant)
--   and supplier (fleet owner or merchant). Stored on the Booking row.
data BPPInvoiceProviderInfo = BPPInvoiceProviderInfo
  { issuedById :: Maybe Text,
    issuedByName :: Maybe Text,
    issuedByAddress :: Maybe Text,
    supplierName :: Maybe Text,
    supplierAddress :: Maybe Text,
    supplierGSTIN :: Maybe Text,
    supplierTaxNo :: Maybe Text,
    supplierId :: Maybe Text,
    issuedByGstin :: Maybe Text,
    issuedByTaxNo :: Maybe Text,
    issuedByLogoUrl :: Maybe Text
  }

bppInvoiceProviderInfoToFields :: BPPInvoiceProviderInfo -> QRBE.BPPInvoiceProviderFields
bppInvoiceProviderInfoToFields info =
  QRBE.BPPInvoiceProviderFields
    { issuedById = info.issuedById,
      issuedByName = info.issuedByName,
      issuedByAddress = info.issuedByAddress,
      supplierName = info.supplierName,
      supplierAddress = info.supplierAddress,
      supplierGSTIN = info.supplierGSTIN,
      supplierTaxNo = info.supplierTaxNo,
      supplierId = info.supplierId,
      issuedByGstin = info.issuedByGstin,
      issuedByTaxNo = info.issuedByTaxNo,
      issuedByLogoUrl = info.issuedByLogoUrl
    }

data BookingConfirmedInfo = BookingConfirmedInfo
  { bppBookingId :: Id DRB.BPPBooking,
    specialZoneOtp :: Maybe Text,
    fareBreakups :: [DCommon.DFareBreakup],
    sharedRideMatchingClosesAt :: Maybe UTCTime
  }

data RideAssignedInfo = RideAssignedInfo
  { bppBookingId :: Id DRB.BPPBooking,
    bppRideId :: Id DRide.BPPRide,
    driverName :: Text,
    driverImage :: Maybe Text,
    driverMobileNumber :: Text,
    driverMobileCountryCode :: Maybe Text,
    driverRating :: Maybe Centesimal,
    driverRegisteredAt :: Maybe UTCTime,
    isDriverBirthDay :: Bool,
    vehicleAge :: Maybe Months,
    driverAlternatePhoneNumber :: Maybe Text,
    isFreeRide :: Bool,
    previousRideEndPos :: Maybe LatLong,
    rideOtp :: Text,
    vehicleNumber :: Text,
    vehicleColor :: Maybe Text,
    vehicleModel :: Text,
    assignedVehicleVariant :: Maybe DVeh.VehicleVariant,
    fareBreakups :: Maybe [DCommon.DFareBreakup],
    isAlreadyFav :: Bool,
    favCount :: Maybe Int,
    driverAccountId :: Maybe Payment.AccountId,
    isSafetyPlus :: Bool,
    isTierUpgrade :: Bool,
    assignedServiceTierName :: Maybe Text,
    betterDriverAbortRadiusMeters :: Maybe Meters,
    driverCallIdentity :: Maybe Text,
    bppInvoiceProviderInfo :: BPPInvoiceProviderInfo
  }

data ValidatedOnConfirmReq
  = ValidatedRideAssigned DCommon.ValidatedRideAssignedReq
  | ValidatedBookingConfirmed ValidatedBookingConfirmedReq

data ValidatedBookingConfirmedReq = ValidatedBookingConfirmedReq
  { bppBookingId :: Id DRB.BPPBooking,
    specialZoneOtp :: Maybe Text,
    booking :: DRB.Booking,
    fareBreakups :: [DCommon.DFareBreakup],
    sharedRideMatchingClosesAt :: Maybe UTCTime
  }

onConfirm ::
  ( HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig, "cloudType" ::: Maybe CloudType],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    EsqDBFlow m r,
    Finance.HasActorInfo m r,
    EncFlow m r,
    SchedulerFlow r,
    EsqDBReplicaFlow m r,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasField "storeRidesTimeLimit" r Int,
    HasBAPMetrics m r,
    EventStreamFlow m r,
    HasFlowEnv m r '["isMetroTestTransaction" ::: Bool],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasField "blackListedJobs" r [Text],
    m ~ Kernel.Types.Flow.FlowR AppEnv,
    r ~ AppEnv
  ) =>
  ValidatedOnConfirmReq ->
  m ()
onConfirm validatedReq = do
  onConfirmBooking validatedReq
  -- Rider reschedule: a confirmed replacement retires the booking it replaces. Only a booking that a
  -- reschedule confirm marked does any work; any other booking pays one Redis read.
  SReschedule.completeRescheduleOnConfirm $ case validatedReq of
    ValidatedRideAssigned rideAssignedReq -> rideAssignedReq.booking
    ValidatedBookingConfirmed bookingConfirmedReq -> bookingConfirmedReq.booking

onConfirmBooking :: ValidatedOnConfirmReq -> Flow ()
onConfirmBooking (ValidatedBookingConfirmed ValidatedBookingConfirmedReq {..}) = do
  whenJust specialZoneOtp $ \otp -> do
    void $ QRB.updateOtpCodeBookingId booking.id otp
    fork "notify otp ride confirmed" $ Notify.notifyOtpRideConfirmed booking otp
    when (booking.isDashboardRequest == Just True) $
      fork "sending Booking confirmed dasboard sms" $ do
        let merchantOperatingCityId = booking.merchantOperatingCityId
        merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
        if merchantConfig.enableDashboardSms
          then do
            customer <- B.runInReplica $ QPerson.findById booking.riderId >>= fromMaybeM (PersonDoesNotExist booking.riderId.getId)
            mobileNumber <- mapM decrypt customer.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
            let countryCode = fromMaybe "+91" customer.mobileCountryCode
            let phoneNumber = countryCode <> mobileNumber
            buildSmsReq <- MessageBuilder.buildBookingOtpSmsForCategory merchantOperatingCityId customer.language booking otp
            Sms.sendSMS booking.merchantId merchantOperatingCityId (buildSmsReq phoneNumber) >>= Sms.checkSmsResult
          else do
            logInfo "Merchant not configured to send dashboard sms"
  case booking.bookingDetails of
    DRB.DriverOfferDetails _ -> return ()
    _ -> do
      onDemandSeat <- Passengers.isOnDemandSeat booking
      when onDemandSeat $ whenJust sharedRideMatchingClosesAt $ Passengers.keepMatchingClosesAt bppBookingId
      stillNew <- if onDemandSeat then (== Just DRB.NEW) . fmap (.status) <$> QRB.findById booking.id else pure True
      when stillNew $ void $ QRB.updateStatus booking.riderId booking.id DRB.CONFIRMED
-- TODO: Find a Better way to remove this from on_confirm.
-- void $ QRB.updateStatus booking.id DRB.CONFIRMED
onConfirmBooking (ValidatedRideAssigned req) = DCommon.rideAssignedReqHandler req

-- TODO: Make sure booking status is new here.
validateRequest :: (CacheFlow m r, EsqDBFlow m r, EncFlow m r, EsqDBReplicaFlow m r, HasHttpClientOptions r c, HasLongDurationRetryCfg r c, HasField "minTripDistanceForReferralCfg" r (Maybe Distance)) => OnConfirmReq -> Text -> Bool -> m ValidatedOnConfirmReq

-- | What an on_confirm's locks are scoped to: the BPP booking; on a shared-route run, one BPP booking confirmed once per
-- seat, each with its own transaction, so a seat's locks are its own. Read before the lock is taken (the scope decides
-- the lock), which is why validation reads the booking again under it.
onConfirmLockScope :: (CacheFlow m r, EsqDBFlow m r) => Id DRB.BPPBooking -> Text -> m Text
onConfirmLockScope bppBookingId transactionId = do
  isSharedRun <- maybe False (Trip.hasSharedRouteTrip . (.tripCategory)) <$> QBookingLite.findByBPPBookingIdLite bppBookingId
  pure (perSeatKey isSharedRun bppBookingId.getId transactionId)

-- | The booking a message about a BPP booking is for: the one with that BPP booking id, as ever. A shared-route run is
-- one BPP booking with a booking per seat here, so when that lookup lands on a seat, the message's transaction (the
-- seat's own) names the seat it is for; a message in the run's own transaction is for any seat still on the run
-- (SharedLogic.SharedRoute.Passengers.runSeatFor).
bookingOf :: (CacheFlow m r, EsqDBFlow m r) => Text -> Id DRB.BPPBooking -> m (Maybe DRB.Booking)
bookingOf transactionId bppBookingId = do
  byBppBooking <- QRB.findByBPPBookingId bppBookingId
  case byBppBooking of
    Just booking | Trip.hasSharedRouteTrip booking.tripCategory -> QRB.findByTransactionId transactionId >>= maybe (Passengers.runSeatFor bppBookingId (not . Passengers.seatEnded . (.status))) (pure . Just)
    _ -> pure byBppBooking

validateRequest (BookingConfirmed BookingConfirmedInfo {..}) txnId _isValueAddNP = do
  booking <- runInReplica (bookingOf txnId bppBookingId) >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId-" <> bppBookingId.getId)
  return $ ValidatedBookingConfirmed ValidatedBookingConfirmedReq {..}
validateRequest (RideAssigned RideAssignedInfo {..}) transactionId isValueAddNP = do
  let bookingDetails = DCommon.BookingDetails {otp = rideOtp, isInitiatedByCronJob = False, isBetterDriverSwap = False, ..}
  booking <-
    if isValueAddNP
      then bookingOf transactionId bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "transactionId:-" <> transactionId)
      else QRB.findByTransactionId transactionId >>= fromMaybeM (BookingDoesNotExist $ "transactionId:-" <> transactionId)
  mbMerchant <- CQM.findById booking.merchantId
  let onlinePayment = SPayment.isOnlinePayment mbMerchant booking
  onlinePaymentParameters <-
    if onlinePayment
      then do
        person <- runInReplica $ QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
        (customerPaymentId, paymentMethodId) <- SPayment.getCustomerAndPaymentMethod booking person
        driverAccountId_ <- driverAccountId & fromMaybeM (DriverAccountIdNotFound booking.id.getId)
        let merchantOperatingCityId = person.merchantOperatingCityId
        email <- mapM decrypt person.email
        return $ Just DCommon.OnlinePaymentParameters {driverAccountId = driverAccountId_, ..}
      else return Nothing
  let bppInvoiceProviderFields = bppInvoiceProviderInfoToFields bppInvoiceProviderInfo
  return $ ValidatedRideAssigned DCommon.ValidatedRideAssignedReq {onlinePaymentParameters, driverTrackingUrl = Nothing, sharedRideSeatFare = Nothing, isSynchronousOnUpdateProcessing = False, bppUri = Nothing, bookingPrePersisted = False, isScheduledRideActivated = False, ..}
