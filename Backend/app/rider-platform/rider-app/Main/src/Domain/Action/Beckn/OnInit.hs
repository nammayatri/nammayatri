{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.OnInit where

import qualified Domain.Action.Beckn.Common as DCommon
import Domain.Types
import Domain.Types.Booking (BPPBooking, Booking)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as Person
import qualified Domain.Types.VehicleVariant as DV
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Maps as Maps
import Kernel.Prelude
import Kernel.Storage.Hedis (HedisFlow)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Safety.Domain.Types.Common as SafetyCommon
import qualified Safety.Domain.Types.SafetySettings as Fields
import qualified Safety.Storage.Queries.SafetySettingsExtra as Lib
import qualified SharedLogic.BookingDeposit as BookingDeposit
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import qualified SharedLogic.Person as SLP
import SharedLogic.Utils (generateTwillioCallerIdentity)
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QRideB
import qualified Storage.Queries.Person as QP
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import Tools.Notifications

data OnInitReq = OnInitReq
  { bookingId :: Id Booking,
    bppBookingId :: Maybe (Id BPPBooking),
    estimatedFare :: Price,
    discount :: Maybe Price,
    -- estimatedTotalFare :: Price,
    paymentUrl :: Maybe Text,
    paymentId :: Maybe Text,
    fareBreakups :: [DCommon.DFareBreakup],
    commission :: Maybe HighPrecMoney,
    paymentCharge :: Maybe HighPrecMoney,
    paymentChargeBearer :: Maybe Text
  }
  deriving (Show, Generic)

data OnInitRes = OnInitRes
  { bookingId :: Id DRB.Booking,
    bppBookingId :: Maybe (Id DRB.BPPBooking),
    bookingDetails :: DRB.BookingDetails,
    paymentUrl :: Maybe Text,
    vehicleVariant :: DV.VehicleVariant,
    itemId :: Text,
    fulfillmentId :: Maybe Text,
    bppId :: Text,
    bppUrl :: BaseUrl,
    fromLocation :: DL.Location,
    mbToLocation :: Maybe DL.Location,
    estimatedTotalFare :: Price,
    estimatedFare :: Price,
    riderPhoneCountryCode :: Text,
    riderPhoneNumber :: Text,
    mbRiderName :: Maybe Text,
    transactionId :: Text,
    merchant :: DM.Merchant,
    city :: Context.City,
    nightSafetyCheck :: Bool,
    consentToShareMobileNumber :: Maybe Bool,
    riderCallIdentity :: Maybe Text,
    isValueAddNP :: Bool,
    enableFrequentLocationUpdates :: Bool,
    paymentId :: Maybe Text,
    enableOtpLessRide :: Bool,
    tripCategory :: Maybe TripCategory,
    paymentMode :: Maybe DMPM.PaymentMode,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    driverPreference :: Maybe [Text],
    discount :: Maybe Price,
    riderLanguage :: Maybe Maps.Language,
    bookingDepositAmount :: Maybe HighPrecMoney
  }
  deriving (Generic, Show)

securedDepositAmount :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m (Maybe HighPrecMoney)
securedDepositAmount booking =
  case booking.bookingDepositAmount of
    Nothing -> pure Nothing
    Just amount -> do
      holds <- BookingDeposit.findHolds booking.id
      pure $ if null holds then Nothing else Just amount

createFareBreakup ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> [DCommon.DFareBreakup] -> m ()
createFareBreakup booking fareParams = do
  fareBreakups' <- traverse (DCommon.buildFareBreakupV2 booking.id.getId DFareBreakup.INITIAL_BOOKING) fareParams
  fareBreakups <- traverse (DCommon.buildFareBreakupV2 booking.id.getId DFareBreakup.BOOKING) fareParams
  SFareBreakupInfo.setFareBreakupInfoFromFareBreakups (Just booking.merchantId) (Just booking.merchantOperatingCityId) (fareBreakups <> fareBreakups')

onInit :: (CacheFlow m r, EsqDBFlow m r, EncFlow m r, HedisFlow m r, Metrics.HasBAPMetrics m r) => OnInitReq -> m (OnInitRes, DRB.Booking)
onInit req = do
  whenJust req.bppBookingId $ QRideB.updateBPPBookingId req.bookingId
  booking0 <- QRideB.findById req.bookingId >>= fromMaybeM (BookingDoesNotExist req.bookingId.getId)
  -- a seat on a shared-route run keeps its own fare: the BPP's price is the run's, not the seat's
  unless (hasSharedRouteTrip booking0.tripCategory) $
    void $ QRideB.updatePaymentInfo req.bookingId req.estimatedFare req.discount req.estimatedFare req.paymentUrl -- TODO : 4th parameter is discounted fare (not implemented)
  whenJust req.commission $ QRideB.updateCommission req.bookingId . Just
  when (isJust req.paymentCharge || isJust req.paymentChargeBearer) $ QRideB.updatePaymentCharge req.bookingId req.paymentCharge req.paymentChargeBearer
  booking <- QRideB.findById req.bookingId >>= fromMaybeM (BookingDoesNotExist req.bookingId.getId)
  merchant <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantNotFound booking.merchantId.getId)
  person <- QP.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  decRider <- decrypt person
  createFareBreakup booking req.fareBreakups
  safetySettings <- Lib.findSafetySettingsWithFallback (cast booking.riderId) (Lib.getDefaultSafetySettings (cast booking.riderId) (Just $ SLP.riderPersonToSafetySettingsPersonDefaults person))
  let convertToPersonRideShareOptions :: SafetyCommon.RideShareOptions -> Person.RideShareOptions
      convertToPersonRideShareOptions = \case
        SafetyCommon.ALWAYS_SHARE -> Person.ALWAYS_SHARE
        SafetyCommon.SHARE_WITH_TIME_CONSTRAINTS -> Person.SHARE_WITH_TIME_CONSTRAINTS
        SafetyCommon.NEVER_SHARE -> Person.NEVER_SHARE
  isValueAddNP <- CQVAN.isValueAddNP booking.providerId
  let isDashboardRequest = booking.isDashboardRequest == Just True
      dashboardPlaceholderPhone = "1111111111"
      dashboardPlaceholderCountryCode = "+91"
  riderPhoneCountryCode <- case decRider.mobileCountryCode of
    Just cc -> pure cc
    Nothing | isDashboardRequest -> pure dashboardPlaceholderCountryCode
    Nothing -> throwError (PersonFieldNotPresent "mobileCountryCode")
  riderPhoneNumber <-
    if isValueAddNP
      then case decRider.mobileNumber of
        Just n -> pure n
        Nothing | isDashboardRequest -> pure dashboardPlaceholderPhone
        Nothing -> throwError (PersonFieldNotPresent "mobileNumber")
      else pure $ prependZero booking.primaryExophone
  let bppBookingId = booking.bppBookingId
  city <-
    CQMOC.findById booking.merchantOperatingCityId
      >>= fmap (.city) . fromMaybeM (MerchantOperatingCityNotFound booking.merchantOperatingCityId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = decRider.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist decRider.merchantOperatingCityId.getId)
  now <- getLocalCurrentTime riderConfig.timeDiffFromUtc
  mbSecuredDeposit <- securedDepositAmount booking
  let fromLocation = booking.fromLocation
      mbToLocation = getToLocationFromBookingDetails booking.bookingDetails
      onInitRes =
        OnInitRes
          { bookingId = booking.id,
            paymentUrl = booking.paymentUrl,
            itemId = booking.bppEstimateId,
            vehicleVariant = DV.castServiceTierToVariant booking.vehicleServiceTierType,
            fulfillmentId = booking.fulfillmentId,
            bookingDetails = booking.bookingDetails,
            bppId = booking.providerId,
            bppUrl = booking.providerUrl,
            estimatedTotalFare = booking.estimatedTotalFare,
            estimatedFare = booking.estimatedFare,
            fromLocation = fromLocation,
            mbToLocation = mbToLocation,
            mbRiderName = decRider.firstName,
            transactionId = booking.transactionId,
            paymentInstrument = booking.paymentInstrument,
            merchant = merchant,
            nightSafetyCheck = checkSafetySettingConstraint (Just $ convertToPersonRideShareOptions safetySettings.enableUnexpectedEventsCheck) riderConfig now,
            consentToShareMobileNumber =
              if fromMaybe False riderConfig.enableShareNumberWithDriver
                then Just (fromMaybe False safetySettings.consentToShareMobileNumber)
                else Nothing,
            riderCallIdentity = if fromMaybe False riderConfig.enablePersonCallIdentity then Just (generateTwillioCallerIdentity person.id) else Nothing,
            enableFrequentLocationUpdates = checkSafetySettingConstraint (convertToPersonRideShareOptions <$> safetySettings.aggregatedRideShareSetting) riderConfig now,
            paymentId = req.paymentId,
            enableOtpLessRide = isBookingMeterRide booking.bookingDetails || fromMaybe False safetySettings.enableOtpLessRide,
            tripCategory = booking.tripCategory,
            paymentMode = booking.paymentMode,
            driverPreference = booking.driverPreference,
            discount = booking.discount,
            riderLanguage = decRider.language,
            bookingDepositAmount = mbSecuredDeposit,
            ..
          }
  Metrics.finishMetricsBap Metrics.INIT merchant.name booking.transactionId booking.merchantOperatingCityId.getId
  pure (onInitRes, booking)
  where
    prependZero :: Text -> Text
    prependZero str = "0" <> str

    isBookingMeterRide = \case
      DRB.MeterRideDetails _ -> True
      _ -> False

    getToLocationFromBookingDetails = \case
      DRB.RentalDetails _ -> Nothing
      -- EasyBooking is destination-less like Rental — no toLocation to report on init.
      DRB.EasyBookingDetails _ -> Nothing
      DRB.SharedRouteDetails details -> Just details.toLocation
      DRB.OneWayDetails details -> Just details.toLocation
      DRB.DriverOfferDetails details -> Just details.toLocation
      DRB.OneWaySpecialZoneDetails details -> Just details.toLocation
      DRB.InterCityDetails details -> Just details.toLocation
      DRB.AmbulanceDetails details -> Just details.toLocation
      DRB.DeliveryDetails details -> Just details.toLocation
      DRB.MeterRideDetails details -> details.toLocation

-- | Rebuild OnInitRes from a booking id (e.g. after payment success for RideBooking payment-before-confirm flow).
buildOnInitResFromBooking ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    Metrics.HasBAPMetrics m r
  ) =>
  Id DRB.Booking ->
  m OnInitRes
buildOnInitResFromBooking bookingId = do
  booking <- QRideB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  merchant <- CQM.findById booking.merchantId >>= fromMaybeM (MerchantNotFound booking.merchantId.getId)
  person <- QP.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  decRider <- decrypt person
  safetySettings <- Lib.findSafetySettingsWithFallback (cast booking.riderId) (Lib.getDefaultSafetySettings (cast booking.riderId) (Just $ SLP.riderPersonToSafetySettingsPersonDefaults person))
  isValueAddNP <- CQVAN.isValueAddNP booking.providerId
  -- Same dashboard agent placeholder as the other OnInit builder above.
  let isDashboardRequest = booking.isDashboardRequest == Just True
      dashboardPlaceholderPhone = "1111111111"
      dashboardPlaceholderCountryCode = "+91"
  riderPhoneCountryCode <- case decRider.mobileCountryCode of
    Just cc -> pure cc
    Nothing | isDashboardRequest -> pure dashboardPlaceholderCountryCode
    Nothing -> throwError (PersonFieldNotPresent "mobileCountryCode")
  riderPhoneNumber <-
    if isValueAddNP
      then case decRider.mobileNumber of
        Just n -> pure n
        Nothing | isDashboardRequest -> pure dashboardPlaceholderPhone
        Nothing -> throwError (PersonFieldNotPresent "mobileNumber")
      else pure $ prependZero booking.primaryExophone
  city <-
    CQMOC.findById booking.merchantOperatingCityId
      >>= fmap (.city) . fromMaybeM (MerchantOperatingCityNotFound booking.merchantOperatingCityId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = decRider.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist decRider.merchantOperatingCityId.getId)
  now <- getLocalCurrentTime riderConfig.timeDiffFromUtc
  mbSecuredDeposit <- securedDepositAmount booking
  let fromLocation = booking.fromLocation
      mbToLocation = getToLocationFromBookingDetails booking.bookingDetails
  pure
    OnInitRes
      { bookingId = booking.id,
        bppBookingId = booking.bppBookingId,
        paymentUrl = booking.paymentUrl,
        itemId = booking.bppEstimateId,
        vehicleVariant = DV.castServiceTierToVariant booking.vehicleServiceTierType,
        fulfillmentId = booking.fulfillmentId,
        bookingDetails = booking.bookingDetails,
        bppId = booking.providerId,
        bppUrl = booking.providerUrl,
        fromLocation,
        mbToLocation,
        estimatedTotalFare = booking.estimatedTotalFare,
        estimatedFare = booking.estimatedFare,
        riderPhoneCountryCode,
        riderPhoneNumber,
        mbRiderName = decRider.firstName,
        transactionId = booking.transactionId,
        merchant,
        city,
        nightSafetyCheck = checkSafetySettingConstraint (Just $ convertToPersonRideShareOptions safetySettings.enableUnexpectedEventsCheck) riderConfig now,
        consentToShareMobileNumber =
          if fromMaybe False riderConfig.enableShareNumberWithDriver
            then Just (fromMaybe False safetySettings.consentToShareMobileNumber)
            else Nothing,
        riderCallIdentity = if fromMaybe False riderConfig.enablePersonCallIdentity then Just (generateTwillioCallerIdentity person.id) else Nothing,
        isValueAddNP,
        enableFrequentLocationUpdates = checkSafetySettingConstraint (convertToPersonRideShareOptions <$> safetySettings.aggregatedRideShareSetting) riderConfig now,
        paymentId = Nothing,
        enableOtpLessRide = isBookingMeterRide booking.bookingDetails || fromMaybe False safetySettings.enableOtpLessRide,
        tripCategory = booking.tripCategory,
        paymentMode = booking.paymentMode,
        paymentInstrument = booking.paymentInstrument,
        driverPreference = booking.driverPreference,
        discount = booking.discount,
        riderLanguage = decRider.language,
        bookingDepositAmount = mbSecuredDeposit
      }
  where
    convertToPersonRideShareOptions :: SafetyCommon.RideShareOptions -> Person.RideShareOptions
    convertToPersonRideShareOptions = \case
      SafetyCommon.ALWAYS_SHARE -> Person.ALWAYS_SHARE
      SafetyCommon.SHARE_WITH_TIME_CONSTRAINTS -> Person.SHARE_WITH_TIME_CONSTRAINTS
      SafetyCommon.NEVER_SHARE -> Person.NEVER_SHARE

    prependZero :: Text -> Text
    prependZero str = "0" <> str

    isBookingMeterRide = \case
      DRB.MeterRideDetails _ -> True
      _ -> False

    getToLocationFromBookingDetails = \case
      DRB.RentalDetails _ -> Nothing
      -- EasyBooking is destination-less like Rental — no toLocation to report on init.
      DRB.EasyBookingDetails _ -> Nothing
      DRB.SharedRouteDetails details -> Just details.toLocation
      DRB.OneWayDetails details -> Just details.toLocation
      DRB.DriverOfferDetails details -> Just details.toLocation
      DRB.OneWaySpecialZoneDetails details -> Just details.toLocation
      DRB.InterCityDetails details -> Just details.toLocation
      DRB.AmbulanceDetails details -> Just details.toLocation
      DRB.DeliveryDetails details -> Just details.toLocation
      DRB.MeterRideDetails details -> details.toLocation
