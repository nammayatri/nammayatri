{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Beckn.OnDemand.Utils.Search where

import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Tags as Tag
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.Utils as Utils
import Control.Lens
import Data.Aeson
import qualified Data.Text as T
import qualified Data.Time
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.RefereeLink as DRL
import qualified Domain.Types.RiderPreferredOption as DRPO
import EulerHS.Prelude hiding (id, view, (^?))
import Kernel.External.Maps as Maps
import Kernel.Types.Common
import qualified Kernel.Types.Version as KTV
import Kernel.Utils.Common
import qualified Kernel.Utils.Version as KUV
import qualified Lib.Yudhishthira.Types as LYT
import Tools.Error (GenericError (InvalidRequest))

getPickUpTime :: Spec.SearchReqMessage -> Maybe Data.Time.UTCTime
getPickUpTime req =
  req.searchReqMessageIntent
    >>= (.intentFulfillment)
    >>= (.fulfillmentStops)
    >>= firstStop
    >>= (.stopTime)
    >>= (.timeTimestamp)

getPickUpLocation :: MonadFlow m => Spec.SearchReqMessage -> m Spec.Location
getPickUpLocation req =
  req.searchReqMessageIntent
    >>= (.intentFulfillment)
    >>= (.fulfillmentStops)
    >>= firstStop
    >>= (.stopLocation)
    & fromMaybeM (InvalidRequest "Missing Pickup Location")

getPickUp :: MonadFlow m => Spec.SearchReqMessage -> m Spec.Stop
getPickUp req =
  req.searchReqMessageIntent
    >>= (.intentFulfillment)
    >>= (.fulfillmentStops)
    >>= firstStop
    & fromMaybeM (InvalidRequest "Missing Pickup")

getDropOffLocation :: Spec.SearchReqMessage -> Maybe Spec.Location
getDropOffLocation req = do
  req.searchReqMessageIntent
    >>= (.intentFulfillment)
    >>= (.fulfillmentStops)
    >>= lastStop
    >>= (.stopLocation)

getIntermediateStops :: Spec.SearchReqMessage -> Maybe [Spec.Stop]
getIntermediateStops req = do
  req.searchReqMessageIntent
    >>= (.intentFulfillment)
    >>= (.fulfillmentStops)
    >>= (Just . intermediateStops)

getIntermediateStopLocations :: MonadFlow m => Spec.SearchReqMessage -> m [Spec.Location]
getIntermediateStopLocations req = do
  pickup <- getPickUp req
  case getIntermediateStops req of
    Nothing -> return []
    Just stops -> do
      traverse getIntermediateStopLocation (sequenceStops pickup.stopId stops)
  where
    getIntermediateStopLocation :: MonadFlow m => Spec.Stop -> m Spec.Location
    getIntermediateStopLocation stop = stop.stopLocation & fromMaybeM (InvalidRequest ("Missing Stop Location" <> show stop))

getPickUpLocationGps :: MonadFlow m => Spec.SearchReqMessage -> m Text
getPickUpLocationGps req =
  req.searchReqMessageIntent
    >>= (.intentFulfillment)
    >>= (.fulfillmentStops)
    >>= firstStop
    >>= (.stopLocation)
    >>= (.locationGps)
    & fromMaybeM (InvalidRequest "Missing Pickup Location GPS")

getDropOffLocationGps :: Spec.SearchReqMessage -> Maybe Text
getDropOffLocationGps req = do
  req.searchReqMessageIntent
    >>= (.intentFulfillment)
    >>= (.fulfillmentStops)
    >>= lastStop
    >>= (.stopLocation)
    >>= (.locationGps)

getDistance :: Spec.SearchReqMessage -> Maybe Meters
getDistance req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  let tagValue = Utils.getTag Tag.DISTANCE_INFO_IN_M tagGroups
  Just . Meters =<< readMaybe . T.unpack =<< tagValue

getDuration :: Spec.SearchReqMessage -> Maybe Seconds
getDuration req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  let tagValue = Utils.getTag Tag.DURATION_INFO_IN_S tagGroups
  Just . Seconds =<< readMaybe . T.unpack =<< tagValue

getReturnTime :: Spec.SearchReqMessage -> Maybe Data.Time.UTCTime
getReturnTime req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  let tagValue = Utils.getTag Tag.RETURN_TIME tagGroups
  readMaybe . T.unpack =<< tagValue

getRoundTrip :: Spec.SearchReqMessage -> Maybe Bool
getRoundTrip req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  let tagValue = Utils.getTag Tag.ROUND_TRIP tagGroups
  readMaybe . T.unpack =<< tagValue

buildCustomerLanguage :: Spec.SearchReqMessage -> Maybe Language
buildCustomerLanguage req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  let tagValue = Utils.getTag Tag.CUSTOMER_LANGUAGE tagGroups
  readMaybe . T.unpack =<< tagValue

buildCustomerNammaTags :: Spec.SearchReqMessage -> Maybe [LYT.TagNameValue]
buildCustomerNammaTags req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  let tagValue = Utils.getTag Tag.CUSTOMER_NAMMA_TAGS tagGroups
  fmap LYT.TagNameValue <$> (readMaybe @[Text] . T.unpack =<< tagValue)

getIsMeterRideSearch :: Spec.SearchReqMessage -> Maybe Bool
getIsMeterRideSearch req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  let tagValue = Utils.getTag Tag.IS_METER_RIDE_SEARCH tagGroups
  readMaybe . T.unpack =<< tagValue

getSharedRideRequested :: Spec.SearchReqMessage -> Maybe Bool
getSharedRideRequested req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  let tagValue = Utils.getTag Tag.SHARED_RIDE_REQUESTED tagGroups
  readMaybe . T.unpack =<< tagValue

getNumberOfLuggages :: Spec.SearchReqMessage -> Maybe Int
getNumberOfLuggages req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  let tagValue = Utils.getTag Tag.NUMBER_OF_LUGGAGE tagGroups
  readMaybe . T.unpack =<< tagValue

-- | Rider reschedule: the BPP booking id this search replaces (retired when the new booking is confirmed).
getRescheduledFromBookingId :: Spec.SearchReqMessage -> Maybe Text
getRescheduledFromBookingId req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  Utils.getTag Tag.RESCHEDULED_FROM_BOOKING_ID tagGroups

getIsMultimodalSearch :: Spec.SearchReqMessage -> Maybe Bool
getIsMultimodalSearch req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  let tagValue = Utils.getTag Tag.IS_MULTIMODAL_SEARCH tagGroups
  readMaybe . T.unpack =<< tagValue

checkIfDashboardSearch :: Spec.SearchReqMessage -> Maybe Bool
checkIfDashboardSearch req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  let tagValue = Utils.getTag Tag.DASHBOARD_USER tagGroups
  readMaybe . T.unpack =<< tagValue

buildDisabilityTag :: Spec.SearchReqMessage -> Maybe Text
buildDisabilityTag req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  -- ONDC v2.1.0: try per-type disability tag groups first, then fall back to legacy CUSTOMER_DISABILITY tag
  let disabilityGroups = [Tag.DISABILITY_VIS, Tag.DISABILITY_HEA, Tag.DISABILITY_MOB, Tag.DISABILITY_COG, Tag.DISABILITY_OTH]
      fromNewGroups = asum $ map (\grp -> Utils.getTagV2 grp Tag.DISABILITY_TYPE tagGroups) disabilityGroups
  fromNewGroups <|> Utils.getTag Tag.CUSTOMER_DISABILITY tagGroups

buildCustomerPhoneNumber :: Spec.SearchReqMessage -> Maybe Text
buildCustomerPhoneNumber req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  Utils.getTag Tag.CUSTOMER_PHONE_NUMBER tagGroups

buildUserClientDevice :: Spec.SearchReqMessage -> Maybe KTV.Device
buildUserClientDevice req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
      osTypeText = Utils.getTag Tag.USER_OS_TYPE tagGroups
      osType = osTypeText >>= (readMaybe . T.unpack)
      osVersion = Utils.getTag Tag.USER_OS_VERSION tagGroups
      modelName = Utils.getTag Tag.USER_MODEL_NAME tagGroups
      manufacturer = Utils.getTag Tag.USER_MANUFACTURER tagGroups
  KUV.mkClientDevice osType osVersion modelName manufacturer

buildUserBundleVersion :: Spec.SearchReqMessage -> Maybe Text
buildUserBundleVersion req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  T.strip <$> Utils.getTag Tag.USER_BUNDLE_VERSION tagGroups

buildUserSdkVersion :: Spec.SearchReqMessage -> Maybe Text
buildUserSdkVersion req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  T.strip <$> Utils.getTag Tag.USER_SDK_VERSION tagGroups

buildUserBackendAppVersion :: Spec.SearchReqMessage -> Maybe Text
buildUserBackendAppVersion req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  Utils.getTag Tag.USER_BACKEND_APP_VERSION tagGroups

buildRiderPreferredOption :: Spec.SearchReqMessage -> Maybe Text
buildRiderPreferredOption req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  T.strip <$> Utils.getTag Tag.RIDER_PREFERRED_OPTION tagGroups

buildEmailDomain :: Spec.SearchReqMessage -> Maybe Text
buildEmailDomain req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  Utils.getTag Tag.EMAIL_DOMAIN tagGroups

buildBusinessEmailDomain :: Spec.SearchReqMessage -> Maybe Text
buildBusinessEmailDomain req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentCustomer) >>= (.customerPerson) >>= (.personTags)
  Utils.getTag Tag.BUSINESS_EMAIL_DOMAIN tagGroups

-- customerPerson <- req ^? (ix "searchReqMessageIntent" . key "intentFulfillment" . key "fulfillmentCustomer" . key "customerPerson" . key "tags") & fromMaybeM (InvalidRequest "Missing Fields")

getIsReallocationEnabled :: Spec.SearchReqMessage -> Maybe Bool
getIsReallocationEnabled req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
      tagValue = Utils.getTag Tag.IS_REALLOCATION_ENABLED tagGroups
  readMaybe . T.unpack =<< tagValue

-- | Whether the rider app opted into the silent reallocation window at search time.
-- Carried only so reallocation search tries can be attributed to that cohort.
getIsSilentReallocationEnabled :: Spec.SearchReqMessage -> Maybe Bool
getIsSilentReallocationEnabled req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
      tagValue = Utils.getTag Tag.IS_SILENT_REALLOCATION_ENABLED tagGroups
  readMaybe . T.unpack =<< tagValue

-- | Length of the rider-side silent window, sent only when the rider is in the silent cohort.
getSilentReallocationWindowSeconds :: Spec.SearchReqMessage -> Maybe Seconds
getSilentReallocationWindowSeconds req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
      tagValue = Utils.getTag Tag.SILENT_REALLOCATION_WINDOW_SECONDS tagGroups
  Seconds <$> (readMaybe . T.unpack =<< tagValue)

buildRoutePoints :: Spec.SearchReqMessage -> Maybe [Maps.LatLong]
buildRoutePoints req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  decode . encodeUtf8 =<< Utils.getTag Tag.WAYPOINTS tagGroups

buildMultipleRoutesTag :: Spec.SearchReqMessage -> Maybe [Maps.RouteInfo]
buildMultipleRoutesTag req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  decode . encodeUtf8 =<< Utils.getTag Tag.MULTIPLE_ROUTES tagGroups

getDriverIdentifier :: Spec.SearchReqMessage -> Maybe DRL.DriverIdentifier
getDriverIdentifier req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentFulfillment) >>= (.fulfillmentTags)
  decode . encodeUtf8 =<< Utils.getTag Tag.DRIVER_IDENTITY tagGroups

getPaymentMode :: Spec.SearchReqMessage -> Maybe DMPM.PaymentMode
getPaymentMode req = do
  let tagGroups = req.searchReqMessageIntent >>= (.intentPayment) >>= (.paymentTags)
  isTestMode <- readMaybe . T.unpack =<< Utils.getTagV2Compat Tag.BPP_TERMS Tag.STRIPE_TEST tagGroups
  pure $ if isTestMode then DMPM.TEST else DMPM.LIVE

-- | Extract category.descriptor.code from intent (v2.1.0 format)
getCategoryCode :: Spec.SearchReqMessage -> Maybe Text
getCategoryCode req =
  req.searchReqMessageIntent
    >>= (.intentCategory)
    >>= (.categoryDescriptor)
    >>= (.descriptorCode)

-- | Map ONDC 2.1.0 category codes to RiderPreferredOption
mapCategoryCodeToRiderPreferred :: Text -> DRPO.RiderPreferredOption
mapCategoryCodeToRiderPreferred = \case
  "ON_DEMAND_TRIP" -> DRPO.OneWay
  "ON_DEMAND_RENTAL" -> DRPO.Rental
  "SCHEDULED_TRIP" -> DRPO.OneWay
  "SCHEDULED_RENTAL" -> DRPO.Rental
  -- New EasyBooking category code (destination-less search, Regular/Progressive fare).
  "ON_DEMAND_EASY_BOOKING" -> DRPO.EasyBooking
  "SHARED_ROUTE_TRIP" -> DRPO.SharedRoute
  _ -> DRPO.OneWay

firstStop :: [Spec.Stop] -> Maybe Spec.Stop
firstStop = find (\stop -> Spec.stopType stop == Just (show Enums.START))

lastStop :: [Spec.Stop] -> Maybe Spec.Stop
lastStop = find (\stop -> Spec.stopType stop == Just (show Enums.END))

intermediateStops :: [Spec.Stop] -> [Spec.Stop]
intermediateStops = filter (\stop -> Spec.stopType stop == Just (show Enums.INTERMEDIATE_STOP))

sequenceStops :: Maybe String -> [Spec.Stop] -> [Spec.Stop]
sequenceStops pickupStopId stops = go pickupStopId []
  where
    go mbPreviousStopId acc = do
      case mbPreviousStopId of
        Nothing -> acc
        Just previousStopId -> do
          case findNextStop previousStopId of
            Just nextStop -> go nextStop.stopId (acc ++ [nextStop])
            Nothing -> acc

    findNextStop :: String -> Maybe Spec.Stop
    findNextStop prevStopId = stops & find (\stop -> stop.stopParentStopId == Just prevStopId)
