{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Beckn.ACL.OnConfirm (buildOnConfirmReqV2) where

import Beckn.ACL.Common as ACL
import qualified Beckn.OnDemand.Utils.Common as RiderUtils
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.Tags as Tag
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils
import qualified BecknV2.OnDemand.Utils.Context as ContextV2
import qualified BecknV2.Utils as BecknV2Utils
import qualified Data.Text as T
import qualified Domain.Action.Beckn.Common as DCommon
import qualified Domain.Action.Beckn.OnConfirm as DOnConfirm
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Tools.Error

buildOnConfirmReqV2 ::
  ( HasFlowEnv m r '["_version" ::: Text],
    MonadFlow m,
    CacheFlow m r
  ) =>
  Spec.OnConfirmReq ->
  Bool ->
  m (Maybe DOnConfirm.OnConfirmReq)
buildOnConfirmReqV2 req isValueAddNP = do
  ContextV2.validateContext Context.ON_CONFIRM req.onConfirmReqContext
  handleErrorV2 req $ \message -> do
    let order = message.confirmReqMessageOrder
    fareParamsQuotationBreakup <- order.orderQuote >>= (.quotationBreakup) & fromMaybeM (InvalidRequest "Missing Quote Breakups.")
    let fareBreakups = mapMaybe ACL.mkDFareBreakup fareParamsQuotationBreakup
    case parseData message fareBreakups of
      Right dReq -> do
        case dReq of
          DOnConfirm.BookingConfirmed _ | not isValueAddNP -> do
            -- when its not a value-add-np ride flow, we need on_confirm to have DELIVERY fulfillmentType.
            let fulfType = message.confirmReqMessageOrder.orderFulfillments >>= listToMaybe >>= (.fulfillmentType) >>= readMaybe . T.unpack
            when (fulfType /= Just Enums.DELIVERY) $ do
              throwError . InvalidBecknSchema $ "Invalid fulfillment type in on_confirm:-" <> show fulfType <> ",expected:-" <> show Enums.DELIVERY
          _ -> pure ()
        return $ Just dReq
      Left err -> throwError . InvalidBecknSchema $ "on_confirm error:-" <> show err
  where
    parseData :: Spec.ConfirmReqMessage -> [DCommon.DFareBreakup] -> Either Text DOnConfirm.OnConfirmReq
    parseData message fareBreakups = do
      let order = message.confirmReqMessageOrder
      bppBookingIdText <- order.orderId & maybe (Left "Missing OrderId") Right
      let bppBookingId = Id bppBookingIdText
          fulf = order.orderFulfillments >>= listToMaybe
          mbRideOtp =
            fulf >>= (.fulfillmentStops) >>= Utils.getStartLocation >>= (.stopAuthorization)
              >>= \auth -> if auth.authorizationType == Just (show Enums.OTP) then auth.authorizationToken else Nothing
          orderTagGroups = order.orderTags
          bppInvoiceProviderInfo =
            DOnConfirm.BPPInvoiceProviderInfo
              { issuedById = BecknV2Utils.getTag Tag.ISSUED_BY_ID orderTagGroups,
                issuedByName = BecknV2Utils.getTag Tag.ISSUED_BY_NAME orderTagGroups,
                issuedByAddress = BecknV2Utils.getTag Tag.ISSUED_BY_ADDRESS orderTagGroups,
                supplierName = BecknV2Utils.getTag Tag.SUPPLIER_NAME orderTagGroups,
                supplierAddress = BecknV2Utils.getTag Tag.SUPPLIER_ADDRESS orderTagGroups,
                supplierGSTIN = BecknV2Utils.getTag Tag.SUPPLIER_GSTIN orderTagGroups,
                supplierTaxNo = BecknV2Utils.getTag Tag.SUPPLIER_TAX_NO orderTagGroups,
                supplierId = BecknV2Utils.getTag Tag.SUPPLIER_ID orderTagGroups,
                issuedByGstin = BecknV2Utils.getTag Tag.ISSUED_BY_GSTIN orderTagGroups,
                issuedByTaxNo = BecknV2Utils.getTag Tag.ISSUED_BY_TAX_NO orderTagGroups,
                issuedByLogoUrl = BecknV2Utils.getTag Tag.ISSUED_BY_LOGO_URL orderTagGroups
              }

      let isDriverDetailsPresent = fulf >>= (.fulfillmentAgent) >>= (.agentContact) >>= (.contactPhone) & isJust

      if isDriverDetailsPresent
        then do
          let agentPerson = fulf >>= (.fulfillmentAgent) >>= (.agentPerson)
              tagGroups = agentPerson >>= (.personTags)
              tagGroupsFullfillment = order.orderFulfillments >>= listToMaybe >>= (.fulfillmentTags)
              driverImage = agentPerson >>= (.personImage) >>= (.imageUrl)
              driverMobileCountryCode = Just $ fromMaybe "+91" (BecknV2Utils.getTag Tag.DRIVER_PHONE_COUNTRY_CODE tagGroups)
              driverRating :: Maybe Centesimal = readMaybe . T.unpack =<< BecknV2Utils.getTag Tag.RATING tagGroups
              driverRegisteredAt :: Maybe UTCTime = readMaybe . T.unpack =<< BecknV2Utils.getTag Tag.REGISTERED_AT tagGroups
              isDriverBirthDay = isJust $ BecknV2Utils.getTag Tag.IS_DRIVER_BIRTHDAY tagGroups
              isFreeRide = isJust $ BecknV2Utils.getTag Tag.IS_FREE_RIDE tagGroups
              previousRideEndPos = getLocationFromTagV2 tagGroupsFullfillment Tag.PREVIOUS_RIDE_DROP_LOCATION_LAT Tag.PREVIOUS_RIDE_DROP_LOCATION_LON
              vehicleAge :: Maybe Months = readMaybe . T.unpack =<< BecknV2Utils.getTag Tag.VEHICLE_AGE tagGroupsFullfillment
              driverAlternatePhoneNumber :: Maybe Text = BecknV2Utils.getTag Tag.DRIVER_ALTERNATE_NUMBER tagGroups
              isAlreadyFav = isJust $ BecknV2Utils.getTag Tag.IS_ALREADY_FAVOURITE tagGroups
              favCount :: Maybe Int = readMaybe . T.unpack =<< BecknV2Utils.getTag Tag.FAVOURITE_COUNT tagGroups
              driverAccountId = BecknV2Utils.getTag Tag.DRIVER_ACCOUNT_ID tagGroups
              isSafetyPlus' = isJust $ BecknV2Utils.getTag Tag.IS_SAFETY_PLUS tagGroups
              isTierUpgrade = fromMaybe False (readMaybe . T.unpack =<< BecknV2Utils.getTag Tag.IS_TIER_UPGRADE tagGroupsFullfillment)
              assignedServiceTierName = BecknV2Utils.getTag Tag.ASSIGNED_SERVICE_TIER_NAME tagGroupsFullfillment
              betterDriverAbortRadiusMeters = Meters <$> (readMaybe . T.unpack =<< BecknV2Utils.getTag Tag.BETTER_DRIVER_ABORT_RADIUS_METERS tagGroupsFullfillment)
              offeredAcUpgradeCharge =
                if BecknV2Utils.getTag Tag.AC_UPGRADE_AVAILABLE tagGroupsFullfillment == Just (show True)
                  then readMaybe . T.unpack =<< BecknV2Utils.getTag Tag.AC_UPGRADE_CHARGE tagGroupsFullfillment
                  else Nothing
              driverCallIdentity = BecknV2Utils.getTag Tag.DRIVER_CALL_IDENTITY tagGroups
              -- the tag, because a BPP sticking to ONDC codes reports an upcoming ride as RIDE_ASSIGNED
              isUpcoming =
                isJust (BecknV2Utils.getTag Tag.IS_SCHEDULED_RIDE_UPCOMING tagGroups)
                  || (fulf >>= (.fulfillmentState) >>= (.fulfillmentStateDescriptor) >>= (.descriptorCode)) == Just "SCHEDULED_RIDE_ASSIGNED"
          rideOtp <- maybe (Left "Missing rideOtp in on_confirm") Right mbRideOtp
          bppRideId <- fulf >>= (.fulfillmentId) & maybe (Left "Missing fulfillmentId") (Right . Id)
          driverName <- fulf >>= (.fulfillmentAgent) >>= (.agentPerson) >>= (.personName) & maybe (Left "Missing fulfillment.agent.person.name in on_confirm") Right
          driverMobileNumber <- fulf >>= (.fulfillmentAgent) >>= (.agentContact) >>= (.contactPhone) & maybe (Left "Missing fulfillment.agent.contact.phone in on_confirm") Right
          vehicleNumber <- fulf >>= (.fulfillmentVehicle) >>= (.vehicleRegistration) & maybe (Left "Missing fulfillment.vehicle.registration in on_confirm") Right
          let vehicleColor = fulf >>= (.fulfillmentVehicle) >>= (.vehicleColor)
              vehicleCategory = fulf >>= (.fulfillmentVehicle) >>= (.vehicleCategory)
              vehicleVariantText = fulf >>= (.fulfillmentVehicle) >>= (.vehicleVariant)
              assignedVehicleVariant = RiderUtils.parseVehicleVariant (T.toUpper <$> vehicleCategory) (T.toUpper <$> vehicleVariantText)
          vehicleModel <- fulf >>= (.fulfillmentVehicle) >>= (.vehicleModel) & maybe (Left "Missing fulfillment.vehicle.model in on_confirm") Right
          Right $ DOnConfirm.RideAssigned DOnConfirm.RideAssignedInfo {fareBreakups = Just fareBreakups, isSafetyPlus = isSafetyPlus', ..}
        else Right $ DOnConfirm.BookingConfirmed DOnConfirm.BookingConfirmedInfo {specialZoneOtp = mbRideOtp, ..}

handleErrorV2 ::
  (MonadFlow m) =>
  Spec.OnConfirmReq ->
  (Spec.ConfirmReqMessage -> m (Maybe DOnConfirm.OnConfirmReq)) ->
  m (Maybe DOnConfirm.OnConfirmReq)
handleErrorV2 req action =
  case req.onConfirmReqError of
    Nothing -> req.onConfirmReqMessage & maybe (pure Nothing) action
    Just err -> do
      logTagError "on_confirm req" $ "on_confirm error:-" <> show err
      pure Nothing
