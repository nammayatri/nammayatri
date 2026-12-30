{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Beckn.ACL.OnCancel
  ( buildOnCancelMessageV2,
    module Reexport,
  )
where

import qualified Beckn.ACL.Common as Common
import qualified Beckn.OnDemand.Utils.Common as BUtils
import qualified Beckn.OnDemand.Utils.OndcScheduledRide.Common as OSRCommon
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import BecknV2.OnDemand.FareBreakup.Tax (mkTaxBreakup)
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified BecknV2.OnDemand.Settlement as Settlement
import qualified BecknV2.OnDemand.Tags as Tags
import qualified BecknV2.OnDemand.Types as Spec
import qualified BecknV2.OnDemand.Utils.Common as Utils
import BecknV2.OnDemand.Utils.Constructors
import qualified BecknV2.OnDemand.Utils.Context as CU
import BecknV2.OnDemand.Utils.Payment
import qualified Data.List as L
import Data.Time (NominalDiffTime)
import qualified Domain.Action.UI.Person as DP
import Domain.Types
import qualified Domain.Types.BecknConfig as DBC
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.CancellationConsequenceMatrix as Fields
import qualified Domain.Types.CancellationDuesDetails as DCDD
import qualified Domain.Types.DriverStats as Fields
import qualified Domain.Types.FarePolicy as FarePolicyD
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import Domain.Types.OnCancel as Reexport
import qualified Domain.Types.OnCancel as OC
import Domain.Types.PaymentChargeBearer (PaymentChargeBearer (..))
import Domain.Types.Ride
import qualified Domain.Types.Vehicle as DVeh
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions
import Kernel.External.Encryption (decrypt)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common hiding (mkPrice)
import qualified Kernel.Utils.Common as Common (mkPrice)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified SharedLogic.CancellationFault as CancellationFault
import SharedLogic.FareCalculator
import qualified SharedLogic.FarePolicy as SFP
import SharedLogic.MerchantPaymentMethod (resolveBookingPaymentMethodInfo)
import qualified Storage.CachedQueries.BecknConfig as QBC
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.CancellationConsequenceMatrix as QCCM
import qualified Storage.Queries.CancellationDuesDetails as QCDD
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RiderDetails as QRiderDetails
import qualified Storage.Queries.Vehicle as QVeh
import Tools.Error
import qualified Tools.Fields as Fields

buildOnCancelMessageV2 ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl]
  ) =>
  DM.Merchant ->
  Maybe Context.City ->
  Maybe Context.Country ->
  Text ->
  OnCancelBuildReq ->
  Maybe Text ->
  m Spec.OnCancelReq
buildOnCancelMessageV2 merchant mbBapCity mbBapCountry cancelStatus (OC.BookingCancelledBuildReqV2 OC.DBookingCancelledReqV2 {..}) mbMsgId = do
  msgId <- maybe generateGUID return mbMsgId
  let bppId = getShortId $ merchant.subscriberId
      city = fromMaybe merchant.city mbBapCity
      country = fromMaybe merchant.country mbBapCountry
  bppUri <- BUtils.mkBppUri merchant.id.getId
  mbRide' <- case mbRide of
    Just _ -> pure mbRide
    Nothing -> QRide.findOneByBookingId booking.id
  mbCancellationDuesDetails <- maybe (pure Nothing) (QCDD.findByRideId . (.id)) mbRide'
  -- consequence-matrix row that produced the charge: carries the BAP-side notification key
  mbConsequenceRow <- maybe (pure Nothing) (QCCM.findByPrimaryKey . Id) (mbCancellationDuesDetails >>= (.cancellationConsequenceRowId))
  let mbCustomerNotificationKey = (.customerNotificationKey) =<< mbConsequenceRow
  -- Soft cancel runs before any dues row exists, so the collection mode comes from the
  -- matrix row stashed on the ride by the soft-cancel quote (lets the BAP tell the rider
  -- whether the fee will be captured immediately or carried to the next ride)
  mbSoftCancelRow <-
    if isNothing mbCancellationDuesDetails && cancelStatus == show Enums.SOFT_CANCEL
      then maybe (pure Nothing) (QCCM.findByPrimaryKey . Id) (mbRide' >>= (.cancellationConsequenceRowIdIfCancelled))
      else pure Nothing
  -- Fault verdict for the BAP, only when the customer is at fault. Driver cancels only, because after a
  -- reallocation or driver swap the latest ride can still carry the previous driver's verdict, which
  -- says nothing about this cancel.
  let mbFaultParty = guard (cancellationSource == SBCR.ByDriver) *> mfilter (== show CancellationFault.CustomerAtFault) (mbRide' >>= (.cancellationFaultVerdict))
  let mbCollectionMode = (mbCancellationDuesDetails >>= (.cancellationCollectionMode)) <|> (show <$> (mbSoftCancelRow >>= (.collectionMode)))
  -- a shared-route run's booking has no rider (its seats are the rider platform's), so its cancel carries no customer phone
  customerPhoneNo <- forM booking.riderId $ \riderId -> do
    riderDetails <- runInReplica $ QRiderDetails.findById riderId >>= fromMaybeM (RiderDetailsNotFound riderId.getId)
    decrypt riderDetails.mobileNumber
  let vehicleCategory = Utils.mapServiceTierToCategory booking.vehicleServiceTier
  mbVehicle <- maybe (pure Nothing) (runInReplica . QVeh.findById . (.driverId)) mbRide'
  mbPerson <- maybe (pure Nothing) (runInReplica . QPerson.findById . (.driverId)) mbRide'
  mbDriverStats <- maybe (pure Nothing) (runInReplica . QDriverStats.findById . (.driverId)) mbRide'
  mbFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
  becknConfig <- QBC.findByMerchantIdDomainAndVehicle merchant.id (show Context.MOBILITY) vehicleCategory >>= fromMaybeM (InternalError "Beckn Config not found")
  let driverName = DP.getPersonFullName =<< mbPerson
      driverGender = mbPerson <&> \p -> show p.gender -- ONDC v2.1.0: extract driver gender
      driverRating = show <$> (mbDriverStats >>= (.rating))
  driverPhone <- maybe (pure Nothing) DP.getPersonNumber mbPerson
  -- Needed only by the ONDC override below; resolved here rather than threaded through
  -- buildOnCancelReq, which every other cancel path also calls.
  isValueAddNP <- CQVAN.isValueAddNP booking.bapId
  mbPaymentMethodInfo <- resolveBookingPaymentMethodInfo booking
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  onCancelReq <- buildOnCancelReq Context.ON_CANCEL Context.MOBILITY msgId bppId bppUri city country cancelStatus merchant driverName driverGender customerPhoneNo (OC.BookingCancelledBuildReqV2 OC.DBookingCancelledReqV2 {..}) (mbRide' <&> (.status)) becknConfig mbVehicle mbFarePolicy driverPhone mbCancellationDuesDetails mbCollectionMode mbCustomerNotificationKey mbFaultParty driverRating mbPaymentMethodInfo transporterConfig.scheduleRideBufferTime
  patchedMessage <- OSRCommon.applyOnCancelOrderOverridesIfEnabled isValueAddNP booking onCancelReq.onCancelReqMessage
  pure onCancelReq {Spec.onCancelReqMessage = patchedMessage}

buildOnCancelReq ::
  (MonadFlow m, EncFlow m r) =>
  Context.Action ->
  Context.Domain ->
  Text ->
  Text ->
  BaseUrl ->
  Context.City ->
  Context.Country ->
  Text ->
  DM.Merchant ->
  Maybe Text ->
  Maybe Text -> -- driverGender
  Maybe Text -> -- customerPhoneNo
  OC.OnCancelBuildReq ->
  Maybe RideStatus ->
  DBC.BecknConfig ->
  Maybe DVeh.Vehicle ->
  Maybe FarePolicyD.FullFarePolicy ->
  Maybe Text ->
  Maybe DCDD.CancellationDuesDetails ->
  Maybe Text -> -- collection mode
  Maybe Text ->
  Maybe Text -> -- fault party
  Maybe Text -> -- driverRating
  Maybe DMPM.PaymentMethodInfo ->
  NominalDiffTime -> -- the city's scheduled ride buffer: the pickup window said on a scheduled booking
  m Spec.OnCancelReq
buildOnCancelReq action domain messageId bppSubscriberId bppUri city country cancelStatus merchant driverName driverGender customerPhoneNo (OC.BookingCancelledBuildReqV2 OC.DBookingCancelledReqV2 {..}) rideStatus becknConfig mbVehicle mbFarePolicy driverPhone mbCancellationDuesDetails mbCollectionMode mbCustomerNotificationKey mbFaultParty driverRating mbPaymentMethodInfo scheduleRideBufferTime = do
  ttl <- becknConfig.onCancelTTLSec & fromMaybeM (InternalError "Invalid ttl") <&> Utils.computeTtlISO8601
  bapUri <- Kernel.Prelude.parseBaseUrl booking.bapUri
  context <- CU.buildContextV2 action domain messageId (Just booking.transactionId) booking.bapId bapUri (Just bppSubscriberId) (Just bppUri) city country (Just ttl)
  pure $
    Spec.OnCancelReq
      { onCancelReqError = Nothing,
        onCancelReqContext = context,
        onCancelReqMessage = buildOnCancelMessageReqV2 booking cancelStatus cancellationSource cancellationFee cancellationReasonCode merchant driverName driverGender customerPhoneNo becknConfig rideStatus mbVehicle mbFarePolicy driverPhone mbCancellationDuesDetails mbCollectionMode mbCustomerNotificationKey mbFaultParty driverRating mbPaymentMethodInfo mbInvoiceDocumentUrl scheduleRideBufferTime
      }

buildOnCancelMessageReqV2 :: DRB.Booking -> Text -> SBCR.CancellationSource -> Maybe PriceAPIEntity -> Maybe Text -> DM.Merchant -> Maybe Text -> Maybe Text -> Maybe Text -> DBC.BecknConfig -> Maybe RideStatus -> Maybe DVeh.Vehicle -> Maybe FarePolicyD.FullFarePolicy -> Maybe Text -> Maybe DCDD.CancellationDuesDetails -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe DMPM.PaymentMethodInfo -> Maybe Text -> NominalDiffTime -> Maybe Spec.ConfirmReqMessage
buildOnCancelMessageReqV2 booking cancelStatus cancellationSource cancellationFee cancellationReasonCode merchant driverName driverGender customerPhoneNo becknConfig rideStatus mbVehicle mbFarePolicy driverPhone mbCancellationDuesDetails' mbCollectionMode mbCustomerNotificationKey mbFaultParty driverRating mbPaymentMethodInfo mbInvoiceDocumentUrl scheduleRideBufferTime = do
  Just $
    Spec.ConfirmReqMessage
      { confirmReqMessageOrder = tfOrder booking cancelStatus cancellationSource cancellationFee cancellationReasonCode merchant driverName driverGender customerPhoneNo becknConfig rideStatus mbVehicle mbFarePolicy driverPhone mbCancellationDuesDetails' mbCollectionMode mbCustomerNotificationKey mbFaultParty driverRating mbPaymentMethodInfo mbInvoiceDocumentUrl scheduleRideBufferTime
      }

tfOrder :: DRB.Booking -> Text -> SBCR.CancellationSource -> Maybe PriceAPIEntity -> Maybe Text -> DM.Merchant -> Maybe Text -> Maybe Text -> Maybe Text -> DBC.BecknConfig -> Maybe RideStatus -> Maybe DVeh.Vehicle -> Maybe FarePolicyD.FullFarePolicy -> Maybe Text -> Maybe DCDD.CancellationDuesDetails -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe DMPM.PaymentMethodInfo -> Maybe Text -> NominalDiffTime -> Spec.Order
tfOrder booking cancelStatus cancellationSource cancellationFee cancellationReasonCode merchant driverName driverGender customerPhoneNo becknConfig rideStatus mbVehicle mbFarePolicy driverPhone mbCancellationDuesDetails' mbCollectionMode mbCustomerNotificationKey mbFaultParty driverRating mbPaymentMethodInfo mbInvoiceDocumentUrl scheduleRideBufferTime = do
  Spec.Order
    { orderId = Just booking.id.getId,
      -- ONDC on_cancel: attach the cancellation tax-invoice PDF (pre-signed URL) so
      -- the BAP receives it in the cancellation response, mirroring on_status.
      orderDocuments = Utils.mkInvoiceDocuments <$> mbInvoiceDocumentUrl,
      -- Cancellation-consequence handoff to the BAP: how the fee is collected
      -- (matrix collectionMode) + the rider notification key + who the cancellation is blamed on
      orderTags = Tags.convertToTagGroup [(Tags.CANCELLATION_COLLECTION_MODE, mbCollectionMode), (Tags.CUSTOMER_CANCELLATION_NOTIFICATION_KEY, mbCustomerNotificationKey), (Tags.CANCELLATION_FAULT_PARTY, mbFaultParty)],
      orderStatus = Just cancelStatus,
      orderFulfillments = tfFulfillments booking driverName driverGender customerPhoneNo rideStatus mbVehicle driverPhone driverRating scheduleRideBufferTime,
      orderCancellation = tfCancellation (fromMaybe False becknConfig.sendOndcCancellationCodes) cancellationSource cancellationReasonCode,
      orderBilling = Nothing,
      orderCancellationTerms = Just $ tfCancellationTerms grossCancellationFee,
      orderItems = tfItems booking merchant mbFarePolicy,
      orderPayments = map (\payment -> payment {Spec.paymentTags = payment.paymentTags <> (mbCancellationDuesDetails' >>= cancellationSettlementTags)}) <$> tfPayments (Common.mkPrice (Just booking.currency) booking.estimatedFare) merchant becknConfig booking.paymentId (show <$> booking.paymentInstrument) mbPaymentMethodInfo booking.paymentStatus,
      orderProvider = BUtils.tfProvider (Just merchant) becknConfig,
      orderQuote = tfQuotation booking mbCancellationDuesDetails',
      orderCreatedAt = Just booking.createdAt,
      orderUpdatedAt = Just booking.updatedAt
    }
  where
    customerPaymentCharge
      | cancelStatus == show Enums.CANCELLED = maybe 0 (\cdd -> customerBorneCancellationCharge booking.paymentChargeDetails cdd.paymentCharge cdd.paymentChargeTaxBreakup) mbCancellationDuesDetails'
      | otherwise = 0
    grossCancellationFee = cancellationFee <&> \fee -> PriceAPIEntity {amount = fee.amount + customerPaymentCharge, currency = fee.currency}
    cancellationSettlementTags cdd =
      Settlement.settlementTagGroups
        Settlement.SettlementTags
          { commission = cdd.cancellationCommission,
            commissionTaxBreakup = cdd.cancellationCommissionTaxBreakup,
            paymentCharge = (+ Tax.taxTotal cdd.paymentChargeTaxBreakup) <$> cdd.paymentCharge,
            paymentChargeTaxBreakup = cdd.paymentChargeTaxBreakup,
            paymentChargeDetails = booking.paymentChargeDetails
          }

tfFulfillments :: DRB.Booking -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe RideStatus -> Maybe DVeh.Vehicle -> Maybe Text -> Maybe Text -> NominalDiffTime -> Maybe [Spec.Fulfillment]
tfFulfillments booking driverName driverGender customerPhoneNo rideStatus mbVehicle driverPhone driverRating scheduleRideBufferTime = do
  let stops = BUtils.mkStops' booking.fromLocation booking.toLocation booking.stops booking.specialZoneOtpCode Nothing (Just booking.startTime) (BUtils.mkScheduledPickupDuration scheduleRideBufferTime booking.isScheduled)
  Just
    [ emptyFulfillment
        { Spec.fulfillmentId = Just booking.quoteId,
          Spec.fulfillmentState = mkFulfillmentState rideStatus,
          Spec.fulfillmentStops = stops,
          Spec.fulfillmentType = Just $ Utils.tripCategoryToFulfillmentType booking.tripCategory,
          Spec.fulfillmentAgent = tfAgent booking driverName driverGender driverPhone driverRating,
          Spec.fulfillmentCustomer = tfCustomer booking customerPhoneNo,
          Spec.fulfillmentVehicle = tfVehicle mbVehicle
        }
    ]
  where
    mkFulfillmentState rideStatus' =
      Just $
        Spec.FulfillmentState
          { fulfillmentStateDescriptor =
              Just $ emptyDescriptor {Spec.descriptorCode = (Just . show . BUtils.mapRideStatus) rideStatus'}
          }

tfQuotation :: DRB.Booking -> Maybe DCDD.CancellationDuesDetails -> Maybe Spec.Quotation
tfQuotation booking mbCancellationDuesDetails' =
  Just
    emptyQuotation
      { Spec.quotationBreakup = mkQuotationBreakup booking mbCancellationDuesDetails',
        Spec.quotationPrice = tfQuotationPrice booking
      }

tfQuotationPrice :: DRB.Booking -> Maybe Spec.Price
tfQuotationPrice booking =
  Just
    emptyPrice
      { Spec.priceCurrency = Just $ show booking.currency,
        Spec.priceOfferedValue = Just $ highPrecMoneyToText booking.estimatedFare,
        Spec.priceValue = Just $ highPrecMoneyToText booking.estimatedFare
      }

mkQuotationBreakup :: DRB.Booking -> Maybe DCDD.CancellationDuesDetails -> Maybe [Spec.QuotationBreakupInner]
mkQuotationBreakup booking mbCancellationDuesDetails' =
  Just $
    case mbCancellationDuesDetails' of
      Just cancellationDuesDetails ->
        mkQuotationBreakupInner (show Enums.RIDE_CANCELLATION_CHARGES) (mkPrice (fromMaybe 0 cancellationDuesDetails.cancellationFee)) :
        map (\(title, amount) -> mkQuotationBreakupInner title (mkPrice amount)) (componentTaxLines ((.cancellationFee) FB.taxTags) (cancellationDuesDetails.cancellationFeeTaxBreakup <|> mkTaxBreakup cancellationDuesDetails.cancellationFeeTax Nothing Nothing Nothing))
          <> case (booking.paymentChargeDetails, cancellationDuesDetails.paymentCharge) of
            (Just details, Just charge)
              | details.bearer == PAYMENT_CUSTOMER ->
                mkQuotationBreakupInner (show Enums.PAYMENT_CHARGE) (mkPrice charge) :
                map (\(title, amount) -> mkQuotationBreakupInner title (mkPrice amount)) (componentTaxLines ((.paymentCharge) FB.taxTags) cancellationDuesDetails.paymentChargeTaxBreakup)
            _ -> []
      Nothing -> []
  where
    mkPrice money =
      Just
        emptyPrice
          { Spec.priceCurrency = Just $ show booking.currency,
            Spec.priceValue = Just $ highPrecMoneyToText money
          }

    mkQuotationBreakupInner title price =
      Spec.QuotationBreakupInner
        { quotationBreakupInnerPrice = price,
          quotationBreakupInnerTitle = Just title
        }

tfPayments :: Price -> DM.Merchant -> DBC.BecknConfig -> Maybe Text -> Maybe Text -> Maybe DMPM.PaymentMethodInfo -> Maybe Text -> Maybe [Spec.Payment]
tfPayments estimatedFare merchant bppConfig mbPaymentId mPaymentInstrument mbPaymentMethodInfo mbBapPaymentStatus = do
  let mPrice = Just estimatedFare
  let mkParams :: Maybe BknPaymentParams = decodeFromText =<< bppConfig.paymentParamsJson
  Just . L.singleton . BUtils.withBapPaymentStatus mbBapPaymentStatus $ mkPayment (show merchant.city) (BUtils.resolvePaymentCollectedBy mbPaymentMethodInfo bppConfig) Enums.NOT_PAID mPrice mbPaymentId mkParams bppConfig.settlementType bppConfig.settlementWindow bppConfig.staticTermsUrl bppConfig.buyerFinderFee False Nothing mPaymentInstrument

tfItems :: DRB.Booking -> DM.Merchant -> Maybe FarePolicyD.FullFarePolicy -> Maybe [Spec.Item]
tfItems booking merchant mbFarePolicy =
  Just
    [ emptyItem
        { Spec.itemDescriptor = BUtils.tfItemDescriptor booking,
          Spec.itemFulfillmentIds = Just [booking.quoteId],
          Spec.itemId = Just $ maybe (Common.mkItemId merchant.shortId.getShortId booking.vehicleServiceTier) getId (booking.estimateId),
          Spec.itemCategoryIds = Just [BUtils.tripCategoryToCategoryCode booking.tripCategory],
          Spec.itemPaymentIds = tfPaymentId booking.paymentId,
          Spec.itemPrice = tfItemPrice booking,
          Spec.itemTags = BUtils.mkRateCardTag Nothing booking.fareParams.customerCancellationDues Nothing booking.estimatedFare booking.fareParams.congestionChargeViaDp (Just . FarePolicyD.fullFarePolicyToFarePolicy =<< mbFarePolicy) Nothing Nothing Nothing (not $ null booking.stops)
        }
    ]

tfPaymentId :: Maybe Text -> Maybe [Text]
tfPaymentId mbPaymentId = do
  paymentId <- mbPaymentId
  Just [paymentId]

tfItemPrice :: DRB.Booking -> Maybe Spec.Price
tfItemPrice booking =
  Just
    emptyPrice
      { Spec.priceCurrency = Just $ show booking.currency,
        Spec.priceValue = Just $ highPrecMoneyToText booking.estimatedFare
      }

tfVehicle :: Maybe DVeh.Vehicle -> Maybe Spec.Vehicle
tfVehicle mbVehicle =
  mbVehicle >>= \vehicle -> do
    let (category, variant) = BUtils.castVariant vehicle.variant
    Just $
      emptyVehicle
        { Spec.vehicleColor = Just vehicle.color,
          Spec.vehicleModel = Just vehicle.model,
          Spec.vehicleRegistration = Just vehicle.registrationNo,
          Spec.vehicleCategory = Just category,
          Spec.vehicleVariant = Just variant,
          Spec.vehicleEnergyType = vehicle.energyType
        }

tfAgent :: DRB.Booking -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Spec.Agent
tfAgent _booking driverName driverGender driverPhone driverRating = do
  Just $
    Spec.Agent
      { agentContact = Common.tfContact driverPhone,
        agentPerson = Just $ emptyPerson {Spec.personName = driverName, Spec.personGender = driverGender},
        agentRating = driverRating
      }

tfCustomer :: DRB.Booking -> Maybe Text -> Maybe Spec.Customer
tfCustomer booking customerPhoneNo = do
  Just $
    Spec.Customer
      { customerContact =
          Just Spec.Contact {contactPhone = customerPhoneNo},
        customerPerson =
          Just $ emptyPerson {Spec.personName = booking.riderName}
      }

tfCancellation :: Bool -> SBCR.CancellationSource -> Maybe Text -> Maybe Spec.Cancellation
tfCancellation sendOndcCodes cancellationSource cancellationReasonCode =
  Just $
    Spec.Cancellation
      { cancellationCancelledBy = castCancellatonSource cancellationSource,
        cancellationReason = Common.mkCancellationReason sendOndcCodes cancellationReasonCode Nothing
      }
  where
    castCancellatonSource = \case
      SBCR.ByUser -> Just (show Enums.CONSUMER)
      SBCR.ByDriver -> Just (show Enums.PROVIDER)
      _ -> Just (show Enums.PROVIDER) -- if it is cancelled by any other source like by ByMerchant, ByAllocator or ByApplication then we are considering as ByProvider

tfCancellationTerms :: Maybe PriceAPIEntity -> [Spec.CancellationTerm]
tfCancellationTerms cancellationFee =
  L.singleton
    Spec.CancellationTerm
      { cancellationTermCancellationFee = BUtils.tfCancellationFee cancellationFee,
        cancellationTermFulfillmentState = BUtils.tfFulfillmentState Enums.RIDE_CANCELLED,
        cancellationTermReasonRequired = Just False -- TODO : Make true if reason parsing is added
      }
