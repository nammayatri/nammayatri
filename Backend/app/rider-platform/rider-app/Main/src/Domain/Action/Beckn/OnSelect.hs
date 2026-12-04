{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.OnSelect
  ( module Domain.Action.Beckn.OnSelect,
  )
where

import qualified Beckn.ACL.Init as ACL
import qualified Domain.Action.Beckn.OnSearch as DOnSearch
import qualified Domain.Action.UI.Confirm as DConfirm
import Domain.Types
import qualified Domain.Types.DriverOffer as DDriverOffer
import qualified Domain.Types.Estimate as DEstimate
import qualified Domain.Types.EstimateStatus as DEstimate
import qualified Domain.Types.FareBreakup as DFareBreakup
import Domain.Types.FareBreakupInfo (FareBreakupInfoItem)
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.ServiceTierType as DVST
import Domain.Types.VehicleVariant
import qualified Domain.Types.VehicleVariant as DV
import Environment
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common hiding (id)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.Error.BaseError.HTTPError.BecknAPIError
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.Confirm as SConfirm
import qualified SharedLogic.FareBreakupInfo as SFareBreakupInfo
import SharedLogic.Type
import qualified Storage.CachedQueries.BppDetails as CQBPP
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.Queries.Estimate as QEstimate
import qualified Storage.Queries.Person as Person
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite
import qualified Storage.Queries.Quote as QQuote
import Tools.Error
import Tools.Event
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import qualified Tools.Notifications as Notify

data DOnSelectReq = DOnSelectReq
  { bppEstimateId :: Id DEstimate.BPPEstimate,
    providerInfo :: ProviderInfo,
    quotesInfo :: [QuoteInfo]
  }

data ProviderInfo = ProviderInfo
  { providerId :: Text,
    name :: Maybe Text,
    url :: BaseUrl,
    mobileNumber :: Maybe Text
  }

data QuoteInfo = QuoteInfo
  { vehicleVariant :: VehicleVariant,
    estimatedFare :: Price,
    discount :: Maybe Price,
    -- estimatedTotalFare :: Price,
    quoteDetails :: DriverOfferQuoteDetails,
    specialLocationTag :: Maybe Text,
    serviceTierName :: Maybe Text,
    serviceTierType :: Maybe DVST.ServiceTierType,
    serviceTierShortDesc :: Maybe Text,
    isCustomerPrefferedSearchRoute :: Maybe Bool,
    isBlockedRoute :: Maybe Bool,
    quoteValidTill :: UTCTime,
    billingCategory :: BillingCategory,
    tripCategory :: TripCategory,
    quoteBreakupList :: [DOnSearch.QuoteBreakupInfo],
    fareBreakups :: [FareBreakupInfoItem]
  }

data DriverOfferQuoteDetails = DriverOfferQuoteDetails
  { driverName :: Text,
    durationToPickup :: Maybe Int, -- Seconds?
    distanceToPickup :: Maybe HighPrecMeters,
    validTill :: UTCTime,
    rating :: Maybe Centesimal,
    isUpgradedToCab :: Maybe Bool,
    bppDriverQuoteId :: Text,
    isSafetyPlus :: Bool,
    driverSelectedFare :: Maybe HighPrecMoney -- v2.1.0: driver's counter-offer fare from quote breakup
  }
  deriving (Generic, Show)

data OnSelectValidatedReq = OnSelectValidatedReq
  { estimate :: DEstimate.Estimate,
    searchRequest :: QSRLite.SearchRequestLite,
    person :: DPerson.Person,
    bppEstimateId :: Id DEstimate.BPPEstimate,
    providerInfo :: ProviderInfo,
    quotesInfo :: [QuoteInfo]
  }
  deriving (Generic)

onSelect ::
  OnSelectValidatedReq ->
  Flow ()
onSelect OnSelectValidatedReq {..} = do
  now <- getCurrentTime
  quotes <- traverse (buildSelectedQuote estimate providerInfo now searchRequest) quotesInfo
  forM_ quotes $ \quote -> do
    triggerQuoteEvent QuoteEventData {quote = quote, person = person, merchantId = searchRequest.merchantId}
  QQuote.createMany quotes
  forM_ (zip quotes quotesInfo) $ \(quote, quoteInfo) ->
    unless (null quoteInfo.fareBreakups) $ SFareBreakupInfo.upsertFareBreakupInfo quote.id.getId DFareBreakup.QUOTE quoteInfo.fareBreakups (Just searchRequest.merchantId) (Just searchRequest.merchantOperatingCityId)
  void $ QEstimate.updateStatusAndProviderUrl DEstimate.GOT_DRIVER_QUOTE providerInfo.url estimate.id
  if searchRequest.autoAssignEnabledV2 == Just True
    then do
      let lowestFareQuote = selectLowestFareQuote quotes
      case lowestFareQuote of
        Just (autoAssignQuote, False) -> do
          -- Lock Description: This is a Lock held between OnSelect which calls Confirm Internally to create Booking and UI Confirm for the Quote, if UI Confirm is OnGoing then the OnSelect will not do Confirm and simply ignore.
          -- Lock Release: Held for 10 seconds once acquired.
          isLockAcquired <- SConfirm.tryInitTriggerLock autoAssignQuote.requestId
          when isLockAcquired $ do
            merchant <- CQM.findById searchRequest.merchantId >>= fromMaybeM (MerchantNotFound searchRequest.merchantId.getId)
            let dConfirmReq = SConfirm.DConfirmReq {personId = person.id, dashboardAgentId = Nothing, quote = autoAssignQuote, paymentMethodId = searchRequest.selectedPaymentMethodId, paymentInstrument = searchRequest.selectedPaymentInstrument, merchant, requiresPaymentBeforeConfirm = False, mbOneShotDetails = Nothing, mbBetterDriverSwapDetails = Nothing, supportsBookingDeposit = Nothing, numberOfPassengers = Nothing, numberOfCheckInBags = Nothing, numberOfCabinBags = Nothing}
            dConfirmRes <- SConfirm.confirm dConfirmReq
            becknInitReq <- ACL.buildInitReqV2 dConfirmRes
            handle (errHandler dConfirmRes.booking) $ do
              Metrics.startMetricsBap Metrics.INIT dConfirmRes.merchant.name searchRequest.id.getId dConfirmRes.booking.merchantOperatingCityId.getId
              void . withShortRetry $ CallBPP.initV2 dConfirmRes.providerUrl becknInitReq searchRequest.merchantId
        _ -> do
          bppDetails <- forM ((.providerId) <$> quotes) (\bppId -> CQBPP.findBySubscriberIdAndDomain bppId Context.MOBILITY >>= fromMaybeM (InternalError $ "BPP details not found for providerId:-" <> bppId <> "and domain:-" <> show Context.MOBILITY))
          Notify.notifyOnDriverOfferIncoming estimate.id estimate.tripCategory quotes person bppDetails
    else do
      bppDetails <- forM ((.providerId) <$> quotes) (\bppId -> CQBPP.findBySubscriberIdAndDomain bppId Context.MOBILITY >>= fromMaybeM (InternalError $ "BPP details not found for providerId:-" <> bppId <> "and domain:-" <> show Context.MOBILITY))
      Notify.notifyOnDriverOfferIncoming estimate.id estimate.tripCategory quotes person bppDetails
  where
    errHandler booking exc
      | Just BecknAPICallError {} <- fromException @BecknAPICallError exc = DConfirm.cancelBooking booking
      | Just ExternalAPICallError {} <- fromException @ExternalAPICallError exc = DConfirm.cancelBooking booking
      | otherwise = throwM exc

selectLowestFareQuote :: [DQuote.Quote] -> Maybe (DQuote.Quote, Bool)
selectLowestFareQuote (quoteInfo : quoteInfoArray) = do
  quote <-
    if null quoteInfoArray
      then Just quoteInfo
      else do
        (restQuoteResult, _) <- selectLowestFareQuote quoteInfoArray
        Just $ comparator quoteInfo restQuoteResult
  let isUpgradedToCab =
        case quote.quoteDetails of
          DQuote.DriverOfferDetails details -> fromMaybe False details.isUpgradedToCab
          _ -> False
  Just (quote, isUpgradedToCab)
selectLowestFareQuote [] = Nothing

comparator :: DQuote.Quote -> DQuote.Quote -> DQuote.Quote
comparator quote1 quote2 =
  if quote1.estimatedFare.amount < quote2.estimatedFare.amount
    then quote1
    else quote2

buildSelectedQuote ::
  MonadFlow m =>
  DEstimate.Estimate ->
  ProviderInfo ->
  UTCTime ->
  QSRLite.SearchRequestLite ->
  QuoteInfo ->
  m DQuote.Quote
buildSelectedQuote estimate providerInfo now req@QSRLite.SearchRequestLite {..} QuoteInfo {quoteBreakupList = quoteBreakupInfos, ..} = do
  uid <- generateGUID
  quoteDetails_ <- buildDriverQuoteDetails tripCategory
  quoteBreakups <- DOnSearch.buildQuoteBreakUp quoteBreakupInfos uid req.merchantId req.merchantOperatingCityId
  let quote =
        DQuote.Quote
          { id = uid,
            bookingDeposit = Nothing,
            providerId = providerInfo.providerId,
            providerUrl = providerInfo.url,
            createdAt = now,
            updatedAt = now,
            quoteDetails = quoteDetails_,
            requestId = estimate.requestId,
            itemId = estimate.itemId,
            validTill = quoteValidTill,
            estimatedTotalFare = estimatedFare,
            estimatedPickupDuration = Nothing,
            vehicleServiceTierType = fromMaybe (DV.castVariantToServiceTier vehicleVariant) serviceTierType,
            tollChargesInfo =
              ((,) <$> (estimate.tollChargesInfo <&> (.tollCharges)) <*> (estimate.tollChargesInfo <&> (.tollNames)))
                <&> \(tollCharges', tollNames') ->
                  DQuote.TollChargesInfo
                    { tollCharges = tollCharges',
                      tollNames = tollNames'
                    },
            vehicleServiceTierAirConditioned = estimate.vehicleServiceTierAirConditioned,
            isAirConditioned = estimate.isAirConditioned,
            driverCancellationNotAllowed = estimate.driverCancellationNotAllowed,
            vehicleServiceTierSeatingCapacity = estimate.vehicleServiceTierSeatingCapacity,
            vehicleServiceTierLuggageCapacity = estimate.vehicleServiceTierLuggageCapacity,
            luggageFitEnabled = estimate.luggageFitEnabled,
            specialLocationName = estimate.specialLocationName,
            specialLocationSupportNumber = Nothing,
            fareSettlementType = estimate.fareSettlementType,
            quoteBreakupList = quoteBreakups,
            tripCategory = Just tripCategory,
            vehicleIconUrl = estimate.vehicleIconUrl,
            isSafetyPlus = quoteDetails.isSafetyPlus,
            billingCategory = billingCategory,
            selectedOfferId = estimate.selectedOfferId,
            selectedOfferDiscountAmount = estimate.selectedOfferDiscountAmount,
            fixedPriceIncludedCharges = estimate.fixedPriceIncludedCharges,
            area = estimate.area,
            navigationInstruction = estimate.navigationInstruction,
            riderTaxRates = estimate.riderTaxRates,
            ..
          }
  pure quote
  where
    buildDriverQuoteDetails = \case
      Ambulance _ -> DQuote.AmbulanceDetails <$> buildDriverOffer estimate.id quoteDetails req tripCategory
      Delivery _ -> DQuote.DeliveryDetails <$> buildDriverOffer estimate.id quoteDetails req tripCategory
      _ -> DQuote.DriverOfferDetails <$> buildDriverOffer estimate.id quoteDetails req tripCategory

buildDriverOffer ::
  MonadFlow m =>
  Id DEstimate.Estimate ->
  DriverOfferQuoteDetails ->
  QSRLite.SearchRequestLite ->
  TripCategory ->
  m DDriverOffer.DriverOffer
buildDriverOffer estimateId DriverOfferQuoteDetails {..} searchRequest tripCategory = do
  uid <- generateGUID
  now <- getCurrentTime
  let _driverSelectedFare = driverSelectedFare -- v2.1.0: parsed from quote breakup; wire to domain when DriverOffer schema updated
  pure
    DDriverOffer.DriverOffer
      { id = uid,
        merchantId = Just searchRequest.merchantId,
        merchantOperatingCityId = Just searchRequest.merchantOperatingCityId,
        bppQuoteId = bppDriverQuoteId,
        status = DDriverOffer.ACTIVE,
        createdAt = now,
        updatedAt = now,
        distanceUnit = searchRequest.distanceUnit,
        distanceToPickup = convertHighPrecMetersToDistance searchRequest.distanceUnit <$> distanceToPickup,
        fareProductType = Just $ getFareProductType tripCategory,
        ..
      }

validateRequest :: DOnSelectReq -> Flow OnSelectValidatedReq
validateRequest DOnSelectReq {..} = do
  estimate <- QEstimate.findByBPPEstimateId bppEstimateId >>= fromMaybeM (EstimateDoesNotExist $ "bppEstimateId-" <> bppEstimateId.getId)
  searchRequest <-
    QSRLite.findByIdLite estimate.requestId
      >>= fromMaybeM (SearchRequestDoesNotExist estimate.requestId.getId)
  let personId = searchRequest.riderId
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  whenM (duplicateCheckCond (quotesInfo <&> (.quoteDetails.bppDriverQuoteId)) providerInfo.providerId) $
    throwError $ InvalidRequest "Duplicate OnSelect quote"
  return $
    OnSelectValidatedReq
      { ..
      }
  where
    duplicateCheckCond :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => [Text] -> Text -> m Bool
    duplicateCheckCond [] _ = return False
    duplicateCheckCond (bppQuoteId_ : _) bppId_ =
      isJust <$> runInReplica (QQuote.findByBppIdAndBPPQuoteId bppId_ bppQuoteId_)
