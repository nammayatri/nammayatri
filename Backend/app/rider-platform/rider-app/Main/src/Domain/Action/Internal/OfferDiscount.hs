module Domain.Action.Internal.OfferDiscount where

import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified Data.Aeson as A
import Data.OpenApi (ToSchema)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.ServiceTierType as DVST
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions as B
import Kernel.External.Maps.Types (LatLong)
import qualified Kernel.External.Payment.Interface.Types as Fields
import Kernel.External.Types (Language, ServiceFlow)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common hiding (id)
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Storage.Queries.Offer as QOffer
import qualified Lib.Types.SpecialLocation as SL
import Lib.Yudhishthira.Storage.Beam.BeamFlow
import qualified SharedLogic.InternalAuth as SIA
import qualified SharedLogic.Offer as SOffer
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Ride as QRide
import qualified Tools.Fields as Fields

data OfferDiscountReq = OfferDiscountReq
  { fareAmount :: Maybe HighPrecMoney,
    fareBreakups :: Maybe [FB.BreakupLine],
    serviceTier :: Maybe DVST.ServiceTierType,
    -- | Where the ride ended, or the drop it is moving to on an edit; the booking's drop when not sent. A fixed price holds only for a ride that ends at the drop it was booked to.
    tripEndLocation :: Maybe LatLong,
    -- | Asks also for the offer's fare split texts in this language, else English.
    language :: Maybe Language,
    -- | Finds the booking by its search instead: a swapped booking's new id reaches us later.
    transactionId :: Maybe Text,
    -- | The offer the driver side got at select, whose fare split texts are returned before a one-shot booking exists here.
    offerId :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data OfferDiscountResp = OfferDiscountResp
  { discountAmount :: Maybe HighPrecMoney,
    driverMessages :: Maybe A.Value,
    fareSplitTexts :: Maybe OfferFareSplitTexts
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

getOfferDiscount ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    ServiceFlow m r,
    EsqDBReplicaFlow m r,
    BeamFlow m r,
    HasFlowEnv m r '["internalAPIKey" ::: Text, "enforcingInternalAuth" ::: Bool]
  ) =>
  Maybe Text ->
  Text ->
  OfferDiscountReq ->
  m OfferDiscountResp
getOfferDiscount apiKey bppBookingId req = do
  internalAPIKey <- asks (.internalAPIKey)
  SIA.checkInternalKey "offerDiscount" [internalAPIKey] apiKey
  mbBooking <- case req.transactionId of
    Just transactionId -> QBooking.findByTransactionId transactionId
    Nothing -> B.runInReplica $ QBooking.findByBPPBookingId (Id bppBookingId)
  case (mbBooking, req.language, req.offerId) of
    -- A one-shot assignment reaches the driver before we create its booking, with the offer the driver side got at select.
    (Nothing, Just language, Just offerId) -> do
      offer <- QOffer.findById (Id offerId) >>= fromMaybeM (InvalidRequest $ "Offer does not exist: " <> offerId)
      fareSplitTexts <- Just <$> offerFareSplitTexts (Id offer.merchantOperatingCityId) language offerId
      pure OfferDiscountResp {discountAmount = Nothing, driverMessages = Nothing, fareSplitTexts}
    _ -> offerDiscountOf req =<< fromMaybeM (BookingDoesNotExist $ maybe ("BppBookingId: " <> bppBookingId) ("TransactionId: " <>) req.transactionId) mbBooking

offerDiscountOf ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    ServiceFlow m r,
    EsqDBReplicaFlow m r,
    BeamFlow m r
  ) =>
  OfferDiscountReq ->
  DRB.Booking ->
  m OfferDiscountResp
offerDiscountOf req booking = do
  fareSplitTexts <- case (req.language, booking.selectedOfferId) of
    (Just language, Just offerId) -> Just <$> offerFareSplitTexts booking.merchantOperatingCityId language offerId
    _ -> pure Nothing
  let mbOfferBase = req.fareAmount <&> \fare -> maybe fare (\breakupLines -> if null breakupLines then fare else FB.discountableAmount fare breakupLines) (FB.withoutBoothLines (SL.edcCollectsParking booking.fareSettlementType) (.title) <$> req.fareBreakups)
  case (booking.selectedOfferId, mbOfferBase) of
    (Just offerId, Just offerBase) -> do
      let serviceTier = fromMaybe booking.vehicleServiceTierType req.serviceTier
          offerBooking = booking {DRB.vehicleServiceTierType = serviceTier}
          productId = show serviceTier
          price = mkPrice (Just booking.estimatedTotalFare.currency) offerBase
          fareCtx = (,) <$> req.fareAmount <*> (FB.withoutBoothLines (SL.edcCollectsParking booking.fareSettlementType) (.title) <$> req.fareBreakups)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      let enableRideHailingOffers = maybe False (.enableRideHailingOffers) riderConfig
      unless enableRideHailingOffers $ throwError $ InternalError "RideHailing offers disabled"
      mbRide <- B.runInReplica $ QRide.findOneByBookingId booking.id
      mbFixedPriceTerms <- SOffer.fixedPriceTerms offerId
      includedCharges <- SOffer.bookingIncludedChargesOf booking mbFixedPriceTerms
      mbSearchRequestData <- SOffer.bookingSearchRequestData booking offerId
      inBookedDropZone <- SOffer.isInBookedDropZone booking mbFixedPriceTerms (req.tripEndLocation <|> SOffer.bookingDropLatLong booking)
      unless inBookedDropZone $ logInfo $ "Fixed-price offer " <> offerId <> " not applied to booking " <> booking.id.getId <> ": the trip does not end inside its booked drop special location"
      productOffers <- SOffer.offerListWithBasket booking.merchantId booking.riderId booking.merchantOperatingCityId DOrder.RideHailing [(productId, price, SOffer.chargesOutsideOffer fareCtx)] [] [] mbRide (Just offerBooking) (SOffer.BookedSearchOf <$> mbSearchRequestData) ((offerId,) <$> includedCharges)
      let mbListedOffer = find (\(pid, _) -> pid == productId) productOffers >>= find (\o -> o.offerId == offerId) . (.offerResp) . snd
      -- A booked fixed price is kept even when the offer was switched off, ended or stopped passing its rule, but only
      -- for a ride that ended at the drop it was booked to, and on a tier change only when the new tier takes it.
      mbEligibleOffer <- case (mbListedOffer, includedCharges) of
        _ | not inBookedDropZone -> pure Nothing
        (Nothing, Just bookedCharges) | isNothing req.serviceTier -> SOffer.bookedFixedPriceOffer offerId bookedCharges price fareCtx
        _ -> pure mbListedOffer
      let mbDiscount = (.discountAmount) <$> mbEligibleOffer
          mbDriverMessages = (mbFixedPriceTerms >>= (.driverMessages)) <* mfilter (> 0) mbDiscount
      pure $
        OfferDiscountResp
          { discountAmount = mbDiscount,
            driverMessages = mbDriverMessages,
            fareSplitTexts
          }
    _ -> pure $ OfferDiscountResp {discountAmount = Nothing, driverMessages = Nothing, fareSplitTexts}

data OfferFareSplitTexts = OfferFareSplitTexts
  { title :: Maybe Text,
    subtitle :: Maybe Text,
    customerLabel :: Maybe Text,
    discountLabel :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

offerFareSplitTexts :: (CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> Language -> Text -> m OfferFareSplitTexts
offerFareSplitTexts cityId language offerId = do
  let textOf key = storedText <$> CQTranslations.findTextByKey cityId (Just language) (key offerId)
  title <- textOf Offer_FareSplitTitle
  subtitle <- textOf Offer_FareSplitSubtitle
  customerLabel <- textOf Offer_FareSplitCustomerLabel
  discountLabel <- textOf Offer_FareSplitDiscountLabel
  pure OfferFareSplitTexts {..}
