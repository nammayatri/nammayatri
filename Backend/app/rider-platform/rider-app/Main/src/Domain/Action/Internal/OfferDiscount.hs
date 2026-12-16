module Domain.Action.Internal.OfferDiscount where

import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified Data.Aeson as A
import Data.OpenApi (ToSchema)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.ServiceTierType as DVST
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions as B
import Kernel.External.Maps.Types (LatLong)
import qualified Kernel.External.Payment.Interface.Types as Fields
import Kernel.External.Types (ServiceFlow)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common hiding (id)
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Types.SpecialLocation as SL
import Lib.Yudhishthira.Storage.Beam.BeamFlow
import qualified SharedLogic.InternalAuth as SIA
import qualified SharedLogic.Offer as SOffer
import Storage.Beam.Payment ()
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Ride as QRide
import qualified Tools.Fields as Fields

data OfferDiscountReq = OfferDiscountReq
  { fareAmount :: Maybe HighPrecMoney,
    fareBreakups :: Maybe [FB.BreakupLine],
    serviceTier :: Maybe DVST.ServiceTierType,
    -- | Where the ride ended, or the drop it is moving to on an edit; the booking's drop when not sent. A fixed price holds only for a ride that ends at the drop it was booked to.
    tripEndLocation :: Maybe LatLong
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data OfferDiscountResp = OfferDiscountResp
  { discountAmount :: Maybe HighPrecMoney,
    driverMessages :: Maybe A.Value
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
  booking <- B.runInReplica $ QBooking.findByBPPBookingId (Id bppBookingId) >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId: " <> bppBookingId)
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
      mbSearchRequest <- SOffer.fixedPriceSearchRequest booking includedCharges
      inBookedDropZone <- SOffer.isInBookedDropZone mbSearchRequest (req.tripEndLocation <|> SOffer.bookingDropLatLong booking)
      unless inBookedDropZone $ logInfo $ "Fixed-price offer " <> offerId <> " not applied to booking " <> booking.id.getId <> ": the trip does not end inside its booked drop special location"
      productOffers <- SOffer.offerListWithBasket booking.merchantId booking.riderId booking.merchantOperatingCityId DOrder.RideHailing [(productId, price, SOffer.chargesOutsideOffer fareCtx)] [] [] mbRide (Just offerBooking) mbSearchRequest ((offerId,) <$> includedCharges)
      let mbListedOffer = find (\(pid, _) -> pid == productId) productOffers >>= find (\o -> o.offerId == offerId) . (.offerResp) . snd
      -- A booked fixed price is kept even when the offer was switched off, ended or stopped passing its rule, but only
      -- for a ride that ended at the drop it was booked to.
      mbEligibleOffer <- case (mbListedOffer, includedCharges) of
        _ | not inBookedDropZone -> pure Nothing
        (Nothing, Just bookedCharges) -> SOffer.bookedFixedPriceOffer offerId bookedCharges price fareCtx
        _ -> pure mbListedOffer
      let mbDiscount = (.discountAmount) <$> mbEligibleOffer
          mbDriverMessages = (mbFixedPriceTerms >>= (.driverMessages)) <* mfilter (> 0) mbDiscount
      pure $
        OfferDiscountResp
          { discountAmount = mbDiscount,
            driverMessages = mbDriverMessages
          }
    _ -> pure $ OfferDiscountResp {discountAmount = Nothing, driverMessages = Nothing}
