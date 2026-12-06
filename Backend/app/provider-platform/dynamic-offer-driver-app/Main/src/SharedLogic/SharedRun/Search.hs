{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Starting the driver search of a corporate-shuttle run. The run is a scheduled static offer, so one call queues
-- the scheduled search (initiateDriverSearchBatch): its rounds at the tier's scheduleTryTimes, the NYOwned silent
-- assign at the head of each batch, the popup for everyone else, a retry while a try time is left, and the run's
-- cancel when none is.
module SharedLogic.SharedRun.Search
  ( startRunSearch,
  )
where

import qualified Domain.Action.UI.SearchRequestForDriver as USRD
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.FareParameters as Fields
import qualified Domain.Types.FarePolicy as DFP
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchTry as DST
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers (SendSearchRequestJobFlow, sendSearchRequestToDrivers')
import SharedLogic.DriverPool.Types (DriverSearchBatchInput (..))
import SharedLogic.SearchTry (buildTripQuoteDetail, initiateDriverSearchBatch)
import qualified SharedLogic.Type as SLT

-- | Queues the run's driver search. isRepeatSearch is True when a driver dropped the run and it is searched again.
startRunSearch :: SendSearchRequestJobFlow m r c => DM.Merchant -> DSR.SearchRequest -> DQuote.Quote -> DRB.Booking -> Bool -> m DST.SearchTry
startRunSearch merchant searchReq quote booking isRepeatSearch = do
  let mbDriverExtraFeeBounds = ((,) <$> searchReq.estimatedDistance <*> ((.driverExtraFeeBounds) =<< quote.farePolicy)) <&> uncurry DFP.findDriverExtraFeeBoundsByDistance
      driverPickUpCharge = USRD.extractDriverPickupCharges . (.farePolicyDetails) =<< quote.farePolicy
      driverParkingCharge = (.parkingCharge) =<< quote.farePolicy
  tripQuoteDetail <-
    buildTripQuoteDetail searchReq booking.tripCategory booking.vehicleServiceTier quote.vehicleServiceTierName booking.estimatedFare (Just False) (mbDriverExtraFeeBounds <&> (.minFee)) (mbDriverExtraFeeBounds <&> (.maxFee)) (mbDriverExtraFeeBounds <&> (.stepFee)) (mbDriverExtraFeeBounds <&> (.defaultStepFee)) driverPickUpCharge driverParkingCharge quote.id.getId [] False booking.fareParams.congestionCharge booking.fareParams.petCharges booking.fareParams.priorityCharges booking.commission booking.fareParams.tollCharges booking.fareParams.govtCharges booking.fareParams.driverCancellationNotAllowed booking.fareParams.bufferedFare quote.farePolicy (Just booking.fareParams)
  searchTry <-
    initiateDriverSearchBatch
      DriverSearchBatchInput
        { sendSearchRequestToDrivers = sendSearchRequestToDrivers',
          merchant,
          searchReq,
          tripQuoteDetails = [tripQuoteDetail],
          customerExtraFee = Nothing,
          negativeFareAdjustment = Nothing,
          paymentChargeDetails = Nothing,
          estimateOfferDiscounts = [],
          messageId = booking.id.getId,
          isRepeatSearch,
          isAllocatorBatch = False,
          billingCategory = SLT.PERSONAL,
          paymentMethodInfo = Nothing,
          riderDetails = Nothing,
          emailDomain = Nothing,
          businessEmailDomain = Nothing,
          driverPreference = Nothing,
          addOnData = [],
          betterDriverSearchForBookingId = Nothing
        }
  logInfo $ "shared run " <> booking.id.getId <> ": driver search " <> searchTry.id.getId <> " queued (" <> show searchTry.searchRepeatType <> ")"
  pure searchTry
