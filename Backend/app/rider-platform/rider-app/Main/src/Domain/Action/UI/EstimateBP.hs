module Domain.Action.UI.EstimateBP where

import qualified "this" API.Types.RiderPlatform.Management.Ride as Common
import API.Types.UI.EstimateBP as DTEst
import qualified API.Types.UI.EstimateBP
import qualified Data.Aeson as A
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Time as Time
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.DriverOffer as Fields
import qualified Domain.Types.Estimate as DE
import qualified Domain.Types.Extra.RentalDetails as DRentalExtra
import qualified Domain.Types.InterCityDetails
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.Person as Person
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.QuoteBreakup as DQB
import qualified Domain.Types.RentalDetails
import qualified Domain.Types.Ride as Ride
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions as B
import qualified Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Types.Common as KTC
import qualified Kernel.Types.Distance as KDistance
import Kernel.Types.Error
import qualified Kernel.Types.Id as Id
import Kernel.Types.Price (PriceAPIEntity (..))
import Kernel.Utils.Common
import qualified Storage.Clickhouse.Estimate as CHE
import qualified Storage.Clickhouse.EstimateBreakup as CH
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.QueriesExtra.RideLite as QRideLite
import qualified Storage.Queries.Quote as QQuote

getRideEstimateBreakup :: ((Kernel.Prelude.Maybe (Id.Id Person.Person), Id.Id Merchant.Merchant) -> Id.Id Ride.Ride -> Environment.Flow API.Types.UI.EstimateBP.EstimateDetailsRes)
getRideEstimateBreakup (_, _) rideId_ = do
  ride <- B.runInReplica $ QRideLite.findByIdLite rideId_ >>= fromMaybeM (RideDoesNotExist rideId_.getId)
  booking <- B.runInReplica $ QBookingLite.findByIdLite ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  getBookingEstimateBreakup booking

getRideBookingEstimateBreakup :: ((Kernel.Prelude.Maybe (Id.Id Person.Person), Id.Id Merchant.Merchant) -> Id.Id DBooking.Booking -> Environment.Flow API.Types.UI.EstimateBP.EstimateDetailsRes)
getRideBookingEstimateBreakup (_, _) bookingId = do
  booking <- B.runInReplica $ QBookingLite.findByIdLite bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  getBookingEstimateBreakup booking

getBookingEstimateBreakup :: QBookingLite.BookingLite -> Environment.Flow API.Types.UI.EstimateBP.EstimateDetailsRes
getBookingEstimateBreakup booking =
  case booking.quoteId of
    Just quoteId -> do
      quote <- B.runInReplica $ QQuote.findById quoteId >>= fromMaybeM (QuoteDoesNotExist quoteId.getId)
      estimateBreakup <- getEstimateBreakupFromQuote booking.estimatedDistance booking.estimatedDuration quote
      pure $ API.Types.UI.EstimateBP.EstimateDetailsRes {estimateBreakup = estimateBreakup}
    Nothing -> pure $ API.Types.UI.EstimateBP.EstimateDetailsRes {estimateBreakup = []}

getEstimateBreakupFromQuote :: (EsqDBFlow m r, MonadFlow m, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m) => Kernel.Prelude.Maybe KTC.Distance -> Kernel.Prelude.Maybe KTC.Seconds -> DQuote.Quote -> m [API.Types.UI.EstimateBP.EstimateBreakup]
getEstimateBreakupFromQuote mbEstimatedDistance mbEstimatedDuration quote =
  case quote.quoteDetails of
    DQuote.OneWayDetails _ -> pure oneWayRateCard
    DQuote.AmbulanceDetails _ -> pure []
    DQuote.MeterRideDetails _ -> pure []
    DQuote.DeliveryDetails driverOfferDetails ->
      findEstimateBreakupCH (Id.cast driverOfferDetails.estimateId) quote.createdAt
    DQuote.InterCityDetails interCityDetails -> pure $ transformInterCityDetails interCityDetails quote.quoteBreakupList
    DQuote.RentalDetails rentalDetails -> pure $ transformRentalDetails rentalDetails
    DQuote.DriverOfferDetails driverOfferDetails ->
      findEstimateBreakupCH (Id.cast driverOfferDetails.estimateId) quote.createdAt
    DQuote.OneWaySpecialZoneDetails _ -> pure oneWayRateCard
    -- EasyBooking's quote details reuse RentalDetails's shape, so the same transformer applies.
    DQuote.EasyBookingDetails rentalDetails -> pure $ transformRentalDetails rentalDetails
  where
    oneWayRateCard = transformOneWayRateCard (KDistance.distanceToMeters <$> mbEstimatedDistance) mbEstimatedDuration quote.quoteBreakupList

transformOneWayRateCard :: Kernel.Prelude.Maybe KTC.Meters -> Kernel.Prelude.Maybe KTC.Seconds -> [DQB.QuoteBreakup] -> [API.Types.UI.EstimateBP.EstimateBreakup]
transformOneWayRateCard mbEstimatedDistance mbEstimatedDuration breakups =
  catMaybes
    [ quoteBreakupItem "Base Fare" <$> find ((== "BASE_FARE") . (.title)) breakups,
      quoteBreakupItem "Dead Km Fare" <$> find ((== "DEAD_KILOMETER_FARE") . (.title)) breakups,
      quoteBreakupItem "Per Extra Km Rate" <$> bandFor "EXTRA_PER_KM_STEP_FARE_" ((.getMeters) <$> mbEstimatedDistance),
      quoteBreakupItem "Per Extra Min Rate" <$> bandFor "PER_MINUTE_STEP_FARE_" ((`div` 60) . (.getSeconds) <$> mbEstimatedDuration)
    ]
  where
    bandFor prefix mbTarget =
      let bands = [(T.splitOn "_" bandRange, breakup) | breakup <- breakups, Just bandRange <- [T.stripPrefix prefix breakup.title]]
          contains target ([startTxt, endTxt], _) = maybe False (<= target) (readMaybe $ T.unpack startTxt) && maybe True (target <) (readMaybe $ T.unpack endTxt)
          contains _ _ = False
       in snd <$> ((mbTarget >>= \target -> find (contains target) bands) <|> Kernel.Prelude.listToMaybe bands)

-- | Slim JSON shape mirroring
-- 'Storage.Queries.Transformers.Estimate.EstimateBreakupItem'. Duplicated here
-- to keep the dependency direction clean (UI handler doesn't import Storage
-- transformer internals).
data EstimateBreakupItemJson = EstimateBreakupItemJson
  { title :: Text,
    price :: KTC.Price
  }
  deriving (Generic)

instance A.FromJSON EstimateBreakupItemJson

-- | Try the new estimate.breakup_list_json Clickhouse column first; fall
-- back to the legacy estimate_breakup Clickhouse table on cache miss or
-- parse failure. Lets us migrate without a flag-day.
findEstimateBreakupCH ::
  (MonadFlow m, CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m) =>
  Id.Id DE.Estimate ->
  UTCTime ->
  m [API.Types.UI.EstimateBP.EstimateBreakup]
findEstimateBreakupCH estimateId createdAt = do
  mEstimate <- CHE.findById estimateId createdAt
  let mItems = do
        e <- mEstimate
        jsonText <- e.breakupListJson
        A.decodeStrict (TE.encodeUtf8 jsonText) :: Maybe [EstimateBreakupItemJson]
  case mItems of
    Just items@(_ : _) -> pure $ map itemToApi items
    _ -> do
      breakup <- CH.findAllByEstimateIdT estimateId createdAt
      pure $ transformEstimate <$> breakup
  where
    itemToApi item =
      API.Types.UI.EstimateBP.EstimateBreakup
        { price =
            API.Types.UI.EstimateBP.EstimateBreakupPrice
              { value =
                  PriceAPIEntity
                    { amount = item.price.amount,
                      currency = item.price.currency
                    }
              },
          title = item.title
        }

transformEstimate :: CH.EstimateBreakup -> API.Types.UI.EstimateBP.EstimateBreakup
transformEstimate estimate =
  API.Types.UI.EstimateBP.EstimateBreakup
    { price =
        API.Types.UI.EstimateBP.EstimateBreakupPrice
          { value =
              Kernel.Types.Price.PriceAPIEntity
                { amount = CH.priceValue estimate,
                  currency = CH.priceCurrency estimate
                }
          },
      title = CH.title estimate
    }

transformEstimate' :: API.Types.UI.EstimateBP.EstimateBreakup -> Common.EstimateBreakup
transformEstimate' API.Types.UI.EstimateBP.EstimateBreakup {..} = do
  Common.EstimateBreakup
    { price =
        Common.EstimateBreakupPrice
          { value =
              Kernel.Types.Price.PriceAPIEntity
                { amount = price.value.amount,
                  currency = price.value.currency
                }
          },
      title = title
    }

createEstimateBreakup :: Price -> Text -> API.Types.UI.EstimateBP.EstimateBreakup
createEstimateBreakup price title =
  API.Types.UI.EstimateBP.EstimateBreakup
    { price =
        API.Types.UI.EstimateBP.EstimateBreakupPrice
          { value =
              Kernel.Types.Price.PriceAPIEntity
                { amount = price.amount,
                  currency = price.currency
                }
          },
      title = title
    }

quoteBreakupItem :: Text -> DQB.QuoteBreakup -> API.Types.UI.EstimateBP.EstimateBreakup
quoteBreakupItem itemTitle breakup = createEstimateBreakup breakup.price itemTitle

-- | The 'InterCityDetails' rates, then the lines only the quote's rate card tags carry; those are left out when the
-- quote doesn't charge them. The planned trip's distance and duration aren't prices, so they go in its fare's title.
transformInterCityDetails :: Domain.Types.InterCityDetails.InterCityDetails -> [DQB.QuoteBreakup] -> [API.Types.UI.EstimateBP.EstimateBreakup]
transformInterCityDetails interCityDetails breakups =
  [ createEstimateBreakup interCityDetails.perExtraKmRate "Per Extra Km Rate",
    createEstimateBreakup interCityDetails.perExtraMinRate "Per Extra Min Rate",
    createEstimateBreakup interCityDetails.perHourCharge "Per Hour Charge"
  ]
    <> plannedPerKmRates
    <> catMaybes
      [ quoteBreakupItem plannedTripFareTitle <$> chargedBreakup "PLANNED_TRIP_FARE",
        quoteBreakupItem "State Permit Charge" <$> chargedBreakup "STATE_ENTRY_PERMIT_CHARGES",
        quoteBreakupItem "Tolls" <$> chargedBreakup "TOLL_CHARGES",
        quoteBreakupItem nightChargeTitle <$> chargedBreakup "CONSTANT_NIGHT_SHIFT_CHARGE"
      ]
  where
    plannedPerKmRates = case interCityDetails.roundTrip of
      Just True -> [plannedRoundTripRate]
      Just False -> [plannedOneWayRate]
      Nothing -> [plannedOneWayRate, plannedRoundTripRate]
    plannedOneWayRate = createEstimateBreakup interCityDetails.plannedPerKmRateOneWay "Planned Per Km Rate One Way"
    plannedRoundTripRate = createEstimateBreakup interCityDetails.plannedPerKmRateRoundTrip "Planned Per Km Rate Round Trip"
    chargedBreakup code = find (\breakup -> breakup.title == code && breakup.price.amount > 0) breakups
    plannedTrip =
      catMaybes
        [ (\distanceKm -> show distanceKm <> " km") . wholeAmount <$> chargedBreakup "PLANNED_TRIP_DISTANCE_KM",
          formatMinutes . wholeAmount <$> chargedBreakup "PLANNED_TRIP_DURATION_IN_MINS"
        ]
    plannedTripFareTitle
      | null plannedTrip = "Distance Fare"
      | otherwise = "Distance Fare for " <> T.intercalate " / " plannedTrip
    wholeAmount breakup = round (getHighPrecMoney breakup.price.amount) :: Int
    formatMinutes minutes = case minutes `divMod` 60 of
      (0, mins) -> show mins <> " min"
      (hours, 0) -> show hours <> " hr"
      (hours, mins) -> show hours <> " hr " <> show mins <> " min"
    nightChargeTitle = case interCityDetails.nightShiftInfo of
      Just nightShift ->
        "Night Charges ("
          <> formatClockTime (DRentalExtra.getNightShiftInfoStart nightShift)
          <> " - "
          <> formatClockTime (DRentalExtra.getNightShiftInfoEnd nightShift)
          <> ")"
      Nothing -> "Night Charges"

-- | Night shift bounds are stored as local time of day, so they are shown as-is, e.g. "10 PM" or "5:30 AM".
formatClockTime :: Time.TimeOfDay -> Text
formatClockTime time =
  show hour12 <> minutes <> " " <> period
  where
    hour = Time.todHour time
    hour12 = if hour `mod` 12 == 0 then 12 else hour `mod` 12
    minutes = if Time.todMin time == 0 then "" else ":" <> T.justifyRight 2 '0' (show (Time.todMin time))
    period = if hour < 12 then "AM" else "PM" :: Text

transformRentalDetails :: Domain.Types.RentalDetails.RentalDetails -> [API.Types.UI.EstimateBP.EstimateBreakup]
transformRentalDetails rentalDetails =
  [ createEstimateBreakup rentalDetails.baseFare "Base Fare",
    createEstimateBreakup rentalDetails.deadKmFare "Dead Km Fare",
    createEstimateBreakup rentalDetails.perExtraKmRate "Per Extra Km Rate",
    createEstimateBreakup rentalDetails.perExtraMinRate "Per Extra Min Rate",
    createEstimateBreakup rentalDetails.perHourCharge "Per Hour Charge",
    createEstimateBreakup rentalDetails.plannedPerKmRate "Planned Per Km Rate"
  ]
