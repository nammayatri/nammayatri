module Domain.Action.UI.Invoice
  ( getInvoice,
    getInvoiceList,
    bookingFareAmounts,
    invoiceFareLines,
  )
where

import qualified API.Types.UI.Invoice as DTInvoice
import qualified BecknV2.OnDemand.Enums as Enums
import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified Data.Text as T
import qualified Domain.Types.FareBreakup as DFareBreakup
import qualified Domain.Types.FareBreakupInfo as Fields
import Domain.Types.Invoice (InvoiceType, IssuedToType (..))
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Types (Language)
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.Invoice as FinanceInvoice
import qualified Lib.Finance.Invoice.Service as InvoiceSvc
import qualified Lib.Finance.Storage.Queries.InvoiceExtra as QInvoiceExtra
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.Clickhouse.Booking as CHB
import qualified Storage.Clickhouse.FareBreakup as CHFB
import qualified Storage.Clickhouse.FareBreakupInfo as CHFBI
import qualified Storage.Clickhouse.Location as CHL
import qualified Storage.Clickhouse.Ride as CHR
import qualified Storage.Queries.Person as QP
import Tools.Error
import qualified Tools.Fields as Fields

getInvoice :: (Maybe (Id DP.Person), Id DM.Merchant) -> UTCTime -> UTCTime -> Flow [DTInvoice.InvoiceRes]
getInvoice (mbPersonId, merchantId) from to = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  bookings <- CHB.findAllCompletedRiderBookingsByMerchantInRange merchantId personId from to
  invoices <- mapM (makeInvoiceResponse merchant person.language) bookings
  return $ catMaybes invoices
  where
    makeInvoiceResponse merchant mbLanguage booking = do
      mbRide <- CHR.findRideByBookingId booking.id booking.createdAt
      case mbRide of
        Just ride -> do
          fareAmounts <- bookingFareAmounts booking (fromMaybe ride.updatedAt ride.rideEndTime)
          fareLines <- invoiceFareLines merchant mbLanguage booking fareAmounts
          mbSource <- case booking.fromLocationId of
            Just fromLocId -> CHL.findLocationById fromLocId booking.createdAt
            Nothing -> return Nothing
          mbDestination <- case booking.toLocationId of
            Just toLocId -> CHL.findLocationById toLocId booking.createdAt
            Nothing -> return Nothing
          return $
            Just $
              DTInvoice.InvoiceRes
                { date = booking.createdAt,
                  destination = maybe notAvailableText buildAddress mbDestination,
                  driverName = fromMaybe notAvailableText ride.driverName,
                  faresList = [DTInvoice.FareBreakup {price, title} | (title, price) <- fareLines],
                  rideEndTime = fromMaybe ride.updatedAt ride.rideEndTime,
                  rideStartTime = fromMaybe ride.createdAt ride.rideStartTime,
                  shortRideId = ride.shortId.getShortId,
                  source = maybe notAvailableText buildAddress mbSource,
                  totalAmount = maybe notAvailableText show ride.totalFare,
                  vehicleNumber = fromMaybe notAvailableText ride.vehicleNumber,
                  chargeableDistance = ride.chargeableDistance,
                  chargeableDistanceWithUnit = convertHighPrecMetersToDistance Meter <$> ride.chargeableDistance -- FIXME use proper unit
                }
        Nothing -> return Nothing
    buildAddress loc =
      case loc.ward of
        Just w -> w
        Nothing ->
          let parts = catMaybes [loc.area, loc.street, loc.building, loc.city]
           in if Kernel.Prelude.null parts then notAvailableText else T.intercalate ", " parts
    notAvailableText = "N/A"

-- | Gets the fare items of a booking as (description, price) pairs.
--
-- First, it reads fare_breakup_info. That table has one row for each booking
-- (SharedLogic.FareBreakupInfo writes it). If that table has no row, it reads
-- fare_breakup in one query. That table has one row for each item.
-- The app invoice and the dashboard invoice both use this function.
--
-- The title of a gate fee item is a name that an operator sets. Thus the callers
-- find gate fees by their GATE_FEE: prefix, not by a fixed tag.
--
-- Both queries are limited in time, so that ClickHouse reads only a few partitions.
-- With no upper limit, a booking that has no fare_breakup_info row (every booking
-- before that table started) made ClickHouse read every row from the booking to today.
-- The fare_breakup_info row of a booking is created at on_init (Domain.Action.Beckn.OnInit),
-- right after the booking. Thus the first query reads 10 minutes after the booking.
-- If a row is created later (at the end of the ride, when there was none at on_init),
-- the second query finds it. That query reads up to one day after the booking, or
-- one hour after the end of the ride if that is later. The fare_breakup query uses
-- the same window, because a destination edit writes its rows again during the ride.
bookingFareAmounts :: CHB.Booking -> UTCTime -> Flow [(Text, Text)]
bookingFareAmounts booking rideEndTime = do
  let fromTime = addUTCTime (-120) booking.createdAt
      upTo = max (addUTCTime 86400 booking.createdAt) (addUTCTime 3600 rideEndTime)
      findInfoItems = CHFBI.findFareBreakupItemsByEntityIdAndType booking.id.getId DFareBreakup.BOOKING fromTime
  mbInfoItems <-
    findInfoItems (addUTCTime 600 booking.createdAt) >>= \case
      Just infoItems -> return (Just infoItems)
      Nothing -> findInfoItems upTo
  case mbInfoItems of
    Just infoItems -> return [(item.description, show item.amount) | item <- infoItems]
    Nothing -> do
      breakups <- CHFB.findFareBreakupsByBookingId booking.id fromTime upTo
      return [(breakup.description, maybe "N/A" show breakup.amount) | breakup <- breakups]

getInvoiceList ::
  (Maybe (Id DP.Person), Id DM.Merchant) ->
  Maybe InvoiceType ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Flow DTInvoice.FinanceInvoiceListRes
getInvoiceList (mbPersonId, _) mbInvoiceType mbLimit mbOffset mbReferenceId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  let riderIdText = personId.getId
      limit = min 20 . fromMaybe 10 $ mbLimit
      offset = fromMaybe 0 mbOffset
  matchingInvoices <- case mbReferenceId of
    Just refId -> Kernel.Prelude.filter (\i -> i.issuedToId == riderIdText) <$> QInvoiceExtra.findByReferenceIdWithStatusFallback refId mbInvoiceType (Just RIDER)
    Nothing ->
      Kernel.Prelude.filter
        ( \i ->
            i.status `Kernel.Prelude.elem` [FinanceInvoice.Paid, FinanceInvoice.Issued, FinanceInvoice.Draft]
              && maybe True (== i.invoiceType) mbInvoiceType
        )
        <$> InvoiceSvc.findByIssuedTo RIDER riderIdText
  let invoices = Kernel.Prelude.take limit . Kernel.Prelude.drop offset $ matchingInvoices
  items <- forM invoices $ \inv -> roundPriceByCurrency inv.currency . buildInvoiceItem inv <$> QInvoiceExtra.findLinkedInvoices inv
  pure $
    DTInvoice.FinanceInvoiceListRes
      { invoices = items,
        totalItems = Kernel.Prelude.length items
      }
  where
    buildInvoiceItem :: FinanceInvoice.Invoice -> [(InvoiceType, [FinanceInvoice.Invoice])] -> DTInvoice.FinanceInvoiceItem
    buildInvoiceItem inv linkedGroups =
      let taxAmount = inv.totalAmount - inv.subtotal
       in DTInvoice.FinanceInvoiceItem
            { invoiceNumber = inv.invoiceNumber,
              invoiceType = inv.invoiceType,
              invoiceStatus = inv.status,
              invoiceDate = inv.issuedAt,
              totalAmount = inv.totalAmount,
              subtotal = inv.subtotal,
              taxAmount = taxAmount,
              lineItems = Just inv.lineItems,
              issuedToName = inv.issuedToName,
              issuedToAddress = inv.issuedToAddress,
              issuedByName = inv.issuedByName,
              issuedByAddress = inv.issuedByAddress,
              taxRate = Nothing,
              issuedToTaxNo = Nothing,
              issuedByTaxNo = Nothing,
              linkedInvoices = [DTInvoice.FinanceLinkedInvoices {invoiceType = linkedType, invoices = Kernel.Prelude.map (`buildInvoiceItem` []) linked} | (linkedType, linked) <- linkedGroups]
            }

-- | The fare items an invoice can show, in invoice order, as (fare breakup tag, title).
--   The app invoice and the dashboard invoice both use this list, so they show the same lines.
--   The caller passes in the titles that depend on the booking.
invoiceBreakupItems :: Text -> Text -> Text -> Text -> [(Text, Text)]
invoiceBreakupItems govtChargesLabel rideEditChargeLabel acUpgradeChargeLabel fareRoundOffLabel =
  [ ("BASE_FARE", "Base Fare"),
    ("CUSTOMER_SELECTED_FARE", "Customer Selected Fare"),
    ("DEAD_KILOMETER_FARE", "Dead Kilometer Fare"),
    ("DISTANCE_FARE", "Distance Fare"),
    ("DRIVER_SELECTED_FARE", "Driver Selected Fare"),
    ("EXTRA_TIME_FARE", "Extra Time Fare"),
    ("FIXED_GOVERNMENT_RATE", govtChargesLabel),
    ("NIGHT_SHIFT_CHARGE", "Night Shift Charge"),
    ("RIDE_DURATION_FARE", "Ride duration Fare"),
    ("PLATFORM_FEE", "Platform Fee"),
    ("CGST", "CGST"),
    ("SGST", "SGST"),
    ("SERVICE_CHARGE", "Service Charge"),
    ("TIME_BASED_FARE", "Time Based Fare"),
    ("DIST_BASED_FARE", "Distance Based Fare"),
    ("SEAT_CHARGE", "Seat Charge"),
    ("OCCUPANCY_DISCOUNT", "Shared Ride Discount"),
    ("EXTRA_DISTANCE_FARE", "Extra Distance Fare"),
    ("WAITING_OR_PICKUP_CHARGES", "Waiting Charge"),
    ("PARKING_CHARGE", "Parking Charge"),
    ("TOLL_CHARGES", "Toll Charge"),
    ("RIDE_STOP_CHARGES", "Ride Stop Charges"),
    ("PER_STOP_CHARGES", "Per Stop Charges"),
    ("LUGGAGE_CHARGE", "Luggage Charge"),
    ("DRIVER_ALLOWANCE", "Driver Allowance"),
    ("AIRPORT_CONVENIENCE_FEE", "Airport Convenience Fee"),
    ("RETURN_FEE", "Return Fee"),
    ("BOOTH_CHARGE", "Booth Charge"),
    ("SCHEDULING_CHARGE", "Scheduling Charge"),
    (show Enums.RIDE_EDIT_CHARGE, rideEditChargeLabel),
    (show Enums.AC_UPGRADE_CHARGE, acUpgradeChargeLabel)
  ]
    <> taxBreakupItems govtChargesLabel
    <> [(show Enums.FARE_ROUND_OFF, fareRoundOffLabel)]

taxBreakupItems :: Text -> [(Text, Text)]
taxBreakupItems govtChargesLabel =
  [ (FB.tagTitle FB.taxTags.rideFare.tax, govtChargesLabel),
    (FB.tagTitle FB.taxTags.toll.tax, "Toll Tax"),
    (FB.tagTitle FB.taxTags.parking.tax, "Parking Tax"),
    (show Enums.AIRPORT_PARKING_CHARGE, "Airport Parking Charge"),
    (show Enums.AIRPORT_ENTRY_FEE, "Airport Entry Fee"),
    (FB.tagTitle FB.taxTags.airportEntryFee.tax, "Airport Parking Charge Tax"),
    (show Enums.AIRPORT_ENTRY_FEE_TAX, "Airport Entry Fee Tax"),
    (show Enums.PAYMENT_CHARGE, "Payment Charge"),
    (FB.tagTitle FB.taxTags.paymentCharge.tax, "Payment Charge Tax")
  ]

-- | The fare lines of a booking's invoice as (title, price): first the items of invoiceBreakupItems
--   that the booking has, in that order, then its gate fees. The title of a gate fee item is a name
--   that an operator sets, so it is not in the item list; gate fees are found by their GATE_FEE:
--   prefix, which keeps internal tags (RIDE_FARE_*, ...) off the invoice.
--   Each caller wraps the pairs in its own response type.
invoiceFareLines :: DM.Merchant -> Maybe Language -> CHB.Booking -> [(Text, Text)] -> Flow [(Text, Text)]
invoiceFareLines merchant mbLanguage booking fareAmounts = do
  govtChargesLabel <- govtChargesTitle merchant booking
  rideEditChargeLabel <- rideEditChargeTitle mbLanguage booking
  acUpgradeChargeLabel <- acUpgradeChargeTitle mbLanguage booking
  fareRoundOffLabel <- fareRoundOffTitle mbLanguage booking
  let itemLines =
        [ (title, price)
          | (tag, title) <- invoiceBreakupItems govtChargesLabel rideEditChargeLabel acUpgradeChargeLabel fareRoundOffLabel,
            Just price <- [snd <$> Kernel.Prelude.find ((== tag) . fst) fareAmounts]
        ]
      gateFeeLines =
        [ (title, price)
          | (description, price) <- fareAmounts,
            Just title <- [Enums.gateFeeBreakupItemName description]
        ]
  pure (itemLines <> gateFeeLines)

-- | Invoice title of the fare's government charges: "GST" for a booking in an Indian city; elsewhere
--   (e.g. European cities) the tax is not GST, so the generic title stays. The booking's own city
--   decides; the merchant's country is the fallback when the booking carries no city.
govtChargesTitle :: DM.Merchant -> CHB.Booking -> Flow Text
govtChargesTitle merchant booking = do
  mbCity <- maybe (pure Nothing) CQMOC.findById booking.merchantOperatingCityId
  let country = maybe merchant.country (.country) mbCity
  pure $ if country == Context.India then "GST" else "Fixed Government Fare"

-- | Invoice title of the charge a rider's edit during the ride adds to the fare, in the rider's language
--   (English when the city has no row for it, or the booking carries no city).
rideEditChargeTitle :: Maybe Language -> CHB.Booking -> Flow Text
rideEditChargeTitle = fareLineTitle FareBreakup_Title_RideEditCharge "Ride Edit Charge"

-- | Invoice title of the fee an AC upgrade adds to the fare, in the rider's language
--   (English when the city has no row for it, or the booking carries no city).
acUpgradeChargeTitle :: Maybe Language -> CHB.Booking -> Flow Text
acUpgradeChargeTitle = fareLineTitle FareBreakup_Title_AcUpgradeCharge "AC Charge"

fareRoundOffTitle :: Maybe Language -> CHB.Booking -> Flow Text
fareRoundOffTitle = fareLineTitle FareBreakup_Title_FareRoundOff "Round Off"

fareLineTitle :: RiderTranslationKey -> Text -> Maybe Language -> CHB.Booking -> Flow Text
fareLineTitle key english mbLanguage booking =
  fromMaybe english <$> case booking.merchantOperatingCityId of
    Just cityId -> storedText <$> CQTranslations.findTextByKey cityId mbLanguage key
    Nothing -> pure Nothing
