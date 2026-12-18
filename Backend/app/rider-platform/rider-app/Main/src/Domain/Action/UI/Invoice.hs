module Domain.Action.UI.Invoice
  ( getInvoice,
    getInvoiceList,
    govtChargesTitle,
    rideEditChargeTitle,
    taxBreakupItems,
    invoiceBreakupItems,
    resolveInvoiceFareBreakupItems,
    buildBreakupPairsFromInfo,
    buildGateFeePairsFromTitles,
    getInvoiceFareBreakups,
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
          govtChargesLabel <- govtChargesTitle merchant booking
          rideEditChargeLabel <- rideEditChargeTitle mbLanguage booking
          let breakupItems = invoiceBreakupItems govtChargesLabel rideEditChargeLabel
          fareBreakupPairs <- getInvoiceFareBreakups booking ride breakupItems
          let faresList = [DTInvoice.FareBreakup {price, title} | (title, price) <- fareBreakupPairs]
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
                  faresList,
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

-- | Prefer final RIDE fare breakups (saved upon ride completion) and fall back
--   to BOOKING breakups when no non-empty RIDE breakup snapshot exists.
resolveInvoiceFareBreakupItems ::
  Maybe [Fields.FareBreakupInfoItem] ->
  Maybe [Fields.FareBreakupInfoItem] ->
  Maybe [Fields.FareBreakupInfoItem]
resolveInvoiceFareBreakupItems mbRideItems mbBookingItems =
  case mbRideItems of
    Just items | not (Kernel.Prelude.null items) -> Just items
    _ -> mbBookingItems

buildBreakupPairsFromInfo :: [(Text, Text)] -> [Fields.FareBreakupInfoItem] -> [(Text, Text)]
buildBreakupPairsFromInfo breakupSpecs infoItems =
  [ (title, show item.amount)
    | (tag, title) <- breakupSpecs,
      Just item <- [Kernel.Prelude.find ((== tag) . (.description)) infoItems]
  ]

-- | Pick operator-configured gate fees by their GATE_FEE: prefix so internal
--   summary tags stay off the invoice.
buildGateFeePairsFromTitles :: [(Text, Text)] -> [(Text, Text)]
buildGateFeePairsFromTitles titledAmounts =
  [ (title, price)
    | (description, price) <- titledAmounts,
      Just title <- [Enums.gateFeeBreakupItemName description]
  ]

getInvoiceFareBreakups :: CHB.Booking -> CHR.Ride -> [(Text, Text)] -> Flow [(Text, Text)]
getInvoiceFareBreakups booking ride breakupItems = do
  mbRideInfoItems <- CHFBI.findFareBreakupItemsByEntityIdAndType ride.id.getId DFareBreakup.RIDE ride.createdAt
  mbBookingInfoItems <-
    case resolveInvoiceFareBreakupItems mbRideInfoItems Nothing of
      Just _ -> return Nothing
      Nothing -> CHFBI.findFareBreakupItemsByEntityIdAndType booking.id.getId DFareBreakup.BOOKING booking.createdAt
  case resolveInvoiceFareBreakupItems mbRideInfoItems mbBookingInfoItems of
    Just infoItems -> do
      let fareBreakups = buildBreakupPairsFromInfo breakupItems infoItems
          gateFeeBreakups = buildGateFeePairsFromTitles [(item.description, show item.amount) | item <- infoItems]
      return $ fareBreakups <> gateFeeBreakups
    Nothing -> do
      fareBreakups <- fmap catMaybes $ mapM (getLegacyFareBreakup booking) breakupItems
      breakups <- CHFB.findFareBreakupsByBookingId booking.id booking.createdAt
      let gateFeeBreakups = buildGateFeePairsFromTitles [(breakup.description, maybe notAvailableText show breakup.amount) | breakup <- breakups]
      return $ fareBreakups <> gateFeeBreakups
  where
    getLegacyFareBreakup bk (tag, title) = do
      fareBreakup <- CHFB.findFareBreakupByBookingIdAndDescription bk.id tag bk.createdAt
      return $ (\breakup -> (title, maybe notAvailableText show breakup.amount)) <$> fareBreakup
    notAvailableText = "N/A"

invoiceBreakupItems :: Text -> Text -> [(Text, Text)]
invoiceBreakupItems govtChargesLabel rideEditChargeLabel =
  [ ("BASE_FARE", "Base Fare"),
    ("CUSTOMER_SELECTED_FARE", "Customer Selected Fare"),
    ("DEAD_KILOMETER_FARE", "Dead Kilometer Fare"),
    ("DISTANCE_FARE", "Distance Fare"),
    ("DRIVER_SELECTED_FARE", "Driver Selected Fare"),
    ("EXTRA_TIME_FARE", "Extra Time Fare"),
    ("FIXED_GOVERNMENT_RATE", govtChargesLabel),
    (show Enums.CONGESTION_CHARGE, "Congestion Charge"),
    ("NIGHT_SHIFT_CHARGE", "Night Shift Charge"),
    (show Enums.NIGHT_CHARGES, "Night Shift Charge"),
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
    ("WAITING_OR_PICKUP_CHARGES", "Wating Charge"),
    (show Enums.WAITING_CHARGES, "Waiting Charge"),
    ("PARKING_CHARGE", "Parking Charge"),
    (show Enums.PARKING_CHARGES, "Parking Charge"),
    ("TOLL_CHARGES", "Toll Charge"),
    ("RIDE_STOP_CHARGES", "Ride Stop Charges"),
    ("PER_STOP_CHARGES", "Per Stop Charges"),
    ("LUGGAGE_CHARGE", "Luggage Charge"),
    ("DRIVER_ALLOWANCE", "Driver Allowance"),
    ("AIRPORT_CONVENIENCE_FEE", "Airport Convenience Fee"),
    ("RETURN_FEE", "Return Fee"),
    ("BOOTH_CHARGE", "Booth Charge"),
    ("SCHEDULING_CHARGE", "Scheduling Charge"),
    (show Enums.ADD_ON_CHARGES, "Add On Charges"),
    (show Enums.NEGOTIATED_FARE_DELTA, "Negotiated Fare Delta"),
    (show Enums.PRIORITY_CHARGES, "Priority Charges"),
    (show Enums.PET_CHARGES, "Pet Charges"),
    (show Enums.INSURANCE_CHARGES, "Insurance Charges"),
    (show Enums.STATE_ENTRY_PERMIT_CHARGES, "State Entry Permit Charges"),
    (show Enums.CANCELLATION_CHARGES, "Cancellation Charges"),
    (show Enums.RIDE_CANCELLATION_CHARGES, "Ride Cancellation Charges"),
    (show Enums.BUSINESS_DISCOUNT, "Business Discount"),
    (show Enums.PERSONAL_DISCOUNT, "Personal Discount"),
    (show Enums.BUYER_ADDITIONAL_AMOUNT, "Tip"),
    (show Enums.RIDE_EDIT_CHARGE, rideEditChargeLabel)
  ]
    <> taxBreakupItems govtChargesLabel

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
rideEditChargeTitle mbLanguage booking =
  fromMaybe "Ride Edit Charge" <$> case booking.merchantOperatingCityId of
    Just cityId -> storedText <$> CQTranslations.findTextByKey cityId mbLanguage FareBreakup_Title_RideEditCharge
    Nothing -> pure Nothing
