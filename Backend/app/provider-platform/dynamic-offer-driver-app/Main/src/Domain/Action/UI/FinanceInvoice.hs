module Domain.Action.UI.FinanceInvoice
  ( getSubscriptionInvoices,
    getFinanceInvoicePdf,
    getFinanceInvoicePdfUrl,
  )
where

import qualified API.Types.UI.FinanceInvoice as API
import qualified Data.List.NonEmpty as NE
import "beckn-spec" Domain.Types.Invoice (InvoiceType (..))
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import Domain.Types.Person (Person)
import qualified Domain.Types.Ride as Fields
import qualified Domain.Types.SubscriptionPurchase as Fields
import Environment (Flow)
import qualified Environment as Fields
import EulerHS.Prelude hiding (id)
import Kernel.Prelude (listToMaybe)
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as Fields
import qualified Lib.Finance.Domain.Types.Invoice as FinanceInvoice
import Lib.Finance.Invoice.PdfService
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransaction as QIndirectTaxExtra
import qualified Lib.Finance.Storage.Queries.Invoice as QFinanceInvoice
import qualified Lib.Finance.Storage.Queries.InvoiceExtra as QFinanceInvoiceExtra
import Lib.Finance.Utils.GstBreakdown (summariseInvoiceTaxTxns)
import qualified Lib.Payment.Domain.Types.PaymentTransaction as Fields
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as HQPaymentTransaction
import qualified SharedLogic.Finance.InvoiceDocument as InvoiceDocument
import SharedLogic.Finance.RideInvoice (isFinalRideOfBooking, rideFinanceInvoiceId)
import SharedLogic.Merchant (withCityCurrencyRounding)
import Storage.Beam.Payment ()
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SubscriptionPurchase as QSubscriptionPurchase
import Tools.Error
import qualified Tools.Fields as Fields

-- | Invoice-level component rate (CGST/SGST/IGST %) from the summed amount
--   and summed taxable value across ITT rows. Returns Nothing when the
--   invoice has no taxable base or no component contribution.
mkInvoiceComponentRate :: HighPrecMoney -> HighPrecMoney -> Maybe Double
mkInvoiceComponentRate componentAmount taxableValue
  | componentAmount <= 0 || taxableValue <= 0 = Nothing
  | otherwise = Just $ realToFrac (componentAmount / taxableValue) * 100.0

-- | List finance invoices for the authenticated driver/fleet owner.
getSubscriptionInvoices ::
  ( Maybe (Id Person),
    Id Merchant,
    Id MerchantOperatingCity
  ) ->
  Maybe UTCTime ->
  Maybe InvoiceType ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Flow API.FinanceInvoiceListRes
getSubscriptionInvoices (mbDriverId, _, merchantOpCityId) mbFrom mbInvoiceType mbLimit mbOffset mbTo = withCityCurrencyRounding merchantOpCityId $ do
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person found")
  _driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)

  now <- getCurrentTime
  let fromDate = mbFrom
      toDate = mbTo <|> Just now
      limit = min 20 . fromMaybe 10 $ mbLimit
      offset = fromMaybe 0 mbOffset

  let driverIdText = driverId.getId

  invoicesAll <- case mbInvoiceType of
    Just Ride ->
      QFinanceInvoiceExtra.findBySupplierAndType
        driverIdText
        (Just Ride)
        fromDate
        toDate
        (Just limit)
        (Just offset)
    _ ->
      QFinanceInvoiceExtra.findByIssuedToAndType
        driverIdText
        mbInvoiceType
        fromDate
        toDate
        (Just limit)
        (Just offset)

  -- Hide Voided/Cancelled (incl. 0-amount AggregatedCommission markers).
  let invoices = filter (\i -> i.status `notElem` [FinanceInvoice.Voided, FinanceInvoice.Cancelled]) invoicesAll

  items <- mapM buildInvoiceItem invoices

  pure $
    API.FinanceInvoiceListRes
      { invoices = items,
        totalItems = length items
      }
  where
    buildInvoiceItem :: FinanceInvoice.Invoice -> Flow API.FinanceInvoiceItem
    buildInvoiceItem invoice = do
      indirectTaxTxns <- QIndirectTaxExtra.findByInvoiceNumber (Just invoice.invoiceNumber)
      -- Each ITT row carries only a scaled slice of the invoice breakdown;
      -- summariseInvoiceTaxTxns folds them into one synthesised invoice-level
      -- row we can read sums + effective rate off directly.
      let mbSummary = summariseInvoiceTaxTxns indirectTaxTxns
          totalCgst = maybe 0 (.cgstAmount) mbSummary
          totalSgst = maybe 0 (.sgstAmount) mbSummary
          totalIgst = maybe 0 (.igstAmount) mbSummary
          totalGstAcrossRows = maybe 0 (.totalGstAmount) mbSummary
          totalTaxable = maybe 0 (.taxableValue) mbSummary
          invoiceGstRate = (.gstRate) <$> mbSummary

      mbPaymentMethod <- case invoice.entityReferenceId of
        Just orderId -> do
          txns <- HQPaymentTransaction.findAllByOrderId (Id orderId)
          pure $ Kernel.Prelude.listToMaybe txns >>= (.paymentMethod)
        Nothing -> pure Nothing

      mbTotalCredit <- case invoice.invoiceType of
        SubscriptionPurchase -> do
          mbSub <- QSubscriptionPurchase.findByFinanceInvoiceId invoice.id
          pure $ (.planRideCredit) <$> mbSub
        _ -> pure Nothing

      let taxAmount = case invoice.invoiceType of
            SubscriptionFee -> maybe (invoice.totalAmount - invoice.subtotal) (const totalGstAcrossRows) mbSummary
            _ -> invoice.totalAmount - invoice.subtotal

      pure $
        API.FinanceInvoiceItem
          { invoiceId = invoice.id.getId,
            invoiceNumber = invoice.invoiceNumber,
            invoiceType = invoice.invoiceType,
            invoiceDate = invoice.issuedAt,
            taxAmount = taxAmount,
            taxableValue = invoice.subtotal,
            totalAmountPayable = invoice.totalAmount,
            gstRate = invoiceGstRate,
            cgstRate = mkInvoiceComponentRate totalCgst totalTaxable,
            sgstRate = mkInvoiceComponentRate totalSgst totalTaxable,
            igstRate = mkInvoiceComponentRate totalIgst totalTaxable,
            sgstAmount = (.sgstAmount) <$> mbSummary,
            cgstAmount = (.cgstAmount) <$> mbSummary,
            igstAmount = (.igstAmount) <$> mbSummary,
            totalGstAmount = (.totalGstAmount) <$> mbSummary,
            paymentMethod = mbPaymentMethod <|> invoice.paymentMode,
            issuedToName = invoice.issuedToName,
            issuedToAddress = invoice.issuedToAddress,
            issuedByName = invoice.issuedByName,
            issuedByAddress = invoice.issuedByAddress,
            supplierAddress = invoice.supplierAddress,
            supplierName = invoice.supplierName,
            supplierGSTIN = invoice.supplierGSTIN,
            supplierTaxNo = invoice.supplierTaxNo,
            merchantGstin = invoice.merchantGstin,
            -- summariseInvoiceTaxTxns preserves categorical fields from the first row,
            -- which are invariant across an invoice's ITT rows.
            gstinOfParty = mbSummary >>= (.gstinOfParty),
            sacCode = mbSummary >>= (.sacCode),
            lineItems = Just invoice.lineItems,
            totalCredit = mbTotalCredit,
            taxRate = mbSummary >>= (.taxRate),
            issuedToTaxNo = mbSummary >>= (.issuedToTaxNo),
            issuedByTaxNo = mbSummary >>= (.issuedByTaxNo)
          }

-- | Generate a PDF for a single invoice.
getFinanceInvoicePdf ::
  ( Maybe (Id Person),
    Id Merchant,
    Id MerchantOperatingCity
  ) ->
  Maybe DateOrTime ->
  Maybe InvoiceType ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe DateOrTime ->
  Flow API.FinanceInvoicePdfResp
getFinanceInvoicePdf (mbDriverId, _, merchantOpCityId) mbFrom mbInvoiceType mbLimit mbOffset mbReferenceId mbTo = do
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person found")
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing

  let fromTime = toUTCTimeFrom <$> mbFrom
      toTime = toUTCTimeTo <$> mbTo

  -- referenceId is a ride id; invoices are keyed by booking id, so resolves to that.
  invoicesAll <- case mbReferenceId of
    Just rideId -> do
      ride <- QRide.findById (Id rideId) >>= fromMaybeM (RideDoesNotExist rideId)
      unless (ride.driverId == driverId) $ throwError (RideDoesNotExist rideId)
      partyId <- maybe driverId.getId (.getId) <$> QFDA.resolveFinanceFleetOwner ride.driverId ride.fleetOwnerId
      filter (\i -> i.issuedToId == partyId || i.supplierId == Just partyId)
        <$> QFinanceInvoiceExtra.findByReferenceIdWithStatusFallback ride.bookingId.getId mbInvoiceType Nothing
    Nothing ->
      QFinanceInvoiceExtra.findByMerchantOpCityIdAndDateRange
        merchantOpCityId.getId
        fromTime
        toTime
        mbInvoiceType
        Nothing
        (Just driverId.getId)
        Nothing
        []
        []
        (mbLimit <|> Just 10)
        (mbOffset <|> Just 0)

  -- Hide Voided/Cancelled (incl. 0-amount AggregatedCommission markers).
  let invoices = filter (\i -> i.status `notElem` [FinanceInvoice.Voided, FinanceInvoice.Cancelled]) invoicesAll

  invoicesNE <-
    NE.nonEmpty invoices
      & fromMaybeM (InvalidRequest "No invoices found for the given criteria")

  let inv = NE.head invoicesNE
  -- Read path: return the stored artifact if present, else render on demand.
  -- Write-through: when the merchant opts into PDF storage, persist the freshly
  -- rendered PDF so subsequent reads (and ONDC sharing) are served from S3.
  let storePdf =
        fromMaybe False (mbTransporterConfig >>= (.invoiceConfig) >>= (.enableInvoicePdfS3Storage))
          || fromMaybe False (mbTransporterConfig >>= (.invoiceConfig) >>= (.enableInvoiceDigitalSign))
      renderPdf invoice linkedInvoices = do
        pdfBase64 <- InvoiceDocument.getInvoicePdfBase64 storePdf invoice
        pure API.FinanceInvoicePdfResp {pdfBase64, invoiceNumber = invoice.invoiceNumber, linkedInvoices}
  linkedGroups <- QFinanceInvoiceExtra.findLinkedInvoices inv
  linkedInvoices <- forM linkedGroups $ \(linkedType, linked) -> do
    linkedPdfs <- mapM (`renderPdf` []) linked
    pure API.FinanceLinkedInvoicePdfs {invoiceType = linkedType, invoices = linkedPdfs}
  renderPdf inv linkedInvoices

-- | Resolve a short-lived presigned S3 GET URL for a single invoice's PDF, keyed by
--   invoice id. Authorises that the invoice belongs to the requesting driver (as the
--   supplier, the issued-to party, or the driver of the invoiced ride) before handing back a link. When PDF storage is
--   enabled and the object is not yet materialised, it is rendered + stored on demand
--   (write-through). @pdfUrl@ is Nothing when storage is disabled — clients then fall
--   back to the base64 /finance/invoice/pdf endpoint.
getFinanceInvoicePdfUrl ::
  ( Maybe (Id Person),
    Id Merchant,
    Id MerchantOperatingCity
  ) ->
  Text ->
  Flow API.FinanceInvoicePdfUrlResp
getFinanceInvoicePdfUrl (mbDriverId, _, _) invoiceId = do
  driverId <- mbDriverId & fromMaybeM (PersonNotFound "No person found")
  inv <- QFinanceInvoice.findById (Id invoiceId) >>= fromMaybeM (InvalidRequest $ "Invoice not found: " <> invoiceId)
  let driverIdText = driverId.getId
      isPartyToInvoice = inv.supplierId == Just driverIdText || inv.issuedToId == driverIdText
  isAllowed <- if isPartyToInvoice then pure True else isDriverOfInvoicedRide driverId inv
  unless isAllowed $ throwError AccessDenied
  mbPdfUrl <- InvoiceDocument.getInvoicePdfPresignedUrl InvoiceDocument.interactivePresignTtl (Id invoiceId)
  pure $ API.FinanceInvoicePdfUrlResp {invoiceId = invoiceId, pdfUrl = mbPdfUrl}

isDriverOfInvoicedRide :: Id Person -> FinanceInvoice.Invoice -> Flow Bool
isDriverOfInvoicedRide driverId inv = case inv.referenceId of
  Nothing -> pure False
  Just bookingId -> do
    mbBooking <- QBooking.findById (Id bookingId)
    rides <- QRide.findRidesByBookingId [Id bookingId]
    pure $
      any
        (\ride -> ride.driverId == driverId && isFinalRideOfBooking ride.createdAt rides && (mbBooking >>= rideFinanceInvoiceId ride) == Just inv.id.getId)
        rides
