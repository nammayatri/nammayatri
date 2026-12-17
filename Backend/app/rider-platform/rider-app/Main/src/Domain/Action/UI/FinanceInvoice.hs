module Domain.Action.UI.FinanceInvoice (getFinanceInvoicePdf, renderFinanceInvoicePdf) where

import qualified API.Types.UI.FinanceInvoice as API
import Data.List.NonEmpty as NE
import qualified Data.Time as DT
import qualified Domain.Types.Booking as Fields
import Domain.Types.Invoice (InvoiceType (..))
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RiderConfig as Fields
import Environment (Flow)
import qualified Environment as Fields
import EulerHS.Prelude hiding (id)
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude (listToMaybe)
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.Finance.Domain.Types.Invoice (InvoiceStatus (..))
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import Lib.Finance.Invoice.PdfService
import qualified Lib.Finance.Invoice.RenderTemplate as FRT
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransaction as QIndirectTaxExtra
import qualified Lib.Finance.Storage.Queries.Invoice as QFinanceInvoice
import qualified Lib.Finance.Storage.Queries.InvoiceExtra as QInvoiceExtra
import Lib.Finance.Utils.GstBreakdown (summariseInvoiceTaxTxns)
import qualified Lib.Payment.Domain.Types.PaymentTransaction as Fields
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as HQPaymentTransaction
import qualified Lib.Yudhishthira.Storage.Beam.BeamFlow as YudhishthiraBeamFlow
import qualified SharedLogic.RenderInvoiceFromTemplate as RIFT
import Storage.Beam.Payment ()
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.QueriesExtra.RideLite as QRideLite
import Tools.Error
import "beckn-services" Tools.InvoicePdf (generateFinanceInvoicePdf)

getFinanceInvoicePdf ::
  ( Maybe (Id DP.Person),
    Id DM.Merchant
  ) ->
  Maybe DateOrTime ->
  Maybe Text ->
  Maybe InvoiceType ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe DateOrTime ->
  Flow API.FinanceInvoicePdfResp
getFinanceInvoicePdf (mbPersonId, _) mbFrom mbInvoiceId mbInvoiceType mbLimit mbOffset mbReferenceId mbTo = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)

  let fromTime = toUTCTimeFrom <$> mbFrom
      toTime = toUTCTimeTo <$> mbTo

  invoices <- case mbInvoiceId of
    Just invoiceId -> do
      inv <- QFinanceInvoice.findById (Id invoiceId) >>= fromMaybeM (InvalidRequest $ "Invoice not found: " <> invoiceId)
      unless (inv.issuedToId == personId.getId) $
        throwError $ InvalidRequest "Invoice does not belong to this rider"
      pure [inv]
    Nothing -> case (mbInvoiceType, mbReferenceId) of
      (_, Just rideId) -> fetchInvoicesByRideId rideId personId mbInvoiceType
      (Just Ride, Nothing) -> throwError $ InvalidRequest "referenceId (rideId) is required for invoiceType=Ride"
      (Just RideCancellation, Nothing) -> throwError $ InvalidRequest "referenceId (rideId) is required for invoiceType=RideCancellation"
      (Just Refund, Nothing) -> throwError $ InvalidRequest "referenceId (rideId) is required for invoiceType=Refund"
      _ ->
        let hasDateRange = isJust mbFrom || isJust mbTo
            statusFilter = if hasDateRange then [] else [Draft, Issued, Paid]
            limitArg = if hasDateRange then mbLimit else Just 1
         in QInvoiceExtra.findByMerchantOpCityIdAndDateRange
              person.merchantOperatingCityId.getId
              fromTime
              toTime
              mbInvoiceType
              Nothing
              (Just personId.getId)
              Nothing
              []
              statusFilter
              limitArg
              (mbOffset <|> Just 0)

  when (null invoices) $
    throwError $ InvalidRequest "No invoices found for the given criteria"

  (pdfBase64, invoiceNumber) <- renderFinanceInvoicePdf person.merchantOperatingCityId.getId (fromMaybe ENGLISH person.language) invoices
  pure $ API.FinanceInvoicePdfResp {pdfBase64, invoiceNumber}

-- | Render the first (newest) renderable invoice to a base64 PDF. Returns
-- (pdfBase64, invoiceNumber). Callers own the access checks on @invoices@.
renderFinanceInvoicePdf ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    ClickhouseFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    YudhishthiraBeamFlow.BeamFlow m r,
    PaymentBeamFlow.BeamFlow m r
  ) =>
  Text ->
  Language ->
  [FInvoice.Invoice] ->
  m (Text, Text)
renderFinanceInvoicePdf merchantOperatingCityId lang invoices = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId}) Nothing
  let tz = maybe DT.utc (\rc -> DT.minutesToTimeZone (fromIntegral rc.timeDiffFromUtc `div` 60)) mbRiderConfig
      -- AggregatedCommission isn't rendered for riders — these BPP-side fields aren't on RiderConfig.
      tmplSellerTradeName = Nothing :: Maybe Text
      tmplAppName = Nothing :: Maybe Text

  -- Per-invoice isolation: parseLineItems throws on legacy/unmigrated rows;
  -- skip those individually so one bad row doesn't kill the whole list response.
  results <- forM invoices $ \inv -> do
    res <- withTryCatch ("renderInvoice:" <> inv.invoiceNumber) $ do
      let items = parseLineItems inv.lineItems
      taxTxns <- QIndirectTaxExtra.findByInvoiceNumber (Just inv.invoiceNumber)
      -- Synthesize an invoice-level summary: ITT rows now carry only scaled
      -- slices per fare component, so picking one row would stamp a partial
      -- amount into the PDF.
      let mbTaxTxn = summariseInvoiceTaxTxns taxTxns
      (mbPayType, mbBrand, mbLast4) <- case inv.entityReferenceId of
        Just orderId -> do
          txns <- HQPaymentTransaction.findAllByOrderId (Id orderId)
          let mbTxn = Kernel.Prelude.listToMaybe txns
          pure (mbTxn >>= (.paymentMethodType), mbTxn >>= (.cardBrand), mbTxn >>= (.cardLastFourDigits))
        Nothing -> pure (Nothing, Nothing, Nothing)
      pure $ buildInvoicePdfData inv items mbTaxTxn mbPayType mbBrand mbLast4 Nothing Nothing Nothing
    case res of
      Right pdfData -> pure (Just pdfData)
      Left err -> do
        logError $ "Skipping invoice " <> inv.invoiceNumber <> " (render failed): " <> show err
        pure Nothing
  let pdfDatas = catMaybes results
  pdfDatasNE <- case NE.nonEmpty pdfDatas of
    Nothing -> throwError $ InvalidRequest "No invoices could be rendered (all failed)"
    Just ne -> pure ne

  -- Always render a single invoice PDF; never aggregate. If multiple invoices
  -- match the filters, the first (newest by issuedAt DESC) is rendered.
  let chosenPdfData = NE.head pdfDatasNE
      chosenInv = chosenPdfData.financeInvoice
  mbChosenRide <- maybe (pure Nothing) (QRideLite.findByIdLite . Id) chosenInv.referenceId
  mbChosenBooking <- maybe (pure Nothing) (QBooking.findById . (.bookingId)) mbChosenRide
  let tmplLogoUrl = mbChosenBooking >>= (.issuedByLogoUrl)
      ctx =
        FRT.buildInvoiceContext
          FRT.BuildInvoiceContextInput
            { language = lang,
              logoUrl = tmplLogoUrl,
              sellerTradeName = tmplSellerTradeName,
              appName = tmplAppName,
              invoice = chosenInv,
              lineItems = chosenPdfData.parsedLineItems,
              mbTaxTxn = chosenPdfData.mbTaxTxn,
              mbPaymentMode = chosenPdfData.mbPaymentMethodType,
              mbCardBrand = chosenPdfData.mbCardBrand,
              mbCardLastFour = chosenPdfData.mbCardLastFour,
              mbRecipientBusinessId = chosenPdfData.mbRecipientBusinessId,
              mbSellerBusinessId = chosenPdfData.mbSellerBusinessId,
              mbSellerVatNumber = chosenPdfData.mbSellerVatNumber,
              -- ECO/GST-compliance fields are BPP-side (driver-app) config; not applicable to rider-app.
              reverseCharge = Nothing,
              ecoName = Nothing,
              ecoAddress = Nothing,
              ecoGstin = Nothing,
              hsnSacCode = Nothing,
              categoryOfServices = Nothing,
              signatureImageUrl = Nothing,
              cityState = Nothing,
              qrImageDataUri = Nothing
            }
      mbInvType = case chosenInv.invoiceType of
        AggregatedCommission -> Just AggregatedCommission
        _ -> Nothing
  html <- RIFT.renderHtml (Id chosenInv.merchantOperatingCityId) mbInvType lang tz ctx
  pdfBase64 <- generateFinanceInvoicePdf chosenInv.invoiceNumber html
  pure (pdfBase64, chosenInv.invoiceNumber)

fetchInvoicesByRideId :: Text -> Id DP.Person -> Maybe InvoiceType -> Flow [FInvoice.Invoice]
fetchInvoicesByRideId rideId personId mbInvoiceType = do
  ride <- QRideLite.findByIdLite (Id rideId) >>= fromMaybeM (RideNotFound rideId)
  booking <- QBookingLite.findByIdLite ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  unless (booking.riderId == personId) $
    throwError $ InvalidRequest "Ride does not belong to this rider"
  QInvoiceExtra.findByReferenceIdWithStatusFallback rideId mbInvoiceType Nothing
