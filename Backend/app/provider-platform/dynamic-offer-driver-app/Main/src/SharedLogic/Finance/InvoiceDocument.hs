-- | Render a finance invoice to a PDF and store it in S3.
--
--   'renderInvoicePdfBase64' builds the invoice HTML context (same inputs as the
--   on-demand @/finance/invoice/pdf@ endpoint) and returns a base64 PDF.
--
--   For merchants without digital signing, 'generateAndStoreInvoicePdf' renders
--   the PDF and uploads it to S3, stamping 'pdfS3Path'.
--
--   For merchants with digital signing, the unsigned PDF is stored under
--   @/finance-invoices/unverified/@, signed, then the signed PDF is published to
--   the original @/finance-invoices/@ folder. Fetch serves only the published
--   copy; if it is missing, the invoice is rendered and signed again. Unsigned
--   PDFs are never returned for a signing merchant.
module SharedLogic.Finance.InvoiceDocument
  ( InvoicePdfFlow,
    renderInvoicePdfBase64,
    storeInvoicePdf,
    getInvoicePdfBase64,
    getStoredInvoicePdfBase64,
    materialiseInvoicePdf,
    generateAndStoreInvoicePdf,
    getInvoiceDocumentUrl,
    getStoredInvoiceDocumentUrl,
    presignStoredInvoicePdf,
    getInvoicePdfPresignedUrl,
    interactivePresignTtl,
    mkInvoiceQrDataUri,
    isInvoiceDigitalSignEnabled,
    shouldStoreInvoicePdf,
  )
where

import qualified AWS.S3 as S3
import Control.Applicative ((<|>))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Time as DT
import qualified Domain.Types.Booking as DRB
import "beckn-spec" Domain.Types.Invoice (InvoiceType (..), IssuedToType (..))
import qualified Domain.Types.TransporterConfig as DTC
import Environment (Flow)
import qualified Environment as Fields
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.Invoice as FinanceInvoice
import Lib.Finance.Invoice.PdfService (parseLineItems)
import qualified Lib.Finance.Invoice.RenderTemplate as FRT
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransaction as QIndirectTaxExtra
import qualified Lib.Finance.Storage.Queries.Invoice as QFInvoice
import Lib.Finance.Utils.GstBreakdown (summariseInvoiceTaxTxns)
import qualified Lib.Payment.Domain.Types.PaymentTransaction as Fields
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as HQPaymentTransaction
import qualified Lib.Yudhishthira.Storage.Beam.BeamFlow as YudhishthiraBeamFlow
import qualified SharedLogic.Finance.InvoiceDigitalSign as InvoiceDigitalSign
import qualified SharedLogic.RenderInvoiceFromTemplate as RIFT
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Tools.Fields as Fields
import "beckn-services" Tools.InvoicePdf (generateFinanceInvoicePdf)
import qualified Utils.QRCode.Encoder as QREncoder

-- | What rendering + storing an invoice PDF needs. Satisfied by both the app's and
--   the allocator's 'Flow', so the PDF can be materialised from a scheduler job.
type InvoicePdfFlow m r =
  ( MonadFlow m,
    EncFlow m r,
    CoreMetrics m,
    CacheFlow m r,
    EsqDBFlow m r,
    ClickhouseFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    PaymentBeamFlow.BeamFlow m r,
    YudhishthiraBeamFlow.BeamFlow m r,
    HasField "s3Env" r (S3.S3Env m)
  )

-- | Encode the invoice's QR payload (signed IRP QR for B2B, else the
--   self-generated B2C unsigned QR) into a base64 PNG @data:@ URI for the
--   invoice template. Nothing when neither QR is present or encoding fails.
mkInvoiceQrDataUri :: MonadIO m => FinanceInvoice.Invoice -> m (Maybe Text)
mkInvoiceQrDataUri inv =
  case inv.signedQRCode <|> inv.unsignedQRCode of
    Nothing -> pure Nothing
    Just content -> liftIO (QREncoder.encodeQRCodePngDataUri content)

isInvoiceDigitalSignEnabled :: (CacheFlow m r, EsqDBFlow m r) => FinanceInvoice.Invoice -> m Bool
isInvoiceDigitalSignEnabled inv = do
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = inv.merchantOperatingCityId}) Nothing
  pure $ fromMaybe False (mbTransporterConfig >>= DTC.invoiceConfig >>= DTC.enableInvoiceDigitalSign)

shouldStoreInvoicePdf :: (CacheFlow m r, EsqDBFlow m r) => FinanceInvoice.Invoice -> m Bool
shouldStoreInvoicePdf inv = do
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = inv.merchantOperatingCityId}) Nothing
  let invoiceConfig = mbTransporterConfig >>= DTC.invoiceConfig
  pure $
    fromMaybe False (invoiceConfig >>= DTC.enableInvoicePdfS3Storage)
      || fromMaybe False (invoiceConfig >>= DTC.enableInvoiceDigitalSign)

-- | Build the invoice HTML and render it to a base64 PDF. Pure lookups off the
--   invoice row — no auth context needed, so it works from a background trigger.
renderInvoicePdfBase64 :: InvoicePdfFlow m r => FinanceInvoice.Invoice -> m Text
renderInvoicePdfBase64 inv = do
  mbTransporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = inv.merchantOperatingCityId}) Nothing

  let items = parseLineItems inv.lineItems

  taxTxns <- QIndirectTaxExtra.findByInvoiceNumber (Just inv.invoiceNumber)
  -- Synthesize an invoice-level view: pick the first row's categorical fields
  -- (sacCode/gstinOfParty/issuedToTaxNo/issuedByTaxNo are same across rows
  -- for one invoice) and SUM the numeric amounts (each row now carries only a
  -- scaled slice). Downstream PDF rendering reads fields off this one Maybe.
  let mbTaxTxn = summariseInvoiceTaxTxns taxTxns

  (mbPayType, mbBrand, mbLast4) <- case inv.entityReferenceId of
    Just orderId -> do
      txns <- HQPaymentTransaction.findAllByOrderId (Id orderId)
      let mbTxn = listToMaybe txns
      pure (mbTxn >>= (.paymentMethodType), mbTxn >>= (.cardBrand), mbTxn >>= (.cardLastFourDigits))
    Nothing -> pure (Nothing, Nothing, Nothing)

  -- AggregatedCommission party metadata (not persisted on the row).
  (mbRecipientBid, mbSellerBid, mbSellerVat) <- case inv.invoiceType of
    AggregatedCommission -> do
      mbRecipientBid' <- case inv.issuedToType of
        FLEET_OWNER -> do
          mbFleet <- QFOI.findByPrimaryKey (Id inv.issuedToId)
          pure $ mbFleet >>= (.businessLicenseNumberDec)
        _ -> pure Nothing
      mbMerchant <- CQM.findById (Id inv.merchantId)
      pure (mbRecipientBid', mbMerchant >>= (.businessId), mbMerchant >>= (.vatNumber))
    _ -> pure (Nothing, Nothing, Nothing)

  mbQrDataUri <- mkInvoiceQrDataUri inv

  let lang = ENGLISH
      tz = maybe DT.utc (\tc -> DT.minutesToTimeZone (fromIntegral (DTC.timeDiffFromUtc tc) `div` 60)) mbTransporterConfig
      mbInvoiceConfig = mbTransporterConfig >>= DTC.invoiceConfig
      ctx =
        FRT.buildInvoiceContext
          FRT.BuildInvoiceContextInput
            { language = lang,
              logoUrl = mbInvoiceConfig >>= DTC.logoUrl <&> showBaseUrl,
              sellerTradeName = mbInvoiceConfig >>= DTC.invoiceSellerTradeName,
              appName = mbInvoiceConfig >>= DTC.invoiceAppName,
              invoice = inv,
              lineItems = items,
              mbTaxTxn = mbTaxTxn,
              mbPaymentMode = mbPayType,
              mbCardBrand = mbBrand,
              mbCardLastFour = mbLast4,
              mbRecipientBusinessId = mbRecipientBid,
              mbSellerBusinessId = mbSellerBid,
              mbSellerVatNumber = mbSellerVat,
              reverseCharge = mbInvoiceConfig >>= DTC.reverseCharge,
              ecoName = mbInvoiceConfig >>= DTC.ecoName,
              ecoAddress = mbInvoiceConfig >>= DTC.ecoAddress,
              ecoGstin = mbInvoiceConfig >>= DTC.ecoGstin,
              hsnSacCode = mbInvoiceConfig >>= DTC.hsnSacCode,
              categoryOfServices = mbInvoiceConfig >>= DTC.categoryOfServices,
              signatureImageUrl = mbInvoiceConfig >>= DTC.signatureImageUrl <&> showBaseUrl,
              cityState = mbInvoiceConfig >>= DTC.cityState,
              qrImageDataUri = mbQrDataUri
            }
  html <- RIFT.renderHtml (Id inv.merchantOperatingCityId) (Just inv.invoiceType) lang tz ctx
  generateFinanceInvoicePdf inv.invoiceNumber html

-- | Persist a rendered PDF. Signing merchants store the unsigned copy in the
--   unverified folder, sign it, then publish the signed PDF. Other merchants
--   write the rendered PDF straight to the published folder.
storeInvoicePdf :: InvoicePdfFlow m r => FinanceInvoice.Invoice -> Text -> m ()
storeInvoicePdf inv pdfBase64 = do
  signing <- isInvoiceDigitalSignEnabled inv
  if signing
    then storeUnverifiedAndPublishSigned inv pdfBase64
    else storePublishedPdf inv pdfBase64

storePublishedPdf :: InvoicePdfFlow m r => FinanceInvoice.Invoice -> Text -> m ()
storePublishedPdf inv pdfBase64 = do
  filePath <- S3.createFilePath "/finance-invoices/" ("invoice-" <> inv.id.getId) S3.PDF "pdf"
  S3.putRaw (T.unpack filePath) (decodePdfBytes pdfBase64) "application/pdf"
  ensureInvoiceStampUnchanged inv
  QFInvoice.updatePdfS3Path (Just filePath) Nothing Nothing inv.id
  logInfo $ "Stored invoice PDF for " <> inv.id.getId <> " at " <> filePath

storeUnverifiedPdf :: InvoicePdfFlow m r => FinanceInvoice.Invoice -> Text -> m Text
storeUnverifiedPdf inv pdfBase64 = do
  filePath <- S3.createFilePath "/finance-invoices/unverified/" ("invoice-" <> inv.id.getId) S3.PDF "pdf"
  S3.putRaw (T.unpack filePath) (decodePdfBytes pdfBase64) "application/pdf"
  ensureInvoiceStampUnchanged inv
  QFInvoice.updateUnverifiedPdfS3Path (Just filePath) Nothing Nothing inv.id
  logInfo $ "Stored unverified invoice PDF for " <> inv.id.getId <> " at " <> filePath
  pure filePath

-- | Abort the S3 path write when IRN / signed QR changed after this PDF was rendered.
ensureInvoiceStampUnchanged :: InvoicePdfFlow m r => FinanceInvoice.Invoice -> m ()
ensureInvoiceStampUnchanged inv = do
  mbInv' <- QFInvoice.findById inv.id
  whenJust mbInv' $ \inv' ->
    when (invoiceEInvoiceStamp inv' /= invoiceEInvoiceStamp inv) $ do
      logInfo $ "Invoice stamp changed before saving PDF path for " <> inv.id.getId <> ", skipping store"
      throwError $ InternalError $ "Invoice PDF became stale after e-invoice update for " <> inv.id.getId

storeUnverifiedAndPublishSigned :: InvoicePdfFlow m r => FinanceInvoice.Invoice -> Text -> m ()
storeUnverifiedAndPublishSigned inv pdfBase64 = do
  unverifiedPath <- storeUnverifiedPdf inv pdfBase64
  publishSignedPdf inv pdfBase64 (Just unverifiedPath)

publishSignedPdf :: InvoicePdfFlow m r => FinanceInvoice.Invoice -> Text -> Maybe Text -> m ()
publishSignedPdf inv unsignedPdfBase64 mbUnverifiedPath = do
  signedPdfBase64 <- InvoiceDigitalSign.signInvoicePdf inv unsignedPdfBase64
  storePublishedPdf inv signedPdfBase64
  QFInvoice.updateUnverifiedPdfS3Path Nothing Nothing Nothing inv.id
  whenJust mbUnverifiedPath $ \unverifiedPath ->
    fork "delete unverified invoice PDF" $
      S3.delete (T.unpack unverifiedPath)
        `catch` (\(e :: SomeException) -> logError $ "Failed to delete unverified invoice PDF " <> unverifiedPath <> ": " <> show e)

-- | Base64 PDF for an invoice. Signing merchants get only the published signed
--   PDF: a missing published object is rendered and signed again before it is
--   returned. Other merchants keep the stored-or-render path. @storeOnRender@
--   write-throughs a freshly rendered PDF for non-signing merchants.
getInvoicePdfBase64 :: Bool -> FinanceInvoice.Invoice -> Flow Text
getInvoicePdfBase64 storeOnRender inv = do
  signing <- isInvoiceDigitalSignEnabled inv
  if signing
    then getSignedInvoicePdfBase64 inv
    else do
      mbStored <- getStoredInvoicePdfBase64 inv
      case mbStored of
        Just pdf -> pure pdf
        Nothing -> renderInvoicePdfCheckingStamp storeOnRender inv invoicePdfStampRetries

-- | Render a non-signing invoice PDF. If IRN / signed QR land while the PDF is
--   being built, skip the S3 write and render again from the fresh row.
renderInvoicePdfCheckingStamp :: Bool -> FinanceInvoice.Invoice -> Int -> Flow Text
renderInvoicePdfCheckingStamp storeOnRender inv retries = do
  (invRendered, pdf) <- renderInvoicePdfWithCurrentStamp retries inv
  when storeOnRender $ storeInvoicePdf invRendered pdf
  mbInv' <- QFInvoice.findById invRendered.id
  case mbInv' of
    Just inv'
      | invoiceEInvoiceStamp inv' /= invoiceEInvoiceStamp invRendered -> do
        when storeOnRender $ discardStaleInvoicePdf inv'
        if retries > 0
          then renderInvoicePdfCheckingStamp storeOnRender inv' (retries - 1)
          else throwError $ InternalError $ "Invoice PDF became stale after e-invoice update for " <> inv.id.getId
    _ -> pure pdf

-- | Render a PDF and re-read the invoice. A stamp change means the PDF is stale,
--   so it is not returned for storage; rendering retries from the fresh row.
renderInvoicePdfWithCurrentStamp ::
  InvoicePdfFlow m r =>
  Int ->
  FinanceInvoice.Invoice ->
  m (FinanceInvoice.Invoice, Text)
renderInvoicePdfWithCurrentStamp retries inv = do
  pdf <- renderInvoicePdfBase64 inv
  mbInv' <- QFInvoice.findById inv.id
  case mbInv' of
    Just inv'
      | invoiceEInvoiceStamp inv' /= invoiceEInvoiceStamp inv -> do
        logInfo $ "Invoice stamp changed while rendering PDF for " <> inv.id.getId <> ", skipping store"
        if retries > 0
          then renderInvoicePdfWithCurrentStamp (retries - 1) inv'
          else throwError $ InternalError $ "Invoice PDF became stale after e-invoice update for " <> inv.id.getId
    Just inv' -> pure (inv', pdf)
    Nothing -> pure (inv, pdf)

getSignedInvoicePdfBase64 :: FinanceInvoice.Invoice -> Flow Text
getSignedInvoicePdfBase64 inv = do
  mbStored <- getStoredInvoicePdfBase64 inv
  case mbStored of
    Just pdf -> pure pdf
    Nothing -> do
      materialiseInvoicePdf inv.id
      inv' <- QFInvoice.findById inv.id >>= fromMaybeM (InternalError $ "Invoice not found after signing: " <> inv.id.getId)
      getStoredInvoicePdfBase64 inv'
        >>= fromMaybeM (InternalError $ "Signed invoice PDF missing after materialise for " <> inv.id.getId)

getStoredInvoicePdfBase64 :: InvoicePdfFlow m r => FinanceInvoice.Invoice -> m (Maybe Text)
getStoredInvoicePdfBase64 inv = case inv.pdfS3Path of
  Nothing -> pure Nothing
  Just path -> readStoredPdfBase64 inv.id.getId path "getStoredInvoicePdfBase64:s3Get"

readStoredPdfBase64 :: InvoicePdfFlow m r => Text -> Text -> Text -> m (Maybe Text)
readStoredPdfBase64 invoiceId path tag = do
  eBytes <- withTryCatch tag $ S3.getRaw (T.unpack path)
  case eBytes of
    Left err -> do
      logError $ "Stored invoice PDF unreadable for " <> invoiceId <> " at " <> path <> ": " <> show err
      pure Nothing
    Right bytes -> pure . Just $ pdfBytesToBase64 bytes

-- | Render + store, keyed on invoice id. Idempotent when the published PDF is
--   already readable. Signing merchants always re-render from the current invoice
--   row rather than signing a previously saved unverified PDF, so a retry cannot
--   publish a pre-IRN artifact. After publish, re-reads the invoice: if IRN /
--   signed QR changed since render started, the stored PDF is discarded and
--   materialise retries. Throws on render / sign / upload failure so a scheduler
--   job can retry.
materialiseInvoicePdf :: InvoicePdfFlow m r => Id FinanceInvoice.Invoice -> m ()
materialiseInvoicePdf = materialiseInvoicePdfWithRetry invoicePdfStampRetries

invoicePdfStampRetries :: Int
invoicePdfStampRetries = 2

materialiseInvoicePdfWithRetry :: InvoicePdfFlow m r => Int -> Id FinanceInvoice.Invoice -> m ()
materialiseInvoicePdfWithRetry retries invoiceId = do
  mbInv <- QFInvoice.findById invoiceId
  whenJust mbInv $ \inv -> do
    signing <- isInvoiceDigitalSignEnabled inv
    alreadyStored <-
      if signing
        then isJust <$> getStoredInvoicePdfBase64 inv
        else pure $ isJust inv.pdfS3Path
    unless alreadyStored $ do
      invStored <-
        if signing
          then materialiseSignedInvoicePdf inv
          else do
            (invRendered, pdfBase64) <- renderInvoicePdfWithCurrentStamp invoicePdfStampRetries inv
            storeInvoicePdf invRendered pdfBase64
            pure invRendered
      discardAndRetryIfStampChanged retries invoiceId invStored

invoiceEInvoiceStamp :: FinanceInvoice.Invoice -> (Maybe Text, Maybe Text)
invoiceEInvoiceStamp inv = (inv.irn, inv.signedQRCode)

discardAndRetryIfStampChanged ::
  InvoicePdfFlow m r =>
  Int ->
  Id FinanceInvoice.Invoice ->
  FinanceInvoice.Invoice ->
  m ()
discardAndRetryIfStampChanged retries invoiceId inv = do
  mbInv' <- QFInvoice.findById invoiceId
  whenJust mbInv' $ \inv' ->
    when (invoiceEInvoiceStamp inv' /= invoiceEInvoiceStamp inv) $ do
      discardStaleInvoicePdf inv'
      if retries > 0
        then materialiseInvoicePdfWithRetry (retries - 1) invoiceId
        else throwError $ InternalError $ "Invoice PDF became stale after e-invoice update for " <> invoiceId.getId

discardStaleInvoicePdf :: InvoicePdfFlow m r => FinanceInvoice.Invoice -> m ()
discardStaleInvoicePdf inv = do
  QFInvoice.updatePdfS3Path Nothing Nothing Nothing inv.id
  QFInvoice.updateUnverifiedPdfS3Path Nothing Nothing Nothing inv.id
  logInfo $ "Discarded stale invoice PDF after e-invoice stamp change for " <> inv.id.getId

materialiseSignedInvoicePdf :: InvoicePdfFlow m r => FinanceInvoice.Invoice -> m FinanceInvoice.Invoice
materialiseSignedInvoicePdf inv = do
  (invRendered, pdfBase64) <- renderInvoicePdfWithCurrentStamp invoicePdfStampRetries inv
  storeUnverifiedAndPublishSigned invRendered pdfBase64
  pure invRendered

-- | 'materialiseInvoicePdf' that never throws — a failure just leaves 'pdfS3Path'
--   NULL and is logged.
generateAndStoreInvoicePdf :: InvoicePdfFlow m r => Id FinanceInvoice.Invoice -> m ()
generateAndStoreInvoicePdf invoiceId = do
  eRes <- withTryCatch "generateAndStoreInvoicePdf" $ materialiseInvoicePdf invoiceId
  case eRes of
    Left err -> logError $ "generateAndStoreInvoicePdf failed for " <> invoiceId.getId <> ": " <> show err
    Right _ -> pure ()

decodePdfBytes :: Text -> BS.ByteString
decodePdfBytes pdfBase64 = B64.decodeLenient (TE.encodeUtf8 pdfBase64)

pdfBytesToBase64 :: BS.ByteString -> Text
pdfBytesToBase64 bytes
  -- Objects written before the putRaw switch hold base64 text, not PDF bytes.
  | "%PDF" `BS.isPrefixOf` bytes = TE.decodeUtf8 $ B64.encode bytes
  | otherwise = TE.decodeUtf8 bytes

-- | Presign TTL for a click-to-download link handed straight to a dashboard / app user.
interactivePresignTtl :: Seconds
interactivePresignTtl = Seconds 300

-- | Presign TTL for a link shared with the BAP in ONDC @order.documents[]@, which the
--   BAP persists and shows whenever the rider opens their receipt. 7 days is the SigV4
--   maximum; a presign signed with temporary (STS / instance-role) credentials still
--   expires when those credentials do.
ondcDocumentPresignTtl :: Seconds
ondcDocumentPresignTtl = Seconds 604800

-- | ONDC on_cancel: presigned URL for the booking's invoice, rendering + storing it
--   on demand when the merchant opted into PDF storage. Never throws — a failure
--   just omits the document. Call it off the ACK path (it may render a PDF).
getInvoiceDocumentUrl :: DRB.Booking -> Flow (Maybe Text)
getInvoiceDocumentUrl booking = case booking.financeInvoiceId of
  Nothing -> pure Nothing
  Just invIdText ->
    neverThrow "getInvoiceDocumentUrl" invIdText $
      getInvoicePdfPresignedUrl ondcDocumentPresignTtl (Id invIdText)

-- | ONDC on_status: presigned URL for the booking's invoice only when its PDF is
--   already stored. Never renders (the /status request is on the Beckn ACK path) and
--   never throws — a failure just omits the document.
getStoredInvoiceDocumentUrl :: DRB.Booking -> Flow (Maybe Text)
getStoredInvoiceDocumentUrl booking = case booking.financeInvoiceId of
  Nothing -> pure Nothing
  Just invIdText -> neverThrow "getStoredInvoiceDocumentUrl" invIdText $ presignStoredInvoicePdf (Id invIdText)

-- | Presign a stored invoice PDF. Nothing when the row or 'pdfS3Path' is missing.
--   Does not render. Polymorphic so the invoice PDF job can attach the URL to on_status.
presignStoredInvoicePdf ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    HasField "s3Env" r (S3.S3Env m)
  ) =>
  Id FinanceInvoice.Invoice ->
  m (Maybe Text)
presignStoredInvoicePdf invoiceId = do
  mbInv <- QFInvoice.findById invoiceId
  forM (mbInv >>= (.pdfS3Path)) $ \path ->
    S3.generateDownloadUrl (T.unpack path) ondcDocumentPresignTtl

neverThrow :: Text -> Text -> Flow (Maybe Text) -> Flow (Maybe Text)
neverThrow tag invIdText action = do
  eRes <- withTryCatch tag action
  case eRes of
    Left err -> do
      logError $ tag <> " failed for invoice " <> invIdText <> ": " <> show err
      pure Nothing
    Right res -> pure res

-- | Resolve a presigned GET URL for an invoice's stored PDF, keyed by invoice id.
--   Presigns the S3 object when already materialised; otherwise — and only when the
--   merchant opted into PDF storage or digital signing — renders + stores it on
--   demand (write-through) so subsequent calls are cheap presigns. Nothing when the
--   invoice does not exist, storage is disabled, or the render/store failed. Callers
--   are responsible for authorizing access to @invoiceId@ before calling.
getInvoicePdfPresignedUrl :: Seconds -> Id FinanceInvoice.Invoice -> Flow (Maybe Text)
getInvoicePdfPresignedUrl ttl invoiceId = do
  mbInv <- QFInvoice.findById invoiceId
  case mbInv of
    Nothing -> pure Nothing
    Just inv -> do
      signing <- isInvoiceDigitalSignEnabled inv
      mbPath <-
        if signing
          then publishedSignedPdfPath inv
          else case inv.pdfS3Path of
            Just path -> pure (Just path)
            Nothing -> do
              storePdf <- shouldStoreInvoicePdf inv
              if storePdf
                then do
                  generateAndStoreInvoicePdf invoiceId -- idempotent + never throws; stamps pdfS3Path
                  (>>= (.pdfS3Path)) <$> QFInvoice.findById invoiceId
                else pure Nothing
      forM mbPath $ \path -> S3.generateDownloadUrl (T.unpack path) ttl

-- | Published signed PDF path, signing first when the published object is missing.
publishedSignedPdfPath :: FinanceInvoice.Invoice -> Flow (Maybe Text)
publishedSignedPdfPath inv = do
  mbStored <- getStoredInvoicePdfBase64 inv
  case mbStored of
    Just _ -> pure inv.pdfS3Path
    Nothing -> do
      generateAndStoreInvoicePdf inv.id
      mbInv' <- QFInvoice.findById inv.id
      case mbInv' of
        Nothing -> pure Nothing
        Just inv' -> do
          mbStored' <- getStoredInvoicePdfBase64 inv'
          pure $ mbStored' >> inv'.pdfS3Path
