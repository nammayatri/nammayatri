module Lib.Finance.Settlement.Store
  ( storeParseResult,
    IngestionResult (..),
    emptyIngestionResult,
  )
where

import qualified Data.Aeson as Aeson
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Kernel.Beam.Functions (ToTType' (..))
import Kernel.External.Settlement.Interface.Types (ParsePaymentSettlementResult, ParseResult (..), TxnType (..))
import qualified Kernel.External.Settlement.Interface.Types as Ext
import qualified Kernel.External.Settlement.Interface.Types as PaymentSettlementReport (PaymentSettlementReport (..))
import Kernel.Prelude
import qualified Kernel.Types.ActorInfo as Fields
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common (logInfo, logWarning)
import Lib.Finance.Audit.Interface (AuditInput (..))
import qualified Lib.Finance.Audit.Service as Audit
import Lib.Finance.Core.Types (ActorInfo, HasActorInfo)
import Lib.Finance.Domain.Types.AuditEntry (AuditAction (..))
import qualified Lib.Finance.Domain.Types.AuditEntry as AuditDomain
import Lib.Finance.Domain.Types.PgPaymentSettlementReport (PgPaymentSettlementReport (..))
import qualified Lib.Finance.Domain.Types.PgPaymentSettlementReport as Dom
import qualified Lib.Finance.Settlement.Transformer as Transformer
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Beam.PgPaymentSettlementReport as BeamPgReport
import qualified Lib.Finance.Storage.Queries.PgPaymentSettlementReport as QPgReport
import qualified Lib.Finance.Utils.SensitiveData as SD

chunkSize :: Int
chunkSize = 100

data IngestionResult = IngestionResult
  { totalParsed :: Int,
    totalStored :: Int,
    totalDuplicates :: Int,
    totalFailed :: Int,
    parseErrors :: [Text],
    storeErrors :: [Text],
    totalPaidAmount :: HighPrecMoney,
    totalRefundAmount :: HighPrecMoney,
    totalChargebackAmount :: HighPrecMoney
  }
  deriving (Show, Generic, ToJSON)

emptyIngestionResult :: IngestionResult
emptyIngestionResult = IngestionResult 0 0 0 0 [] [] 0 0 0

storeParseResult ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  Maybe Text ->
  Int ->
  Text ->
  Text ->
  Maybe Text ->
  (Text -> m (Maybe Dom.OrderType, Maybe Bool, Maybe Text)) ->
  ParsePaymentSettlementResult ->
  m IngestionResult
storeParseResult mbFileId baseCursor merchantId merchantOperatingCityId mbBankCode resolveOrderType parseResult = do
  actorInfo <- asks (.actorInfo)
  logInfo $
    "Parse complete. Total rows: " <> show (totalRows parseResult)
      <> ", Failed: "
      <> show (failedRows parseResult)
      <> ", Errors: "
      <> show (length $ errors parseResult)

  when (not $ null $ errors parseResult) $
    logWarning $ "Parse errors: " <> show (errors parseResult)

  let indexedReports = zip [baseCursor ..] (reports parseResult)
      chunks = chunksOf chunkSize indexedReports

  chunkResults <- forM (zip [1 :: Int ..] chunks) $ \(chunkNum, chunk) -> do
    let (orderRows, nonOrderRows) = List.partition (\(_, r) -> r.txnType /= CHARGEBACK || not (T.null r.orderId)) chunk
        deterministicIdFor idx = fmap (\fId -> fId <> "_" <> T.pack (show idx)) mbFileId

    orderPgReports <- forM orderRows $ \(idx, report) ->
      Transformer.toPgPaymentSettlementReportWithId
        (deterministicIdFor idx)
        merchantId
        merchantOperatingCityId
        Nothing
        Nothing
        mbBankCode
        resolveOrderType
        report

    let chargebackRefTxnIds = List.nub [tId | (_, r) <- nonOrderRows, Just tId <- [r.txnId]]
    refOrders <- QPgReport.findOrdersByTxnIds chargebackRefTxnIds
    let refOrderIdByTxnId = Map.fromList [(tId, o.orderId) | o <- refOrders, Just tId <- [o.txnId]]

    chargebackPgReports <- forM nonOrderRows $ \(idx, report) -> do
      let resolvedOrderId = case report.txnId of
            Just refTxnId -> Map.findWithDefault report.orderId refTxnId refOrderIdByTxnId
            Nothing -> report.orderId
      Transformer.toPgPaymentSettlementReportWithId
        (deterministicIdFor idx)
        merchantId
        merchantOperatingCityId
        Nothing
        Nothing
        mbBankCode
        resolveOrderType
        (report {PaymentSettlementReport.orderId = resolvedOrderId})

    results <- storeChunk actorInfo (orderPgReports <> chargebackPgReports)

    let chunkStored = length [() | (True, _, _, _) <- results]
        chunkDupes = length [() | (_, _, True, _) <- results]
        chunkErrs = length [e | (_, Just e, _, _) <- results]
    logInfo $ "Store [CHUNK " <> show chunkNum <> "/" <> show (length chunks) <> "] stored=" <> show chunkStored <> " dupes=" <> show chunkDupes <> " errors=" <> show chunkErrs
    pure results

  let allResults = concat chunkResults
      stored = length [() | (True, _, _, _) <- allResults]
      storeErrs = [e | (_, Just e, _, _) <- allResults]
      duplicates = length [() | (_, _, True, _) <- allResults]
      storedReports = [r | (True, _, _, r) <- allResults]
      paidAmt = sum [r.settlementAmount | r <- storedReports, r.txnType == Dom.ORDER]
      refundAmt = sum [fromMaybe 0 r.refundAmount | r <- storedReports, r.txnType == Dom.REFUND]
      chargebackAmt = sum [fromMaybe 0 r.chargebackAmount | r <- storedReports, r.txnType == Dom.CHARGEBACK]

  logInfo $
    "Ingestion complete. Stored: " <> show stored
      <> ", Duplicates: "
      <> show duplicates
      <> ", Store errors: "
      <> show (length storeErrs)
      <> ", Paid: "
      <> show paidAmt
      <> ", Refunds: "
      <> show refundAmt
      <> ", Chargebacks: "
      <> show chargebackAmt

  pure
    IngestionResult
      { totalParsed = totalRows parseResult,
        totalStored = stored,
        totalDuplicates = duplicates,
        totalFailed = failedRows parseResult + length storeErrs,
        parseErrors = errors parseResult,
        storeErrors = storeErrs,
        totalPaidAmount = paidAmt,
        totalRefundAmount = refundAmt,
        totalChargebackAmount = chargebackAmt
      }

-- | Store a chunk of parsed reports.
--
--   Returns one tuple per input row: @(wasStored, mbStoreError, wasDuplicate, report)@.
--   Exactly one of the three flags is \"active\" per row:
--
--     * @(True,  Nothing,    False, r)@ — new row inserted.
--     * @(False, Just err,   False, r)@ — insert failed; @err@ describes why.
--     * @(False, Nothing,    True,  r)@ — skipped as a duplicate (by PK or by txnId+utr composite).
storeChunk ::
  (BeamFlow.BeamFlow m r) =>
  ActorInfo ->
  [PgPaymentSettlementReport] ->
  m [(Bool, Maybe Text, Bool, PgPaymentSettlementReport)]
storeChunk _ [] = pure []
storeChunk actorInfo reports = do
  existingById <- QPgReport.findByIds (map ((.getId) . (.id)) reports)
  let existingIdSet = Set.fromList (map ((.getId) . (.id)) existingById)
      (idDupes, afterIdDedup) = List.partition (\r -> Set.member r.id.getId existingIdSet) reports

  let compositeCandidates = [r | r <- afterIdDedup, isJust r.txnId, isJust r.utr]
      candidateTxnIds = List.nub [tId | r <- compositeCandidates, Just tId <- [r.txnId]]
      candidateUtrs = List.nub [utr | r <- compositeCandidates, Just utr <- [r.utr]]
  existingByComposite <- QPgReport.findByTxnIdsAndUtrs candidateTxnIds candidateUtrs
  let existingCompositeSet =
        Set.fromList
          [ (tId, utr, e.refundId, e.disputeId)
            | e <- existingByComposite,
              Just tId <- [e.txnId],
              Just utr <- [e.utr]
          ]
      isCompositeDupe r = case (r.txnId, r.utr) of
        (Just tId, Just utr) -> Set.member (tId, utr, r.refundId, r.disputeId) existingCompositeSet
        _ -> False
      (compositeDupes, toCreate) = List.partition isCompositeDupe afterIdDedup

  forM_ idDupes $ \r ->
    logInfo $ "Duplicate (by id) skipped id=" <> r.id.getId
  forM_ compositeDupes $ \r ->
    logInfo $ "Duplicate skipped for orderId=" <> r.orderId <> " txnId=" <> fromMaybe "" r.txnId <> " utr=" <> fromMaybe "" r.utr

  createResults <- case toCreate of
    [] -> pure []
    _ -> do
      bulkResult <- try @_ @SomeException $ QPgReport.createManyAtomic toCreate
      case bulkResult of
        Right () -> do
          let auditInputs = map (mkAuditInput actorInfo) toCreate
          bulkAudit <- try @_ @SomeException $ Audit.logAuditMany auditInputs
          case bulkAudit of
            Right () -> pure ()
            Left auditErr ->
              logWarning $ "Bulk audit insert failed (rows ARE stored): " <> T.pack (show auditErr)
          pure [(True, Nothing, False, r) | r <- toCreate]
        Left bulkErr -> do
          logWarning $ "Bulk insert failed, falling back to per-row: " <> T.pack (show bulkErr)
          forM toCreate $ \pgReport -> do
            result <- try @_ @SomeException $ QPgReport.create pgReport
            case result of
              Right _ -> do
                auditCreate actorInfo pgReport
                pure (True, Nothing, False, pgReport)
              Left err ->
                pure (False, Just $ "Store error for orderId " <> pgReport.orderId <> ": " <> T.pack (show err), False, pgReport)

  let dupeResults = [(False, Nothing, True, r) | r <- idDupes <> compositeDupes]
  pure $ createResults <> dupeResults

mkAuditInput :: ActorInfo -> PgPaymentSettlementReport -> AuditInput
mkAuditInput actorInfo report =
  AuditInput
    { entityType = AuditDomain.PgPaymentSettlementReport,
      entityId = report.id.getId,
      action = Created,
      actorType = actorInfo.actorType,
      actorId = actorInfo.actorId,
      beforeState = Nothing,
      afterState = Just $ toAuditValue report,
      merchantId = report.merchantId,
      merchantOperatingCityId = report.merchantOperatingCityId
    }

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (chunk, rest) = splitAt n xs in chunk : chunksOf n rest

auditCreate ::
  BeamFlow.BeamFlow m r =>
  ActorInfo ->
  PgPaymentSettlementReport ->
  m ()
auditCreate actorInfo report = do
  auditResult <- Audit.logAudit (mkAuditInput actorInfo report)
  case auditResult of
    Left err ->
      logWarning $
        "Failed to audit PgPaymentSettlementReport (Created): " <> show err
    Right _ -> pure ()

toAuditValue :: PgPaymentSettlementReport -> Aeson.Value
toAuditValue =
  Aeson.toJSON . toTType' @BeamPgReport.PgPaymentSettlementReport . maskSensitive
  where
    maskSensitive :: PgPaymentSettlementReport -> PgPaymentSettlementReport
    maskSensitive PgPaymentSettlementReport {..} =
      PgPaymentSettlementReport
        { cardNumber = SD.maskCardNumber <$> cardNumber,
          rawData = Nothing,
          ..
        }
