module Lib.Finance.Storage.Queries.InvoiceExtra where

import Data.List (nub)
import Data.Time (UTCTime (UTCTime), utctDay)
import qualified Database.Beam as B
import qualified Domain.Types.Invoice as DInvoiceSpec
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.Beam.Lib.UtilsTH (HasSchemaName)
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id (Id, getId)
import Kernel.Utils.Common (throwError)
import qualified Lib.Finance.Domain.Types.Invoice as DInvoice
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Beam.Invoice as Beam
import Lib.Finance.Storage.Queries.OrphanInstances.Invoice ()
import qualified Sequelize as Se

findByIds ::
  (BeamFlow.BeamFlow m r) =>
  [Id DInvoice.Invoice] ->
  m [DInvoice.Invoice]
findByIds [] = pure []
findByIds ids = findAllWithKV [Se.Is Beam.id $ Se.In (map getId ids)]

-- | Find the latest invoice created today (for sequence number fallback).
-- Filters by createdAt >= start of today, ordered by createdAt DESC, limit 1.
findLatestByCreatedAt ::
  (BeamFlow.BeamFlow m r) =>
  UTCTime -> -- current time (used to compute today's start)
  m (Maybe DInvoice.Invoice)
findLatestByCreatedAt now = do
  let todayStart = UTCTime (utctDay now) 0
  findAllWithOptionsKV
    [Se.Is Beam.createdAt $ Se.GreaterThanOrEq todayStart]
    (Se.Desc Beam.createdAt)
    (Just 1)
    Nothing
    <&> listToMaybe

-- | Find invoices by merchant op city and optional filters.
-- Filters by merchantOperatingCityId, optional issuedAt range, invoiceType, status, optional issuedToId/supplierId,
-- with limit/offset.
findByMerchantOpCityIdAndDateRange ::
  (BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe UTCTime ->
  Kernel.Prelude.Maybe UTCTime ->
  Kernel.Prelude.Maybe DInvoiceSpec.InvoiceType ->
  Kernel.Prelude.Maybe DInvoice.InvoiceStatus ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe DInvoiceSpec.IssuedToType -> -- issuedToType (DRIVER / RIDER / CUSTOMER / FLEET_OWNER)
  [DInvoiceSpec.IssuedToType] -> -- issuedToTypeIn: empty list means no filter; non-empty filters via IN
  [DInvoice.InvoiceStatus] -> -- statusIn: empty list means no filter; non-empty filters via IN
  Kernel.Prelude.Maybe Int ->
  Kernel.Prelude.Maybe Int ->
  m [DInvoice.Invoice]
findByMerchantOpCityIdAndDateRange merchantOpCityId mbFrom mbTo mbInvoiceType = findByMerchantOpCityIdDateRangeAndReference merchantOpCityId mbFrom mbTo mbInvoiceType Nothing

-- | 'findByMerchantOpCityIdAndDateRange' also matching the invoice's referenceId (e.g. a deduction
--   invoice's deduction type), so a value shared by many invoices is still read a page at a time.
findByMerchantOpCityIdDateRangeAndReference ::
  (BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe UTCTime ->
  Kernel.Prelude.Maybe UTCTime ->
  Kernel.Prelude.Maybe DInvoiceSpec.InvoiceType ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text -> -- referenceId
  Kernel.Prelude.Maybe DInvoice.InvoiceStatus ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe DInvoiceSpec.IssuedToType ->
  [DInvoiceSpec.IssuedToType] ->
  [DInvoice.InvoiceStatus] ->
  Kernel.Prelude.Maybe Int ->
  Kernel.Prelude.Maybe Int ->
  m [DInvoice.Invoice]
findByMerchantOpCityIdDateRangeAndReference merchantOpCityId mbFrom mbTo mbInvoiceType mbReferenceId mbStatus mbPartyId mbIssuedToType issuedToTypeIn statusIn mbLimit mbOffset = do
  let conds =
        [Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId]
          <> [Se.Is Beam.referenceId $ Se.Eq (Just referenceId) | Just referenceId <- [mbReferenceId]]
          <> [Se.Is Beam.issuedAt $ Se.GreaterThanOrEq from | Just from <- [mbFrom]]
          <> [Se.Is Beam.issuedAt $ Se.LessThanOrEq to | Just to <- [mbTo]]
          <> [Se.Is Beam.invoiceType $ Se.Eq ty | Just ty <- [mbInvoiceType]]
          <> [Se.Is Beam.status $ Se.Eq st | Just st <- [mbStatus]]
          <> [Se.Or [Se.Is Beam.issuedToId $ Se.Eq partyId, Se.Is Beam.supplierId $ Se.Eq (Just partyId)] | Just partyId <- [mbPartyId]]
          <> [Se.Is Beam.issuedToType $ Se.Eq issuedToType | Just issuedToType <- [mbIssuedToType]]
          <> [Se.Is Beam.issuedToType $ Se.In issuedToTypeIn | not (null issuedToTypeIn)]
          <> [Se.Is Beam.status $ Se.In statusIn | not (null statusIn)]
  findAllWithOptionsKV
    (if null conds then [Se.Is Beam.id $ Se.Not $ Se.Eq ""] else [Se.And conds])
    (Se.Desc Beam.issuedAt)
    mbLimit
    mbOffset

-- | Find invoices issued TO a specific person (driver/fleet) with optional type and date filters.
-- Used for SubscriptionPurchase and RideCancellation where the driver is the issuedTo party.
findByIssuedToAndType ::
  (BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text -> -- issuedToId or supplierId (driverId or fleetOwnerId)
  Kernel.Prelude.Maybe DInvoiceSpec.InvoiceType ->
  Kernel.Prelude.Maybe UTCTime ->
  Kernel.Prelude.Maybe UTCTime ->
  Kernel.Prelude.Maybe Int ->
  Kernel.Prelude.Maybe Int ->
  m [DInvoice.Invoice]
findByIssuedToAndType partyId mbInvoiceType mbFrom mbTo mbLimit mbOffset = do
  let conds =
        [Se.Or [Se.Is Beam.issuedToId $ Se.Eq partyId, Se.Is Beam.supplierId $ Se.Eq (Just partyId)]]
          <> [Se.Is Beam.invoiceType $ Se.Eq ty | Just ty <- [mbInvoiceType]]
          <> [Se.Is Beam.issuedAt $ Se.GreaterThanOrEq from | Just from <- [mbFrom]]
          <> [Se.Is Beam.issuedAt $ Se.LessThanOrEq to | Just to <- [mbTo]]
  findAllWithOptionsKV
    [Se.And conds]
    (Se.Desc Beam.issuedAt)
    mbLimit
    mbOffset

-- | Find invoices where a specific person is the supplier, with optional type and date filters.
-- Used for Ride invoices where the driver is the supplier of the service.
findBySupplierAndType ::
  (BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text -> -- supplierId (driverId)
  Kernel.Prelude.Maybe DInvoiceSpec.InvoiceType ->
  Kernel.Prelude.Maybe UTCTime ->
  Kernel.Prelude.Maybe UTCTime ->
  Kernel.Prelude.Maybe Int ->
  Kernel.Prelude.Maybe Int ->
  m [DInvoice.Invoice]
findBySupplierAndType supplierId mbInvoiceType mbFrom mbTo mbLimit mbOffset = do
  let conds =
        [Se.Is Beam.supplierId $ Se.Eq (Just supplierId)]
          <> [Se.Is Beam.invoiceType $ Se.Eq ty | Just ty <- [mbInvoiceType]]
          <> [Se.Is Beam.issuedAt $ Se.GreaterThanOrEq from | Just from <- [mbFrom]]
          <> [Se.Is Beam.issuedAt $ Se.LessThanOrEq to | Just to <- [mbTo]]
  findAllWithOptionsKV
    [Se.And conds]
    (Se.Desc Beam.issuedAt)
    mbLimit
    mbOffset

-- | Find invoices by referenceId with optional invoiceType, issuedToType and status filters.
-- statusIn: empty list means no filter; non-empty filters via IN clause.
findByReferenceIdWithOptions ::
  (BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe DInvoiceSpec.InvoiceType ->
  Kernel.Prelude.Maybe DInvoiceSpec.IssuedToType ->
  [DInvoice.InvoiceStatus] ->
  Kernel.Prelude.Maybe Int ->
  Kernel.Prelude.Maybe Int ->
  m [DInvoice.Invoice]
findByReferenceIdWithOptions referenceId mbInvoiceType mbIssuedToType statusIn mbLimit mbOffset = do
  let conds =
        [Se.Is Beam.referenceId $ Se.Eq (Just referenceId)]
          <> [Se.Is Beam.invoiceType $ Se.Eq ty | Just ty <- [mbInvoiceType]]
          <> [Se.Is Beam.issuedToType $ Se.Eq it | Just it <- [mbIssuedToType]]
          <> [Se.Is Beam.status $ Se.In statusIn | not (null statusIn)]
  findAllWithOptionsKV
    [Se.And conds]
    (Se.Desc Beam.issuedAt)
    mbLimit
    mbOffset

findByReferenceIdWithStatusFallback ::
  (BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe DInvoiceSpec.InvoiceType ->
  Kernel.Prelude.Maybe DInvoiceSpec.IssuedToType ->
  m [DInvoice.Invoice]
findByReferenceIdWithStatusFallback referenceId mbInvoiceType mbIssuedToType = do
  invoices <- findByReferenceIdWithOptions referenceId mbInvoiceType mbIssuedToType [DInvoice.Paid, DInvoice.Issued, DInvoice.Draft] Nothing Nothing
  let statusRank invoice = case invoice.status of
        DInvoice.Paid -> 0 :: Int
        DInvoice.Issued -> 1
        _ -> 2
      sameParty a b = a.invoiceType == b.invoiceType && a.issuedToType == b.issuedToType && a.issuedToId == b.issuedToId
      isBestForParty invoice = all (\other -> not (sameParty invoice other) || statusRank invoice <= statusRank other) invoices
  pure $ filter isBestForParty invoices

findLinkedInvoices :: (BeamFlow.BeamFlow m r) => DInvoice.Invoice -> m [(DInvoiceSpec.InvoiceType, [DInvoice.Invoice])]
findLinkedInvoices invoice = case invoice.referenceId of
  Nothing -> pure []
  Just referenceId -> do
    linked <-
      filter (\linkedInvoice -> linkedInvoice.id /= invoice.id && linkedInvoice.issuedToId == invoice.issuedToId)
        <$> findByReferenceIdWithOptions referenceId Nothing (Just invoice.issuedToType) [DInvoice.Paid, DInvoice.Issued, DInvoice.Draft] Nothing Nothing
    pure [(invoiceType, filter ((== invoiceType) . (.invoiceType)) linked) | invoiceType <- nub (map (.invoiceType) linked)]

-- | Commission and CommissionRefund invoices in date range (Issued/Draft only). ASC by issuedAt.
-- Type filtering (FLEET_OWNER vs DRIVER) done in Haskell, not SQL — when
-- issuedToId is provided it already pins the recipient. Paginated via
-- (limit, offset) to bound per-query load under concurrent fleet chains.
findCommissionInvoicesInRange ::
  (BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text -> -- merchantOpCityId
  UTCTime -> -- from
  UTCTime -> -- to
  Kernel.Prelude.Maybe Kernel.Prelude.Text -> -- fleetOwnerId / driverId
  Kernel.Prelude.Maybe Kernel.Prelude.Int -> -- limit
  Kernel.Prelude.Maybe Kernel.Prelude.Int -> -- offset
  m [DInvoice.Invoice]
findCommissionInvoicesInRange merchantOpCityId from to mbFleetOwnerOrDriverId mbLimit mbOffset = do
  let conds =
        [Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId]
          <> [Se.Is Beam.invoiceType $ Se.In [DInvoiceSpec.Commission, DInvoiceSpec.CommissionRefund]]
          <> [Se.Is Beam.issuedAt $ Se.GreaterThanOrEq from]
          <> [Se.Is Beam.issuedAt $ Se.LessThanOrEq to]
          <> [Se.Is Beam.status $ Se.In [DInvoice.Issued, DInvoice.Draft]]
          <> [Se.Is Beam.issuedToId $ Se.Eq fid | Just fid <- [mbFleetOwnerOrDriverId]]
  findAllWithOptionsKV
    [Se.And conds]
    (Se.Asc Beam.issuedAt)
    mbLimit
    mbOffset

-- | Highest periodEnd of prior AggregatedCommission rows for this
-- (merchantOpCity, recipient). Drives the runtime idempotency check.
findLatestAggregatedCommissionPeriodEnd ::
  (BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text -> -- merchantOpCityId
  Kernel.Prelude.Text -> -- issuedToId
  m (Kernel.Prelude.Maybe UTCTime)
findLatestAggregatedCommissionPeriodEnd merchantOpCityId issuedToId = do
  invoices <-
    findAllWithOptionsKV
      [ Se.And
          [ Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId,
            Se.Is Beam.invoiceType $ Se.Eq DInvoiceSpec.AggregatedCommission,
            Se.Is Beam.issuedToId $ Se.Eq issuedToId,
            Se.Is Beam.status $ Se.In [DInvoice.Issued, DInvoice.Draft]
          ]
      ]
      (Se.Desc Beam.periodEnd)
      (Just 1)
      Nothing
  pure $ listToMaybe invoices >>= (.periodEnd)

-- | DB fallback for the AggregatedCommission Redis sequence ("CMB" counter).
-- Scoped to AggregatedCommission rows so the isolated series is recovered
-- correctly on Redis miss.
findLatestAggregatedCommissionByCreatedAt ::
  (BeamFlow.BeamFlow m r) =>
  UTCTime ->
  m (Kernel.Prelude.Maybe DInvoice.Invoice)
findLatestAggregatedCommissionByCreatedAt now = do
  let todayStart = UTCTime (utctDay now) 0
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.invoiceType $ Se.Eq DInvoiceSpec.AggregatedCommission,
          Se.Is Beam.createdAt $ Se.GreaterThanOrEq todayStart
        ]
    ]
    (Se.Desc Beam.createdAt)
    (Just 1)
    Nothing
    <&> listToMaybe

-- | The referenceIds (deduction types) of a city's invoices of one type in a date range, each once,
--   optionally for one party and recipient types. Read from the database: KV has no DISTINCT.
findDistinctReferenceIds ::
  (BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text ->
  DInvoiceSpec.InvoiceType ->
  Kernel.Prelude.Maybe UTCTime ->
  Kernel.Prelude.Maybe UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text -> -- issuedToId or supplierId
  [DInvoiceSpec.IssuedToType] -> -- empty list means no filter
  m [Kernel.Prelude.Text]
findDistinctReferenceIds merchantOpCityId invoiceType mbFrom mbTo mbPartyId issuedToTypeIn = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          B.nub_ $
            fmap Beam.referenceId $
              B.filter_' matches $
                B.all_ (invoices invoiceDB)
  case res of
    Left err -> throwError $ InternalError ("Invoice referenceIds failed: " <> show err)
    Right referenceIds -> pure (catMaybes referenceIds)
  where
    always = B.sqlBool_ (B.val_ True)
    matches i =
      B.sqlBool_ (Beam.merchantOperatingCityId i B.==. B.val_ merchantOpCityId)
        B.&&?. B.sqlBool_ (Beam.invoiceType i B.==. B.val_ invoiceType)
        B.&&?. maybe always (\from -> B.sqlBool_ (Beam.issuedAt i B.>=. B.val_ from)) mbFrom
        B.&&?. maybe always (\to -> B.sqlBool_ (Beam.issuedAt i B.<=. B.val_ to)) mbTo
        B.&&?. (if null issuedToTypeIn then always else B.sqlBool_ (Beam.issuedToType i `B.in_` map B.val_ issuedToTypeIn))
        B.&&?. maybe always (\partyId -> B.sqlBool_ (Beam.issuedToId i B.==. B.val_ partyId) B.||?. (Beam.supplierId i B.==?. B.val_ (Just partyId))) mbPartyId

-- A one-table database for 'findDistinctReferenceIds', which runs as a plain beam query.
newtype InvoiceDB f = InvoiceDB {invoices :: f (B.TableEntity Beam.InvoiceT)}
  deriving (Generic)

instance B.Database be InvoiceDB

invoiceDB :: (HasSchemaName Beam.InvoiceT) => B.DatabaseSettings be InvoiceDB
invoiceDB = B.defaultDbSettings `B.withDbModification` B.dbModification {invoices = Beam.invoiceTable}
