{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | Driver coins on the finance-kernel ledger: a per-driver Liability account (sub-ledger COINS) against a
--   per-merchant Expense budget. Earns are expiring lots; spends and expiries name a lot; penalties name none.
--   Lapses are booked lazily on read. Writers hold 'withCoinLock'.
module SharedLogic.Finance.CoinLedger
  ( coinsSubLedger,
    coinUnitCurrency,
    CoinFlow,
    CoinAttrs (..),
    CoinCredit (..),
    CoinDebit (..),
    CoinEvent (..),
    withCoinLock,
    postCoinEvent,
    findCoinAccount,
    ensureCoinAccount,
    postCoinCredit,
    postCoinDebit,
    spendCoins,
    unspendCoins,
    sweepLapsedCoins,
    getSpendableCoins,
    coinCashSubLedger,
    getCoinCashLeft,
    creditCoinCash,
    debitCoinCash,
    findCoinLotsByEvent,
    getCoinsByEvent,
    coinActivity,
    coinsOfDay,
    coinsOfPreviousDay,
    coinHistoryPage,
    liveLotsExpiringBetween,
    countCoinsExpiringBetween,
    entryToCoinHistory,
  )
where

import qualified "this" API.Types.ProviderPlatform.Management.DriverCoins as DCoins
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BSL
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime (UTCTime, utctDay), addDays)
import qualified Domain.Types.Coins.CoinHistory as DTCC
import qualified Domain.Types.Common as DTC
import qualified Domain.Types.DriverStats as DDS
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleCategory as DTV
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.DriverCoins.Types as DCT
import Lib.Finance
  ( Account (..),
    AccountInput (..),
    AccountType (Expense, Liability),
    CounterpartyType (DRIVER, SELLER),
    EntityReferenceType (ExpiringLot),
    EntryStatus (SETTLED),
    EntryType (LiabilityCreated, LiabilitySettled),
    LedgerEntry (..),
    LedgerEntryInput (..),
    SettlementStatus (UNSETTLED),
    createEntryWithBalanceUpdate,
    createReversal,
    findAccountByCounterpartyAndType,
    getOrCreateAccount,
    markEntriesAsClaimed,
    markEntriesAsUnclaimed,
  )
import Lib.Finance.Domain.Types.Extra.LedgerEntry (LedgerEntryMetadata (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as DLE
import Lib.Finance.Lot (LotView (..), allocateInExpiryOrder, lapsedLots, openLots, partitionByExpiry)
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra
import qualified SharedLogic.Merchant as SMerchant
import qualified Storage.Queries.Coins.CoinHistory as CHistory
import qualified Storage.Queries.DriverStats as QDS
import qualified Storage.Queries.Person as QP
import Tools.Error

-- | Sub-ledger of the driver's coin account and the merchant's coin budget.
coinsSubLedger :: Text
coinsSubLedger = "COINS"

-- | Amounts are coin counts; this only fills the currency field.
coinUnitCurrency :: Currency
coinUnitCurrency = INR

-- | Reference type of expiry entries.
coinExpiryReferenceType :: Text
coinExpiryReferenceType = "CoinExpiry"

-- | Reference type of the entry that gives back a debit that lapsed.
coinDebitLapseReferenceType :: Text
coinDebitLapseReferenceType = "CoinDebitLapse"

type CoinFlow m r = (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r)

-- | Per-driver coin write lock (not the finance owner lock, which wallet flows hold). Not re-entrant.
withCoinLock :: CoinFlow m r => Id DP.Person -> m a -> m a
withCoinLock driverId = Redis.withWaitAndLockRedis ("CoinLedger:" <> driverId.getId) 60 50000

-- | Local now; expiries are stored as local wall-clock time.
localNow :: MonadFlow m => Seconds -> m UTCTime
localNow timeDiffFromUtc = addUTCTime (secondsToNominalDiffTime timeDiffFromUtc) <$> getCurrentTime

-- | Coin details stored as JSON in metadata.reason.
data CoinAttrs = CoinAttrs
  { bulkUploadTitle :: Maybe DCoins.Translations,
    vehicleCategory :: Maybe DTV.VehicleCategory,
    serviceTierType :: Maybe DTC.ServiceTierType,
    displayName :: Maybe Text,
    -- | When the coins were really earned, for lots opened from before the ledger held coins.
    earnedAt :: Maybe UTCTime
  }
  deriving (Generic, ToJSON, FromJSON)

noCoinAttrs :: CoinAttrs
noCoinAttrs = CoinAttrs {bulkUploadTitle = Nothing, vehicleCategory = Nothing, serviceTierType = Nothing, displayName = Nothing, earnedAt = Nothing}

data CoinCredit = CoinCredit
  { driverId :: Id DP.Person,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    eventFunction :: DCT.DriverCoinsFunctionType,
    coins :: Int,
    expiresAt :: Maybe UTCTime,
    entityId :: Maybe Text,
    -- | Nothing = fresh id; a fixed id makes a repost a no-op.
    referenceId :: Maybe Text,
    attrs :: CoinAttrs
  }

data CoinDebit = CoinDebit
  { driverId :: Id DP.Person,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    eventFunction :: DCT.DriverCoinsFunctionType,
    coins :: Int,
    expiresAt :: Maybe UTCTime,
    entityId :: Maybe Text,
    referenceId :: Maybe Text,
    attrs :: CoinAttrs
  }

-- | A coin movement as an event gives it: positive coins are earned, negative are taken off.
data CoinEvent = CoinEvent
  { driverId :: Id DP.Person,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    eventFunction :: DCT.DriverCoinsFunctionType,
    coins :: Int,
    expiresAt :: Maybe UTCTime,
    entityId :: Maybe Text,
    attrs :: CoinAttrs
  }

-- | Posts the event under 'withCoinLock' (credit if > 0, debit if < 0).
postCoinEvent :: CoinFlow m r => CoinEvent -> m ()
postCoinEvent e =
  withCoinLock e.driverId $
    if
        | e.coins > 0 ->
          void $ postCoinCredit CoinCredit {driverId = e.driverId, merchantId = e.merchantId, merchantOperatingCityId = e.merchantOperatingCityId, eventFunction = e.eventFunction, coins = e.coins, expiresAt = e.expiresAt, entityId = e.entityId, referenceId = Nothing, attrs = e.attrs}
        | e.coins < 0 ->
          void $ postCoinDebit CoinDebit {driverId = e.driverId, merchantId = e.merchantId, merchantOperatingCityId = e.merchantOperatingCityId, eventFunction = e.eventFunction, coins = negate e.coins, expiresAt = e.expiresAt, entityId = e.entityId, referenceId = Nothing, attrs = e.attrs}
        | otherwise -> pure ()

findCoinAccount :: BeamFlow m r => Id DP.Person -> m (Maybe Account)
findCoinAccount driverId =
  findAccountByCounterpartyAndType (Just DRIVER) (Just driverId.getId) Liability (Just coinsSubLedger)

getCoinBudgetAccount :: (BeamFlow m r, MonadFlow m) => Text -> Text -> m Account
getCoinBudgetAccount mId cityId =
  getOrCreateAccount
    AccountInput
      { accountType = Expense,
        counterpartyType = Just SELLER,
        counterpartyId = Just mId,
        subLedger = Just coinsSubLedger,
        currency = coinUnitCurrency,
        merchantId = mId,
        merchantOperatingCityId = cityId
      }
    >>= fromEitherM (\e -> InternalError ("Coin ledger: coin budget account: " <> show e))

createDriverCoinAccount :: (BeamFlow m r, MonadFlow m) => Id DP.Person -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> m Account
createDriverCoinAccount driverId mId cityId =
  getOrCreateAccount
    AccountInput
      { accountType = Liability,
        counterpartyType = Just DRIVER,
        counterpartyId = Just driverId.getId,
        subLedger = Just coinsSubLedger,
        currency = coinUnitCurrency,
        merchantId = mId.getId,
        merchantOperatingCityId = cityId.getId
      }
    >>= fromEitherM (\e -> InternalError ("Coin ledger: driver coin account: " <> show e))

-- | Driver's coin account, opened on first use from legacy coin_history (idempotent on row id; a Redis
--   marker resumes an interrupted opening).
ensureCoinAccount ::
  (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r) =>
  Id DP.Person ->
  m Account
ensureCoinAccount driverId = do
  let markerKey = "CoinAccountOpening:" <> driverId.getId
  findCoinAccount driverId >>= \case
    Just acc -> do
      unfinished <- openingUnfinished markerKey
      if unfinished then openAccount markerKey else pure acc
    Nothing -> openAccount markerKey
  where
    openAccount markerKey = do
      driver <- QP.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      Redis.withWaitAndLockRedis ("CoinAccountOpen:" <> driverId.getId) 60 10000 $ do
        mbAcc <- findCoinAccount driverId
        unfinished <- openingUnfinished markerKey
        case mbAcc of
          Just acc | not unfinished -> pure acc
          _ -> do
            Redis.setExp markerKey True openingMarkerTtl
            acc <- createDriverCoinAccount driverId driver.merchantId driver.merchantOperatingCityId
            openFromLegacyHistory acc driverId driver.merchantId driver.merchantOperatingCityId
            Redis.del markerKey
            findCoinAccount driverId >>= fromMaybeM (InternalError "Coin ledger: coin account missing after opening")

openingUnfinished :: forall m r. Redis.HedisFlow m r => Text -> m Bool
openingUnfinished markerKey = isJust <$> (Redis.get markerKey :: m (Maybe Bool))

openingMarkerTtl :: Int
openingMarkerTtl = 30 * 24 * 60 * 60

-- | Opens unexpired legacy rows: positive as lots (remaining), negative as debits.
openFromLegacyHistory ::
  (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r) =>
  Account ->
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m ()
openFromLegacyHistory driverAcc driverId mId cityId = do
  -- UTC on purpose; the first sweep drops rows already lapsed in local time.
  rows <- CHistory.getTotalCoins driverId 0
  forM_ (sortOn (.createdAt) rows) $ \row -> do
    let attrs =
          CoinAttrs
            { bulkUploadTitle = row.bulkUploadTitle,
              vehicleCategory = row.vehicleCategory,
              serviceTierType = row.serviceTierType,
              displayName = row.displayName,
              earnedAt = Just row.createdAt
            }
        remaining = row.coins - row.coinsUsed
    if
        | row.coins > 0 && remaining > 0 ->
          void $ postCoinCreditTo driverAcc CoinCredit {driverId, merchantId = mId, merchantOperatingCityId = cityId, eventFunction = row.eventFunction, coins = remaining, expiresAt = row.expirationAt, entityId = row.entityId, referenceId = Just row.id.getId, attrs}
        | row.coins < 0 ->
          void $ postCoinDebitFrom driverAcc CoinDebit {driverId, merchantId = mId, merchantOperatingCityId = cityId, eventFunction = row.eventFunction, coins = negate row.coins, expiresAt = row.expirationAt, entityId = row.entityId, referenceId = Just row.id.getId, attrs}
        | otherwise -> pure ()

encodeAttrs :: CoinAttrs -> Text
encodeAttrs = TE.decodeUtf8 . BSL.toStrict . A.encode

decodeAttrs :: LedgerEntry -> CoinAttrs
decodeAttrs entry =
  fromMaybe noCoinAttrs $ do
    metadata <- entry.metadataV2
    reason <- metadata.reason
    A.decodeStrict (TE.encodeUtf8 reason)

mkMetadata :: CoinAttrs -> LedgerEntryMetadata
mkMetadata attrs =
  LedgerEntryMetadata
    { d2cReferralEarnings = Nothing,
      d2dReferralEarnings = Nothing,
      dailyStatsId = Nothing,
      driverPayable = Nothing,
      payoutOrderId = Nothing,
      reason = Just (encodeAttrs attrs),
      subscriptionAllocations = Nothing
    }

post :: (BeamFlow m r, MonadFlow m, HasActorInfo m r) => LedgerEntryInput -> m LedgerEntry
post input = createEntryWithBalanceUpdate input >>= fromEitherM (\e -> InternalError ("Coin ledger: posting: " <> show e))

postCoinCredit ::
  (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r) =>
  CoinCredit ->
  m LedgerEntry
postCoinCredit c = do
  driverAcc <- ensureCoinAccount c.driverId
  postCoinCreditTo driverAcc c

postCoinCreditTo :: (BeamFlow m r, MonadFlow m, HasActorInfo m r) => Account -> CoinCredit -> m LedgerEntry
postCoinCreditTo driverAcc c = do
  budgetAcc <- getCoinBudgetAccount c.merchantId.getId c.merchantOperatingCityId.getId
  freshId <- generateGUIDText
  post
    LedgerEntryInput
      { fromAccountId = budgetAcc.id,
        toAccountId = driverAcc.id,
        concernedIndividualId = Just c.driverId.getId,
        amount = fromIntegral c.coins,
        currency = coinUnitCurrency,
        entryType = LiabilityCreated,
        status = SETTLED,
        referenceType = show c.eventFunction,
        referenceId = fromMaybe freshId c.referenceId,
        entityReferenceId = c.entityId,
        entityReferenceType = Nothing,
        metadata = Just (mkMetadata c.attrs),
        merchantId = c.merchantId.getId,
        merchantOperatingCityId = c.merchantOperatingCityId.getId,
        settlementStatus = Just UNSETTLED,
        isOnline = Nothing,
        expiresAt = c.expiresAt
      }

-- | Debit that names no lot (penalty); restored when its expiresAt lapses.
postCoinDebit ::
  (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r) =>
  CoinDebit ->
  m LedgerEntry
postCoinDebit d = do
  driverAcc <- ensureCoinAccount d.driverId
  postCoinDebitFrom driverAcc d

postCoinDebitFrom :: (BeamFlow m r, MonadFlow m, HasActorInfo m r) => Account -> CoinDebit -> m LedgerEntry
postCoinDebitFrom driverAcc d = do
  budgetAcc <- getCoinBudgetAccount d.merchantId.getId d.merchantOperatingCityId.getId
  freshId <- generateGUIDText
  post
    LedgerEntryInput
      { fromAccountId = driverAcc.id,
        toAccountId = budgetAcc.id,
        concernedIndividualId = Just d.driverId.getId,
        amount = fromIntegral d.coins,
        currency = coinUnitCurrency,
        entryType = LiabilitySettled,
        status = SETTLED,
        referenceType = show d.eventFunction,
        referenceId = fromMaybe freshId d.referenceId,
        entityReferenceId = d.entityId,
        entityReferenceType = Nothing,
        metadata = Just (mkMetadata d.attrs),
        merchantId = d.merchantId.getId,
        merchantOperatingCityId = d.merchantOperatingCityId.getId,
        settlementStatus = Just UNSETTLED,
        isOnline = Nothing,
        expiresAt = d.expiresAt
      }

-- | Spends from live lots, earliest expiry first; Nothing if they can't cover it, else the posted entries.
--   Reverses posted entries on failure. Caller holds 'withCoinLock'.
spendCoins ::
  (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r) =>
  Id DP.Person ->
  Seconds ->
  Int ->
  Text ->
  Text ->
  m (Maybe [LedgerEntry])
spendCoins driverId timeDiffFromUtc coins referenceType referenceId = do
  now <- localNow timeDiffFromUtc
  sweepLapsedCoins driverId now
  driverAcc <- ensureCoinAccount driverId
  budgetAcc <- getCoinBudgetAccount driverAcc.merchantId driverAcc.merchantOperatingCityId
  views <- openLots driverAcc.id
  let (live, _) = partitionByExpiry now views
      (takes, shortfall) = allocateInExpiryOrder (fromIntegral coins) live
  if shortfall > 0
    then pure Nothing
    else do
      let spendLeg (view, taken) =
            post
              LedgerEntryInput
                { fromAccountId = driverAcc.id,
                  toAccountId = budgetAcc.id,
                  concernedIndividualId = Just driverId.getId,
                  amount = taken,
                  currency = coinUnitCurrency,
                  entryType = LiabilitySettled,
                  status = SETTLED,
                  referenceType = referenceType,
                  referenceId = referenceId,
                  entityReferenceId = Just view.lot.id.getId,
                  entityReferenceType = Just ExpiringLot,
                  metadata = Nothing,
                  merchantId = driverAcc.merchantId,
                  merchantOperatingCityId = driverAcc.merchantOperatingCityId,
                  settlementStatus = Just UNSETTLED,
                  isOnline = Nothing,
                  expiresAt = Nothing
                }
          postLegs posted [] = pure (Right posted)
          postLegs posted (leg : rest) =
            withTryCatch "spendCoins:post" (spendLeg leg) >>= \case
              Right entry -> postLegs (entry : posted) rest
              Left err -> pure (Left (posted, err))
      postLegs [] takes >>= \case
        Left (posted, err) -> do
          unspendCoins posted
          throwM err
        Right posted -> do
          markEntriesAsClaimed [view.lot.id | (view, taken) <- takes, taken >= view.remaining]
          pure (Just posted)

-- | Undoes a spend: reverses its entries and reopens the lots it used up, so they keep their own expiry.
--   Caller holds 'withCoinLock'.
unspendCoins :: (BeamFlow m r, MonadFlow m, HasActorInfo m r) => [LedgerEntry] -> m ()
unspendCoins legs = do
  forM_ legs $ \leg ->
    createReversal leg.id "Coin spend rolled back"
      >>= either (\e -> logError ("Coin ledger: could not roll back spend entry " <> leg.id.getId <> ": " <> show e)) (const (pure ()))
  markEntriesAsUnclaimed (mapMaybe (fmap Id . (.entityReferenceId)) legs)

-- | Books lapsed lots and restores lapsed debits (idempotent), then retires them.
sweepLapsedCoins ::
  (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r) =>
  Id DP.Person ->
  UTCTime ->
  m ()
sweepLapsedCoins driverId now = do
  driverAcc <- ensureCoinAccount driverId
  budgetAcc <- getCoinBudgetAccount driverAcc.merchantId driverAcc.merchantOperatingCityId
  lapsed <- lapsedLots driverAcc.id now
  forM_ lapsed $ \view ->
    post
      LedgerEntryInput
        { fromAccountId = driverAcc.id,
          toAccountId = budgetAcc.id,
          concernedIndividualId = Just driverId.getId,
          amount = view.remaining,
          currency = coinUnitCurrency,
          entryType = LiabilitySettled,
          status = SETTLED,
          referenceType = coinExpiryReferenceType,
          referenceId = view.lot.id.getId,
          entityReferenceId = Just view.lot.id.getId,
          entityReferenceType = Just ExpiringLot,
          metadata = Nothing,
          merchantId = driverAcc.merchantId,
          merchantOperatingCityId = driverAcc.merchantOperatingCityId,
          settlementStatus = Just UNSETTLED,
          isOnline = Nothing,
          expiresAt = Nothing
        }
  lapsedDebits <- QLedgerExtra.findLapsedUnlinkedDebitsByFromAccount driverAcc.id now
  forM_ lapsedDebits $ \debit ->
    post
      LedgerEntryInput
        { fromAccountId = budgetAcc.id,
          toAccountId = driverAcc.id,
          concernedIndividualId = Just driverId.getId,
          amount = debit.amount,
          currency = coinUnitCurrency,
          entryType = DLE.Adjustment,
          status = SETTLED,
          referenceType = coinDebitLapseReferenceType,
          referenceId = debit.id.getId,
          entityReferenceId = Nothing,
          entityReferenceType = Nothing,
          metadata = Nothing,
          merchantId = driverAcc.merchantId,
          merchantOperatingCityId = driverAcc.merchantOperatingCityId,
          settlementStatus = Just UNSETTLED,
          isOnline = Nothing,
          expiresAt = Nothing
        }
  markEntriesAsClaimed (map (.lot.id) lapsed <> map (.id) lapsedDebits)

-- | Balance less unbooked lapsed lots plus unbooked lapsed debits; sweeps them if any.
getSpendableCoins ::
  (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r) =>
  Id DP.Person ->
  Seconds ->
  m Int
getSpendableCoins driverId timeDiffFromUtc = do
  now <- localNow timeDiffFromUtc
  driverAcc <- ensureCoinAccount driverId
  lapsed <- lapsedLots driverAcc.id now
  lapsedDebits <- QLedgerExtra.findLapsedUnlinkedDebitsByFromAccount driverAcc.id now
  unless (null lapsed && null lapsedDebits) $ withCoinLock driverId (sweepLapsedCoins driverId now)
  pure . round . getHighPrecMoney $ driverAcc.balance - sum (map (.remaining) lapsed) + sum (map (.amount) lapsedDebits)

-- | Lots earned under one event function and entity.
findCoinLotsByEvent ::
  (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r) =>
  Id DP.Person ->
  DCT.DriverCoinsFunctionType ->
  Maybe Text ->
  m [DTCC.CoinHistory]
findCoinLotsByEvent driverId eventFunction entityId =
  findCoinAccount driverId >>= \case
    Nothing -> pure []
    Just driverAcc -> do
      entries <- QLedgerExtra.findLotsByToAccountReferenceAndEntity driverAcc.id (show eventFunction) entityId
      pure $ mapMaybe (entryToCoinHistory Map.empty) entries

-- | Legacy coin_history first, then the ledger.
getCoinsByEvent ::
  CoinFlow m r =>
  Id DP.Person ->
  DCT.DriverCoinsFunctionType ->
  Maybe Text ->
  m (Maybe DTCC.CoinHistory)
getCoinsByEvent driverId eventFunction entityId =
  CHistory.getCoinsByEventFunction driverId eventFunction entityId >>= \case
    Just row -> pure (Just row)
    Nothing -> listToMaybe <$> findCoinLotsByEvent driverId eventFunction entityId

-- | Earns and penalties as coin history rows, newest first, with coins used filled in.
coinActivity ::
  (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r) =>
  Id DP.Person ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  m [DTCC.CoinHistory]
coinActivity driverId mbFrom mbTo mbLimit mbOffset = do
  driverAcc <- ensureCoinAccount driverId
  entries <- QLedgerExtra.findAccountActivity driverAcc.id mbFrom mbTo mbLimit mbOffset
  consumptions <- QLedgerExtra.findLotConsumptions [e.id.getId | e <- entries, e.toAccountId == driverAcc.id]
  let spentFromLot =
        Map.fromListWith
          (+)
          [(lotId, c.amount) | c <- consumptions, c.referenceType /= coinExpiryReferenceType, Just lotId <- [c.entityReferenceId]]
  pure $ mapMaybe (entryToCoinHistory spentFromLot) (filter (not . isOpenedFromLegacy) entries)

-- | Opened from a legacy row; the legacy row is what history shows.
isOpenedFromLegacy :: LedgerEntry -> Bool
isOpenedFromLegacy = isJust . (.earnedAt) . decodeAttrs

-- | Legacy and ledger history in [from, to), newest first.
coinHistoryBetween :: CoinFlow m r => Id DP.Person -> UTCTime -> UTCTime -> m [DTCC.CoinHistory]
coinHistoryBetween driverId from to = do
  legacy <- CHistory.getCoinHistoryBetween driverId from to
  ledger <- coinActivity driverId (Just from) (Just to) Nothing Nothing
  pure $ sortOn (Down . (.createdAt)) (legacy <> ledger)

-- | What the driver earned or lost on the local day of @istTime@.
coinsOfDay :: CoinFlow m r => Id DP.Person -> UTCTime -> NominalDiffTime -> m [DTCC.CoinHistory]
coinsOfDay driverId istTime timeDiffFromUtc =
  coinHistoryBetween driverId (addUTCTime (- timeDiffFromUtc) todayStart) (addUTCTime (- timeDiffFromUtc) (addUTCTime 86400 todayStart))
  where
    todayStart = UTCTime (utctDay istTime) 0

-- | What the driver earned or lost on the local day before that of @istTime@.
coinsOfPreviousDay :: CoinFlow m r => Id DP.Person -> UTCTime -> NominalDiffTime -> m [DTCC.CoinHistory]
coinsOfPreviousDay driverId istTime timeDiffFromUtc =
  coinHistoryBetween driverId (addUTCTime (- timeDiffFromUtc) yesterdayStart) (addUTCTime (- timeDiffFromUtc) todayStart)
  where
    todayStart = UTCTime (utctDay istTime) 0
    yesterdayStart = UTCTime (addDays (-1) (utctDay istTime)) 0

-- | A page of legacy and ledger history, newest first.
coinHistoryPage :: CoinFlow m r => Id DP.Person -> Maybe Integer -> Maybe Integer -> m [DTCC.CoinHistory]
coinHistoryPage driverId mbLimit mbOffset = do
  let limitVal = maybe 10 fromInteger mbLimit
      offsetVal = maybe 0 fromInteger mbOffset
  legacy <- CHistory.totalCoinEarnHistory driverId (Just (toInteger (limitVal + offsetVal))) (Just 0)
  ledger <- coinActivity driverId Nothing Nothing (Just (limitVal + offsetVal)) (Just 0)
  pure . take limitVal . drop offsetVal $ sortOn (Down . (.createdAt)) (legacy <> ledger)

-- | Live lots lapsing inside [from, to].
liveLotsExpiringBetween ::
  (BeamFlow m r, MonadFlow m, HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r) =>
  Id DP.Person ->
  UTCTime ->
  UTCTime ->
  m [LotView]
liveLotsExpiringBetween driverId from to = do
  driverAcc <- ensureCoinAccount driverId
  views <- openLots driverAcc.id
  let (live, _) = partitionByExpiry from views
  pure [v | v <- live, Just expiry <- [v.lot.expiresAt], expiry <= to]

countCoinsExpiringBetween :: CoinFlow m r => Id DP.Person -> UTCTime -> UTCTime -> m Int
countCoinsExpiringBetween driverId from to = do
  lots <- liveLotsExpiringBetween driverId from to
  pure . round . getHighPrecMoney . sum $ map (.remaining) lots

-- | Lot or penalty as a legacy CoinHistory row; Nothing for non-event reference types.
entryToCoinHistory :: Map.Map Text HighPrecMoney -> LedgerEntry -> Maybe DTCC.CoinHistory
entryToCoinHistory spentFromLot entry = do
  eventFunction <- readMaybe (T.unpack entry.referenceType)
  let attrs = decodeAttrs entry
      isLot = entry.entryType == LiabilityCreated
      amountCoins = round (getHighPrecMoney entry.amount) :: Int
      usedCoins = round (getHighPrecMoney (Map.findWithDefault 0 entry.id.getId spentFromLot)) :: Int
  pure
    DTCC.CoinHistory
      { id = Id entry.id.getId,
        driverId = fromMaybe "" entry.concernedIndividualId,
        merchantId = entry.merchantId,
        merchantOptCityId = entry.merchantOperatingCityId,
        eventFunction = eventFunction,
        displayName = attrs.displayName,
        coins = if isLot then amountCoins else negate amountCoins,
        createdAt = fromMaybe entry.timestamp attrs.earnedAt,
        updatedAt = entry.updatedAt,
        expirationAt = entry.expiresAt,
        coinsUsed = if isLot then usedCoins else 0,
        status = if isLot && usedCoins < amountCoins then DCT.Remaining else DCT.Used,
        bulkUploadTitle = attrs.bulkUploadTitle,
        entityId = entry.entityReferenceId,
        vehicleCategory = attrs.vehicleCategory,
        serviceTierType = attrs.serviceTierType
      }

-- Coin cash: money from redeemed coins, spendable only on plan fees (sub-ledger COIN_CASH).

coinCashSubLedger :: Text
coinCashSubLedger = "COIN_CASH"

findCoinCashAccount :: BeamFlow m r => Id DP.Person -> m (Maybe Account)
findCoinCashAccount driverId =
  findAccountByCounterpartyAndType (Just DRIVER) (Just driverId.getId) Liability (Just coinCashSubLedger)

-- | Opened once from driver_stats.coinCovertedToCashLeft (same marker scheme as 'ensureCoinAccount').
ensureCoinCashAccount :: CoinFlow m r => Id DP.Person -> m Account
ensureCoinCashAccount driverId = do
  let markerKey = "CoinCashOpening:" <> driverId.getId
  findCoinCashAccount driverId >>= \case
    Just acc -> do
      unfinished <- openingUnfinished markerKey
      if unfinished then openAccount markerKey else pure acc
    Nothing -> openAccount markerKey
  where
    openAccount markerKey = do
      driver <- QP.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      Redis.withWaitAndLockRedis ("CoinCashOpen:" <> driverId.getId) 60 10000 $ do
        mbAcc <- findCoinCashAccount driverId
        unfinished <- openingUnfinished markerKey
        case mbAcc of
          Just acc | not unfinished -> pure acc
          _ -> do
            Redis.setExp markerKey True openingMarkerTtl
            currency <- SMerchant.getCurrencyByMerchantOpCity driver.merchantOperatingCityId
            acc <-
              getOrCreateAccount
                AccountInput
                  { accountType = Liability,
                    counterpartyType = Just DRIVER,
                    counterpartyId = Just driverId.getId,
                    subLedger = Just coinCashSubLedger,
                    currency = currency,
                    merchantId = driver.merchantId.getId,
                    merchantOperatingCityId = driver.merchantOperatingCityId.getId
                  }
                >>= fromEitherM (\e -> InternalError ("Coin ledger: coin cash account: " <> show e))
            mbStats <- QDS.findById (cast driverId)
            let legacyLeft = maybe 0 DDS.coinCovertedToCashLeft mbStats
            when (legacyLeft > 0) $ postCoinCash acc driverId LiabilityCreated legacyLeft "CoinCashOpening" driverId.getId Nothing
            Redis.del markerKey
            findCoinCashAccount driverId >>= fromMaybeM (InternalError "Coin ledger: coin cash account missing after opening")

getCoinCashBudgetAccount :: (BeamFlow m r, MonadFlow m) => Account -> m Account
getCoinCashBudgetAccount acc =
  getOrCreateAccount
    AccountInput
      { accountType = Expense,
        counterpartyType = Just SELLER,
        counterpartyId = Just acc.merchantId,
        subLedger = Just coinCashSubLedger,
        currency = acc.currency,
        merchantId = acc.merchantId,
        merchantOperatingCityId = acc.merchantOperatingCityId
      }
    >>= fromEitherM (\e -> InternalError ("Coin ledger: coin cash budget account: " <> show e))

-- | LiabilityCreated credits the driver, LiabilitySettled debits.
postCoinCash :: (BeamFlow m r, MonadFlow m, HasActorInfo m r) => Account -> Id DP.Person -> EntryType -> HighPrecMoney -> Text -> Text -> Maybe Text -> m ()
postCoinCash acc driverId entryType amount refType refId entityRefId = do
  budget <- getCoinCashBudgetAccount acc
  let (fromAcc, toAcc) = if entryType == LiabilityCreated then (budget.id, acc.id) else (acc.id, budget.id)
  void $
    post
      LedgerEntryInput
        { fromAccountId = fromAcc,
          toAccountId = toAcc,
          concernedIndividualId = Just driverId.getId,
          amount = amount,
          currency = acc.currency,
          entryType = entryType,
          status = SETTLED,
          referenceType = refType,
          referenceId = refId,
          entityReferenceId = entityRefId,
          entityReferenceType = Nothing,
          metadata = Nothing,
          merchantId = acc.merchantId,
          merchantOperatingCityId = acc.merchantOperatingCityId,
          settlementStatus = Nothing,
          isOnline = Nothing,
          expiresAt = Nothing
        }

getCoinCashLeft :: CoinFlow m r => Id DP.Person -> m HighPrecMoney
getCoinCashLeft driverId = (.balance) <$> ensureCoinCashAccount driverId

-- | Idempotent on the reference id.
creditCoinCash :: CoinFlow m r => Id DP.Person -> HighPrecMoney -> Text -> Text -> m ()
creditCoinCash driverId amount refType refId = withCoinLock driverId $ do
  acc <- ensureCoinCashAccount driverId
  postCoinCash acc driverId LiabilityCreated amount refType refId Nothing

-- | Each use is its own entry; @entityRefId@ names what it paid for.
debitCoinCash :: CoinFlow m r => Id DP.Person -> HighPrecMoney -> Text -> Maybe Text -> m ()
debitCoinCash driverId amount refType entityRefId = withCoinLock driverId $ do
  acc <- ensureCoinCashAccount driverId
  freshId <- generateGUIDText
  postCoinCash acc driverId LiabilitySettled amount refType freshId entityRefId
