-- | A platform-funded credit to a driver's or fleet owner's wallet, posted once per reference. Each kind of credit
--   checks its reference and builds a 'WalletCredit'; posting it is the same for every kind.
module SharedLogic.Finance.WalletCredit
  ( WalletCredit (..),
    WalletCreditResult (..),
    creditWalletOnce,
    creditPayoutFeePolicy,
  )
where

import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error (GenericError (..))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Finance (AccountRole (..), transferWithEntryType)
import qualified Lib.Finance.Balance as FinanceBalance
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Account as FAccount
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.FinanceM as FinanceCtx (FinanceCtx (..))
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.Account as QFAccount
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerEntryExtra
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import SharedLogic.Finance.PostActions (PostActionsEnv, runFinance)
import SharedLogic.Finance.Wallet (walletReferenceOfferAmount)
import SharedLogic.Finance.WalletAccount (buildDriverChargeCtx)
import SharedLogic.Finance.WalletPayout (PayoutFeePolicy (..))

-- | What a credit posts: the ledger reference it is for, the wallet it goes to and the amount.
data WalletCredit = WalletCredit
  { -- | The ledger entry's reference type. A type that is paid out at once is listed in 'alwaysRedeemableWalletRefs'.
    referenceType :: Text,
    referenceId :: Text,
    walletOwnerId :: Id DP.Person,
    walletOwnerType :: FAccount.CounterpartyType,
    -- | The driver the credit is for, who is not the wallet owner when a fleet owner holds the wallet.
    driverId :: Id DP.Person,
    merchantId :: Text,
    merchantOperatingCityId :: Text,
    currency :: Currency,
    amount :: HighPrecMoney,
    reason :: Maybe Text
  }

data WalletCreditResult = WalletCreditResult
  { ledgerEntryId :: Id LE.LedgerEntry,
    walletOwnerId :: Text,
    amount :: HighPrecMoney,
    -- | The reference was credited before: this is that credit, whatever amount was asked for.
    alreadyCredited :: Bool
  }

-- | The payout fee policy of a credit paid out on its own, by its reference type; Nothing for a type that is not
--   paid out on its own.
creditPayoutFeePolicy :: Text -> Maybe PayoutFeePolicy
creditPayoutFeePolicy referenceType
  | referenceType == walletReferenceOfferAmount = Just WaivePayoutFee
  | otherwise = Nothing

-- | Post the credit from the platform to the wallet, under the owner's lock, unless its reference was credited
--   already. Refused where the city posts no ledger entries.
creditWalletOnce ::
  ( BeamFlow m r,
    Finance.HasActorInfo m r,
    EsqDBFlow m r,
    CacheFlow m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    PostActionsEnv r,
    IJBeamFlow.BeamFlow m r,
    CoreMetrics m
  ) =>
  DTC.TransporterConfig ->
  WalletCredit ->
  m WalletCreditResult
creditWalletOnce transporterConfig credit =
  FinanceBalance.withOwnerLock credit.walletOwnerId.getId $ do
    existingCredits <- filter ((/= LE.VOIDED) . (.status)) <$> QLedgerEntryExtra.findByReferenceIn [credit.referenceType] credit.referenceId
    case existingCredits of
      existingCredit : _ -> do
        creditedAccount <- QFAccount.findById existingCredit.toAccountId
        pure
          WalletCreditResult
            { ledgerEntryId = existingCredit.id,
              walletOwnerId = fromMaybe credit.walletOwnerId.getId (creditedAccount >>= (.counterpartyId)),
              amount = existingCredit.amount,
              alreadyCredited = True
            }
      [] -> do
        let emitLedgerEntries = maybe True (.emitLedgerEntries) transporterConfig.invoiceConfig
        unless emitLedgerEntries $
          throwError (InvalidRequest "Ledger entries are turned off for this city, so nothing can be credited to the wallet")
        let ctx =
              (buildDriverChargeCtx credit.walletOwnerType credit.walletOwnerId.getId credit.merchantId credit.merchantOperatingCityId credit.currency credit.referenceId (fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck))
                { FinanceCtx.concernedIndividualId = Just credit.driverId.getId,
                  FinanceCtx.emitLedgerEntries = emitLedgerEntries
                }
            metadata =
              credit.reason <&> \reason ->
                LE.LedgerEntryMetadata
                  { d2cReferralEarnings = Nothing,
                    d2dReferralEarnings = Nothing,
                    dailyStatsId = Nothing,
                    driverPayable = Nothing,
                    payoutOrderId = Nothing,
                    reason = Just reason,
                    subscriptionAllocations = Nothing
                  }
        (mbEntryId, _) <-
          runFinance ctx (transferWithEntryType LE.Expense (Just LE.UNSETTLED) PlatformAsset OwnerLiability credit.amount credit.referenceType metadata)
            >>= fromEitherM (\err -> InternalError ("Failed to credit " <> credit.referenceType <> " " <> credit.referenceId <> " to the wallet: " <> show err))
        ledgerEntryId <- mbEntryId & fromMaybeM (InternalError $ "No wallet credit was posted for " <> credit.referenceType <> " " <> credit.referenceId)
        pure
          WalletCreditResult
            { ledgerEntryId,
              walletOwnerId = credit.walletOwnerId.getId,
              amount = credit.amount,
              alreadyCredited = False
            }
