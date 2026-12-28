module SharedLogic.Finance.AccountConfigRules
  ( financeAccountConfigErrors,
    duplicateClassErrors,
    driverWalletClass,
  )
where

import qualified Data.Text as T
import Kernel.Prelude
import Kernel.Types.Id
import Lib.Finance.AccountConfig (AccountClass (..), ResolvedAccountConfig, defaultAccountConfig, resolveRow, toResolved)
import Lib.Finance.Domain.Types.Account (AccountType (..), CounterpartyType (..))
import qualified Lib.Finance.Domain.Types.FinanceAccountConfig as DFAC

-- | What is wrong with an account-class row, checked when ops create one and when they verify a change to it.
-- A payout that is instant must be allowed at all; limits must be positive; a class that pays the subscription
-- from its balance must allow a negative balance, since the nightly debit is taken even into negative.
financeAccountConfigErrors :: DFAC.FinanceAccountConfig -> [Text]
financeAccountConfigErrors config =
  ["merchantOperatingCityId can't be empty (use '*' for a merchant-wide row)" | T.null (T.strip config.merchantOperatingCityId)]
    <> ["minTransferOutAmount can't be negative" | config.minTransferOutAmount < 0]
    <> ["minRetainedBalance can't be negative" | config.minRetainedBalance < 0]
    <> ["instantTransferOutEnabled needs transferOutEnabled" | config.instantTransferOutEnabled && not config.transferOutEnabled]
    <> ["maxTransferOutPerDay must be more than 0" | maybe False (<= 0) config.maxTransferOutPerDay]
    <> ["pointsConversionRate must be more than 0" | maybe False (<= 0) config.pointsConversionRate]
    <> ["statusCheckIntervalSec must be more than 0" | maybe False (<= 0) config.statusCheckIntervalSec]
    <> ["statusCheckMaxAttempts must be more than 0" | maybe False (<= 0) config.statusCheckMaxAttempts]
    <> ["subscriptionFromBalance needs allowNegativeBalance: the nightly debit is taken even into negative" | config.subscriptionFromBalance == Just True && not config.allowNegativeBalance]

-- | A row's class is its city, account type, counterparty type and sub-ledger: two rows can't share one, or
-- which of them applies would depend on which was updated last.
duplicateClassErrors :: [DFAC.FinanceAccountConfig] -> [Text]
duplicateClassErrors rows =
  [ "more than one row for " <> classOf row
    | (i, row) <- zip [0 :: Int ..] rows,
      any (\(j, other) -> j > i && sameClass row other) (zip [0 ..] rows)
  ]
  where
    sameClass a b =
      a.merchantOperatingCityId == b.merchantOperatingCityId
        && a.accountType == b.accountType
        && a.counterpartyType == b.counterpartyType
        && a.subLedger == b.subLedger
    classOf row =
      row.merchantOperatingCityId <> " / " <> show row.accountType <> " / " <> maybe "any counterparty" show row.counterpartyType <> maybe "" (" / " <>) row.subLedger <> " (" <> row.id.getId <> ")"

-- | The driver wallet class of a city as these rows resolve it: the same row the runtime picks (a city row
-- beats a merchant-wide '*' one, a set counterparty beats none, then the newest).
driverWalletClass :: Text -> Text -> [DFAC.FinanceAccountConfig] -> ResolvedAccountConfig
driverWalletClass merchantId merchantOperatingCityId rows =
  maybe defaultAccountConfig toResolved $
    resolveRow AccountClass {merchantId, merchantOperatingCityId, accountType = Liability, counterpartyType = Just DRIVER, subLedger = Nothing} rows
