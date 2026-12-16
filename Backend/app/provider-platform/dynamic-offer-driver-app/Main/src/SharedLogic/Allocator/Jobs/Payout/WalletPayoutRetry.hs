module SharedLogic.Allocator.Jobs.Payout.WalletPayoutRetry (runWalletPayoutRetry) where

import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Payout.Retry as PayoutRetry
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import Lib.Scheduler
import SharedLogic.Allocator
import SharedLogic.Allocator.Jobs.Payout.ScheduledBatchPayout (findKernelSweepRuleAnyState)
import SharedLogic.Finance.WalletPayout (WalletPayoutFlow, walletPayoutRetryHandle)

runWalletPayoutRetry ::
  (WalletPayoutFlow m r, PaymentBeamFlow.BeamFlow m r) =>
  Job 'WalletPayoutRetry ->
  m ExecutionResult
runWalletPayoutRetry Job {id, jobInfo} =
  withLogTag ("JobId-" <> id.getId) $ do
    let jobData = jobInfo.jobData
    mbRule <- findKernelSweepRuleAnyState jobData.merchantId jobData.merchantOperatingCityId
    PayoutRetry.runPayoutRetryJob walletPayoutRetryHandle DPayment.DRIVER_WALLET_TRANSACTION jobData.merchantOperatingCityId.getId mbRule
