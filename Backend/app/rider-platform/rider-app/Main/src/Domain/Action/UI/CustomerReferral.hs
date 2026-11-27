module Domain.Action.UI.CustomerReferral where

import API.Types.UI.CustomerReferral
import qualified Data.List as DL
import qualified Domain.Action.Beckn.Common as Common
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as MerchantOpCity
import qualified Domain.Types.PayoutConfig as Fields
import qualified Domain.Types.Person as Person
import qualified Domain.Types.PersonStats as PS
import qualified Domain.Types.VehicleCategory as VehicleCategory
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Payment.Interface.Types as KT
import qualified Kernel.External.Payout.Interface as Payout
import Kernel.External.Types (SchedulerFlow)
import qualified Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Account as DA
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Domain.Types.Transfer as Fields
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra
import qualified Lib.Finance.Storage.Queries.Transfer as QTransfer
import Lib.Finance.Transfer.Rail (RailSubmitResult (..))
import qualified Lib.Payment.Domain.Action as DP
import qualified Lib.Payment.Domain.Action as Payout
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PayoutOrder as Fields
import qualified Lib.Payment.Domain.Types.PayoutRequest as DPR
import qualified Lib.Payment.Storage.Queries.PayoutOrder as QPayoutOrder
import qualified Lib.Payment.Storage.Queries.PayoutRequest as QPR
import qualified SharedLogic.Finance.Rails as FinanceRails
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import SharedLogic.PayoutStatusCheck (afterPayoutOrderCreated)
import qualified SharedLogic.Referral as Referral
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.PayoutConfig as CQPayoutCfg
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PersonStats as PStats
import Tools.Error
import qualified Tools.Payment as TPayment
import qualified Tools.Payout as TPayout

getCustomerRefferalCount :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Flow ReferredCustomers
getCustomerRefferalCount (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  stats <- PStats.findByPersonId personId >>= fromMaybeM (PersonStatsNotFound personId.getId)
  pure $ ReferredCustomers {count = stats.referralCount}

postPersonApplyReferral :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> ApplyCodeReq -> Flow ReferrerInfo
postPersonApplyReferral (mbPersonId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  res <- Referral.applyReferralCode person shouldShareReferrerInfo req.code req.gps
  let mbAndroidId = bool req.androidId Nothing (isJust person.androidId)
      mbDeviceId = bool req.deviceId Nothing (isJust person.deviceId)
  void $ QPerson.updateAndroidIdAndDeviceId personId mbAndroidId mbDeviceId
  case res of
    Left success ->
      -- NOTE: Error shouldn't come if driver app is released with the latest version & before that this api shouldn't be used.
      throwError . InternalError $ "Expected to have referrerInfo but got success: " <> show success
    Right referrerInfo -> pure referrerInfo
  where
    shouldShareReferrerInfo = True

getReferralVerifyVpa :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Kernel.Prelude.Text -> Flow VpaResp
getReferralVerifyVpa (mbPersonId, _mbMerchantId) vpa = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let verifyVPAReq =
        KT.VerifyVPAReq
          { orderId = Nothing,
            customerId = Just personId.getId,
            vpa = vpa
          }
      verifyVpaCall = TPayment.verifyVpa person.merchantId person.merchantOperatingCityId Nothing TPayment.Normal (Just person.id.getId) person.clientSdkVersion
  resp <- withTryCatch "verifyVPAService:postCrisChangeDevice" $ DP.verifyVPAService verifyVPAReq verifyVpaCall
  case resp of
    Left e -> throwError $ InvalidRequest $ "VPA Verification Failed: " <> show e
    Right response -> do
      logDebug $ "verify vpa resp : " <> show response
      pure $ VpaResp {vpa = response.vpa, isValid = response.status == "VALID"}

getReferralPayoutHistory :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> Maybe Int -> Maybe Int -> Flow PayoutHistory
getReferralPayoutHistory (mbPersonId, _mbMerchantId) mbLimit mbOffset = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- The history merges payout orders with expired (forfeited) offer cashback, which never
  -- got a payout order. Each source gives its newest offset+limit rows; the merged list,
  -- newest first, is then cut to the page.
  let offset = fromMaybe 0 mbOffset
      perSourceLimit = (+ offset) <$> mbLimit
  payoutOrders <- QPayoutOrder.findAllByCustomerIdWithLimitOffset perSourceLimit (Just 0) personId.getId
  expiredCashback <-
    RidePaymentFinance.getWalletAccountByOwner DA.RIDER personId.getId
      >>= maybe (pure []) (\wallet -> QLedgerExtra.findForfeitedByToAccountAndReferenceType wallet.id RidePaymentFinance.ridePaymentRefCashbackPayout perSourceLimit)
  let rows =
        DL.sortBy (\a b -> compare (fst b) (fst a)) $
          map (\o -> (o.createdAt, Left o)) payoutOrders <> map (\e -> (expiredAt e, Right e)) expiredCashback
      afterOffset = drop offset (map snd rows)
      page = maybe afterOffset (`take` afterOffset) mbLimit
  history <- forM page $ either (payoutOrderItem person) (pure . expiredCashbackItem)
  pure $ PayoutHistory {..}
  where
    expiredAt :: LE.LedgerEntry -> Kernel.Prelude.UTCTime
    expiredAt e = fromMaybe e.updatedAt e.settlementTimestamp

    -- an offer cashback the rider did not redeem before its deadline; it has no payout
    -- order, so the ride id stands in for the order id
    expiredCashbackItem :: LE.LedgerEntry -> PayoutItem
    expiredCashbackItem e =
      PayoutItem
        { amount = e.amount,
          vpa = Nothing,
          payoutAt = expiredAt e,
          payoutStatus = PS.Expired,
          orderId = e.referenceId
        }

    payoutOrderItem :: Person.Person -> Fields.PayoutOrder -> Flow PayoutItem
    payoutOrderItem person payoutOrder = do
      let personId = person.id
      -- the kernel transfer is the status authority; rows from before the migration have
      -- no transfer and fall back to the order status through the ONE classify mapping
      mbTransfer <- findTransferForOrder payoutOrder
      -- Pre-migration rows have no transfer; main also honored a TERMINAL PayoutRequest
      -- when the order was stuck non-terminal — without this, a CREDITED pre-migration
      -- payout shows Processing and re-polls the gateway on every history load, forever.
      mbRequestOverride <- case mbTransfer of
        Just _ -> pure Nothing
        Nothing ->
          maybe
            (pure Nothing)
            (fmap (>>= terminalRequestStatus) . QPR.findById . Id)
            (Kernel.Prelude.listToMaybe =<< payoutOrder.entityIds)
      let derivedStatus order =
            maybe
              (fromMaybe (FinanceRails.payoutOrderFallbackStatus order.status) mbRequestOverride)
              (FinanceRails.transferStatusToPayoutStatus . (.status))
              mbTransfer
          status0 = derivedStatus payoutOrder
      if status0 `elem` [PS.Success, PS.Failed]
        then pure $ mkPayoutItem payoutOrder status0
        else do
          void $
            withTryCatch ("getReferralPayoutHistory:refreshPayoutStatus:" <> payoutOrder.orderId) $ do
              payoutConfig <-
                getOneConfig
                  (PayoutConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId, vehicleCategory = Just VehicleCategory.AUTO_CATEGORY, isPayoutEnabled = Nothing, payoutEntity = Nothing})
                  Nothing
                  >>= fromMaybeM (PayoutConfigNotFound "AUTO_CATEGORY" person.merchantOperatingCityId.getId)
              let payoutStatusServiceReq = DP.PayoutStatusServiceReq {orderId = payoutOrder.orderId, mbExpand = payoutConfig.expand}
                  payoutOrderStatusCall = TPayout.payoutOrderStatus person.clientSdkVersion person.merchantId person.merchantOperatingCityId (Just personId.getId)
              DP.payoutStatusService (cast person.merchantId) (cast personId) payoutStatusServiceReq payoutOrderStatusCall
          refreshedOrder <- QPayoutOrder.findByOrderId payoutOrder.orderId <&> fromMaybe payoutOrder
          pure $ mkPayoutItem refreshedOrder (derivedStatus refreshedOrder)

    terminalRequestStatus pr = case pr.status of
      DPR.CREDITED -> Just PS.Success
      DPR.CASH_PAID -> Just PS.Success
      DPR.FAILED -> Just PS.Failed
      DPR.AUTO_PAY_FAILED -> Just PS.Failed
      DPR.CANCELLED -> Just PS.Failed
      _ -> Nothing

    -- award transfers are keyed by the payout order id; ride-offer cashback by its
    -- payout-request id (the order's first entity id). Whichever exists wins.
    findTransferForOrder payoutOrder = do
      let candidates =
            [ (RidePaymentFinance.ridePaymentRefReferralAwardPayout, payoutOrder.orderId),
              (RidePaymentFinance.ridePaymentRefMetroCashbackPayout, payoutOrder.orderId)
            ]
              <> maybe [] (\prId -> [(RidePaymentFinance.ridePaymentRefCashbackPayoutTransfer, prId)]) (Kernel.Prelude.listToMaybe =<< payoutOrder.entityIds)
      foldM (\acc (refType, refId) -> maybe (QTransfer.findByReference refType refId) (pure . Just) acc) Nothing candidates

    mkPayoutItem payoutOrder payoutStatus =
      PayoutItem
        { amount = payoutOrder.amount.amount,
          vpa = payoutOrder.vpa,
          payoutAt = payoutOrder.createdAt,
          payoutStatus,
          orderId = payoutOrder.orderId
        }

postPayoutVpaUpsert :: (Maybe (Id Person.Person), Id Merchant.Merchant) -> UpdatePayoutVpaReq -> Flow APISuccess
postPayoutVpaUpsert (mbPersonId, _mbMerchantId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  QPerson.updatePayoutVpa (Just req.vpa) personId
  fork ("processing backlog payout for customer while vpa updation" <> personId.getId) $
    processBacklogReferralPayout personId req.vpa person.merchantOperatingCityId
  pure Success

processBacklogReferralPayout ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Finance.HasActorInfo m r,
    EncFlow m r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    HasKafkaProducer r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  ) =>
  Id Person.Person ->
  Text ->
  Id MerchantOpCity.MerchantOperatingCity ->
  m ()
processBacklogReferralPayout personId vpa merchantOpCityId = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mbPayoutConfig <- getOneConfig (PayoutConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId, vehicleCategory = Just VehicleCategory.AUTO_CATEGORY, isPayoutEnabled = Nothing, payoutEntity = Nothing}) (Just (maybeToList <$> CQPayoutCfg.findByCityIdAndVehicleCategory person.merchantOperatingCityId VehicleCategory.AUTO_CATEGORY (Just [])))
  personStats <- PStats.findByPersonId personId >>= fromMaybeM (PersonStatsNotFound personId.getId)
  let toPayReferredByReward = personStats.referredByEarnings > 0 && isNothing personStats.referredByEarningsPayoutStatus
      toPayBacklogAmount = personStats.backlogPayoutAmount > 0 && isNothing personStats.backlogPayoutStatus
  when (toPayReferredByReward || toPayBacklogAmount) $ do
    Redis.withWaitAndLockRedisWithTimeout (Common.payoutProcessingLockKey personId.getId) 3 3 50000 $ do
      let amount = (bool 0 personStats.backlogPayoutAmount toPayBacklogAmount) + (bool 0 personStats.referredByEarnings toPayReferredByReward)
          entityName = getEntityName toPayReferredByReward toPayBacklogAmount
      case entityName of
        DPayment.REFERRED_BY_AND_BACKLOG_AWARD -> PStats.updateBacklogAndReferredByPayoutStatus (Just PS.Processing) (Just PS.Processing) personId
        DPayment.REFERRED_BY_AWARD -> PStats.updateReferredByEarningsPayoutStatus (Just PS.Processing) personId
        DPayment.BACKLOG -> PStats.updateBacklogPayoutStatus (Just PS.Processing) personId
        _ -> pure ()
      handlePayout person amount mbPayoutConfig entityName
  where
    handlePayout person amount mbPayoutConfig entityName = do
      case mbPayoutConfig of
        Just payoutConfig -> do
          phoneNo <- mapM decrypt person.mobileNumber
          emailId <- mapM decrypt person.email
          uid <- generateGUID
          let payoutServiceFlow = Payout.JuspayFlow -- Stripe payouts are not supported
          let createPayoutOrderReq = Payout.mkCreatePayoutServiceReq uid amount payoutConfig.currency phoneNo emailId person.id.getId payoutConfig.remark person.firstName (Just vpa) payoutConfig.orderType payoutServiceFlow Nothing Nothing
          logDebug $ "create payoutOrder with riderId: " <> person.id.getId <> " | amount: " <> show amount <> " | orderId: " <> show uid
          let createPayoutOrderCall = TPayout.createPayoutOrder person.clientSdkVersion person.merchantId merchantOpCityId (Just person.id.getId)
          merchantOperatingCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
          -- Backlog award accrues into the rider's ledger wallet and pays out through a
          -- kernel transfer — the only money path. Not-submitted just logs: PersonStats
          -- stays Processing, same as a failed direct call before.
          let submitViaKernel =
                Payout.createPayoutServiceWithStatusCheck (cast person.merchantId) (Just $ cast merchantOpCityId) (cast person.id) (Just []) (Just entityName) (show merchantOperatingCity.city) createPayoutOrderReq createPayoutOrderCall Nothing afterPayoutOrderCreated <&> \case
                  (_, Just payoutOrder) -> RailAccepted {railOrderId = payoutOrder.orderId, railStatus = show payoutOrder.status}
                  (Just _, Nothing) -> RailAmbiguous "payout order missing after create"
                  (Nothing, Nothing) -> RailAmbiguous "no response from payout service"
          FinanceRails.runAwardPayoutTransfer
            person.merchantId.getId
            merchantOpCityId.getId
            payoutConfig.currency
            person.id.getId
            uid
            uid
            amount
            RidePaymentFinance.ridePaymentRefReferralAward
            RidePaymentFinance.ridePaymentRefReferralAwardPayout
            RidePaymentFinance.referralAwardPayoutLedgerRefs
            submitViaKernel
            (\reason -> logError $ "backlog award payout not submitted, riderId: " <> show person.id.getId <> " orderId: " <> show uid <> " reason: " <> reason)
            (\reason -> logError $ "backlog award payout parked for review, riderId: " <> show person.id.getId <> " orderId: " <> show uid <> " reason: " <> reason)
        Nothing -> logTagError "Payout Config Error" $ "PayoutConfig Not Found During Backlog Payout for cityId: " <> merchantOpCityId.getId

    getEntityName toPayReferredByReward toPayBacklogAmount = case (toPayReferredByReward, toPayBacklogAmount) of
      (True, True) -> DPayment.REFERRED_BY_AND_BACKLOG_AWARD
      (True, False) -> DPayment.REFERRED_BY_AWARD
      (False, _) -> DPayment.BACKLOG
