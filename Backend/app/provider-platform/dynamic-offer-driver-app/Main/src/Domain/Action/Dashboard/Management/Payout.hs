module Domain.Action.Dashboard.Management.Payout
  ( getPayoutPayout,
    getPayoutPayoutOrder,
    getPayoutPayoutOrderSettledEntries,
    getPayoutPayoutHistory,
    getPayoutPayoutReferralHistory,
    postPayoutPayoutRetry,
    postPayoutPayoutCancel,
    postPayoutPayoutCash,
    postPayoutPayoutVpaDelete,
    postPayoutPayoutVpaUpdate,
    postPayoutPayoutVpaRefundRegistration,
    postPayoutPayoutScheduledPayoutConfigUpsert,
    getPayoutPayoutScheduledPayoutConfig,
    getPayoutAdhocLookup,
    postPayoutAdhocInitiate,
    getPayoutBatchList,
    getPayoutBatchOrders,
    getPayoutExcluded,
    postPayoutPayoutReleaseHold,
    postPayoutBatchRecheck,
    getPayoutTransferNeedsReview,
    getPayoutPayoutParked,
    getPayoutPayoutOfferPayouts,
    postPayoutPayoutApprove,
    postPayoutPayoutReject,
    postPayoutTransferResolve,
  )
where

import qualified API.Types.ProviderPlatform.Management.Payout as ApiPayout
import Control.Applicative ((<|>))
import qualified "lib-dashboard" Dashboard.Common as DC
import Data.Char (isDigit)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Time (Day, minutesToTimeZone, utcToLocalTime)
import qualified Domain.Action.Common.PayoutRequest as CommonPayout
import qualified Domain.Action.Dashboard.AdhocPayout as AdhocPayout
import qualified Domain.Action.Dashboard.Common as DCommon
import qualified Domain.Action.Dashboard.PayoutBatch as PayoutBatch
import qualified Domain.Action.Dashboard.PayoutHoldRelease as PayoutHoldRelease
import qualified Domain.Action.Dashboard.PayoutRequest as DashboardPayoutRequest
import qualified Domain.Action.UI.DriverWallet as UIDriverWallet
import qualified Domain.Action.UI.Payout as UIPayout
import qualified Domain.Types.Extra.MerchantServiceConfig as DEMSC
import Domain.Types.Extra.Plan (ServiceNames (PREPAID_SUBSCRIPTION))
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RiderDetails as DR
import qualified Domain.Types.ScheduledPayoutConfig as DSPC
import Domain.Types.TranslationKey (textAsReceived)
import qualified Environment
import Kernel.Beam.Functions (runInReplica)
import Kernel.External.Encryption (decrypt, getDbHash)
import qualified Kernel.External.Payout.Interface as IPayout
import qualified Kernel.External.Payout.Juspay.Types.Payout as Payout
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id as Id
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.Account as Account
import qualified Lib.Finance.Domain.Types.LedgerEntry as DLE
import qualified Lib.Finance.Domain.Types.ScheduledTransferRule as STR
import qualified Lib.Finance.Domain.Types.Transfer as DT
import qualified Lib.Finance.Ledger.Service as LedgerService
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra
import qualified Lib.Finance.Storage.Queries.Transfer as QTransfer
import qualified Lib.Finance.Storage.Queries.TransferExtra as QTransferExtra
import qualified Lib.Payment.API.Payout as PayoutAPI
import qualified Lib.Payment.API.Payout.Types as PayoutTypes
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PayoutBatch as DPayoutBatch
import qualified Lib.Payment.Domain.Types.PayoutOrder as PayoutOrder
import qualified Lib.Payment.Domain.Types.PayoutRequest as PayoutRequest
import Lib.Payment.Domain.Types.SupportReferences (payoutSupportReferences)
import qualified Lib.Payment.Payout.HoldRelease as TransferReview
import qualified Lib.Payment.Payout.Retry as PayoutRetry
import Lib.Payment.Payout.StatusCheck (isPayoutOrderSuccess)
import qualified Lib.Payment.Storage.Queries.PayoutOrder as QPayoutOrder
import qualified Lib.Payment.Storage.Queries.PayoutRequest as QPayoutRequest
import qualified Lib.Payment.Storage.Queries.PayoutRequestExtra as QPayoutRequestExtra
import Servant (ServerT, (:<|>) (..))
import qualified SharedLogic.Allocator.Jobs.Payout.ScheduledBatchPayout as ScheduledBatchPayout
import qualified SharedLogic.Finance.OfferPayout as OfferPayout
import qualified SharedLogic.Finance.Wallet as WalletFinance
import qualified SharedLogic.Finance.WalletPayout as WalletPayout
import SharedLogic.Payout.Bulk.Driver (runInstantPayout)
import qualified SharedLogic.Payout.RetimeScheduledBatchPayout as Retime
import qualified Storage.CachedQueries.Merchant as QM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QR
import qualified Storage.Queries.RiderDetails as QRD
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Payout as TP

payoutServer ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  ServerT PayoutAPI.DashboardAPI Environment.Flow
payoutServer merchantShortId opCity =
  PayoutAPI.payoutDashboardHandler
    PayoutAPI.PayoutDashboardHandlerConfig
      { refreshPayoutRequest = CommonPayout.refreshPayoutRequestStatus,
        executePayoutRetry = CommonPayout.executeSpecialZonePayoutRequest,
        handleDeleteVpa = DashboardPayoutRequest.deleteVpa,
        handleUpdateVpa = DashboardPayoutRequest.updateVpa,
        handleRefundRegistrationAmount = DashboardPayoutRequest.refundRegistrationAmount merchantShortId opCity,
        merchantCity = opCity,
        mkHistoryItemEnricher = buildHistoryItemEnricher merchantShortId opCity
      }

-- | Look up merchant, operating city, and transporter config in one shot.
-- Used by both the payout-history enricher and the referral-history handler
-- to avoid repeating the same three queries + error mapping.
resolveMerchantOpCityAndTz ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Environment.Flow (Domain.Types.Merchant.Merchant, DMOC.MerchantOperatingCity, Minutes)
resolveMerchantOpCityAndTz merchantShortId opCity = do
  merchant <- QM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist merchantOpCity.id.getId)
  pure (merchant, merchantOpCity, secondsToMinutes transporterConfig.timeDiffFromUtc)

-- | Resolves merchant + operating-city + transporter config once per request
-- and returns a closure that does the cheap per-row enrichment (person lookup
-- + phone decrypt + timezone conversion). Avoids N+1 on repeated lookups.
buildHistoryItemEnricher ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Environment.Flow (PayoutOrder.PayoutOrder -> Environment.Flow PayoutTypes.PayoutHistoryItem)
buildHistoryItemEnricher merchantShortId opCity = do
  (_, _, timeZoneDiff) <- resolveMerchantOpCityAndTz merchantShortId opCity
  let timeZone = minutesToTimeZone timeZoneDiff.getMinutes
  pure $ \payoutOrder -> do
    person <- QPerson.findById (Id.Id payoutOrder.customerId) >>= fromMaybeM (PersonNotFound payoutOrder.customerId)
    phoneNo <- decrypt payoutOrder.mobileNo
    pure
      PayoutTypes.PayoutHistoryItem
        { driverName = person.firstName,
          driverPhoneNo = phoneNo,
          driverId = payoutOrder.customerId,
          payoutAmount = payoutOrder.amount.amount,
          payoutStatus = show payoutOrder.status,
          payoutTime = utcToLocalTime timeZone payoutOrder.createdAt,
          payoutEntity = payoutOrder.entityName,
          payoutOrderId = payoutOrder.orderId,
          responseMessage = payoutOrder.responseMessage,
          responseCode = payoutOrder.responseCode,
          payoutRetriedOrderId = payoutOrder.retriedOrderId,
          transferAmount = payoutOrder.transferAmount,
          ledgerTransferAmount = payoutOrder.ledgerTransferAmount,
          merchantTopUpAmount = payoutOrder.merchantTopUpAmount
        }

getPayoutPayout ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id.Id PayoutRequest.PayoutRequest ->
  Maybe Text ->
  Environment.Flow PayoutTypes.PayoutRequestResp
getPayoutPayout merchantShortId opCity payoutRequestId _mbRequestorId = do
  let (_history :<|> getById :<|> _retry :<|> _cancel :<|> _cash :<|> _deleteVpa :<|> _updateVpa :<|> _refund) =
        payoutServer merchantShortId opCity
  getById payoutRequestId

getPayoutPayoutOrder ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Maybe Text ->
  Environment.Flow PayoutTypes.PayoutOrderResp
getPayoutPayoutOrder merchantShortId opCity payoutOrderIdText _mbRequestorId = do
  (merchant, _merchantOpCity, _) <- resolveMerchantOpCityAndTz merchantShortId opCity
  payoutOrder <- QPayoutOrder.findByOrderId payoutOrderIdText >>= fromMaybeM (PayoutOrderNotFound payoutOrderIdText)
  unless (payoutOrder.merchantId == merchant.id.getId) $
    throwError $ PayoutOrderNotFound payoutOrderIdText
  unless (payoutOrder.city == show opCity) $
    throwError $ PayoutOrderNotFound payoutOrderIdText
  refreshedOrder <-
    withTryCatch "dashboardPayoutOrderRefresh" (UIPayout.refreshPayoutOrderWithSettlement payoutOrder) >>= \case
      Right order -> pure order
      Left err -> do
        logWarning $ "Payout order " <> payoutOrder.orderId <> ": status refresh failed, serving the stored order: " <> show err
        pure payoutOrder
  buildPayoutOrderResp merchantShortId opCity refreshedOrder

getPayoutPayoutOrderSettledEntries ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Maybe Text ->
  Environment.Flow ApiPayout.PayoutSettledEntriesRes
getPayoutPayoutOrderSettledEntries merchantShortId opCity payoutOrderIdText _mbRequestorId = do
  (merchant, _, _) <- resolveMerchantOpCityAndTz merchantShortId opCity
  payoutOrder <- QPayoutOrder.findByOrderId payoutOrderIdText >>= fromMaybeM (PayoutOrderNotFound payoutOrderIdText)
  unless (payoutOrder.merchantId == merchant.id.getId && payoutOrder.city == show opCity) $
    throwError $ PayoutOrderNotFound payoutOrderIdText
  let requestIds = fromMaybe [] payoutOrder.entityIds
  requests <- catMaybes <$> mapM (QPayoutRequest.findById . Id.Id) requestIds
  stamped <- concat <$> mapM LedgerService.findBySettlementId requestIds
  let coveredIds = List.nub (concatMap (fromMaybe [] . (.ledgerEntryIds)) requests)
      stampedIds = Set.fromList (map (.id.getId) stamped)
      unstampedIds = filter (`Set.notMember` stampedIds) coveredIds
  unstamped <- QLedgerExtra.findByIds (map Id.Id unstampedIds)
  (mbPerson, mbWallet) <- case listToMaybe requests of
    Nothing -> pure (Nothing, Nothing)
    Just request -> do
      mbPerson <- QPerson.findById (Id.Id request.beneficiaryId)
      let counterparty = maybe Account.DRIVER (WalletFinance.counterpartyFromRole . (.role)) mbPerson
      (mbPerson,) <$> WalletFinance.getWalletAccountByOwner counterparty request.beneficiaryId
  let requestIdSet = Set.fromList requestIds
      coveredSet = Set.fromList coveredIds
      entries = List.sortOn (.timestamp) (stamped <> unstamped)
      items = map (toSettledEntryItem ((.id) <$> mbWallet) requestIdSet coveredSet) entries
      foundIds = Set.fromList (map (.entryId) items)
      totalCredit = sum [i.amount | i <- items, i.isCredit]
      totalDebit = sum [i.amount | i <- items, not i.isCredit]
  ledger <- case (mbPerson, mbWallet) of
    (Just person, Just walletAcc) -> do
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist person.merchantOperatingCityId.getId)
      let walletEntries = filter (\e -> e.toAccountId == walletAcc.id || e.fromAccountId == walletAcc.id) (List.sortOn (.timestamp) stamped)
      Just <$> UIDriverWallet.buildWalletLedgerResponse (.walletItemGroupsDashboardConfig) person transporterConfig walletAcc Nothing Nothing (length walletEntries) 0 walletEntries
    _ -> pure Nothing
  pure
    ApiPayout.PayoutSettledEntriesRes
      { payoutOrderId = payoutOrder.orderId,
        payoutRequestIds = requestIds,
        payoutType = show <$> (listToMaybe requests >>= (.payoutType)),
        coverageFrom = listToMaybe requests >>= (.coverageFrom),
        coverageTo = listToMaybe requests >>= (.coverageTo),
        walletAccountId = (.id.getId) <$> mbWallet,
        entries = items,
        totalCredit,
        totalDebit,
        netAmount = totalCredit - totalDebit,
        missingEntryIds = filter (`Set.notMember` foundIds) coveredIds,
        ledger
      }
  where
    toSettledEntryItem :: Maybe (Id.Id Account.Account) -> Set.Set Text -> Set.Set Text -> DLE.LedgerEntry -> ApiPayout.PayoutSettledEntryItem
    toSettledEntryItem mbWalletId requestIdSet coveredSet entry =
      ApiPayout.PayoutSettledEntryItem
        { entryId = entry.id.getId,
          referenceType = entry.referenceType,
          referenceId = entry.referenceId,
          amount = entry.amount,
          isCredit = Just entry.toAccountId == mbWalletId,
          status = show entry.status,
          settlementStatus = show <$> entry.settlementStatus,
          settlementId = entry.settlementId,
          settledAt = entry.settledAt,
          isStampedByThisPayout = maybe False (`Set.member` requestIdSet) entry.settlementId,
          isInRequestCoverage = entry.id.getId `Set.member` coveredSet,
          reason = entry.metadataV2 >>= (.reason),
          timestamp = entry.timestamp,
          createdAt = entry.createdAt
        }

buildPayoutOrderResp ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  PayoutOrder.PayoutOrder ->
  Environment.Flow PayoutTypes.PayoutOrderResp
buildPayoutOrderResp merchantShortId opCity payoutOrder = do
  (_, _, timeZoneDiff) <- resolveMerchantOpCityAndTz merchantShortId opCity
  let timeZone = minutesToTimeZone timeZoneDiff.getMinutes
  person <- QPerson.findById (Id.Id payoutOrder.customerId) >>= fromMaybeM (PersonNotFound payoutOrder.customerId)
  phoneNo <- decrypt payoutOrder.mobileNo
  pure
    PayoutTypes.PayoutOrderResp
      { payoutOrderId = payoutOrder.orderId,
        payoutOrderDbId = payoutOrder.id,
        driverId = payoutOrder.customerId,
        driverName = person.firstName,
        driverPhoneNo = phoneNo,
        amount = payoutOrder.amount.amount,
        transferAmount = payoutOrder.transferAmount,
        ledgerTransferAmount = payoutOrder.ledgerTransferAmount,
        merchantTopUpAmount = payoutOrder.merchantTopUpAmount,
        status = show payoutOrder.status,
        entityName = payoutOrder.entityName,
        entityIds = payoutOrder.entityIds,
        responseMessage = payoutOrder.responseMessage,
        responseCode = payoutOrder.responseCode,
        retriedOrderId = payoutOrder.retriedOrderId,
        vpa = payoutOrder.vpa,
        payoutTime = utcToLocalTime timeZone payoutOrder.createdAt,
        supportReferences = Just $ payoutSupportReferences payoutOrder,
        createdAt = payoutOrder.createdAt,
        updatedAt = payoutOrder.updatedAt
      }

getPayoutPayoutHistory ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Bool ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Maybe Text ->
  Environment.Flow PayoutTypes.PayoutHistoryRes
getPayoutPayoutHistory merchantShortId opCity mbDriverId mbDriverPhoneNo mbFrom mbIsFailedOnly mbLimit mbOffset mbTo _mbRequestorId = do
  let (history :<|> _getById :<|> _retry :<|> _cancel :<|> _cash :<|> _deleteVpa :<|> _updateVpa :<|> _refund) =
        payoutServer merchantShortId opCity
  history mbDriverId mbDriverPhoneNo mbFrom mbIsFailedOnly mbLimit mbOffset mbTo

data RiderDetailsWithRide = RiderDetailsWithRide
  { riderDetail :: DR.RiderDetails,
    ride :: Maybe DRide.Ride
  }

getPayoutPayoutReferralHistory ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Bool ->
  Maybe Text ->
  Maybe (Id.Id DC.Driver) ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe UTCTime ->
  Maybe Text ->
  Environment.Flow ApiPayout.PayoutReferralHistoryRes
getPayoutPayoutReferralHistory merchantShortId opCity areActivatedRidesOnly_ mbCustomerPhoneNo mbDriverId_ mbDriverPhoneCountryCode mbDriverPhoneNo mbFrom mbLimit mbOffset mbTo _mbRequestorId = do
  let limit = min maxLimit . fromMaybe defaultLimit $ mbLimit
      offset = fromMaybe 0 mbOffset
      areActivatedRidesOnly = fromMaybe False areActivatedRidesOnly_
  (merchant, merchantOpCity, timeZoneDiff) <- resolveMerchantOpCityAndTz merchantShortId opCity
  mbMobileNumberHash <- mapM getDbHash mbCustomerPhoneNo
  mbDriverId <- resolveDriverId merchant merchantOpCity.country
  allRiderDetails <-
    runInReplica $
      QRD.findAllRiderDetailsWithOptions
        merchant.id
        limit
        offset
        mbFrom
        mbTo
        areActivatedRidesOnly
        (Id.cast <$> mbDriverId)
        mbMobileNumberHash
  riderDetailsWithRide_ <- mapM attachFirstRide allRiderDetails
  -- Filter out rows whose first ride is in a different operating city.
  -- Pre-existing semantics: keep rows with no ride (ride = Nothing) and rows
  -- whose ride.merchantOperatingCityId matches. Intentional trade-off: the
  -- filter runs AFTER pagination so `count` may be < `limit` even when more
  -- rows would match; acceptable to preserve pre-removal behavior.
  let riderDetailsWithRide = filter (maybe True ((==) merchantOpCity.id . (.merchantOperatingCityId)) . (.ride)) riderDetailsWithRide_
  now <- getCurrentTime
  history <- mapM (buildReferralHistoryItem timeZoneDiff now) riderDetailsWithRide
  let count = length history
      summary = DC.Summary {totalCount = count, count}
  pure $ ApiPayout.PayoutReferralHistoryRes {history, summary}
  where
    maxLimit = 20
    defaultLimit = 10

    buildReferralHistoryItem tz now riderDetailWithRide = do
      let rd = riderDetailWithRide.riderDetail
          rideEndTime = (.tripEndTime) =<< riderDetailWithRide.ride
      phoneNo <- decrypt rd.mobileNumber
      pure $
        ApiPayout.ReferralHistoryItem
          { referralDate = fromMaybe now rd.referredAt,
            customerPhone = Just phoneNo,
            hasTakenValidActivatedRide = isNothing rd.payoutFlagReason && isJust rd.firstRideId,
            riderDetailsId = rd.id.getId,
            dateOfActivation = utcToIst tz rideEndTime,
            fraudFlaggedReason = castFlagReasonToCommon <$> rd.payoutFlagReason,
            rideId = Id.Id <$> rd.firstRideId,
            driverId = Id.cast <$> rd.referredByDriver,
            isReviewed = isJust rd.isFlagConfirmed
          }

    attachFirstRide riderDetail = do
      mbRide <- forM riderDetail.firstRideId $ \rideId -> runInReplica $ QR.findById (Id.Id rideId) >>= fromMaybeM (RideDoesNotExist rideId)
      pure RiderDetailsWithRide {riderDetail, ride = mbRide}

    resolveDriverId :: Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.Country -> Environment.Flow (Maybe (Id.Id DC.Driver))
    resolveDriverId merchant country = case (mbDriverId_, mbDriverPhoneNo) of
      (Just driverId, _) -> pure $ Just driverId
      (_, Just driverPhoneNo) -> do
        driverNumberHash <- getDbHash driverPhoneNo
        let mobileCountryCode = fromMaybe (P.getCountryMobileCode country) (DCommon.appendPlusInMobileCountryCode mbDriverPhoneCountryCode)
        driver <- QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode driverNumberHash merchant.id DP.DRIVER >>= fromMaybeM (PersonWithPhoneNotFound driverPhoneNo)
        pure . Just $ Id.cast driver.id
      _ -> pure Nothing

utcToIst :: Minutes -> Maybe UTCTime -> Maybe LocalTime
utcToIst timeZoneDiff = fmap $ utcToLocalTime (minutesToTimeZone timeZoneDiff.getMinutes)

castFlagReasonToCommon :: DR.PayoutFlagReason -> ApiPayout.PayoutFlagReason
castFlagReasonToCommon flag = case flag of
  DR.ExceededMaxReferral -> ApiPayout.ExceededMaxReferral
  DR.MinRideDistanceInvalid -> ApiPayout.MinRideDistanceInvalid
  DR.MinPickupDistanceInvalid -> ApiPayout.MinPickupDistanceInvalid
  DR.RideConstraintInvalid -> ApiPayout.RideConstraintInvalid
  DR.CustomerExistAsDriver -> ApiPayout.CustomerExistAsDriver
  DR.MultipleDeviceIdExists -> ApiPayout.MultipleDeviceIdExists

postPayoutPayoutRetry ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id.Id PayoutRequest.PayoutRequest ->
  Maybe Text ->
  Environment.Flow PayoutTypes.PayoutSuccess
postPayoutPayoutRetry merchantShortId opCity payoutRequestId _mbRequestorId = do
  -- Retry re-runs the special-zone payout, which the bulk rail does not carry. Refuse before anything
  -- changes; otherwise the retry fails inside and the admin still sees Success.
  (_, merchantOpCity, _) <- resolveMerchantOpCityAndTz merchantShortId opCity
  mbRequest <- QPayoutRequest.findById payoutRequestId
  when ((mbRequest >>= (.entityName)) == Just DPayment.DRIVER_WALLET_TRANSACTION) $
    throwError $ InvalidRequest "Wallet payouts can't be retried here: use RETRY_PAYOUT on /transfer/{transferId}/resolve"
  (ridePayoutFlow, _) <- TP.getPayoutServiceFlowForMerchant (.createPayoutOrder) TP.MerchantServiceUsageConfigOption DEMSC.RidePayoutService merchantOpCity.id
  when (ridePayoutFlow == IPayout.BulkFlow) $
    throwError $ InvalidRequest "Special-zone payouts can't be retried on the bulk payout rail"
  let (_history :<|> _getById :<|> retry :<|> _cancel :<|> _cash :<|> _deleteVpa :<|> _updateVpa :<|> _refund) =
        payoutServer merchantShortId opCity
  retry payoutRequestId

postPayoutPayoutCancel ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id.Id PayoutRequest.PayoutRequest ->
  Maybe Text ->
  PayoutTypes.PayoutCancelReq ->
  Environment.Flow PayoutTypes.PayoutSuccess
postPayoutPayoutCancel merchantShortId opCity payoutRequestId _mbRequestorId req = do
  let (_history :<|> _getById :<|> _retry :<|> cancelPayout :<|> _cash :<|> _deleteVpa :<|> _updateVpa :<|> _refund) =
        payoutServer merchantShortId opCity
  cancelPayout payoutRequestId req

postPayoutPayoutCash ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id.Id PayoutRequest.PayoutRequest ->
  Maybe Text ->
  PayoutTypes.PayoutCashUpdateReq ->
  Environment.Flow PayoutTypes.PayoutSuccess
postPayoutPayoutCash merchantShortId opCity payoutRequestId _mbRequestorId req = do
  -- A payout waiting for approval is paid only through approve, which settles its ledger entry.
  mbRequest <- QPayoutRequest.findById payoutRequestId
  when ((mbRequest <&> (.status)) == Just PayoutRequest.APPROVAL_PENDING) $
    throwError (InvalidRequest "A payout waiting for approval can't be marked as cash; approve it instead")
  -- A rejected offer payout is never paid.
  when (any (\request -> request.status == PayoutRequest.CANCELLED && isJust request.entityRefId && request.entityName == Just DPayment.DRIVER_WALLET_TRANSACTION) mbRequest) $
    throwError (InvalidRequest "A rejected offer payout can't be marked as cash")
  let (_history :<|> _getById :<|> _retry :<|> _cancel :<|> markCash :<|> _deleteVpa :<|> _updateVpa :<|> _refund) =
        payoutServer merchantShortId opCity
  markCash payoutRequestId req

postPayoutPayoutVpaDelete ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Text ->
  PayoutTypes.DeleteVpaReq ->
  Environment.Flow PayoutTypes.PayoutSuccess
postPayoutPayoutVpaDelete merchantShortId opCity _mbRequestorId req = do
  let (_history :<|> _getById :<|> _retry :<|> _cancel :<|> _cash :<|> deleteVpa :<|> _updateVpa :<|> _refund) =
        payoutServer merchantShortId opCity
  deleteVpa req

postPayoutPayoutVpaUpdate ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Text ->
  PayoutTypes.UpdateVpaReq ->
  Environment.Flow PayoutTypes.PayoutSuccess
postPayoutPayoutVpaUpdate merchantShortId opCity _mbRequestorId req = do
  let (_history :<|> _getById :<|> _retry :<|> _cancel :<|> _cash :<|> _deleteVpa :<|> updateVpa :<|> _refund) =
        payoutServer merchantShortId opCity
  updateVpa req

postPayoutPayoutVpaRefundRegistration ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Text ->
  PayoutTypes.RefundRegAmountReq ->
  Environment.Flow PayoutTypes.PayoutSuccess
postPayoutPayoutVpaRefundRegistration merchantShortId opCity _mbRequestorId req = do
  let (_history :<|> _getById :<|> _retry :<|> _cancel :<|> _cash :<|> _deleteVpa :<|> _updateVpa :<|> refundReg) =
        payoutServer merchantShortId opCity
  refundReg req

postPayoutPayoutScheduledPayoutConfigUpsert ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Text ->
  ApiPayout.UpdateScheduledPayoutConfigReq ->
  Environment.Flow APISuccess
postPayoutPayoutScheduledPayoutConfigUpsert merchantShortId opCity _mbRequestorId apiReq = do
  let domainReq =
        DashboardPayoutRequest.UpdateScheduledPayoutConfigReq
          { payoutCategory = apiReq.payoutCategory,
            isEnabled = apiReq.isEnabled,
            frequency = castFrequency <$> apiReq.frequency,
            dayOfWeek = apiReq.dayOfWeek,
            dayOfMonth = apiReq.dayOfMonth,
            timeOfDay = apiReq.timeOfDay,
            batchSize = apiReq.batchSize,
            minimumPayoutAmount = apiReq.minimumPayoutAmount,
            maxRetriesPerDriver = apiReq.maxRetriesPerDriver,
            vehicleCategory = apiReq.vehicleCategory,
            remark = apiReq.remark,
            orderType = apiReq.orderType,
            timeDiffFromUtc = apiReq.timeDiffFromUtc,
            intervalHours = apiReq.intervalHours,
            intervalDays = apiReq.intervalDays,
            rescheduleBufferMinutes = apiReq.rescheduleBufferMinutes,
            bufferCheckEnabled = apiReq.bufferCheckEnabled,
            itemsPerBatchLimit = apiReq.itemsPerBatchLimit,
            defaultPayoutRail = apiReq.defaultPayoutRail,
            bulkStatusCheckIntervalMinutes = apiReq.bulkStatusCheckIntervalMinutes,
            bulkStatusCheckBatchLimit = apiReq.bulkStatusCheckBatchLimit,
            payoutRetryIntervalMinutes = apiReq.payoutRetryIntervalMinutes
          }
  DashboardPayoutRequest.upsertScheduledPayoutConfig merchantShortId opCity domainReq
  where
    castFrequency :: ApiPayout.ScheduledPayoutFrequency -> DSPC.ScheduledPayoutFrequency
    castFrequency = \case
      ApiPayout.DAILY -> DSPC.DAILY
      ApiPayout.WEEKLY -> DSPC.WEEKLY
      ApiPayout.MONTHLY -> DSPC.MONTHLY
      ApiPayout.HOURLY -> DSPC.HOURLY
      ApiPayout.EVERY_N_DAYS -> DSPC.EVERY_N_DAYS

-- | Read-only. VIEW returns the stored configs; VIEW_DIFF previews what the given values would change,
--   including the effect on the queued job.
getPayoutPayoutScheduledPayoutConfig ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Bool ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Bool ->
  Maybe Kernel.Types.Common.HighPrecMoney ->
  Maybe Text ->
  Maybe Int ->
  Maybe Text ->
  Maybe Text ->
  Environment.Flow ApiPayout.ScheduledPayoutConfigViewResp
getPayoutPayoutScheduledPayoutConfig merchantShortId opCity mbBatchSize mbBufferCheckEnabled mbRawCommand mbDayOfMonth mbDayOfWeek mbRawFrequency mbIntervalDays mbIntervalHours mbIsEnabled mbMinimumPayoutAmount mbRawPayoutCategory mbRescheduleBufferMinutes mbTimeOfDay _mbRequestorId = do
  -- The annotations pick the enum each Text param is parsed into.
  mbCommand :: Maybe ApiPayout.PayoutConfigCommand <- parseEnumParam "command" "VIEW, VIEW_DIFF" mbRawCommand
  mbFrequency :: Maybe ApiPayout.ScheduledPayoutFrequency <- parseEnumParam "frequency" "DAILY, WEEKLY, MONTHLY, HOURLY, EVERY_N_DAYS" mbRawFrequency
  mbPayoutCategory :: Maybe DPayment.EntityName <- parseEnumParam "payoutCategory" "e.g. DRIVER_WALLET_TRANSACTION" mbRawPayoutCategory
  case fromMaybe ApiPayout.VIEW mbCommand of
    ApiPayout.VIEW -> do
      configs <- DashboardPayoutRequest.viewScheduledPayoutConfigs merchantShortId opCity mbPayoutCategory
      pure ApiPayout.ScheduledPayoutConfigViewResp {configs = map toConfigEntity configs, diff = Nothing, scheduleEffect = Nothing}
    ApiPayout.VIEW_DIFF -> do
      -- A diff is against one stored config, so the category is required.
      payoutCategory <- mbPayoutCategory & fromMaybeM (InvalidRequest "payoutCategory is required for VIEW_DIFF")
      let domainReq =
            DashboardPayoutRequest.UpdateScheduledPayoutConfigReq
              { payoutCategory = payoutCategory,
                isEnabled = mbIsEnabled,
                frequency = castFrequency <$> mbFrequency,
                dayOfWeek = mbDayOfWeek,
                dayOfMonth = mbDayOfMonth,
                timeOfDay = mbTimeOfDay,
                intervalHours = mbIntervalHours,
                intervalDays = mbIntervalDays,
                rescheduleBufferMinutes = mbRescheduleBufferMinutes,
                bufferCheckEnabled = mbBufferCheckEnabled,
                batchSize = mbBatchSize,
                minimumPayoutAmount = mbMinimumPayoutAmount,
                -- Not in the GET's query params; they do not affect the schedule, so the diff never lists them.
                maxRetriesPerDriver = Nothing,
                vehicleCategory = Nothing,
                remark = Nothing,
                orderType = Nothing,
                timeDiffFromUtc = Nothing,
                itemsPerBatchLimit = Nothing,
                defaultPayoutRail = Nothing,
                bulkStatusCheckIntervalMinutes = Nothing,
                bulkStatusCheckBatchLimit = Nothing,
                payoutRetryIntervalMinutes = Nothing
              }
      (proposed, changes, effect) <- DashboardPayoutRequest.diffScheduledPayoutConfig merchantShortId opCity domainReq
      pure
        ApiPayout.ScheduledPayoutConfigViewResp
          { configs = [toConfigEntity proposed],
            diff = Just (map toFieldDiff changes),
            scheduleEffect = Just (toScheduleEffect effect)
          }
  where
    -- Exact names only (DAILY, not daily): a wrong value errors with the allowed ones instead of a guess.
    parseEnumParam :: Read a => Text -> Text -> Maybe Text -> Environment.Flow (Maybe a)
    parseEnumParam paramName allowed = \case
      Nothing -> pure Nothing
      Just raw ->
        readMaybe (T.unpack raw)
          & fromMaybeM (InvalidRequest $ paramName <> " must be one of " <> allowed <> "; got " <> raw)
          <&> Just
    toFieldDiff d = ApiPayout.ScheduledPayoutConfigFieldDiff {field = d.field, from = d.from, to = d.to}
    toScheduleEffect e =
      let (decidedAction, mbQueuedAt) = case e.decision of
            Retime.NoQueuedJob -> (ApiPayout.NO_QUEUED_JOB, Nothing)
            Retime.LeaveInsideBuffer queuedAt -> (ApiPayout.LEAVE_INSIDE_BUFFER, Just queuedAt)
            Retime.MoveJobTo queuedAt _ -> (ApiPayout.MOVE_JOB, Just queuedAt)
            Retime.NotMoved mbQueued -> (ApiPayout.NOT_MOVED, mbQueued)
       in ApiPayout.ScheduledPayoutScheduleEffect
            { currentNextRunAt = e.currentNextRunAt,
              proposedNextRunAt = e.proposedNextRunAt,
              queuedJobAt = mbQueuedAt,
              action = decidedAction,
              bufferMinutes = e.bufferMinutes
            }
    toConfigEntity c =
      ApiPayout.ScheduledPayoutConfigAPIEntity
        { payoutCategory = c.payoutCategory,
          isEnabled = c.isEnabled,
          frequency = uncastFrequency c.frequency,
          dayOfWeek = c.dayOfWeek,
          dayOfMonth = c.dayOfMonth,
          timeOfDay = c.timeOfDay,
          intervalHours = c.intervalHours,
          intervalDays = c.intervalDays,
          batchSize = c.batchSize,
          itemsPerBatchLimit = c.itemsPerBatchLimit,
          minimumPayoutAmount = c.minimumPayoutAmount,
          maxRetriesPerDriver = c.maxRetriesPerDriver,
          defaultPayoutRail = c.defaultPayoutRail,
          timeDiffFromUtc = c.timeDiffFromUtc,
          rescheduleBufferMinutes = c.rescheduleBufferMinutes,
          bufferCheckEnabled = c.bufferCheckEnabled,
          bulkStatusCheckIntervalMinutes = c.bulkStatusCheckIntervalMinutes,
          bulkStatusCheckBatchLimit = c.bulkStatusCheckBatchLimit,
          payoutRetryIntervalMinutes = c.payoutRetryIntervalMinutes,
          vehicleCategory = c.vehicleCategory,
          orderType = c.orderType,
          remark = c.remark,
          updatedAt = c.updatedAt
        }
    castFrequency :: ApiPayout.ScheduledPayoutFrequency -> DSPC.ScheduledPayoutFrequency
    castFrequency = \case
      ApiPayout.DAILY -> DSPC.DAILY
      ApiPayout.WEEKLY -> DSPC.WEEKLY
      ApiPayout.MONTHLY -> DSPC.MONTHLY
      ApiPayout.HOURLY -> DSPC.HOURLY
      ApiPayout.EVERY_N_DAYS -> DSPC.EVERY_N_DAYS
    uncastFrequency :: DSPC.ScheduledPayoutFrequency -> ApiPayout.ScheduledPayoutFrequency
    uncastFrequency = \case
      DSPC.DAILY -> ApiPayout.DAILY
      DSPC.WEEKLY -> ApiPayout.WEEKLY
      DSPC.MONTHLY -> ApiPayout.MONTHLY
      DSPC.HOURLY -> ApiPayout.HOURLY
      DSPC.EVERY_N_DAYS -> ApiPayout.EVERY_N_DAYS

getPayoutAdhocLookup ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Environment.Flow ApiPayout.AdhocPayoutLookupResp
getPayoutAdhocLookup merchantShortId opCity mbMobileCountryCode mbMobileNumber mbPersonId _mbRequestorId =
  AdhocPayout.lookupPayoutEligibility merchantShortId opCity (Id.Id <$> mbPersonId) mbMobileNumber mbMobileCountryCode

postPayoutAdhocInitiate ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Text ->
  ApiPayout.AdhocPayoutInitiateReq ->
  Environment.Flow ApiPayout.AdhocPayoutInitiateResp
postPayoutAdhocInitiate merchantShortId opCity _mbRequestorId req =
  AdhocPayout.initiateAdhocPayouts merchantShortId opCity (map Id.Id req.personIds)

-- | Arg order is the generator's: optional params A-Z, the requestor, then mandatory params A-Z.
getPayoutBatchList ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe DPayoutBatch.PayoutBatchOrigin ->
  Maybe DPayoutBatch.PayoutBatchRail ->
  Maybe DPayoutBatch.PayoutBatchStatus ->
  Maybe Text ->
  Day ->
  Day ->
  Environment.Flow ApiPayout.PayoutBatchListRes
getPayoutBatchList merchantShortId opCity limit offset origin payoutRail status _mbRequestorId fromDate toDate =
  PayoutBatch.listPayoutBatches merchantShortId opCity limit offset fromDate toDate status origin payoutRail

getPayoutBatchOrders ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Maybe Text ->
  Environment.Flow ApiPayout.PayoutBatchOrdersRes
getPayoutBatchOrders merchantShortId opCity batchId _mbRequestorId =
  PayoutBatch.listPayoutBatchOrders merchantShortId opCity batchId

getPayoutExcluded ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Day ->
  Maybe Int ->
  Maybe Int ->
  Maybe Day ->
  Maybe Text ->
  Environment.Flow ApiPayout.PayoutExcludedRes
getPayoutExcluded merchantShortId opCity from limit offset to _mbRequestorId =
  PayoutBatch.listPayoutExcluded merchantShortId opCity limit offset from to

postPayoutPayoutReleaseHold ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Text ->
  ApiPayout.PayoutReleaseHoldReq ->
  Environment.Flow ApiPayout.PayoutReleaseHoldResp
postPayoutPayoutReleaseHold = PayoutHoldRelease.releaseHolds

postPayoutBatchRecheck ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Maybe Text ->
  ApiPayout.PayoutBatchRecheckReq ->
  Environment.Flow APISuccess
postPayoutBatchRecheck = PayoutHoldRelease.recheckBatch

-- | Transfers the finance kernel parked as NEEDS_REVIEW in this city, most recently touched first.
getPayoutTransferNeedsReview ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe ApiPayout.TransferReviewReason ->
  Maybe Text ->
  Environment.Flow ApiPayout.TransferReviewListRes
getPayoutTransferNeedsReview merchantShortId opCity mbLimit mbOffset mbReason _mbRequestorId = do
  (merchant, merchantOpCity, _) <- resolveMerchantOpCityAndTz merchantShortId opCity
  let limit = max 0 (min 100 (fromMaybe 20 mbLimit))
      offset = max 0 (fromMaybe 0 mbOffset)
  parked <- TransferReview.listParkedTransfers merchant.id.getId merchantOpCity.id.getId (show <$> mbReason) limit offset
  pure ApiPayout.TransferReviewListRes {items = map toReviewItem parked}
  where
    toReviewItem p =
      let t = p.transfer
       in ApiPayout.TransferReviewItem
            { transferId = t.id.getId,
              direction = show t.direction,
              railKey = show <$> t.railKey,
              referenceType = t.referenceType,
              referenceId = t.referenceId,
              railOrderId = t.railOrderId,
              railStatus = t.railStatus,
              amount = t.amount,
              feeAmount = t.feeAmount,
              currency = t.currency,
              ownerType = p.ownerType,
              ownerId = p.ownerId,
              lastError = t.lastError,
              attemptCount = t.attemptCount,
              holdEntryId = (.getId) <$> t.holdEntryId,
              entryIds = fromMaybe [] t.entryIds,
              coveredEntryIds = fromMaybe [] t.coveredEntryIds,
              canResolve = isResolvableTransfer t,
              createdAt = t.createdAt,
              updatedAt = t.updatedAt
            }

getPayoutPayoutParked ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Environment.Flow ApiPayout.ParkedPayoutListRes
getPayoutPayoutParked merchantShortId opCity mbLimit mbOffset _mbRequestorId = do
  (merchant, merchantOpCity, _) <- resolveMerchantOpCityAndTz merchantShortId opCity
  let limit = max 0 (min 100 (fromMaybe 20 mbLimit))
      offset = max 0 (fromMaybe 0 mbOffset)
  maxRetries <- maybe 0 (.maxRetries) <$> ScheduledBatchPayout.findKernelSweepRuleAnyState merchant.id merchantOpCity.id
  requests <- QPayoutRequestExtra.findRetryingByCityAndEntity merchantOpCity.id.getId DPayment.DRIVER_WALLET_TRANSACTION Nothing limit (Just offset)
  items <- forM requests $ \pr -> do
    mbTransfer <- QTransfer.findByReference WalletFinance.walletReferencePayout pr.id.getId
    pure
      ApiPayout.ParkedPayoutItem
        { payoutRequestId = pr.id.getId,
          beneficiaryId = pr.beneficiaryId,
          amount = pr.amount,
          retryCount = fromMaybe 0 pr.retryCount,
          maxRetries,
          lastFailure = pr.failureReason,
          transferId = (.id.getId) <$> mbTransfer,
          createdAt = pr.createdAt,
          updatedAt = pr.updatedAt
        }
  pure ApiPayout.ParkedPayoutListRes {items}

getPayoutPayoutOfferPayouts ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  [PayoutRequest.PayoutRequestStatus] ->
  Environment.Flow ApiPayout.OfferPayoutListRes
getPayoutPayoutOfferPayouts merchantShortId opCity mbLimit mbOffset mbPhoneNumber mbRideShortId _mbRequestorId statuses = do
  (merchant, merchantOpCity, _) <- resolveMerchantOpCityAndTz merchantShortId opCity
  let limit = max 0 (min 100 (fromMaybe 20 mbLimit))
      offset = max 0 (fromMaybe 0 mbOffset)
  mbPayee <- forM (mfilter (not . T.null) (T.strip <$> mbPhoneNumber)) (findPayeeByPhone merchant)
  mbRideBookingId <- forM (mfilter (not . T.null) (T.strip <$> mbRideShortId)) (findRideBookingIdInCity merchantOpCity.id)
  requests <- case (mbPayee, mbRideBookingId) of
    (Just Nothing, _) -> pure []
    (_, Just Nothing) -> pure []
    _ -> QPayoutRequestExtra.findOfferPayoutsByStatusInCity merchantOpCity.id.getId statuses (join mbPayee) (join mbRideBookingId) limit offset
  let bookingIds = mapMaybe (.entityRefId) requests
  rides <- if null bookingIds then pure [] else QR.findRidesByBookingId (map Id.Id bookingIds)
  beneficiaries <- if null requests then pure [] else QPerson.getDriversByIdIn (map (Id.Id . (.beneficiaryId)) requests)
  let rideByBookingId = Map.fromList [(ride.bookingId.getId, ride) | ride <- rides]
      nameByPersonId = Map.fromList [(person.id.getId, person.firstName) | person <- beneficiaries]
      toItem pr =
        let mbRide = pr.entityRefId >>= (`Map.lookup` rideByBookingId)
         in ApiPayout.OfferPayoutItem
              { payoutRequestId = pr.id.getId,
                beneficiaryId = pr.beneficiaryId,
                beneficiaryName = Map.lookup pr.beneficiaryId nameByPersonId,
                amount = pr.amount,
                bookingId = pr.entityRefId,
                rideId = (.id.getId) <$> mbRide,
                rideShortId = (.shortId.getShortId) <$> mbRide,
                createdAt = pr.createdAt,
                failureReason = textAsReceived <$> pr.failureReason
              }
  pure ApiPayout.OfferPayoutListRes {items = map toItem requests}

-- | The person with this phone number, with or without +91 or 91; Nothing when it is not a phone number or no one has it.
findPayeeByPhone :: Domain.Types.Merchant.Merchant -> Text -> Environment.Flow (Maybe Text)
findPayeeByPhone merchant phoneNumber = do
  let digits = T.dropWhile (== '+') (T.filter (`notElem` [' ', '-']) phoneNumber)
      phone = if T.length digits == 12 && "91" `T.isPrefixOf` digits then T.drop 2 digits else digits
  if T.length phone == 10 && T.all isDigit phone
    then do
      phoneHash <- getDbHash phone
      fmap (.id.getId) <$> QPerson.findByMobileNumberAndMerchant phoneHash merchant.id
    else pure Nothing

-- | The booking of the ride with this short id; Nothing when no ride in this city has it.
findRideBookingIdInCity :: Id.Id DMOC.MerchantOperatingCity -> Text -> Environment.Flow (Maybe Text)
findRideBookingIdInCity merchantOpCityId rideShortId = do
  mbRide <- QR.findByShortId (Id.ShortId rideShortId)
  pure $ (.bookingId.getId) <$> mfilter ((== merchantOpCityId) . (.merchantOperatingCityId)) mbRide

-- | Sends a payout waiting for approval: exactly its ledger entry, fee waived, to the wallet owner.
postPayoutPayoutApprove ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id.Id PayoutRequest.PayoutRequest ->
  Maybe Text ->
  Environment.Flow APISuccess
postPayoutPayoutApprove merchantShortId opCity payoutRequestId mbRequestorId = do
  (merchant, merchantOpCity, _) <- resolveMerchantOpCityAndTz merchantShortId opCity
  payoutRequest <- QPayoutRequest.findById payoutRequestId >>= fromMaybeM (InvalidRequest "Payout request not found")
  unless (payoutRequest.merchantOperatingCityId == merchantOpCity.id.getId) $
    throwError (InvalidRequest "Payout request belongs to another city")
  logInfo $ "Approving payout request " <> payoutRequestId.getId <> " by " <> fromMaybe "unknown" mbRequestorId
  ctx <- WalletPayout.loadPayoutContext (Just (Id.Id payoutRequest.beneficiaryId)) merchant.id merchantOpCity.id
  WalletPayout.ensurePayoutsEnabled ctx
  -- Resolved before the payout so a missing route or UPI id changes nothing.
  (payoutServiceFlow, _, _) <- TP.getCreatePayoutServiceFlow (TP.SubscriptionConfigOption PREPAID_SUBSCRIPTION) DEMSC.PayoutService ctx.person.clientSdkVersion ctx.person.merchantOperatingCityId ctx.person.id
  when (payoutServiceFlow == IPayout.JuspayFlow && isNothing ctx.payoutVpa) $
    throwError (InvalidRequest "The driver has no payout UPI id")
  runInstantPayout
    ctx
    WalletPayout.WalletPayoutParams
      { payoutType = PayoutRequest.ADHOC,
        mbMinimumPayoutOverride = Nothing,
        throwOnBelowMinimum = True,
        mbEntryPayout = Just WalletPayout.EntryPayout {payoutRequest}
      }
  -- A payout that was refused or failed on sending answers with the reason, not Success.
  sent <- QPayoutRequest.findById payoutRequestId >>= fromMaybeM (InvalidRequest "Payout request not found")
  when (sent.status `elem` [PayoutRequest.AUTO_PAY_FAILED, PayoutRequest.FAILED, PayoutRequest.CANCELLED]) $
    throwError (InvalidRequest $ "The payout failed: " <> fromMaybe "no reason given" sent.failureReason)
  when (sent.status == PayoutRequest.APPROVAL_PENDING) $
    throwError (InvalidRequest "The payout was not sent")
  pure Success

postPayoutPayoutReject ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Id.Id PayoutRequest.PayoutRequest ->
  Maybe Text ->
  PayoutTypes.PayoutCancelReq ->
  Environment.Flow APISuccess
postPayoutPayoutReject merchantShortId opCity payoutRequestId mbRequestorId req = do
  (_, merchantOpCity, _) <- resolveMerchantOpCityAndTz merchantShortId opCity
  payoutRequest <- QPayoutRequest.findById payoutRequestId >>= fromMaybeM (InvalidRequest "Payout request not found")
  unless (payoutRequest.merchantOperatingCityId == merchantOpCity.id.getId) $
    throwError (InvalidRequest "Payout request belongs to another city")
  when (T.null (T.strip req.reason)) $
    throwError (InvalidRequest "A reason is required")
  logInfo $ "Rejecting payout request " <> payoutRequestId.getId <> " by " <> fromMaybe "unknown" mbRequestorId
  OfferPayout.rejectOfferPayout payoutRequest req.reason
  pure Success

-- | Only driver wallet payouts can be settled by hand here; inbound topups and refunds are listed for
--   visibility but settle through their own flows, and HDFC bulk payouts end only through their batch.
isResolvableTransfer :: DT.Transfer -> Bool
isResolvableTransfer t = t.direction == DT.OUTBOUND && t.referenceType == WalletFinance.walletReferencePayout && t.railKey /= Just DT.HDFC_BULK

-- | Act on a parked wallet payout: ask the partner again, or record ops' decision that it was paid or not.
--   A decision closes the payout order (who and why) and runs the same settlement as a partner status.
postPayoutTransferResolve ::
  Id.ShortId Domain.Types.Merchant.Merchant ->
  Kernel.Types.Beckn.Context.City ->
  Text ->
  Maybe Text ->
  ApiPayout.TransferResolveReq ->
  Environment.Flow ApiPayout.TransferResolveRes
postPayoutTransferResolve merchantShortId opCity transferId mbRequestorId req = do
  (merchant, merchantOpCity, _) <- resolveMerchantOpCityAndTz merchantShortId opCity
  let reason = T.strip req.reason
      actor = fromMaybe "unknown" mbRequestorId
  when (req.action /= ApiPayout.RECHECK && T.null reason) $
    throwError (InvalidRequest "reason is required: say why this transfer is being resolved")
  -- One decision at a time per transfer: a double click must not settle twice.
  Redis.withWaitAndLockRedisWithTimeout ("PayoutTransferResolve:" <> transferId) 60 10 50000 $ do
    transfer <- TransferReview.loadParkedTransfer merchant.id.getId merchantOpCity.id.getId transferId
    unless (isResolvableTransfer transfer) $
      throwError (InvalidRequest "Only driver wallet payouts can be resolved here")
    order <- payoutOrderOf transfer
    -- HDFC bulk orders belong to their batch: only the batch check and the hold release can end them.
    when (isJust order.batchId) $
      throwError (InvalidRequest "This payout is part of a bulk batch: use the batch re-check or the release-hold action instead")
    logInfo $ "Parked transfer " <> transferId <> " " <> show req.action <> " by " <> actor <> ": " <> reason
    payoutRequest <- QPayoutRequest.findById (Id.Id transfer.referenceId) >>= fromMaybeM (InvalidRequest ("Payout request not found: " <> transfer.referenceId))
    let ledgerTransferMade = PayoutRetry.stripeLedgerTransferMade transfer payoutRequest order
    case req.action of
      ApiPayout.RECHECK -> void $ UIPayout.refreshPayoutOrderWithSettlement order
      ApiPayout.MARK_SUCCEEDED -> decide merchant merchantOpCity order TransferReview.ManualSucceeded actor reason
      ApiPayout.MARK_FAILED -> do
        when ledgerTransferMade $
          throwError (InvalidRequest "The Stripe ledger transfer for this payout already went through, so its money can't be given back: use RETRY_PAYOUT, or MARK_SUCCEEDED if it was paid by hand")
        decide merchant merchantOpCity order TransferReview.ManualFailed actor reason
      ApiPayout.RETRY_PAYOUT -> do
        unless ledgerTransferMade $
          throwError (InvalidRequest "RETRY_PAYOUT is only for Stripe payouts whose ledger transfer went through: use RECHECK, MARK_SUCCEEDED or MARK_FAILED")
        QTransferExtra.updateStatusById DT.IN_FLIGHT Nothing Nothing transfer.id
        QTransferExtra.clearLastErrorById transfer.id
        PayoutRetry.retryPayoutNow WalletPayout.walletPayoutRetryHandle ("Retried by " <> actor <> ": " <> reason) payoutRequest
  after <- QTransfer.findById (Id.Id transferId)
  let status = maybe "UNKNOWN" (show . (.status)) after
  pure
    ApiPayout.TransferResolveRes
      { transferId,
        status,
        message =
          if fmap (.status) after == Just DT.NEEDS_REVIEW
            then
              if req.action == ApiPayout.RECHECK
                then "Still awaiting review: the partner has not given a final answer yet. Decide by hand or re-check later."
                else "Still awaiting review: the order was updated but the ledger step did not finish. Check the logs and retry the same action."
            else "Transfer is now " <> status
      }
  where
    decide merchant merchantOpCity order decision actor reason
      -- The partner already said paid (a later failure or reversal parked the transfer): accepting it as paid
      -- tells the ledger directly; marking it failed is refused by 'closeOrderByDecision'.
      | isPayoutOrderSuccess order.status = do
        void $ TransferReview.closeOrderByDecision order decision actor reason
        UIPayout.settleWalletPayoutAcceptedAsPaid merchantOpCity.id order
      | otherwise = do
        let payoutStatus = case decision of
              TransferReview.ManualSucceeded -> Payout.SUCCESS
              TransferReview.ManualFailed -> Payout.FAILURE
        -- The order is closed inside the settlement, under the wallet lock and after its own "already
        -- paid" check, so a partner webhook that lands first wins and this decision is refused.
        UIPayout.payoutSettlementAction merchant.id merchantOpCity.id payoutStatus order.amount.amount order.orderId $
          \orderId _ _ -> (,orderId) <$> TransferReview.closeOrderByDecision order decision actor reason
    payoutOrderOf transfer = do
      mbRequest <- QPayoutRequest.findById (Id.Id transfer.referenceId)
      mbByRail <- maybe (pure Nothing) QPayoutOrder.findByOrderId transfer.railOrderId
      mbByRequest <- case mbRequest >>= (.payoutTransactionId) of
        Just orderDbId -> QPayoutOrder.findById (Id.Id orderDbId)
        Nothing -> pure Nothing
      fromMaybeM (InvalidRequest "No payout order exists for this transfer, so there is nothing to settle against") (mbByRail <|> mbByRequest)
