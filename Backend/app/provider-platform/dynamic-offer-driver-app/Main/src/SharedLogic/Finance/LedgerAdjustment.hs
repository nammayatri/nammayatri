module SharedLogic.Finance.LedgerAdjustment
  ( ledgerAdjustmentSubmit,
    ledgerAdjustmentList,
    ledgerAdjustmentApproveAndPost,
    ledgerAdjustmentReject,
    ledgerAdjustmentLockKey,
    mkAdminName,
  )
where

import qualified API.Types.ProviderPlatform.Management.Endpoints.FinanceManagement as API
import qualified AWS.S3 as S3
import Control.Applicative ((<|>))
import qualified Dashboard.Common
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.List (sortOn)
import qualified Data.Ord
import qualified Data.Text as T
import Data.Time.Clock (utctDay)
import qualified Domain.Action.UI.DriverOnboarding.Image as Image
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.CancellationDuesDetails as Fields
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DriverPanCard as DPanCard
import Domain.Types.FinancialYear (financialYearOf)
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.LedgerAdjustmentRequest as DLA
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.TransporterConfig as DTC
import Environment
import EulerHS.Types (base64Decode)
import Kernel.Beam.Functions as B
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance as Finance
import Lib.Finance.Audit.Interface (AuditInput (..))
import qualified Lib.Finance.Audit.Service as Audit
import Lib.Finance.Balance (withOwnerLock)
import qualified Lib.Finance.Domain.Types.AuditEntry as AuditDomain
import qualified Lib.Finance.Domain.Types.DirectTaxTransaction as DirectTax
import qualified Lib.Finance.Domain.Types.FinanceTdsReimbursementInvoiceMapping as DTdsMap
import qualified Lib.Finance.Domain.Types.FinanceTdsReimbursementRequest as DTdsReq
import qualified Lib.Finance.Domain.Types.Invoice as FinanceInvoice
import qualified Lib.Finance.Domain.Types.LedgerEntry as DLE
import qualified Lib.Finance.FinanceM as FinanceCtx (FinanceCtx (..))
import qualified Lib.Finance.Storage.Queries.FinanceTdsReimbursementInvoiceMapping as QTdsMap
import qualified Lib.Finance.Storage.Queries.FinanceTdsReimbursementRequest as QTdsReq
import qualified Lib.Finance.Storage.Queries.LedgerEntry as QLedgerEntry
import qualified Lib.Payment.Domain.Types.PayoutRequest as DPayoutRequest
import qualified Lib.Payment.Storage.Queries.PayoutRequest as QPayoutRequest
import qualified SharedLogic.DriverFyEarnings as SDFE
import qualified SharedLogic.DriverOnboarding.DocumentRead as SDocRead
import qualified SharedLogic.FareCalculator as SFC
import SharedLogic.Finance.LedgerAdjustmentCast
import qualified SharedLogic.Finance.PostActions as PostActions
import qualified SharedLogic.Finance.Prepaid as FinancePrepaid
import qualified SharedLogic.Finance.TdsReimbursement as TdsReimbursement
import qualified SharedLogic.Finance.Wallet as Wallet
import qualified SharedLogic.Merchant as SMerchant
import Storage.Beam.IncentiveJourney ()
import qualified Storage.Beam.LedgerAdjustmentRequest as BeamLA
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.CancellationDuesDetails as QCDD
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.FareParameters as QFareParams
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Image as QImage
import qualified Storage.Queries.LedgerAdjustmentRequest as QLedgerAdjustmentRequest
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields

mkAdminName :: Text -> Maybe DP.Person -> Text
mkAdminName requestorName = \case
  Nothing -> requestorName
  Just person ->
    person.firstName
      <> maybe "" (" " <>) person.middleName
      <> maybe "" (" " <>) person.lastName

--------------------------------------------------------------------------------
-- Supporting document (maker)
--------------------------------------------------------------------------------

-- | Largest supporting document a maker can send with an adjustment.
maxLedgerAdjustmentDocumentBytes :: Int
maxLedgerAdjustmentDocumentBytes = 2 * 1024 * 1024

-- | A supporting document that passed the checks and is ready to be stored.
data LedgerAdjustmentDocument = LedgerAdjustmentDocument
  { base64Content :: Text,
    storedExtension :: Text
  }

hasSupportingDocument :: API.SubmitLedgerAdjustmentReq -> Bool
hasSupportingDocument req = isJust req.documentId || isJust req.documentBase64

validateLedgerAdjustmentDocument :: DTC.TransporterConfig -> Text -> Maybe Text -> Flow LedgerAdjustmentDocument
validateLedgerAdjustmentDocument transporterConfig documentBase64 mbFileExtension = do
  content <- base64Decode documentBase64 & fromMaybeM (InvalidRequest "Failed to decode the supporting document")
  when (BS.length content > maxLedgerAdjustmentDocumentBytes) $
    throwError (InvalidRequest "The supporting document must be 2 MB or smaller")
  let enforceFileTypeCheck = fromMaybe False transporterConfig.enforceUploadFileTypeCheck
  mbFileType <- Image.validateUploadedFileType enforceFileTypeCheck DVC.LedgerAdjustmentProof content mbFileExtension
  pure
    LedgerAdjustmentDocument
      { base64Content = documentBase64,
        storedExtension = Image.resolveStoredExtension enforceFileTypeCheck mbFileType mbFileExtension
      }

storeLedgerAdjustmentDocument :: DMOC.MerchantOperatingCity -> Id DP.Person -> LedgerAdjustmentDocument -> Flow (Id DImage.Image)
storeLedgerAdjustmentDocument merchantOpCity personId document = do
  documentPath <- Image.createPath personId.getId merchantOpCity.merchantId.getId DVC.LedgerAdjustmentProof document.storedExtension
  s3Result <-
    withTryCatch "S3:put:ledgerAdjustmentDocument" $
      Redis.withWaitAndLockRedis (Image.imageS3Lock documentPath) 5 50000 $
        S3.put (T.unpack documentPath) document.base64Content
  case s3Result of
    Left err -> do
      logError $ "Ledger adjustment document upload to S3 failed: " <> show err
      throwError $ InternalError "Document upload failed. Please try again"
    Right _ -> pure ()
  image <- Image.mkImage personId merchantOpCity.merchantId (Just merchantOpCity.id) documentPath DVC.LedgerAdjustmentProof Nothing Nothing Nothing Nothing
  QImage.create image
  pure image.id

--------------------------------------------------------------------------------
-- Submit (maker)
--------------------------------------------------------------------------------

ledgerAdjustmentSubmit ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Text ->
  API.SubmitLedgerAdjustmentReq ->
  Flow APISuccess
ledgerAdjustmentSubmit merchantShortId opCity requestorId requestorName req = do
  adjustmentRequestId <- generateGUID
  let personId = cast @Dashboard.Common.Person @DP.Person req.personId
      category = castAdjustmentCategory req.category
      direction = castAdjustmentDirection req.direction
      lockKey = ledgerAdjustmentLockKey req.referenceId adjustmentRequestId
      h = categoryHandlers category -- Per-category handler
  when (isJust req.documentId && isJust req.documentBase64) $
    throwError (InvalidRequest "Send either documentId or documentBase64, not both")
  withLedgerAdjustmentLock lockKey $ do
    whenJust req.referenceId $ \referenceId -> do
      mbExisting <-
        QLedgerAdjustmentRequest.findByReferenceIdAndStatuses
          (Just referenceId)
          [DLA.PENDING_APPROVAL, DLA.POSTED] -- except REJECTED, DLA.POST_FAILED
      whenJust mbExisting $ \_ ->
        throwError (LedgerAdjustmentAlreadyExists referenceId)

    merchant <- SMerchant.findMerchantByShortId merchantShortId
    merchantOpCity <-
      CQMOC.findByMerchantIdAndCity merchant.id opCity
        >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)

    person <- B.runInReplica $ QP.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
    unless (person.merchantOperatingCityId == merchantOpCity.id) $
      throwError (PersonDoesNotExist personId.getId)

    when (req.amount.amount <= 0) $
      throwError (InvalidRequest "Amount should be positive. Use Credit direction to increase wallet balance, Debit to reduce")
    unless (req.amount.currency == merchantOpCity.currency) $
      throwError (InvalidRequest "Invalid currency")

    unless (h.expectedDirection == direction) $
      throwError (InvalidRequest $ "Category " <> show category <> " does not match direction " <> show direction)

    transporterConfig <-
      getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
        >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)

    -- Common wallet gate for all ledger adjustments (category-specific checks below).
    let isPrepaidSubscriptionAndWalletEnabled = fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled
    unless (isPrepaidSubscriptionAndWalletEnabled || transporterConfig.driverWalletConfig.enableDriverWallet) $
      throwError (InvalidRequest "Wallet is not enabled for this merchant")

    let mbDocumentId = cast @Dashboard.Common.Image @DImage.Image <$> req.documentId
    whenJust mbDocumentId $ \documentId -> do
      image <- QImage.findById documentId >>= fromMaybeM (ImageNotFound documentId.getId)
      unless (image.merchantId == merchant.id) $ throwError (ImageNotFound documentId.getId)
      whenJust image.merchantOperatingCityId \imageMerchantOperatingCityId -> do
        unless (imageMerchantOperatingCityId == merchantOpCity.id) $ throwError (ImageNotFound documentId.getId)
    mbDocument <- forM req.documentBase64 $ \documentBase64 ->
      validateLedgerAdjustmentDocument transporterConfig documentBase64 req.documentFileExtension

    -- Per-category domain validation (ride/payout/TDS/etc.).
    h.validateCategory merchantOpCity transporterConfig personId direction req

    mbStoredDocumentId <- forM mbDocument $ storeLedgerAdjustmentDocument merchantOpCity personId
    mbAdminMaker <- QP.findById (Id @DP.Person requestorId)
    let adminMakerName = mkAdminName requestorName mbAdminMaker
    adjustmentRequest <-
      buildLedgerAdjustmentRequest
        adjustmentRequestId
        merchantOpCity
        personId
        category
        direction
        (Id @DP.Person requestorId)
        adminMakerName
        (mbStoredDocumentId <|> mbDocumentId)
        req
    QLedgerAdjustmentRequest.create adjustmentRequest
    logLedgerAdjustmentAudit AuditDomain.Created Nothing adjustmentRequest
    h.submitSideEffect adjustmentRequest
  pure Success

--------------------------------------------------------------------------------
-- Category handlers
--------------------------------------------------------------------------------

-- | Per-category dispatch: expected direction, submit-time validation, submit-time
--   side effect, checker post action and reject side effect, all defined in one
--   place per category.
data CategoryHandlers = CategoryHandlers
  { expectedDirection :: DLA.AdjustmentDirection,
    validateCategory :: ValidateLedgerAdjustment,
    submitSideEffect :: SubmitLedgerAdjustmentSideEffect,
    postCategory :: PostLedgerAdjustment,
    rejectSideEffect :: RejectLedgerAdjustmentSideEffect
  }

-- | Category-specific validate ledger adjustment action
type ValidateLedgerAdjustment =
  DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  Id DP.Person ->
  DLA.AdjustmentDirection ->
  API.SubmitLedgerAdjustmentReq ->
  Flow ()

-- | Category-specific side effect after maker submit (request already created).
type SubmitLedgerAdjustmentSideEffect = DLA.LedgerAdjustmentRequest -> Flow ()

-- | Category-specific post ledger adjustment action
type PostLedgerAdjustment = DTC.TransporterConfig -> Id DP.Person -> Text -> DLA.LedgerAdjustmentRequest -> Flow (Maybe (Id DLE.LedgerEntry))

-- | Category-specific side effects after checker reject (mirror of ledgerAdjustmentPostAction).
--   Does not reverse ledger / wallet — only optional domain sync.
type RejectLedgerAdjustmentSideEffect = Id DP.Person -> Text -> DLA.LedgerAdjustmentRequest -> Flow ()

categoryHandlers :: DLA.AdjustmentCategory -> CategoryHandlers
categoryHandlers category = case category of
  DLA.RideRelatedCredit -> mkCategoryHandlers DLA.Credit validateRideRelated postRideRelatedAdjustment
  DLA.RideRelatedDebit -> mkCategoryHandlers DLA.Debit validateRideRelated postRideRelatedAdjustment
  DLA.PayoutRelatedCredit -> mkCategoryHandlers DLA.Credit validatePayoutRelated postPayoutRelatedAdjustment
  DLA.PayoutRelatedDebit -> mkCategoryHandlers DLA.Debit validatePayoutRelated postPayoutRelatedAdjustment
  DLA.TdsReimbursementCredit ->
    CategoryHandlers
      { expectedDirection = DLA.Credit,
        validateCategory = validateTdsReimbursement,
        submitSideEffect = tdsReimbursementSubmitSideEffect,
        postCategory = postTdsReimbursementAdjustment,
        rejectSideEffect = rejectTdsReimbursementSideEffect
      }
  -- Debit kept in enum for chart symmetry; FO cert reimbursement is Credit-only for now.
  -- On reject there is no domain sync either.
  DLA.TdsReimbursementDebit ->
    mkCategoryHandlers
      DLA.Debit
      (\_ _ _ _ _ -> throwError $ LedgerAdjustmentCategoryNotSupported (show category))
      (\_transporterConfig _checkerId _adminCheckerName adjustmentRequest -> unsupportedLedgerAdjustmentCategory adjustmentRequest)
  DLA.IncentiveCredit -> mkCategoryHandlers DLA.Credit validateIncentive postIncentiveAdjustment
  DLA.IncentiveDebit -> mkCategoryHandlers DLA.Debit validateIncentive postIncentiveAdjustment
  DLA.MiscellaneousCredit -> mkCategoryHandlers DLA.Credit validateMiscellaneous postMiscellaneousAdjustment
  DLA.MiscellaneousDebit -> mkCategoryHandlers DLA.Debit validateMiscellaneous postMiscellaneousAdjustment
  DLA.TdsDeductionDebit -> mkCategoryHandlers DLA.Debit validateTdsDeduction postTdsDeductionAdjustment
  where
    validateRideRelated _merchantOpCity = validateRideRelatedAdjustment
    validatePayoutRelated merchantOpCity _transporterConfig = validatePayoutRelatedAdjustment merchantOpCity
    validateTdsReimbursement merchantOpCity _transporterConfig = validateTdsReimbursementAdjustment merchantOpCity
    validateIncentive _merchantOpCity _transporterConfig = validateIncentiveAdjustment
    validateMiscellaneous _merchantOpCity _transporterConfig = validateMiscellaneousAdjustment
    validateTdsDeduction _merchantOpCity transporterConfig personId _direction = validateTdsDeductionAdjustment transporterConfig personId

mkCategoryHandlers ::
  DLA.AdjustmentDirection ->
  ValidateLedgerAdjustment ->
  PostLedgerAdjustment ->
  CategoryHandlers
mkCategoryHandlers expectedDirection validateCategory postCategory =
  CategoryHandlers
    { expectedDirection,
      validateCategory,
      submitSideEffect = noopSubmitSideEffect,
      postCategory,
      rejectSideEffect = noopRejectSideEffect
    }

noopSubmitSideEffect :: SubmitLedgerAdjustmentSideEffect
noopSubmitSideEffect _ = pure ()

--------------------------------------------------------------------------------
-- Category validation
--------------------------------------------------------------------------------

validateReferenceType :: MonadFlow m => API.SubmitLedgerAdjustmentReq -> [Text] -> m ()
validateReferenceType req allowedReferenceTypes =
  unless (req.referenceType `elem` allowedReferenceTypes) $
    throwError $
      LedgerAdjustmentReferenceTypeNotSupported (show req.category) req.referenceType allowedReferenceTypes

-- | Ride-related checks (referenceId = bookingId).
validateRideRelatedAdjustment ::
  DTC.TransporterConfig ->
  Id DP.Person ->
  DLA.AdjustmentDirection ->
  API.SubmitLedgerAdjustmentReq ->
  Flow ()
validateRideRelatedAdjustment transporterConfig personId direction req = do
  referenceId <- req.referenceId & fromMaybeM (InvalidRequest "Reference id required for RideRelated adjustments")
  let rideRelatedReferenceTypes =
        [ Wallet.walletReferenceBaseRide,
          Wallet.walletReferenceDriverCancellationCharges,
          Wallet.walletReferenceCustomerCancellationCharges
        ]
  validateReferenceType req rideRelatedReferenceTypes

  booking <- QBooking.findById (Id @DBooking.Booking referenceId) >>= fromMaybeM (BookingDoesNotExist referenceId)
  unless (req.amount.currency == booking.currency) $
    throwError (InvalidRequest "Invalid currency")

  if
      | req.referenceType == Wallet.walletReferenceBaseRide ->
        validateBaseRideAdjustment personId direction booking req
      | req.referenceType == Wallet.walletReferenceDriverCancellationCharges ->
        validateCancellationAdjustment True transporterConfig direction req.amount.amount personId booking
      | req.referenceType == Wallet.walletReferenceCustomerCancellationCharges ->
        validateCancellationAdjustment False transporterConfig direction req.amount.amount personId booking
      | otherwise ->
        throwError (LedgerAdjustmentReferenceTypeNotSupported (show req.category) req.referenceType rideRelatedReferenceTypes)

-- | BaseRide: booking COMPLETED; debit capped by ride base fare (totalFare - gst - toll - parking).
validateBaseRideAdjustment ::
  Id DP.Person ->
  DLA.AdjustmentDirection ->
  DBooking.Booking ->
  API.SubmitLedgerAdjustmentReq ->
  Flow ()
validateBaseRideAdjustment personId direction booking req = do
  unless (booking.status == DBooking.COMPLETED) $
    throwError (BookingInvalidStatus "Booking should be COMPLETED")

  ride <- QRide.findOneByBookingId booking.id >>= fromMaybeM (RideDoesNotExist booking.id.getId)
  financeOwnerId <- fromMaybe ride.driverId <$> QFDA.resolveFinanceFleetOwner ride.driverId ride.fleetOwnerId
  unless (financeOwnerId == personId) $
    throwError (InvalidRequest "Invalid personId")

  when (direction == DLA.Debit) $ do
    totalFare <- ride.fare & fromMaybeM (InvalidRequest "Ride fare is not present.")
    fareParams <- case ride.fareParametersId of
      Just fareParametersId | fareParametersId /= booking.fareParams.id -> do
        B.runInReplica $ QFareParams.findById fareParametersId >>= fromMaybeM (FareParametersNotFound fareParametersId.getId)
      _ -> pure booking.fareParams
    let baseFare = SFC.netRideFare fareParams totalFare
    when (req.amount.amount > baseFare) $
      throwError (InvalidRequest $ "Could not debit more than ride base fare: " <> show baseFare)

-- | Cancellation charges: booking CANCELLED.
validateCancellationAdjustment ::
  Bool ->
  DTC.TransporterConfig ->
  DLA.AdjustmentDirection ->
  HighPrecMoney ->
  Id DP.Person ->
  DBooking.Booking ->
  Flow ()
validateCancellationAdjustment isDriverCancellation _transporterConfig direction amount personId booking = do
  unless (booking.status == DBooking.CANCELLED) $
    throwError (BookingInvalidStatus "Booking should be CANCELLED")
  ride <- QRide.findOneByBookingId booking.id >>= fromMaybeM (RideDoesNotExist booking.id.getId)
  financeOwnerId <- fromMaybe ride.driverId <$> QFDA.resolveFinanceFleetOwner ride.driverId ride.fleetOwnerId
  unless (financeOwnerId == personId) $
    throwError (InvalidRequest "Invalid personId")
  if isDriverCancellation
    then do
      maxAmount <- ride.driverCancellationPenaltyAmount & fromMaybeM (InvalidRequest "Driver cancellation penalty amount is not present.")
      -- Credit increases driver balance and reduces driver penalty (vice versa for Debit).
      when (direction == DLA.Credit && amount > maxAmount) $
        throwError (InvalidRequest "Could not credit more than cancellation penalty amount")
    else do
      maxAmountWithGst <- ride.cancellationChargesOnCancel & fromMaybeM (InvalidRequest "User cancellation amount is not present.")
      mbCancellationDuesDetails <- QCDD.findByRideId ride.id
      let maxAmountExcludingGst = maxAmountWithGst - fromMaybe 0 (mbCancellationDuesDetails >>= (.cancellationFeeTax))
      when (direction == DLA.Debit && amount > maxAmountExcludingGst) $
        throwError (InvalidRequest $ "Could not debit more than cancellation charges, exluding gst: " <> show maxAmountExcludingGst)

-- | Payout-related checks.
--   referenceId = payoutRequestId; referenceType = "WalletPayout".
validatePayoutRelatedAdjustment ::
  DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  DLA.AdjustmentDirection ->
  API.SubmitLedgerAdjustmentReq ->
  Flow ()
validatePayoutRelatedAdjustment merchantOpCity personId direction req = do
  let payoutRelatedReferenceTypes = [Wallet.walletReferencePayout]
  validateReferenceType req payoutRelatedReferenceTypes
  referenceId <-
    req.referenceId
      & fromMaybeM (InvalidRequest "Reference id required for PayoutRelated adjustments")
  payoutRequest <-
    QPayoutRequest.findById (Id @DPayoutRequest.PayoutRequest referenceId)
      >>= fromMaybeM (InvalidRequest "Payout request does not exist")
  unless
    ( payoutRequest.merchantId == merchantOpCity.merchantId.getId
        && payoutRequest.merchantOperatingCityId == merchantOpCity.id.getId
    )
    $ throwError (InvalidRequest "Payout request does not exist")
  unless (payoutRequest.beneficiaryId == personId.getId) $
    throwError (InvalidRequest "Invalid personId")

  validatePayoutRequestStatus payoutRequest

  payoutAmount <-
    payoutRequest.amount
      & fromMaybeM (InvalidRequest "Payout request amount is not present.")
  when (direction == DLA.Debit && req.amount.amount > payoutAmount) $
    throwError (InvalidRequest $ "Could not adjust more than payout amount: " <> show payoutAmount)

validatePayoutRequestStatus :: DPayoutRequest.PayoutRequest -> Flow ()
validatePayoutRequestStatus payoutRequest = do
  -- Protected statuses are the same ones that the payout system treats as
  -- "not safely mutable" after the payout is effectively credited/cashed.
  let allowedStatuses =
        [ DPayoutRequest.CREDITED,
          DPayoutRequest.CASH_PAID,
          DPayoutRequest.CASH_PENDING
        ]
  unless (payoutRequest.status `elem` allowedStatuses) $
    throwError $
      InvalidRequest $
        "Invalid payout request status for PayoutRelated adjustments. Allowed: "
          <> T.intercalate ", " (map show allowedStatuses)
          <> "; got: "
          <> show payoutRequest.status

-- | Incentive checks.
--   referenceId = rideId; referenceType = "WalletIncentive".
--   Debit additionally caps amount by the latest WalletIncentive ledger entry.
validateIncentiveAdjustment ::
  Id DP.Person ->
  DLA.AdjustmentDirection ->
  API.SubmitLedgerAdjustmentReq ->
  Flow ()
validateIncentiveAdjustment personId direction req = do
  referenceId <- req.referenceId & fromMaybeM (InvalidRequest "Reference id required for Incentive adjustments")
  let incentiveReferenceTypes = [Wallet.walletReferenceWalletIncentive]
  validateReferenceType req incentiveReferenceTypes

  ride <- QRide.findById (Id @DRide.Ride referenceId) >>= fromMaybeM (RideDoesNotExist referenceId)
  unless (req.amount.currency == ride.currency) $
    throwError (InvalidRequest "Invalid currency")
  financeOwnerId <- fromMaybe ride.driverId <$> QFDA.resolveFinanceFleetOwner ride.driverId ride.fleetOwnerId
  unless (financeOwnerId == personId) $
    throwError (InvalidRequest "Invalid personId")
  unless (ride.status == DRide.COMPLETED) $
    throwError (RideInvalidStatus "Ride should be COMPLETED")

  mbLedgerEntry <-
    listToMaybe . sortOn (Data.Ord.Down . (.createdAt))
      <$> QLedgerEntry.findByReference Wallet.walletReferenceWalletIncentive referenceId
  ledgerEntry <- mbLedgerEntry & fromMaybeM (InvalidRequest "Ledger entry does not exist")
  when (direction == DLA.Debit && req.amount.amount > ledgerEntry.amount) $
    throwError (InvalidRequest $ "Could not debit more than incentives amount: " <> show ledgerEntry.amount)

-- | Catch-all adjustments: require description and/or supporting document for audit.
validateMiscellaneousAdjustment ::
  Id DP.Person ->
  DLA.AdjustmentDirection ->
  API.SubmitLedgerAdjustmentReq ->
  Flow ()
validateMiscellaneousAdjustment personId direction req = do
  when (T.null $ T.strip req.referenceType) $
    throwError (InvalidRequest "Reference type required for Miscellaneous adjustments")

  let hasDescription = maybe False (not . T.null . T.strip) req.description
  unless (hasDescription || hasSupportingDocument req) $
    throwError (InvalidRequest "Miscellaneous adjustments require a description or a supporting document")

  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  unless (person.role `elem` [DP.DRIVER, DP.FLEET_OWNER, DP.FLEET_BUSINESS]) $
    throwError (InvalidRequest "Miscellaneous adjustments are only supported for drivers and fleet owners")

  when (direction == DLA.Debit) $
    validateWalletDebitAmountForPerson person req.amount.amount

-- | TDS reimbursement Credit: referenceType = "TDSReimbursement", referenceId = TDS request id.
--   Payable = frozen Σ tdsCreditReceivable from WS8 submit (not certAmount / Σ tdsAmount).
--   Amount must match payable exactly (±1). TdsReimbursementDebit is unsupported.
validateTdsReimbursementAdjustment ::
  DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  DLA.AdjustmentDirection ->
  API.SubmitLedgerAdjustmentReq ->
  Flow ()
validateTdsReimbursementAdjustment merchantOpCity personId direction req = do
  let tdsReimbursementReferenceTypes = [FinancePrepaid.tdsReimbursementReferenceType]
      roundingTolerance = 1 :: HighPrecMoney
  validateReferenceType req tdsReimbursementReferenceTypes
  unless (direction == DLA.Credit) $
    throwError $ LedgerAdjustmentCategoryNotSupported (show req.category)

  referenceId <-
    req.referenceId
      & fromMaybeM (InvalidRequest "Reference id required for TdsReimbursement adjustments")

  when (isJust req.documentId) $
    throwError (InvalidRequest "Upload the finance approval as the supporting document; an existing document id is not accepted for TDS reimbursement adjustments")
  unless (isJust req.documentBase64) $
    throwError (InvalidRequest "A supporting document is required for TDS reimbursement adjustments")

  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  unless (person.role == DP.FLEET_BUSINESS) $
    throwError (InvalidRequest "TDS reimbursement adjustments are only supported for business fleet owners")

  tdsRequest <-
    QTdsReq.findByPrimaryKey (Id @DTdsReq.FinanceTdsReimbursementRequest referenceId)
      >>= fromMaybeM (InvalidRequest $ "TDS reimbursement request not found: " <> referenceId)
  unless (tdsRequest.merchantOperatingCityId == merchantOpCity.id.getId) $
    throwError (InvalidRequest $ "TDS reimbursement request not found: " <> referenceId)
  unless (tdsRequest.fleetOwnerId == personId.getId) $
    throwError (InvalidRequest "Invalid personId for TDS reimbursement request")

  void $
    assertTdsReimbursementClaimable tdsRequest referenceId $ \mappings -> do
      -- Frozen payable from WS8 submit: Σ invoice-mapping tdsCreditReceivable.
      let payableAmount = sum $ map (.tdsCreditReceivable) mappings
      when (abs (req.amount.amount - payableAmount) > roundingTolerance) $
        throwError $
          InvalidRequest $
            "TDS reimbursement Credit amount ("
              <> show req.amount.amount
              <> ") must equal payable amount Σ tdsCreditReceivable ("
              <> show payableAmount
              <> ")"

-- | Denormalize maker onto the TDS request row so the list API can filter/display without a join.
tdsReimbursementSubmitSideEffect :: SubmitLedgerAdjustmentSideEffect
tdsReimbursementSubmitSideEffect adjustmentRequest =
  whenJust adjustmentRequest.referenceId $ \referenceId ->
    QTdsReq.updateAdminMaker
      (Just adjustmentRequest.adminMakerId.getId)
      (Just adjustmentRequest.adminMakerName)
      (Id @DTdsReq.FinanceTdsReimbursementRequest referenceId)

-- | Shared PENDING / idempotency / invoice-claim checks for TDS reimbursement
--   Credit adjustments, run at submit validation and re-run at post time (TOCTOU).
--   'afterStatusCheck' runs between the PENDING check and the idempotency checks.
assertTdsReimbursementClaimable ::
  DTdsReq.FinanceTdsReimbursementRequest ->
  Text ->
  ([DTdsMap.FinanceTdsReimbursementInvoiceMapping] -> Flow ()) ->
  Flow [(DTdsMap.FinanceTdsReimbursementInvoiceMapping, FinanceInvoice.Invoice)]
assertTdsReimbursementClaimable tdsRequest referenceId afterStatusCheck = do
  unless (tdsRequest.status == DTdsReq.PENDING) $
    throwError $
      InvalidRequest $
        "TDS reimbursement request must be PENDING for Credit adjustments; got: " <> show tdsRequest.status

  mappings <- QTdsMap.findAllByRequestId tdsRequest.id
  afterStatusCheck mappings

  postedAdjustmentEntries <- getSettledTdsReimbursementAdjustmentEntries referenceId
  unless (null postedAdjustmentEntries) $
    throwError (InvalidRequest "TDS reimbursement already has a posted ledger adjustment for this request")

  mappingsWithInvoices <- TdsReimbursement.findInvoiceMappings tdsRequest.id mappings
  TdsReimbursement.assertInvoicesNotAlreadyClaimedForTdsReimbursement (Just tdsRequest.id) (snd <$> mappingsWithInvoices)
  pure mappingsWithInvoices

getSettledTdsReimbursementAdjustmentEntries :: Text -> Flow [DLE.LedgerEntry]
getSettledTdsReimbursementAdjustmentEntries referenceId = do
  entries <- QLedgerEntry.findByReference FinancePrepaid.tdsReimbursementReferenceType referenceId
  pure $
    filter
      (\entry -> entry.entryType == DLE.Adjustment && entry.status == DLE.SETTLED)
      entries

-- | Manual TDS withholding (TdsDeductionDebit).
--   Reuses ride-end threshold gating: driverStats.totalEarnings vs tdsConfig.thresholdAmount.
validateTdsDeductionAdjustment ::
  DTC.TransporterConfig ->
  Id DP.Person ->
  API.SubmitLedgerAdjustmentReq ->
  Flow ()
validateTdsDeductionAdjustment transporterConfig personId req = do
  let tdsDeductionReferenceTypes =
        [ Wallet.walletReferenceTDSDeduction,
          Wallet.walletReferenceTDSDeductionCancellation,
          Wallet.walletReferenceTDSDeductionThreshold
        ]
  validateReferenceType req tdsDeductionReferenceTypes

  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  unless (person.role `elem` [DP.DRIVER, DP.FLEET_OWNER, DP.FLEET_BUSINESS]) $
    throwError (InvalidRequest "TDS deduction is only supported for drivers and fleet owners")

  validateWalletDebitAmountForPerson person req.amount.amount

  if req.referenceType == Wallet.walletReferenceTDSDeductionThreshold
    then assertTdsThresholdDeduction transporterConfig personId person req.amount.amount
    else do
      (mbPanCard, mbEffectiveTdsRate) <- resolveEffectiveTdsRate transporterConfig personId person
      unless (maybe False (> 0) mbEffectiveTdsRate) $
        throwError (InvalidRequest "TDS rate is not configured for this person")
      assertTdsDeductionWithinThresholdCap transporterConfig personId mbPanCard mbEffectiveTdsRate req.amount.amount

assertTdsDeductionWithinThresholdCap ::
  DTC.TransporterConfig ->
  Id DP.Person ->
  Maybe DPanCard.DriverPanCard ->
  Maybe Double ->
  HighPrecMoney ->
  Flow ()
assertTdsDeductionWithinThresholdCap transporterConfig personId mbPanCard mbEffectiveTdsRate amount = do
  localNow <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  let fyStartMonth = transporterConfig.analyticsConfig.financialYearStartMonth
  cumulativeEarnings <-
    Redis.withWaitAndLockRedis (SDFE.makeFyEarningsLockKey personId.getId) 10 1000 $
      SDFE.getFyToDateNetEarnings personId (financialYearOf fyStartMonth (utctDay localNow))

  let mbThresholdAmount = Wallet.selectTds mbPanCard transporterConfig.taxConfig >>= (.thresholdAmount)
  whenJust mbThresholdAmount $ \thresh ->
    when (cumulativeEarnings <= thresh) $
      throwError $
        InvalidRequest $
          "TDS threshold not crossed yet: FY-to-date earnings "
            <> show cumulativeEarnings
            <> " <= "
            <> show thresh

  let maxTdsAmount = maxThresholdTdsDeductionAmount mbEffectiveTdsRate cumulativeEarnings mbThresholdAmount
  when (maxTdsAmount <= 0) $
    throwError (InvalidRequest "No TDS deduction is due for this person")
  when (amount > maxTdsAmount) $
    throwError (InvalidRequest $ "Could not debit more than TDS deduction amount: " <> show maxTdsAmount)

-- | Flat TDS deduction when FY earnings cross the 5L threshold.
-- Validates that the threshold is crossed. Amount is not rate-capped —
-- this is a manual admin deduction (maker-checker), capped only by wallet balance.
assertTdsThresholdDeduction ::
  DTC.TransporterConfig ->
  Id DP.Person ->
  DP.Person ->
  HighPrecMoney ->
  Flow ()
assertTdsThresholdDeduction transporterConfig personId _person _amount = do
  mbPanCard <- SDocRead.findDriverPanCard personId
  let mbThresholdAmount = Wallet.selectTds mbPanCard transporterConfig.taxConfig >>= (.thresholdAmount)
  thresholdAmount <- mbThresholdAmount & fromMaybeM (InvalidRequest "TDS threshold not configured for this merchant/driver cohort")
  localNow <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  let fyStartMonth = transporterConfig.analyticsConfig.financialYearStartMonth
  cumulativeEarnings <-
    Redis.withWaitAndLockRedis (SDFE.makeFyEarningsLockKey personId.getId) 10 1000 $
      SDFE.getFyToDateNetEarnings personId (financialYearOf fyStartMonth (utctDay localNow))
  when (cumulativeEarnings <= thresholdAmount) $
    throwError $
      InvalidRequest $
        "TDS threshold not crossed yet: FY-to-date earnings "
          <> show cumulativeEarnings
          <> " <= "
          <> show thresholdAmount

resolveEffectiveTdsRate ::
  DTC.TransporterConfig ->
  Id DP.Person ->
  DP.Person ->
  Flow (Maybe DPanCard.DriverPanCard, Maybe Double)
resolveEffectiveTdsRate transporterConfig personId person = do
  let panLinkTdsEnabled = Wallet.panAadhaarLinkTdsEnabled transporterConfig.taxConfig
      configTdsRate = (.rate) <$> transporterConfig.taxConfig.defaultTdsRate
  mbMaterializedTdsRate <- case person.role of
    DP.FLEET_OWNER -> lookupFleetOwnerTdsRate personId panLinkTdsEnabled configTdsRate
    DP.FLEET_BUSINESS -> lookupFleetOwnerTdsRate personId panLinkTdsEnabled configTdsRate
    _ -> do
      driverInfo <- QDI.findById personId >>= fromMaybeM DriverInfoNotFound
      pure $ if panLinkTdsEnabled then driverInfo.tdsRate else driverInfo.tdsRate <|> configTdsRate
  mbPanCard <- SDocRead.findDriverPanCard personId
  pure (mbPanCard, Wallet.computeEffectiveTdsRate mbPanCard mbMaterializedTdsRate transporterConfig.taxConfig)

-- | Upper bound for manual threshold TDS debit (rate × earnings above threshold).
maxThresholdTdsDeductionAmount ::
  Maybe Double ->
  HighPrecMoney ->
  Maybe HighPrecMoney ->
  HighPrecMoney
maxThresholdTdsDeductionAmount mbEffectiveTdsRate cumulative mbThresholdAmount =
  let rate = max 0 $ fromMaybe 0 mbEffectiveTdsRate
      thresh = max 0 $ fromMaybe 0 mbThresholdAmount
      excessBase = max 0 (cumulative - thresh)
   in -- applyThresholdBenefit not need here because we already checked that threshold crossed
      excessBase * realToFrac rate -- tdsRate is already decimal (0.01 = 1%)

lookupFleetOwnerTdsRate ::
  (EsqDBFlow m r, CacheFlow m r) =>
  Id DP.Person ->
  Bool ->
  Maybe Double ->
  m (Maybe Double)
lookupFleetOwnerTdsRate personId panLinkTdsEnabled configTdsRate = do
  mbFleetInfo <- QFOI.findByPrimaryKey (cast personId)
  let currentRate = mbFleetInfo >>= (.tdsRate)
  pure $ if panLinkTdsEnabled then currentRate else currentRate <|> configTdsRate

-- | Submit/post TOCTOU guard: debit amount must not exceed current wallet balance.
validateWalletDebitAmountForPerson :: DP.Person -> HighPrecMoney -> Flow ()
validateWalletDebitAmountForPerson person debitAmount =
  Wallet.validateWalletDebitAmount (Wallet.counterpartyFromRole person.role) person.id.getId debitAmount

--------------------------------------------------------------------------------
-- Builders / helpers
--------------------------------------------------------------------------------

buildLedgerAdjustmentRequest ::
  MonadFlow m =>
  Id DLA.LedgerAdjustmentRequest ->
  DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  DLA.AdjustmentCategory ->
  DLA.AdjustmentDirection ->
  Id DP.Person ->
  Text ->
  Maybe (Id DImage.Image) -> -- supporting document (stored from the request, or the documentId sent)
  API.SubmitLedgerAdjustmentReq ->
  m DLA.LedgerAdjustmentRequest
buildLedgerAdjustmentRequest adjustmentRequestId merchantOpCity personId category direction requestorId adminMakerName mbDocumentId req = do
  now <- getCurrentTime
  pure
    DLA.LedgerAdjustmentRequest
      { id = adjustmentRequestId,
        personId,
        category,
        direction,
        amount = req.amount.amount,
        currency = req.amount.currency,
        description = req.description,
        referenceType = req.referenceType,
        referenceId = req.referenceId,
        documentId = mbDocumentId,
        adminMakerId = requestorId,
        adminMakerName,
        adminCheckerId = Nothing,
        adminCheckerName = Nothing,
        status = DLA.PENDING_APPROVAL,
        errorMessage = Nothing,
        ledgerEntryId = Nothing,
        merchantId = merchantOpCity.merchantId,
        merchantOperatingCityId = merchantOpCity.id,
        postedAt = Nothing,
        rejectionReason = Nothing,
        createdAt = now,
        updatedAt = now
      }

ledgerAdjustmentLockKey :: Maybe Text -> Id DLA.LedgerAdjustmentRequest -> Text
ledgerAdjustmentLockKey mbReferenceId adjustmentRequestId =
  "ledgerAdjustment:submit:" <> fromMaybe adjustmentRequestId.getId mbReferenceId

withLedgerAdjustmentLock :: Text -> Flow a -> Flow a
withLedgerAdjustmentLock lockKey action =
  Redis.whenWithLockRedisAndReturnValue lockKey 60 action
    >>= either (\() -> throwError LedgerAdjustmentInProgress) pure

ledgerAdjustmentToAuditValue :: DLA.LedgerAdjustmentRequest -> Aeson.Value
ledgerAdjustmentToAuditValue = Aeson.toJSON . toTType' @BeamLA.LedgerAdjustmentRequest

logLedgerAdjustmentAudit ::
  AuditDomain.AuditAction ->
  Maybe DLA.LedgerAdjustmentRequest ->
  DLA.LedgerAdjustmentRequest ->
  Flow ()
logLedgerAdjustmentAudit action mbBefore afterRequest = do
  actorInfo <- asks (.actorInfo)
  auditResult <-
    withTryCatch "logLedgerAdjustmentAudit" $
      Audit.logAudit
        AuditInput
          { entityType = AuditDomain.LedgerAdjustmentRequest,
            entityId = afterRequest.id.getId,
            action = action,
            actorType = actorInfo.actorType,
            actorId = actorInfo.actorId,
            beforeState = ledgerAdjustmentToAuditValue <$> mbBefore,
            afterState = Just $ ledgerAdjustmentToAuditValue afterRequest,
            merchantId = afterRequest.merchantId.getId,
            merchantOperatingCityId = afterRequest.merchantOperatingCityId.getId
          }
  case auditResult of
    Right (Right _) -> pure ()
    Right (Left err) -> logAuditFailure (show err)
    Left (err :: SomeException) -> logAuditFailure (T.pack $ displayException err)
  where
    logAuditFailure reason =
      logWarning $ "Failed to audit ledger adjustment request " <> afterRequest.id.getId <> " (" <> show action <> "): " <> reason

--------------------------------------------------------------------------------
-- List
--------------------------------------------------------------------------------

ledgerAdjustmentList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Int ->
  Maybe Int ->
  Maybe (Id DLA.LedgerAdjustmentRequest) ->
  Maybe API.AdjustmentRequestStatus ->
  Maybe (Id DP.Person) ->
  Maybe Bool ->
  Maybe API.AdjustmentCategory ->
  Maybe API.AdjustmentDirection ->
  Maybe Text ->
  Maybe Text ->
  Maybe (Id DP.Person) ->
  Maybe (Id DP.Person) ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Text ->
  Flow API.LedgerAdjustmentListRes
ledgerAdjustmentList merchantShortId opCity mbLimit mbOffset mbAdjustmentRequestId mbStatus mbPersonId mbExcludeCurrentAdminMaker mbCategory mbDirection mbReferenceType mbReferenceId mbAdminMakerId mbAdminCheckerId mbFrom mbTo requestorId = do
  let limit = min maxLimit . fromMaybe defaultLimit $ mbLimit
      offset = fromMaybe 0 mbOffset
  merchant <- SMerchant.findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)

  let excludeAdminMakerId = if mbExcludeCurrentAdminMaker == Just True then Just $ Id @DP.Person requestorId else Nothing
  adjustmentRequests <-
    QLedgerAdjustmentRequest.findAllLedgerAdjustmentItems
      merchantOpCity.id
      mbAdjustmentRequestId
      (castAdjustmentRequestStatus <$> mbStatus)
      mbPersonId
      (castAdjustmentCategory <$> mbCategory)
      (castAdjustmentDirection <$> mbDirection)
      mbReferenceType
      mbReferenceId
      mbAdminMakerId
      mbAdminCheckerId
      excludeAdminMakerId
      mbFrom
      mbTo
      limit
      offset
  let count = length adjustmentRequests
      summary = Dashboard.Common.Summary {totalCount = count, count}
  pure $
    API.LedgerAdjustmentListRes
      { adjustmentRequests = mkLedgerAdjustmentItem <$> adjustmentRequests,
        summary
      }
  where
    maxLimit = 20
    defaultLimit = 10

mkLedgerAdjustmentItem :: DLA.LedgerAdjustmentRequest -> API.LedgerAdjustmentItem
mkLedgerAdjustmentItem DLA.LedgerAdjustmentRequest {..} =
  API.LedgerAdjustmentItem
    { adjustmentRequestId = cast @DLA.LedgerAdjustmentRequest @Dashboard.Common.LedgerAdjustmentRequest id,
      personId = cast @DP.Person @Dashboard.Common.Person personId,
      category = toApiAdjustmentCategory category,
      direction = toApiAdjustmentDirection direction,
      amount = PriceAPIEntity amount currency,
      description,
      referenceType,
      referenceId,
      documentId = cast @DImage.Image @Dashboard.Common.Image <$> documentId,
      adminMakerId = cast @DP.Person @Dashboard.Common.Person adminMakerId,
      adminCheckerId = cast @DP.Person @Dashboard.Common.Person <$> adminCheckerId,
      adminMakerName,
      adminCheckerName,
      status = toApiAdjustmentRequestStatus status,
      errorMessage,
      ledgerEntryId = getId <$> ledgerEntryId,
      createdAt,
      updatedAt,
      postedAt,
      rejectionReason,
      -- REJECTED is terminal, so the reject is the row's last update.
      rejectedAt = if status == DLA.REJECTED then Just updatedAt else Nothing
    }

--------------------------------------------------------------------------------
-- Approve and post (checker)
--------------------------------------------------------------------------------

ledgerAdjustmentApproveAndPost ::
  ShortId DM.Merchant ->
  Context.City ->
  Id DLA.LedgerAdjustmentRequest ->
  Text ->
  Text ->
  Flow APISuccess
ledgerAdjustmentApproveAndPost merchantShortId opCity adjustmentRequestId requestorId requestorName =
  withLogTag ("adjustmentRequestId_" <> adjustmentRequestId.getId) $ do
    merchant <- SMerchant.findMerchantByShortId merchantShortId
    merchantOpCity <-
      CQMOC.findByMerchantIdAndCity merchant.id opCity
        >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)

    lockKey <- do
      adjustmentRequest <-
        QLedgerAdjustmentRequest.findById adjustmentRequestId
          >>= fromMaybeM (LedgerAdjustmentDoesNotExist adjustmentRequestId.getId)
      pure $ ledgerAdjustmentLockKey adjustmentRequest.referenceId adjustmentRequestId

    withLedgerAdjustmentLock lockKey $ do
      -- Fetch admin request again to avoid race condition
      adjustmentRequest <-
        QLedgerAdjustmentRequest.findById adjustmentRequestId
          >>= fromMaybeM (LedgerAdjustmentDoesNotExist adjustmentRequestId.getId)
      transporterConfig <-
        getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
          >>= fromMaybeM (TransporterConfigNotFound merchantOpCity.id.getId)
      when (adjustmentRequest.adminMakerId == Id @DP.Person requestorId) $
        throwError (InvalidRequest "Admin Maker and Admin Checker cannot be same")
      unless (adjustmentRequest.merchantOperatingCityId == merchantOpCity.id) $
        throwError (LedgerAdjustmentDoesNotExist adjustmentRequestId.getId)
      unless (adjustmentRequest.status == DLA.PENDING_APPROVAL) $
        throwError (InvalidRequest $ "Request already " <> show adjustmentRequest.status)
      mbAdminChecker <- QP.findById (Id @DP.Person requestorId)
      let adminCheckerName = mkAdminName requestorName mbAdminChecker
          checkerId = Id @DP.Person requestorId
      res <-
        withTryCatch "ledgerAdjustmentPostAction" $
          ledgerAdjustmentPostAction transporterConfig checkerId adminCheckerName adjustmentRequest
      case res of
        Right mbLedgerEntryId -> do
          now <- getCurrentTime
          QLedgerAdjustmentRequest.updateStatusCheckerAndPostResult
            DLA.POSTED
            (Just checkerId)
            (Just adminCheckerName)
            Nothing
            mbLedgerEntryId
            (Just now)
            adjustmentRequest.id
          logLedgerAdjustmentAudit AuditDomain.Approved (Just adjustmentRequest) $
            adjustmentRequest
              { DLA.status = DLA.POSTED,
                DLA.adminCheckerId = Just checkerId,
                DLA.adminCheckerName = Just adminCheckerName,
                DLA.errorMessage = Nothing,
                DLA.ledgerEntryId = mbLedgerEntryId,
                DLA.postedAt = Just now,
                DLA.updatedAt = now
              }
        Left (err :: SomeException) -> do
          let errMessage = T.pack (displayException err)
          logError $
            "Ledger adjustment post failed: "
              <> adjustmentRequest.id.getId
              <> "; error message: "
              <> errMessage
          QLedgerAdjustmentRequest.updateStatusAndChecker
            DLA.POST_FAILED
            (Just checkerId)
            (Just adminCheckerName)
            (Just errMessage)
            adjustmentRequest.id
          now <- getCurrentTime
          logLedgerAdjustmentAudit AuditDomain.StatusChanged (Just adjustmentRequest) $
            adjustmentRequest
              { DLA.status = DLA.POST_FAILED,
                DLA.adminCheckerId = Just checkerId,
                DLA.adminCheckerName = Just adminCheckerName,
                DLA.errorMessage = Just errMessage,
                DLA.updatedAt = now
              }
          throwM err
    pure Success

-- | Checker approve: wallet lock + category-specific ledger posts (stubs below).
ledgerAdjustmentPostAction ::
  DTC.TransporterConfig ->
  Id DP.Person ->
  Text ->
  DLA.LedgerAdjustmentRequest ->
  Flow (Maybe (Id DLE.LedgerEntry))
ledgerAdjustmentPostAction transporterConfig checkerId adminCheckerName adjustmentRequest =
  withOwnerLock adjustmentRequest.personId.getId $ do
    logInfo $
      "Ledger adjustment post triggered: "
        <> adjustmentRequest.id.getId
        <> "; admin checker: "
        <> checkerId.getId
        <> "; category: "
        <> show adjustmentRequest.category
        <> "; direction: "
        <> show adjustmentRequest.direction
        <> maybe "" (("; referenceId: " <>) . show) adjustmentRequest.referenceId
        <> "; amount: "
        <> show adjustmentRequest.amount
    let h = categoryHandlers adjustmentRequest.category -- Per-category handler
    h.postCategory transporterConfig checkerId adminCheckerName adjustmentRequest

-- | Common direction mapping for category-specific manual adjustments.
--   Uses the collecting finance helper because the request stores ledgerEntryId.
adjustment ::
  (EsqDBFlow m r, CacheFlow m r, Finance.HasActorInfo m r, PostActions.PostActionsEnv r) =>
  DLA.AdjustmentDirection ->
  Finance.AccountRole ->
  Finance.AccountRole ->
  HighPrecMoney ->
  Text ->
  Finance.FinanceM m (Maybe (Id DLE.LedgerEntry))
adjustment DLA.Credit fromRole toRole amount = Finance.adjustment fromRole toRole amount
adjustment DLA.Debit fromRole toRole amount = Finance.adjustment fromRole toRole (negate amount)

-- | Unwrap a 'PostActions.runFinance' result for a category post; 'adjustmentName'
--   is interpolated into the error message.
unwrapFinanceResult :: Show err => Text -> Either err (a, b) -> Flow a
unwrapFinanceResult adjustmentName = \case
  Left err -> throwError $ InternalError ("Failed to create " <> adjustmentName <> " ledger adjustment: " <> show err)
  Right (res, _) -> pure res

-- | Shared tail for category posts: direction-mapped adjustment from 'fromRole'
--   to OwnerLiability, unwrapped.
runLedgerAdjustment ::
  Text ->
  Finance.FinanceCtx ->
  Finance.AccountRole ->
  DLA.LedgerAdjustmentRequest ->
  Flow (Maybe (Id DLE.LedgerEntry))
runLedgerAdjustment adjustmentName ctx fromRole adjustmentRequest = do
  result <-
    PostActions.runFinance (withAdjustmentEntity adjustmentRequest ctx) $
      adjustment
        adjustmentRequest.direction
        fromRole
        Finance.OwnerLiability
        adjustmentRequest.amount
        adjustmentRequest.referenceType
  unwrapFinanceResult adjustmentName result

-- | Tag the adjustment's legs with its request id, so each request posts its own
--   legs even when several adjustments share one reference (the kernel posts a
--   leg once per reference + entity reference + accounts).
withAdjustmentEntity :: DLA.LedgerAdjustmentRequest -> Finance.FinanceCtx -> Finance.FinanceCtx
withAdjustmentEntity adjustmentRequest ctx =
  ctx{FinanceCtx.entityReferenceId = Just adjustmentRequest.id.getId,
      FinanceCtx.entityReferenceType = Just DLE.LedgerAdjustmentRequest
     }

-- | Common post shape for adjustments without a ride context: fetch the person,
--   run the category-specific person guard, then post with the invoice-less
--   finance context.
postSimpleAdjustment ::
  Text ->
  Finance.AccountRole ->
  (DP.Person -> Flow ()) ->
  PostLedgerAdjustment
postSimpleAdjustment adjustmentName fromRole personGuard transporterConfig _checkerId _adminCheckerName adjustmentRequest = do
  person <-
    QP.findById adjustmentRequest.personId
      >>= fromMaybeM (PersonNotFound adjustmentRequest.personId.getId)
  personGuard person
  let ctx = mkFinanceContextWithoutInvoice transporterConfig adjustmentRequest person
  runLedgerAdjustment adjustmentName ctx fromRole adjustmentRequest

-- | Ride-scoped finance context shared by ride-related and incentive posts.
buildRideAdjustmentCtx ::
  DTC.TransporterConfig ->
  DBooking.Booking ->
  DRide.Ride ->
  Flow Finance.FinanceCtx
buildRideAdjustmentCtx transporterConfig booking ride = do
  driver <-
    QP.findById ride.driverId
      >>= fromMaybeM (PersonNotFound ride.driverId.getId)
  Wallet.buildFinanceCtx
    booking
    ride
    (Just driver)
    Nothing
    Nothing
    transporterConfig
    False
    Nothing

postRideRelatedAdjustment :: PostLedgerAdjustment
postRideRelatedAdjustment transporterConfig _checkerId _adminCheckerName adjustmentRequest = do
  referenceId <-
    adjustmentRequest.referenceId
      & fromMaybeM (InvalidRequest "Reference id required for RideRelated adjustments")

  booking <-
    QBooking.findById (Id @DBooking.Booking referenceId)
      >>= fromMaybeM (BookingDoesNotExist referenceId)
  ride <-
    QRide.findOneByBookingId booking.id
      >>= fromMaybeM (RideDoesNotExist booking.id.getId)

  ctx <- buildRideAdjustmentCtx transporterConfig booking ride
  runLedgerAdjustment "ride" ctx Finance.SellerExpense adjustmentRequest

postPayoutRelatedAdjustment :: PostLedgerAdjustment
postPayoutRelatedAdjustment transporterConfig checkerId adminCheckerName adjustmentRequest = do
  referenceId <-
    adjustmentRequest.referenceId
      & fromMaybeM (InvalidRequest "Reference id required for PayoutRelated adjustments")

  payoutRequest <-
    QPayoutRequest.findById (Id @DPayoutRequest.PayoutRequest referenceId)
      >>= fromMaybeM (InvalidRequest "Payout request does not exist")

  validatePayoutRequestStatus payoutRequest

  postSimpleAdjustment "payout" Finance.PlatformAsset (\_ -> pure ()) transporterConfig checkerId adminCheckerName adjustmentRequest

-- | Credit-only FO TDS-cert reimbursement post (Debit → unsupportedLedgerAdjustmentCategory).
--   Chart: Dr GovtDirectAsset (TDS Receivable) / Cr OwnerLiability (FO wallet).
--   Also records standalone DirectTaxTransaction rows (tdsTreatment=Reimbursed) per
--   invoice mapping — no new invoice; links to original subscription invoiceNumber.
postTdsReimbursementAdjustment :: PostLedgerAdjustment
postTdsReimbursementAdjustment transporterConfig checkerId adminCheckerName adjustmentRequest = do
  unless (adjustmentRequest.direction == DLA.Credit) $
    void $ unsupportedLedgerAdjustmentCategory adjustmentRequest

  referenceId <-
    adjustmentRequest.referenceId
      & fromMaybeM (InvalidRequest "Reference id required for TdsReimbursement adjustments")

  tdsRequest <-
    QTdsReq.findByPrimaryKey (Id @DTdsReq.FinanceTdsReimbursementRequest referenceId)
      >>= fromMaybeM (InvalidRequest $ "TDS reimbursement request not found: " <> referenceId)

  person <-
    QP.findById adjustmentRequest.personId
      >>= fromMaybeM (PersonNotFound adjustmentRequest.personId.getId)
  unless (person.role == DP.FLEET_BUSINESS) $
    throwError (InvalidRequest "TDS reimbursement adjustments are only supported for business fleet owners")

  -- TOCTOU: re-check request status and credit idempotency under the wallet lock.
  mappingsWithInvoices <- assertTdsReimbursementClaimable tdsRequest referenceId (\_mappings -> pure ())

  let directTaxConfigs =
        [ Finance.DirectTaxConfig
            { transactionType = DirectTax.Subscription, -- tds reimbursement request works only for Subscription currently
              referenceId = referenceId,
              grossAmount = mapping.revenueRecognisedSnapshot,
              tdsAmount = mapping.tdsCreditReceivable,
              tdsTreatment = DirectTax.Reimbursed,
              counterpartyId = tdsRequest.fleetOwnerId,
              panOfParty = Nothing,
              panType = Nothing,
              tdsRateReason = Nothing,
              tanOfDeductee = Just tdsRequest.tanNumber,
              tdsSection = tdsRequest.tdsSection,
              invoiceNumber = Just invoice.invoiceNumber
            }
          | (mapping, invoice) <- mappingsWithInvoices,
            mapping.tdsCreditReceivable > 0
        ]

  let ctx = mkFinanceContextWithoutInvoice transporterConfig adjustmentRequest person
  result <-
    PostActions.runFinance (withAdjustmentEntity adjustmentRequest ctx) $ do
      mbLedgerEntryId <-
        adjustment
          DLA.Credit
          Finance.GovtDirectAsset
          Finance.OwnerLiability
          adjustmentRequest.amount
          adjustmentRequest.referenceType
      forM_ directTaxConfigs $ \cfg -> void $ Finance.recordDirectTax cfg
      pure mbLedgerEntryId
  mbLedgerEntryId <- unwrapFinanceResult "TDS reimbursement" result
  -- Denormalize checker onto the TDS request row so the list API can filter/display without a join.
  QTdsReq.updateStatusRejectionReasonAndAdminChecker
    DTdsReq.APPROVED
    Nothing
    (Just checkerId.getId)
    (Just adminCheckerName)
    tdsRequest.id
  pure mbLedgerEntryId

postIncentiveAdjustment :: PostLedgerAdjustment
postIncentiveAdjustment transporterConfig _checkerId _adminCheckerName adjustmentRequest = do
  referenceId <-
    adjustmentRequest.referenceId
      & fromMaybeM (InvalidRequest "Reference id required for Incentive adjustments")

  ride <-
    QRide.findById (Id @DRide.Ride referenceId)
      >>= fromMaybeM (RideDoesNotExist referenceId)
  booking <-
    QBooking.findById ride.bookingId
      >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)

  ctx <- buildRideAdjustmentCtx transporterConfig booking ride
  runLedgerAdjustment
    "incentive"
    (ctx {FinanceCtx.referenceId = referenceId})
    Finance.OwnerExpense -- SellerAsset ??
    adjustmentRequest

postMiscellaneousAdjustment :: PostLedgerAdjustment
postMiscellaneousAdjustment transporterConfig checkerId adminCheckerName adjustmentRequest =
  -- Chart: Misc Control ↔ Driver-FO Balance. SellerExpense stands in for Misc Control
  -- until a dedicated account role / subLedger exists.
  postSimpleAdjustment
    "miscellaneous"
    Finance.SellerExpense
    ( \person -> do
        unless (person.role `elem` [DP.DRIVER, DP.FLEET_OWNER, DP.FLEET_BUSINESS]) $
          throwError (InvalidRequest "Miscellaneous adjustments are only supported for drivers and fleet owners")
        when (adjustmentRequest.direction == DLA.Debit) $
          validateWalletDebitAmountForPerson person adjustmentRequest.amount
    )
    transporterConfig
    checkerId
    adminCheckerName
    adjustmentRequest

postTdsDeductionAdjustment :: PostLedgerAdjustment
postTdsDeductionAdjustment transporterConfig checkerId adminCheckerName adjustmentRequest =
  -- Credit pair GovtDirect → OwnerLiability; Debit reverses to OwnerLiability → GovtDirect
  -- (Dr driver balance, Cr TDS payable) — same legs as EndRide TDS transfer.
  -- Only Debit category possible currently
  postSimpleAdjustment
    "TDS deduction"
    Finance.GovtDirect
    ( \person -> do
        unless (person.role `elem` [DP.DRIVER, DP.FLEET_OWNER, DP.FLEET_BUSINESS]) $
          throwError (InvalidRequest "TDS deduction is only supported for drivers and fleet owners")
        validateWalletDebitAmountForPerson person adjustmentRequest.amount
        if adjustmentRequest.referenceType == Wallet.walletReferenceTDSDeductionThreshold
          then assertTdsThresholdDeduction transporterConfig adjustmentRequest.personId person adjustmentRequest.amount
          else do
            (mbPanCard, mbEffectiveTdsRate) <- resolveEffectiveTdsRate transporterConfig adjustmentRequest.personId person
            assertTdsDeductionWithinThresholdCap transporterConfig adjustmentRequest.personId mbPanCard mbEffectiveTdsRate adjustmentRequest.amount
    )
    transporterConfig
    checkerId
    adminCheckerName
    adjustmentRequest

mkFinanceContextWithoutInvoice ::
  DTC.TransporterConfig ->
  DLA.LedgerAdjustmentRequest ->
  DP.Person ->
  Finance.FinanceCtx
mkFinanceContextWithoutInvoice transporterConfig adjustmentRequest person =
  let counterpartyType = case person.role of
        DP.FLEET_OWNER -> Finance.FLEET_OWNER
        DP.FLEET_BUSINESS -> Finance.FLEET_OWNER
        _ -> Finance.DRIVER
      referenceId = fromMaybe adjustmentRequest.id.getId adjustmentRequest.referenceId
   in Finance.FinanceCtx
        { merchantId = adjustmentRequest.merchantId.getId,
          merchantOpCityId = adjustmentRequest.merchantOperatingCityId.getId,
          currency = adjustmentRequest.currency,
          isOnline = False,
          counterpartyType,
          counterpartyId = adjustmentRequest.personId.getId,
          concernedIndividualId =
            if counterpartyType == Finance.DRIVER
              then Just adjustmentRequest.personId.getId
              else Nothing,
          referenceId,
          entityReferenceId = Nothing,
          entityReferenceType = Nothing,
          -- Invoice fields (not needed for adjustments)
          merchantName = Nothing,
          merchantShortId = Nothing,
          issuedByAddress = Nothing,
          supplierName = Nothing,
          supplierGSTIN = Nothing,
          supplierVatNumber = Nothing,
          supplierAddress = Nothing,
          merchantGstin = Nothing,
          merchantVatNumber = Nothing,
          supplierId = Nothing,
          panOfParty = Nothing,
          panType = Nothing,
          tdsRateReason = Nothing,
          emitLedgerEntries = maybe True (.emitLedgerEntries) transporterConfig.invoiceConfig,
          fromLocationAddress = Nothing,
          issuedToName = Nothing,
          invoiceIssuedById = Nothing,
          enableWalletGatedTierCheck = fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck,
          initialSettlementStatus = Nothing,
          buyerCounterpartyId = Nothing
        }

unsupportedLedgerAdjustmentCategory ::
  DLA.LedgerAdjustmentRequest ->
  Flow (Maybe (Id DLE.LedgerEntry))
unsupportedLedgerAdjustmentCategory adjustmentRequest =
  throwError $ LedgerAdjustmentCategoryNotSupported (show adjustmentRequest.category)

--------------------------------------------------------------------------------
-- Reject (checker)
--------------------------------------------------------------------------------

ledgerAdjustmentReject ::
  ShortId DM.Merchant ->
  Context.City ->
  Id DLA.LedgerAdjustmentRequest ->
  Text ->
  Text ->
  Text ->
  Flow APISuccess
ledgerAdjustmentReject merchantShortId opCity adjustmentRequestId requestorId requestorName rawRejectionReason =
  withLogTag ("adjustmentRequestId_" <> adjustmentRequestId.getId) $ do
    let rejectionReason = T.strip rawRejectionReason
    when (T.null rejectionReason) $
      throwError (InvalidRequest "rejectionReason must not be empty")
    when (T.length rejectionReason > maxRejectionReasonLength) $
      throwError (InvalidRequest $ "rejectionReason must be at most " <> show maxRejectionReasonLength <> " characters")
    merchant <- SMerchant.findMerchantByShortId merchantShortId
    merchantOpCity <-
      CQMOC.findByMerchantIdAndCity merchant.id opCity
        >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchant.id.getId <> "-city-" <> show opCity)

    lockKey <- do
      adjustmentRequest <-
        QLedgerAdjustmentRequest.findById adjustmentRequestId
          >>= fromMaybeM (LedgerAdjustmentDoesNotExist adjustmentRequestId.getId)
      pure $ ledgerAdjustmentLockKey adjustmentRequest.referenceId adjustmentRequestId

    withLedgerAdjustmentLock lockKey $ do
      -- Fetch admin request again to avoid race condition
      adjustmentRequest <-
        QLedgerAdjustmentRequest.findById adjustmentRequestId
          >>= fromMaybeM (LedgerAdjustmentDoesNotExist adjustmentRequestId.getId)
      when (adjustmentRequest.adminMakerId == Id @DP.Person requestorId) $
        throwError (InvalidRequest "Admin Maker and Admin Checker cannot be same")
      unless (adjustmentRequest.merchantOperatingCityId == merchantOpCity.id) $
        throwError (LedgerAdjustmentDoesNotExist adjustmentRequestId.getId)
      unless (adjustmentRequest.status == DLA.PENDING_APPROVAL) $
        throwError (InvalidRequest $ "Request already " <> show adjustmentRequest.status)
      mbAdminChecker <- QP.findById (Id @DP.Person requestorId)
      let adminCheckerName = mkAdminName requestorName mbAdminChecker
          checkerId = Id @DP.Person requestorId
      QLedgerAdjustmentRequest.updateStatusCheckerAndRejectionReason
        DLA.REJECTED
        (Just checkerId)
        (Just adminCheckerName)
        (Just rejectionReason)
        adjustmentRequest.id
      now <- getCurrentTime
      logLedgerAdjustmentAudit AuditDomain.Rejected (Just adjustmentRequest) $
        adjustmentRequest
          { DLA.status = DLA.REJECTED,
            DLA.adminCheckerId = Just checkerId,
            DLA.adminCheckerName = Just adminCheckerName,
            DLA.rejectionReason = Just rejectionReason,
            DLA.updatedAt = now
          }
      let h = categoryHandlers adjustmentRequest.category -- Per-category handler
      h.rejectSideEffect checkerId adminCheckerName adjustmentRequest {DLA.rejectionReason = Just rejectionReason}
    pure Success

maxRejectionReasonLength :: Int
maxRejectionReasonLength = 100

noopRejectSideEffect :: RejectLedgerAdjustmentSideEffect
noopRejectSideEffect _ _ _ = pure ()

-- | The TDS reject API refuses claims that already have an adjustment, so rejecting the adjustment closes the PENDING cert claim
--   with the checker's reason (FO can resubmit for the same Q/AY).
rejectTdsReimbursementSideEffect :: RejectLedgerAdjustmentSideEffect
rejectTdsReimbursementSideEffect checkerId adminCheckerName adjustmentRequest = do
  whenJust adjustmentRequest.referenceId $ \referenceId -> do
    mbTdsRequest <- QTdsReq.findByPrimaryKey (Id @DTdsReq.FinanceTdsReimbursementRequest referenceId)
    whenJust mbTdsRequest $ \tdsRequest ->
      when (tdsRequest.status == DTdsReq.PENDING) $
        -- Denormalize checker onto the TDS request row so the list API can filter/display without a join.
        QTdsReq.updateStatusRejectionReasonAndAdminChecker
          DTdsReq.REJECTED
          adjustmentRequest.rejectionReason
          (Just checkerId.getId)
          (Just adminCheckerName)
          tdsRequest.id
