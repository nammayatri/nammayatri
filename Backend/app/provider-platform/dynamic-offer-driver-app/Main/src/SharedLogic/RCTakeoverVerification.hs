{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program is

 distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS

 FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of the GNU Affero

 General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Photo check before a driver takes over an RC that is active for another driver.
--
--   * Verify ('verifyTakeoverPhoto') asks Grid whether a fresh vehicle photo matches the RC. A VALID result is
--     staged in Redis for this driver and RC, pinned to the current holder ('HolderSnapshot').
--   * Activation ('requireFreshTakeoverVerification') accepts only that server-side record, re-checked
--     against the live holder.
--   * The evidence is persisted ('persistTakeoverAudit') only after the takeover activation succeeds.
--
--   Before turning on transporterConfig.requireRcTakeoverPhoto for a city, set both the city's Grid_Grid
--   merchant_service_config and transporterConfig.takeoverScoring. Without either, every verify fails with
--   RCTakeoverCheckUnavailable, so no driver-app takeover can succeed in that city.
module SharedLogic.RCTakeoverVerification
  ( HolderSnapshot (..),
    StagedTakeoverVerification (..),
    TakeoverInputs (..),
    TakeoverVerifyOutcome (..),
    verifyTakeoverPhoto,
    requireFreshTakeoverVerification,
    findStagedTakeoverVerification,
    persistTakeoverAudit,
    withHolderUnlinkMark,
    holderUnlinkBlocker,
    RcLink (..),
    rcLinkCheck,
    driverActivationBlocker,
    combineTakeoverScore,
    expectedGridVehicleType,
  )
where

import qualified AWS.S3 as S3
import qualified Control.Monad.Catch as Catch
import qualified Crypto.Hash as Hash
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Aeson.Types as AT
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Typeable (typeOf)
import qualified Domain.Types.Common as DCommon
import qualified Domain.Types.DocumentVerificationConfig as DDVC
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverRCAssociation as DRCA
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as Fields
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleRegistrationCertificate as DVRC
import qualified Domain.Types.VehicleVariant as DV
import qualified EulerHS.Types as ET
import Kernel.External.Encryption
import qualified Kernel.External.Grid.Error as GridError
import qualified Kernel.External.Grid.Types as Grid
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error
import Kernel.Types.Error.BaseError.HTTPError.FromResponse (FromResponse (fromResponse))
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (http11, status200, statusCode)
import Passetto.Client.Error (PassettoClientError (..))
import Servant (Accept (..), Header, JSON, MimeUnrender (..), Post, ReqBody, (:>))
import qualified Servant.Client as Servant
import SharedLogic.DriverOnboarding.DocumentProtection (DocumentProtectionFlow, storeDocument)
import qualified SharedLogic.RCTransferNotice as RCTransferNotice
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as DIQuery
import qualified Storage.Queries.DriverRCAssociation as DAQuery
import qualified Storage.Queries.FleetDriverAssociationExtra as FDA
import qualified Storage.Queries.Image as QImage
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as RQuery
import qualified Storage.Queries.Vehicle as VQuery
import qualified Storage.Queries.VehicleRegistrationCertificate as RCQuery
import qualified Text.Show
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Grid as TGrid

-- | Who holds the RC right now (clash case 1: another driver has it active). The holder's vehicle row is
--   re-created on every activation, so its createdAt differs per ownership period, even though the
--   association row is reused (A -> B -> A).
data HolderSnapshot = HolderSnapshot
  { holderDriverId :: Id DP.Person,
    holderAssociationId :: Id DRCA.DriverRCAssociation,
    holderVehicleCreatedAt :: Maybe UTCTime
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | The four numeric answers, each on a 0-1 scale.
data TakeoverInputs = TakeoverInputs
  { plateVisible :: Double,
    plateMatchesRc :: Double,
    isRealPhoto :: Double,
    -- | Grid's 0-3 photo_quality score divided by 3.
    photoQuality :: Double
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | What verify answers the driver app. Scores are Nothing when the check stopped before Grid answered.
data TakeoverVerifyOutcome = TakeoverVerifyOutcome
  { isValid :: Bool,
    inputs :: Maybe TakeoverInputs,
    takeoverScore :: Maybe Double,
    vehicleType :: Maybe Text,
    -- | Why it is INVALID.
    reason :: Maybe Text
  }

-- | A VALID photo check, staged for one driver and one RC until it is used or expires.
data StagedTakeoverVerification = StagedTakeoverVerification
  { verificationId :: Text,
    driverId :: Id DP.Person,
    rcId :: Id DVRC.VehicleRegistrationCertificate,
    holder :: HolderSnapshot,
    -- | SHA-256 (hex) of the base64 sent to Grid (data-URI prefix stripped). The image itself is in
    --   the image table, under verificationId ('storeTakeoverPhoto').
    imageSha256 :: Text,
    -- | Decoded image size.
    imageSizeBytes :: Int,
    vehicleType :: Text,
    vehicleTypeConfidence :: Maybe Double,
    inputs :: TakeoverInputs,
    takeoverScore :: Double,
    -- | The scoring config the verdict was based on.
    scoring :: DTC.TakeoverScoring,
    requestedModel :: Text,
    resolvedModel :: Maybe Text,
    verifiedAt :: UTCTime,
    -- | Set when a takeover activation unlinked the holder with this check (activateRC may still throw after).
    --   A later no-clash retry then knows the holder lost the RC to this driver, not some other way.
    holderUnlinkedAt :: Maybe UTCTime
  }
  deriving (Generic, ToJSON, FromJSON)

-- Not derived: keep the log line short.
instance Show StagedTakeoverVerification where
  show s =
    "StagedTakeoverVerification{verificationId=" <> show s.verificationId
      <> ", driverId="
      <> show s.driverId.getId
      <> ", rcId="
      <> show s.rcId.getId
      <> ", imageSizeBytes="
      <> show s.imageSizeBytes
      <> ", takeoverScore="
      <> show s.takeoverScore
      <> "}"

takeoverKey :: Id DP.Person -> Id DVRC.VehicleRegistrationCertificate -> Text
takeoverKey driverId rcId = "RCTakeoverVerification:" <> driverId.getId <> ":" <> rcId.getId

takeoverPhotoHitsKey :: Id DP.Person -> Text
takeoverPhotoHitsKey driverId = "BPP:RCTakeoverPhoto:verify:" <> driverId.getId <> ":attempts"

-- | Set by the first refused try of a lockout, until the lockout ends: one limitHitCount per lockout.
takeoverPhotoLimitHitKey :: Id DP.Person -> Text
takeoverPhotoLimitHitKey driverId = "BPP:RCTakeoverPhoto:verify:" <> driverId.getId <> ":limitHit"

stagedTtlSeconds :: Int
stagedTtlSeconds = 600

verifyRateLimit :: APIRateLimitOptions
verifyRateLimit = APIRateLimitOptions {limit = 5, limitResetTimeInSec = 600}

rcNumberBounds :: (Int, Int)
rcNumberBounds = (5, 12)

-- * Holder

-- | Nothing when the RC is not active for another driver: already the requester's, free, or clash case 2
--   (only the vehicle row is with another driver), none of which needs a photo.
currentHolderSnapshot :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DP.Person -> DVRC.VehicleRegistrationCertificate -> m (Maybe HolderSnapshot)
currentHolderSnapshot requesterId rc =
  DAQuery.findActiveAssociationByRC rc.id True >>= \case
    Just assoc
      | assoc.driverId /= requesterId -> do
        mbVehicle <- VQuery.findById assoc.driverId
        -- Rare data state: an active association with no vehicle row. Allowed; A -> B -> A is still caught,
        -- because the holder's next activation creates a vehicle row (Nothing becomes Just).
        when (isNothing mbVehicle) $
          logWarning $ "RC takeover: holder has an active association but no vehicle row: rcId=" <> rc.id.getId <> ", holderId=" <> assoc.driverId.getId
        pure . Just $ HolderSnapshot assoc.driverId assoc.id (truncateToSeconds . (.createdAt) <$> mbVehicle)
    _ -> pure Nothing

-- | vehicle is KV-enabled: the KV/Redis copy can keep picoseconds while a DB read has microseconds, and the
--   staged snapshot round-trips through JSON. Never compare the raw value. Two ownership periods can't start
--   within the same second (the holder cutoff and ride checks prevent it), so seconds lose nothing.
truncateToSeconds :: UTCTime -> UTCTime
truncateToSeconds t = t {Time.utctDayTime = fromIntegral (floor (Time.utctDayTime t) :: Integer)}

-- | Why the current holder can't lose the RC right now, if anything: on a ride, a recent ride within the
--   cutoff (unless offline and allowed), or a brand-new account. Shared by verify and activation.
--   With the readable text activation records on the activating driver's link (it never identifies the holder).
holderUnlinkBlocker :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DTC.TransporterConfig -> UTCTime -> Id DP.Person -> m (Maybe (DriverOnboardingError, Text))
holderUnlinkBlocker transporterConfig now holderId = do
  holderInfo <- DIQuery.findById holderId >>= fromMaybeM (PersonNotFound holderId.getId)
  let canUnlinkWhenOffline = transporterConfig.allowRcUnlinkWhenDriverOffline == Just True && holderInfo.mode == Just DCommon.OFFLINE
      withinCutOff since = nominalDiffTimeToSeconds (diffUTCTime now since) <= transporterConfig.automaticRCActivationCutOff
  if
      | holderInfo.onRide -> pure $ Just (RCOtherDriverOnRide, "Vehicle is on a ride with another driver")
      | canUnlinkWhenOffline -> pure Nothing
      | otherwise ->
        RQuery.findLastRideAssigned holderId >>= \case
          Just lastRide -> pure $ bool Nothing (Just (RCOtherDriverRecentRide, "Vehicle was used for a ride recently on another account")) (withinCutOff lastRide.createdAt)
          Nothing -> do
            -- the holder hasn't taken a ride yet: protect a freshly created account instead
            person <- QPerson.findById holderId >>= fromMaybeM (PersonNotFound holderId.getId)
            pure $ bool Nothing (Just (RCOtherDriverAccountNew, "Vehicle is active on a recently created account")) (withinCutOff person.createdAt)

-- | Why the activating driver can't take this RC right now, if anything, with the readable text activation
--   records on the driver's link. Read-only: activation records the text and throws, verify only throws.
driverActivationBlocker :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DI.DriverInformation -> DTC.TransporterConfig -> DVRC.VehicleRegistrationCertificate -> m (Maybe (DriverOnboardingError, Text))
driverActivationBlocker driverInfo transporterConfig rc = do
  let gated = transporterConfig.requiresOnboardingInspection == Just True || transporterConfig.enableBotFlow == Just True || transporterConfig.unifiedOnboardingFlagsRecompute == Just True
  if
      | gated && not driverInfo.enabled -> pure $ Just (RCActivationDriverNotEnabled, "Driver is not enabled")
      | gated && not (fromMaybe False rc.approved) -> pure $ Just (RCActivationRCNotApproved, "Vehicle is not approved")
      | otherwise -> do
        -- activateRC swaps out the driver's current vehicle, which is refused mid-ride
        isOnRide <- DIQuery.findByDriverIdActiveRide (cast driverInfo.driverId)
        pure $ bool Nothing (Just (RCActivationDriverOnRide, "Driver is on a ride")) (isJust isOnRide)

-- | How the driver may use the RC: already linked, or a fleet RC they may link to.
data RcLink = Linked | UsableFleetRc

-- | The link check activation runs, read-only. Left carries the error and the readable text activation
--   records on the driver's link (Nothing: none recorded). Activation creates the association for
--   UsableFleetRc; verify never does.
rcLinkCheck :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DTC.TransporterConfig -> Id DP.Person -> DVRC.VehicleRegistrationCertificate -> UTCTime -> m (Either (DriverOnboardingError, Maybe Text) RcLink)
rcLinkCheck transporterConfig driverId rc now =
  DAQuery.findLinkedByRCIdAndDriverId driverId rc.id now >>= \case
    Just _ -> pure $ Right Linked
    Nothing
      | transporterConfig.allowDriverToUseFleetRcs /= Just True -> pure $ Left (RCActivationRCNotLinked, Just "RC is not associated with the driver")
      | otherwise ->
        FDA.findByDriverId driverId True <&> \case
          Nothing -> Left (RCActivationRCNotLinked, Nothing)
          Just fda
            | rc.fleetOwnerId == Just fda.fleetOwnerId -> Right UsableFleetRc
            | otherwise -> Left (RCActivationRCNotInFleet, Just "RC does not belong to you or your fleet.")

-- * Verify

-- | VALID or INVALID, with the scores and the reason (also stored on the driver's link to the RC). Precondition failures (RC not linked, no takeover situation, holder can't lose the RC
--   now) are typed errors. A check that can't run (Grid or scoring not configured, Grid unreachable, 5xx,
--   rate-limited, out of budget or rejecting the key, or a failure we can't classify such as an apiKey that
--   doesn't decrypt) is RCTakeoverCheckUnavailable: retryable, an earlier VALID kept, and the attempt
--   refunded unless Grid may have run the model (a response timeout, a 5xx). Grid rejecting the request
--   (another 4xx) or its answer not decoding is INVALID, and revokes an earlier VALID.
verifyTakeoverPhoto ::
  (DocumentProtectionFlow m r, EsqDBFlow m r, CacheFlow m r, EncFlow m r, CoreMetrics m, HasRequestId r) =>
  (Id DP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Text ->
  Text ->
  m TakeoverVerifyOutcome
verifyTakeoverPhoto (driverId, merchantId, merchantOpCityId) rcNo rawImage = do
  rc <- RCQuery.findLastVehicleRCWrapper rcNo >>= fromMaybeM (RCNotFound rcNo)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  -- With the gate off no activation reads a staged check, so don't spend a Grid call on one.
  unless (transporterConfig.requireRcTakeoverPhoto == Just True) $ throwError (InvalidRequest "Vehicle photo check is not required in this city")
  -- The checks activation runs before the gate: a photo for an activation that would fail anyway is wasted.
  unless (rc.verificationStatus == Documents.VALID) $ throwError RCActivationRCNotValid
  now <- getCurrentTime
  rcLinkCheck transporterConfig driverId rc now >>= either (throwError . fst) (const $ pure ())
  driverInfo <- DIQuery.findById (cast driverId) >>= fromMaybeM (PersonNotFound driverId.getId)
  driverActivationBlocker driverInfo transporterConfig rc >>= mapM_ (throwError . fst)
  holder <- currentHolderSnapshot driverId rc >>= fromMaybeM RCTakeoverNoClash
  -- A same-fleet shift handover needs no photo at activation, so none is checked here either.
  handover <- RCTransferNotice.isFleetHandover rc holder.holderDriverId driverId
  when handover $ throwError RCTakeoverNoClash
  -- a vehicle type Grid can't check needs no photo at activation either
  expected <- fromMaybeM RCTakeoverNoClash (expectedGridVehicleType rc)
  holderUnlinkBlocker transporterConfig now holder.holderDriverId >>= mapM_ (throwError . fst)
  verificationId <- generateGUID
  let ctx = StageContext {verificationId, driverId, rcId = rc.id, holder}
      hitsKey = takeoverPhotoHitsKey driverId
      logCtx = "verificationId=" <> verificationId <> ", rcId=" <> rc.id.getId <> ", driverId=" <> driverId.getId
  gridCfg <- TGrid.getGridCfg merchantId merchantOpCityId >>= maybe (checkUnavailable logCtx "Grid is not configured for the city") pure
  scoring <- maybe (checkUnavailable logCtx "takeoverScoring is not configured") pure transporterConfig.takeoverScoring
  rcNumber <- decrypt rc.certificateNumber
  -- the stored RC number, never client text, so nothing user-controlled reaches the prompt
  let mbPlate = Grid.normalizeIdentifier rcNumberBounds rcNumber
  (mbGridResp, mbImage, verdict) <- case mbPlate of
    -- A data gap, not the photo's fault: INVALID, but no Grid call and no attempt charged.
    Nothing -> pure (Nothing, Nothing, Left (Rejection "RC number does not normalize" Nothing Nothing Nothing))
    Just plate -> do
      -- Charged only for a real photo check: precondition failures above must not burn the driver's attempts.
      chargeAttempt hitsKey (recordLimitHit ctx)
      -- Plain try, not withTryCatch: that logs the raw exception, whose servant request carries the Grid key.
      -- Async exceptions (request cancelled, thread killed) are rethrown, never turned into a verdict.
      Catch.try @_ @SomeException (gridVerdict transporterConfig ctx logCtx (gridCfg, scoring, expected, plate) rawImage) >>= \case
        Left err
          | isJust (fromException @SomeAsyncException err) -> Catch.throwM err
          | otherwise -> do
            let (failure, reason) = second ("Grid call failed: " <>) (describeGridFailure err)
            case failure of
              UnavailableRefunded -> refundAttempt hitsKey >> checkUnavailable logCtx reason
              -- Grid may have run it, so the try stays charged and is counted; the stored verdict stays as it was
              UnavailableCharged -> recordChargedFailure ctx >> checkUnavailable logCtx reason
              RequestRejected -> pure (Nothing, Nothing, Left (Rejection reason Nothing Nothing Nothing))
        Right res -> pure res
  let key = takeoverKey driverId rc.id
      logVerdict result reason inputs score =
        logInfo $
          "RC takeover photo " <> result <> ": verificationId=" <> verificationId <> ", rcId=" <> rc.id.getId <> ", driverId=" <> driverId.getId
            <> maybe "" (", reason=" <>) reason
            <> maybe "" ((", inputs=" <>) . show) inputs
            <> maybe "" ((", takeoverScore=" <>) . show) score
  outcome <- case verdict of
    Right staged -> do
      logVerdict "VALID" Nothing (Just staged.inputs) (Just staged.takeoverScore)
      Redis.setExp key staged stagedTtlSeconds
      pure $ TakeoverVerifyOutcome True (Just staged.inputs) (Just staged.takeoverScore) (Just staged.vehicleType) Nothing
    Left Rejection {..} -> do
      logVerdict "INVALID" (Just reason) rejectedInputs rejectedScore
      Redis.del key -- the latest attempt wins
      pure $ TakeoverVerifyOutcome False rejectedInputs rejectedScore rejectedVehicleType (Just reason)
  -- counted only when charged, i.e. a real Grid check (a failed one threw above: counted there if charged)
  storeVerifyResponse ctx logCtx scoring mbGridResp (isJust mbPlate) outcome
  -- Only a photo that came out VALID is kept; an INVALID one leaves just its verdict on the link.
  when outcome.isValid $
    whenJust mbImage $ \image ->
      fork "storeTakeoverPhoto" $ storeTakeoverPhoto ctx logCtx (merchantId, merchantOpCityId) image
  pure outcome

outcomeStatus :: TakeoverVerifyOutcome -> Documents.VerificationStatus
outcomeStatus outcome = if outcome.isValid then Documents.VALID else Documents.INVALID

-- | Keeps a photo that came out VALID: the file in S3 and a VALID image row, one per check. The row's id is
--   the verificationId, which links it to the stored response. Saved through the document vault like an
--   onboarding upload, so it's sealed if the vault's types include RCTakeoverPhoto. Best effort: a failure
--   is only logged, and no row is written without its file.
storeTakeoverPhoto ::
  (DocumentProtectionFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  StageContext ->
  Text ->
  (Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Grid.GridImage ->
  m ()
storeTakeoverPhoto StageContext {..} logCtx (merchantId, merchantOpCityId) image = do
  -- Runs after the verify returns: an RC deleted in between gets no new photo row or file.
  rcExists <- isJust <$> RCQuery.findById rcId
  if not rcExists
    then logWarning $ "RC takeover photo not stored, the RC is gone: " <> logCtx
    else do
      pathPrefix <- asks (.s3Env.pathPrefix)
      let s3Path =
            pathPrefix <> "/driver-onboarding/org-" <> merchantId.getId <> "/" <> driverId.getId <> "/"
              <> show DDVC.RCTakeoverPhoto
              <> "/"
              <> verificationId
              <> "."
              <> extension
      stored <- withTryCatch "storeTakeoverPhoto" $ do
        encryptedDataKey <- storeDocument (Id verificationId) DDVC.RCTakeoverPhoto Nothing s3Path image.base64Data
        now <- getCurrentTime
        QImage.create
          DImage.Image
            { id = Id verificationId,
              personId = driverId,
              merchantId,
              merchantOperatingCityId = Just merchantOpCityId,
              s3Path,
              imageType = DDVC.RCTakeoverPhoto,
              failureReason = Nothing,
              rcId = Just rcId.getId,
              verificationStatus = Just Documents.VALID,
              workflowTransactionId = Nothing,
              documentVersionId = Nothing,
              reviewerEmail = Nothing,
              documentExpiry = Nothing,
              metadata = Nothing,
              encryptedDataKey,
              createdAt = now,
              updatedAt = now
            }
      case stored of
        Left err -> logError $ "RC takeover photo not stored: " <> logCtx <> ", error=" <> show err
        Right () -> pure ()
  where
    extension = case image.mime of
      Grid.ImageJpeg -> "jpg"
      Grid.ImagePng -> "png"
      Grid.ImageWebp -> "webp"

-- | Keeps the latest check on the driver's link to the RC, for debugging and calibration: the verdict, the
--   scores and Grid's raw answers, plus the link's tallies ('CheckTallies') carried over from the check
--   before. Best effort: never fails the verify.
storeVerifyResponse :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => StageContext -> Text -> DTC.TakeoverScoring -> Maybe Grid.GridDecisionResp -> Bool -> TakeoverVerifyOutcome -> m ()
storeVerifyResponse StageContext {..} logCtx scoring mbGridResp charged outcome = do
  now <- getCurrentTime
  stored <- withTryCatch "storeTakeoverVerifyResponse" $ do
    tallies <- talliesOf <$> findStoredCheck driverId rcId now
    let response =
          A.object
            [ "verificationId" A..= verificationId,
              "verifiedAt" A..= now,
              "result" A..= outcomeStatus outcome,
              "reason" A..= outcome.reason,
              "inputs" A..= outcome.inputs,
              "takeoverScore" A..= outcome.takeoverScore,
              "vehicleType" A..= outcome.vehicleType,
              "scoring" A..= scoring,
              "gridResponse" A..= mbGridResp,
              "attemptCount" A..= (tallies.attemptCount + if charged then 1 else 0),
              "limitHitCount" A..= tallies.limitHitCount
            ]
    DAQuery.updateTakeoverVerifyResult driverId rcId now (outcomeStatus outcome) response
  case stored of
    Left err -> logError $ "RC takeover verify response not stored: " <> logCtx <> ", error=" <> show err
    Right () -> pure ()

-- | A fleet RC the driver wasn't linked to at verify time had no link to take the verdict
--   ('DAQuery.updateTakeoverVerifyResponse' writes nothing then). Activation has made the link: it gets the
--   staged verdict now, so the photo's verificationId still joins to it. A link that already has this check is
--   left alone. The link's tallies are kept, plus the staged check. Grid's raw answers aren't staged, so
--   gridResponse stays empty.
recordVerdictOnLink :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DVRC.VehicleRegistrationCertificate -> StagedTakeoverVerification -> m ()
recordVerdictOnLink rcId staged = do
  now <- getCurrentTime
  stored <- findStoredCheck staged.driverId rcId now
  let storedVerificationId = case stored of
        Just (A.Object o) -> AKM.lookup "verificationId" o
        _ -> Nothing
  unless (storedVerificationId == Just (A.String staged.verificationId)) $ do
    let tallies = talliesOf stored
        response =
          A.object
            [ "verificationId" A..= staged.verificationId,
              "verifiedAt" A..= staged.verifiedAt,
              "result" A..= Documents.VALID,
              "reason" A..= (Nothing :: Maybe Text),
              "inputs" A..= staged.inputs,
              "takeoverScore" A..= staged.takeoverScore,
              "vehicleType" A..= staged.vehicleType,
              "scoring" A..= staged.scoring,
              "gridResponse" A..= (Nothing :: Maybe Grid.GridDecisionResp),
              "attemptCount" A..= (tallies.attemptCount + 1), -- the staged check: a real Grid check, counted nowhere yet
              "limitHitCount" A..= tallies.limitHitCount
            ]
    DAQuery.updateTakeoverVerifyResult staged.driverId rcId now Documents.VALID response

-- | Kept per driver and RC link across stored checks, to tune verifyRateLimit from real data: real Grid
--   checks (attemptCount) and lockouts that refused a try (limitHitCount).
data CheckTallies = CheckTallies {attemptCount :: Int, limitHitCount :: Int}

-- | Read from the current link, the same row 'DAQuery.updateTakeoverVerifyResponse' writes.
findStoredCheck :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DP.Person -> Id DVRC.VehicleRegistrationCertificate -> UTCTime -> m (Maybe A.Value)
findStoredCheck driverId rcId now = (>>= (.takeoverVerifyResponse)) <$> DAQuery.findLinkedByRCIdAndDriverId driverId rcId now

-- | 0 for a check stored before the tallies existed.
talliesOf :: Maybe A.Value -> CheckTallies
talliesOf stored = CheckTallies {attemptCount = tally "attemptCount", limitHitCount = tally "limitHitCount"}
  where
    tally name = fromMaybe 0 $ stored >>= AT.parseMaybe (A.withObject "takeoverVerifyResponse" (A..: name))

-- | Adds one to limitHitCount in the stored check, once per lockout however many tries it refuses, so
--   retries during a lockout don't each cost a DB write. Best effort: never changes the refusal.
recordLimitHit :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => StageContext -> Int -> m ()
recordLimitHit StageContext {driverId, rcId} retryAfterSec =
  void . withTryCatch "recordTakeoverLimitHit" $ do
    firstOfLockout <- Redis.setNxExpire (takeoverPhotoLimitHitKey driverId) retryAfterSec ()
    when firstOfLockout $ bumpTally driverId rcId "limitHitCount" (.limitHitCount)

-- | Adds one to attemptCount for a charged check that failed (Grid timeout or 5xx), which throws before
--   'storeVerifyResponse'. Best effort: never changes the failure.
recordChargedFailure :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => StageContext -> m ()
recordChargedFailure StageContext {driverId, rcId} =
  void . withTryCatch "recordTakeoverChargedFailure" $ bumpTally driverId rcId "attemptCount" (.attemptCount)

-- | Adds one to a tally in the stored check and keeps everything else, so the last verdict stays. The
--   verdict column is written from the same JSON, so a check stored in between can't leave the two apart.
bumpTally :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DP.Person -> Id DVRC.VehicleRegistrationCertificate -> A.Key -> (CheckTallies -> Int) -> m ()
bumpTally driverId rcId name tally = do
  now <- getCurrentTime
  stored <- findStoredCheck driverId rcId now
  let count = tally (talliesOf stored) + 1
  case stored of
    Just (A.Object o) ->
      let response = A.Object (AKM.insert name (A.toJSON count) o)
       in case storedStatus response of
            Just status -> DAQuery.updateTakeoverVerifyResult driverId rcId now status response
            Nothing -> DAQuery.updateTakeoverVerifyResponse driverId rcId now response
    -- no check stored yet, so no verdict to keep in step
    _ -> DAQuery.updateTakeoverVerifyResponse driverId rcId now $ A.object [name A..= count]

-- | The verdict a stored check's JSON holds, as 'storeVerifyResponse' writes it.
storedStatus :: A.Value -> Maybe Documents.VerificationStatus
storedStatus = AT.parseMaybe (A.withObject "takeoverVerifyResponse" (A..: "result"))

-- | The photo part of the check: decode the image, ask Grid, judge the answers.
--   Grid's answer and the decoded image come back with the verdict, to be stored.
gridVerdict ::
  (MonadFlow m, CoreMetrics m, EncFlow m r, HasRequestId r, MonadReader r m) =>
  DTC.TransporterConfig ->
  StageContext ->
  Text ->
  (Grid.GridCfg, DTC.TakeoverScoring, Text, Text) ->
  Text ->
  m (Maybe Grid.GridDecisionResp, Maybe Grid.GridImage, Either Rejection StagedTakeoverVerification)
gridVerdict transporterConfig ctx logCtx (gridCfg, scoring, expected, plate) raw =
  case decodeImage transporterConfig gridCfg raw of
    Left rejection -> pure (Nothing, Nothing, Left rejection)
    Right image -> do
      let questions = takeoverQuestions plate
      -- never the image itself
      logInfo $
        "RC takeover Grid request: "
          <> logCtx
          <> ", model="
          <> gridCfg.model
          <> ", questions="
          <> T.intercalate "," (Grid.getQuestionKey <$> Grid.questionKeys questions)
          <> ", imageSizeBytes="
          <> show (base64DecodedSize image.base64Data)
          <> ", imageSha256="
          <> sha256Hex image.base64Data
          -- which stored apiKey this pod uses (a cached old row vs the new one), never the key itself
          <> ", apiKeyCiphertextSha256="
          <> T.take 12 (sha256Hex (unEncrypted gridCfg.apiKey))
          <> ", apiKeyCiphertextLength="
          <> show (T.length (unEncrypted gridCfg.apiKey))
      resp <-
        decideLogged gridCfg $
          Grid.GridDecisionReq
            { model = gridCfg.model,
              state = "Live vehicle photo (attached image) uploaded by a driver in a ride-hailing app in India.",
              images = [image],
              questions
            }
      logInfo $ "RC takeover Grid response: " <> logCtx <> ", response=" <> encodeToText resp
      verifiedAt <- getCurrentTime
      pure (Just resp, Just image, judge ctx verifiedAt gridCfg scoring expected image questions resp)

data StageContext = StageContext
  { verificationId :: Text,
    driverId :: Id DP.Person,
    rcId :: Id DVRC.VehicleRegistrationCertificate,
    holder :: HolderSnapshot
  }

-- | Why a photo check came out INVALID, with whatever scores were known by then (for shadow-mode calibration).
data Rejection = Rejection
  { reason :: Text,
    rejectedInputs :: Maybe TakeoverInputs,
    rejectedScore :: Maybe Double,
    rejectedVehicleType :: Maybe Text
  }

orReject :: Maybe a -> Text -> Either Rejection a
orReject m reason = maybe (Left $ Rejection reason Nothing Nothing Nothing) Right m

-- | The check can't run: misconfiguration or a Grid outage, not the photo. Retryable for the driver and an
--   earlier VALID stays. Logged as an error: with the gate on, a misconfigured city blocks every takeover.
checkUnavailable :: (MonadFlow m) => Text -> Text -> m a
checkUnavailable logCtx reason = do
  logError $ "RC takeover photo check unavailable: " <> logCtx <> ", reason=" <> reason
  throwError RCTakeoverCheckUnavailable

-- | What a failed Grid call means for the driver.
data GridFailure
  = -- | Grid did no paid work (unreachable, 408/502/503/504, 429, 402 out of budget, a rejected key), or the
    --   call failed in a way we can't classify (e.g. the apiKey doesn't decrypt): retryable, attempt refunded.
    UnavailableRefunded
  | -- | Grid may have done paid work (a response timeout, another 5xx a bad image could cause): retryable,
    --   attempt still charged.
    UnavailableCharged
  | -- | Grid rejected the request or its answer didn't decode: INVALID, attempt charged.
    RequestRejected

decodeImage :: DTC.TransporterConfig -> Grid.GridCfg -> Text -> Either Rejection Grid.GridImage
decodeImage transporterConfig gridCfg raw =
  -- 10 MB when the city sets no document size limit: plenty for a phone photo.
  let docLimitBytes = fromMaybe 10 transporterConfig.maxAllowedDocSizeInMB * 1024 * 1024
      maxBytes = maybe docLimitBytes (min docLimitBytes) gridCfg.maxImageBytes
   in either (\err -> Left $ Rejection err Nothing Nothing Nothing) Right $ Grid.mkGridImageFromBase64 (Just maxBytes) raw

takeoverQuestions :: Text -> Grid.GridQuestions
takeoverQuestions plate =
  Grid.mkGridQuestions
    [ ( "vehicle_type",
        Grid.ChoiceQ
          "What kind of vehicle is the main subject of the photo?"
          ( ("auto", "Indian auto rickshaw (tuk-tuk, Bajaj RE style): a small three-wheeler with a single front wheel, an open or canvas-covered body and a driver seat in front")
              :| [ ("cab", "Four-wheeler car or taxi"),
                   ("bike", "Two-wheeler"),
                   ("other", "Some other vehicle"),
                   ("no_vehicle", "No vehicle in the photo")
                 ]
          )
      ),
      ("plate_visible", Grid.NoulQ "Is the vehicle number plate clearly visible and readable?"),
      ("plate_matches_rc", Grid.NoulQ (plateMatchesRcInstructions plate)),
      ("is_real_photo", Grid.NoulQ "Is this a real photo of a physical vehicle, not a photo of a screen, a printout or another photo?"),
      -- vehicle-specific wording in place of the shared-kernel built-in; same key, so Grid.getPhotoQuality still reads it
      ( Grid.photoQualityKey,
        Grid.ScoreQ
          "How usable is this photo for verifying the vehicle?"
          ("unusable: blurry, dark or plate cut off" :| ["poor", "ok", "good: sharp, well lit, full vehicle and plate visible"])
      )
    ]

-- | Auto plates are usually printed on two lines, and the split point varies ("KA01" / "AN3305",
--   "KA01A" / "N3305"). Asked only for the one-line form, the model scored a correct two-line plate as a
--   mismatch, so the question shows the common two-line splits of the same number.
plateMatchesRcInstructions :: Text -> Text
plateMatchesRcInstructions plate =
  "Does the vehicle's number plate show the registration " <> plate <> "? "
    <> twoLineHint
    <> "Ignore spaces, dots, dashes, the word IND and the hologram. "
    <> "Answer yes only if every character matches; compare look-alike characters carefully (A/N/M, 0/O/D, 1/I, 2/Z, 5/S, 8/B)."
  where
    twoLineHint
      | T.length plate >= 7 =
        let (top1, bottom1) = T.splitAt 4 plate
            (top2, bottom2) = T.splitAt (T.length plate - 5) plate
            splits = if top1 == top2 then [(top1, bottom1)] else [(top1, bottom1), (top2, bottom2)]
            showSplit (top, bottom) = "'" <> top <> "' on top and '" <> bottom <> "' below"
         in "The plate is often printed on two lines, for example " <> T.intercalate ", or " (map showSplit splits)
              <> ": read both lines together as one number. "
      | otherwise = "The plate may be printed on two lines: read both lines together as one number. "

-- | All five answers must be present and valid (decodeAnswers silently drops bad ones). The vehicle type is
--   a hard check, kept out of the score.
judge ::
  StageContext ->
  UTCTime ->
  Grid.GridCfg ->
  DTC.TakeoverScoring ->
  Text ->
  Grid.GridImage ->
  Grid.GridQuestions ->
  Grid.GridDecisionResp ->
  Either Rejection StagedTakeoverVerification
judge StageContext {..} verifiedAt gridCfg scoring expected image questions resp = do
  let answers = Grid.decodeAnswers questions resp
  vt <- Grid.getChoice "vehicle_type" answers `orReject` "vehicle_type answer missing or invalid"
  pv <- Grid.getNoul "plate_visible" answers `orReject` "plate_visible answer missing or invalid"
  pm <- Grid.getNoul "plate_matches_rc" answers `orReject` "plate_matches_rc answer missing or invalid"
  real <- Grid.getNoul "is_real_photo" answers `orReject` "is_real_photo answer missing or invalid"
  pq <- Grid.getPhotoQuality answers `orReject` "photo_quality answer missing or invalid"
  let inputs = TakeoverInputs {plateVisible = pv.pYes, plateMatchesRc = pm.pYes, isRealPhoto = real.pYes, photoQuality = pq.score / 3}
      reject :: Text -> Maybe Double -> Either Rejection a
      reject reason score = Left $ Rejection reason (Just inputs) score (Just vt.choice)
  score <- maybe (reject "takeoverScoring could not be applied" Nothing) Right $ combineTakeoverScore scoring inputs
  unless (vt.choice == expected) $ reject ("vehicle_type " <> vt.choice <> ", expected " <> expected) (Just score)
  unless (score >= scoring.takeoverScoreThreshold) $ reject "takeoverScore below threshold" (Just score)
  unless (passesFloors scoring inputs) $ reject "a score is below its floor" (Just score)
  pure
    StagedTakeoverVerification
      { verificationId,
        driverId,
        rcId,
        holder,
        imageSha256 = sha256Hex image.base64Data,
        imageSizeBytes = base64DecodedSize image.base64Data,
        vehicleType = vt.choice,
        vehicleTypeConfidence = vt.confidence,
        inputs,
        takeoverScore = score,
        scoring,
        requestedModel = gridCfg.model,
        resolvedModel = resp.model,
        verifiedAt,
        holderUnlinkedAt = Nothing
      }

-- | The only place the score formula lives. Weights, formula and threshold come from config; there are no
--   built-in values. Nothing (so INVALID) for an unknown formula or weights it can't apply.
--
--   - "v1-geomean" (recommended): Π xᵢ^(wᵢ / Σ wᵢ). Any low score pulls the total down hard, and a zero
--     with a positive weight gives zero, so a strong score can't hide a mismatched plate.
--   - "placeholder-weighted-mean": Σ wᵢ·xᵢ / Σ wᵢ, for local testing only; a strong score can make up for a
--     weak one, so don't enforce it.
--
--   (to build later) The weight and threshold values.
combineTakeoverScore :: DTC.TakeoverScoring -> TakeoverInputs -> Maybe Double
combineTakeoverScore scoring TakeoverInputs {..}
  | not (all (\w -> w >= 0 && not (isNaN w)) weights && totalWeight > 0) = Nothing
  | otherwise = case scoring.formulaVersion of
    "v1-geomean" -> Just $ product (zipWith (\w x -> x ** (w / totalWeight)) weights xs)
    "placeholder-weighted-mean" -> Just $ sum (zipWith (*) weights xs) / totalWeight
    _ -> Nothing
  where
    weights = [scoring.plateVisibleWeight, scoring.plateMatchesRcWeight, scoring.isRealPhotoWeight, scoring.photoQualityWeight]
    xs = [plateVisible, plateMatchesRc, isRealPhoto, photoQuality]
    totalWeight = sum weights

-- | Optional hard minimums the other scores can't compensate for.
passesFloors :: DTC.TakeoverScoring -> TakeoverInputs -> Bool
passesFloors scoring inputs =
  maybe True (inputs.plateMatchesRc >=) scoring.plateMatchesRcFloor
    && maybe True (inputs.isRealPhoto >=) scoring.isRealPhotoFloor

-- | Same derivation the vehicle row uses. Nothing for categories Grid isn't asked about (and no variant):
--   verify answers RCTakeoverNoClash and activation needs no photo (fails open, logged at activation).
expectedGridVehicleType :: DVRC.VehicleRegistrationCertificate -> Maybe Text
expectedGridVehicleType rc =
  rc.vehicleVariant <&> DV.castVehicleVariantToVehicleCategory >>= \case
    DVC.AUTO_CATEGORY -> Just "auto"
    DVC.CAR -> Just "cab"
    DVC.MOTORCYCLE -> Just "bike"
    DVC.AMBULANCE -> Nothing
    DVC.TRUCK -> Nothing
    DVC.BUS -> Nothing
    DVC.BOAT -> Nothing
    DVC.TOTO -> Nothing
    DVC.TRAIN -> Nothing
    DVC.FLIGHT -> Nothing

sha256Hex :: Text -> Text
sha256Hex t = show (Hash.hashWith Hash.SHA256 (encodeUtf8 t :: BS.ByteString))

-- | Bytes a padded base64 text decodes to (already validated by mkGridImageFromBase64).
base64DecodedSize :: Text -> Int
base64DecodedSize b64 = (T.length b64 `div` 4) * 3 - T.length (T.takeWhileEnd (== '=') b64)

-- | Charge one photo check. verifyRateLimit.limit checks, each within limitResetTimeInSec of the one before, lock
--   the driver out for limitResetTimeInSec from the last of them; then they get a fresh set. Stores each check's
--   POSIX second, newest first, under a key that expires limitResetTimeInSec after the latest check. A refused try
--   is not stored; onRefused gets the seconds left. The refusal keeps the 429 HITS_LIMIT_EXCEED of the kernel
--   limiter and adds errorPayload.retryAfterSec.
chargeAttempt :: (MonadFlow m, CacheFlow m r) => Text -> (Int -> m ()) -> m ()
chargeAttempt hitsKey onRefused = do
  now <- floor . utcTimeToPOSIXSeconds <$> getCurrentTime
  hits :: [Integer] <- fromMaybe [] <$> Redis.get hitsKey
  case hits of
    latest : _
      | length hits >= verifyRateLimit.limit -> do
        let retryAfterSec = fromInteger $ max 1 (latest + toInteger verifyRateLimit.limitResetTimeInSec - now)
        onRefused retryAfterSec
        throwError $ RCTakeoverPhotoHitsLimit retryAfterSec
    _ -> Redis.setExp hitsKey (now : hits) verifyRateLimit.limitResetTimeInSec

-- | Give back the attempt charged for a Grid call that got no answer: drops the newest stored check, so a refunded
--   last check never starts the lockout. Best effort: a lost refund only costs the driver one attempt.
refundAttempt :: (MonadFlow m, CacheFlow m r) => Text -> m ()
refundAttempt hitsKey =
  void . withTryCatch "refundTakeoverAttempt" $
    Redis.get hitsKey >>= \case
      Just (_ : rest :: [Integer]) -> Redis.setExp hitsKey rest verifyRateLimit.limitResetTimeInSec
      _ -> pure ()

-- * Activation

-- | The takeover gate. Runs after every existing activation check and before the holder is unlinked. Only a
--   staged VALID for this driver and RC counts, and only while the same holder still has the RC.
requireFreshTakeoverVerification :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DP.Person -> DVRC.VehicleRegistrationCertificate -> m StagedTakeoverVerification
requireFreshTakeoverVerification driverId rc = do
  let key = takeoverKey driverId rc.id
  Redis.safeGet key >>= \case
    Nothing -> rejectTakeover driverId rc "Vehicle photo required to take over this RC" RCTakeoverPhotoRequired
    Just staged -> do
      live <- currentHolderSnapshot driverId rc
      unless (live == Just staged.holder) $ do
        Redis.del key
        rejectTakeover driverId rc "Vehicle status changed, new photo required to take over this RC" RCTakeoverVerificationStale
      pure staged

-- | What a failed Grid call means, with a loggable reason. Never `show` an exception that carries the request:
--   ExternalAPICallError (servant's ClientError), ClientError and HttpException include the Authorization /
--   x-litellm-api-key header. Any other exception is logged by its type name only, never its text.
describeGridFailure :: SomeException -> (GridFailure, Text)
describeGridFailure err
  | Just (gridErr :: GridError.GridError) <- fromException err =
    (if GridError.isGridRetryable gridErr || gridErr == GridError.GridUnauthorized then UnavailableRefunded else RequestRejected, show gridErr)
  | Just (apiErr :: ExternalAPICallError) <- fromException err =
    second ("ExternalAPICallError: " <>) (describeClientError apiErr.clientError)
  -- These carry the request with its headers (x-litellm-api-key is not redacted): only the constructor name
  | Just (httpErr :: HTTP.HttpException) <- fromException err =
    ( case httpErr of
        HTTP.HttpExceptionRequest _ HTTP.ResponseTimeout -> UnavailableCharged
        _ -> UnavailableRefunded,
      "HttpException: " <> case httpErr of
        HTTP.HttpExceptionRequest _ content -> T.takeWhile (/= ' ') (show content)
        HTTP.InvalidUrlException _ _ -> "invalid url"
    )
  | Just (clientErr :: Servant.ClientError) <- fromException err =
    second ("ClientError: " <>) (describeClientError clientErr)
  -- The apiKey didn't decrypt. Not the photo's fault: retryable, refunded. Passetto's own requests carry only
  -- the ciphertext, but its Show includes the whole request, so log the parts that say why it failed.
  | Just (passettoErr :: PassettoClientError) <- fromException err =
    (UnavailableRefunded, "apiKey decrypt failed: " <> describePassettoFailure passettoErr)
  -- Not the photo's fault, so not INVALID and not charged: the driver can retry once fixed. Only the type
  -- name, since the text may carry a request with its headers.
  | SomeException e <- err = (UnavailableRefunded, "unexpected error: " <> show (typeOf e))

-- | A failed Grid HTTP call, the same however it was wrapped. Never the request: it carries the key header.
describeClientError :: Servant.ClientError -> (GridFailure, Text)
describeClientError = \case
  Servant.FailureResponse _ resp ->
    let code = statusCode (Servant.responseStatusCode resp)
     in ( if
              | code >= 500 -> UnavailableCharged
              | code == 402 -> UnavailableRefunded -- out of budget (LiteLLM): Grid ran nothing
              | otherwise -> RequestRejected,
          "status " <> show code
        )
  Servant.DecodeFailure _ _ -> (RequestRejected, "decode failure")
  Servant.UnsupportedContentType _ _ -> (RequestRejected, "unsupported content type")
  Servant.InvalidContentTypeHeader _ -> (RequestRejected, "invalid content type header")
  Servant.ConnectionError e
    -- the request reached Grid, which may have run (and billed) the model
    | Just (HTTP.HttpExceptionRequest _ HTTP.ResponseTimeout) <- fromException e -> (UnavailableCharged, "response timeout")
    | otherwise -> (UnavailableRefunded, "connection error")

-- | Why passetto couldn't decrypt the apiKey: its status and response body, or a JSON error (e.g. the key was
--   stored encrypted as raw text, not a JSON string). Aeson errors can quote the input ("... at 'sk-...'"),
--   which here is the decrypted key, so those are cut before the quote.
describePassettoFailure :: PassettoClientError -> Text
describePassettoFailure = \case
  UnexpectedResponse msg -> "unexpected response: " <> withoutInput msg
  PClientError clientErr -> case clientErr of
    Servant.FailureResponse _ resp ->
      "status "
        <> show (statusCode (Servant.responseStatusCode resp))
        <> ", body="
        <> T.take 300 (decodeUtf8 (BS.toStrict (Servant.responseBody resp)))
    Servant.DecodeFailure msg _ -> "response didn't decode: " <> withoutInput msg
    Servant.UnsupportedContentType _ _ -> "unsupported content type"
    Servant.InvalidContentTypeHeader _ -> "invalid content type header"
    Servant.ConnectionError e
      | Just (HTTP.HttpExceptionRequest _ content) <- fromException e -> "connection error: " <> T.takeWhile (/= ' ') (show content)
      | otherwise -> "connection error: " <> show (typeOf e)
  where
    withoutInput = T.take 300 . fst . T.breakOn " at '"

-- `Grid.decide` with the request and raw response logged. The apiKey is never logged; the image is logged as
-- size and sha256 only. Same call, manager and error mapping as the kernel's.
type GridDecisionRawAPI =
  "v1"
    :> "decisions"
    :> Header "Authorization" Text
    :> Header "x-litellm-api-key" Text
    :> ReqBody '[JSON] Grid.GridDecisionReq
    :> Post '[RawJSON] GridRawBody

data RawJSON

instance Accept RawJSON where
  contentType _ = contentType (Proxy @JSON)
  contentTypes _ = contentTypes (Proxy @JSON)

newtype GridRawBody = GridRawBody LBS.ByteString

instance MimeUnrender RawJSON GridRawBody where
  mimeUnrender _ = Right . GridRawBody

instance ToJSON GridRawBody where
  toJSON (GridRawBody b) = toJSON (decodeUtf8 (BS.toStrict b) :: Text)

decideLogged ::
  (MonadFlow m, CoreMetrics m, EncFlow m r, HasRequestId r, MonadReader r m) =>
  Grid.GridCfg ->
  Grid.GridDecisionReq ->
  m Grid.GridDecisionResp
decideLogged cfg req = do
  apiKey <-
    Catch.try (decrypt cfg.apiKey) >>= \case
      Left (e :: SomeException) -> do
        logError $ "Grid apiKey decrypt failed: " <> show e
        Catch.throwM e
      Right k -> pure k
  let (bearer, litellmKey) = case fromMaybe Grid.AuthorizationBearer cfg.authHeader of
        Grid.AuthorizationBearer -> (Just $ "Bearer " <> apiKey, Nothing)
        Grid.XLiteLLMApiKey -> (Nothing, Just apiKey)
  logInfo $
    "Grid request: POST "
      <> T.pack (Servant.showBaseUrl cfg.url)
      <> "/v1/decisions, authHeader="
      <> (if isJust bearer then "Authorization" else "x-litellm-api-key")
      -- the image as size and hash only: megabytes per line get cut by log pipelines, and it shows the vehicle
      <> ", body (images left out)="
      <> encodeToText req {Grid.images = []}
      <> ", images="
      <> T.intercalate "," ((\img -> "sizeBytes=" <> show (base64DecodedSize img.base64Data) <> " sha256=" <> sha256Hex img.base64Data) <$> req.images)
  res <-
    callAPI'
      (Just $ ET.ManagerSelector Grid.gridHttpManagerKey)
      cfg.url
      (ET.client (Proxy @GridDecisionRawAPI) bearer litellmKey req)
      "GRID-DECISION-API"
      (Proxy @GridDecisionRawAPI)
  let apiError = throwError . ExternalAPICallError (Just "GRID_API_ERROR") cfg.url
  case res of
    Left clientErr@(Servant.FailureResponse _ resp) -> do
      logError $
        "Grid raw response: status "
          <> show (statusCode (Servant.responseStatusCode resp))
          <> ", headers="
          <> show (toList (Servant.responseHeaders resp))
          <> ", body="
          <> decodeUtf8 (BS.toStrict (Servant.responseBody resp))
      maybe (apiError clientErr) (\(e :: GridError.GridError) -> throwError e) (fromResponse resp)
    Left clientErr -> do
      logError $ "Grid call failed: " <> show clientErr
      apiError clientErr
    Right (GridRawBody body) -> do
      logInfo $ "Grid raw response: status 200, body=" <> decodeUtf8 (BS.toStrict body)
      case A.eitherDecode body of
        Right resp -> pure resp
        Left msg ->
          apiError . Servant.DecodeFailure (T.pack msg) $
            Servant.Response {responseStatusCode = status200, responseHeaders = mempty, responseHttpVersion = http11, responseBody = body}

-- | Runs the holder's unlink with the staged check marked as having unlinked them, so a retry after a later
--   throw (in the unlink or in activateRC) knows the holder lost the RC here. If the unlink throws while the
--   holder still has the RC, the mark is cleared: a holder who then gives the RC up gets no push.
withHolderUnlinkMark :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Maybe StagedTakeoverVerification -> m () -> m ()
withHolderUnlinkMark Nothing unlink = unlink
withHolderUnlinkMark (Just staged) unlink = do
  now <- getCurrentTime
  setHolderUnlinkedAt staged (Just now)
  unlink `Catch.onException` do
    holderKeeps <- (== Just staged.holder.holderDriverId) . fmap (.driverId) <$> DAQuery.findActiveAssociationByRC staged.rcId True
    when holderKeeps $ setHolderUnlinkedAt staged Nothing

-- | Best effort: a failure only affects the holder's push on a retry. Keeps the remaining TTL, so the check
--   stays valid only as long as from verify.
setHolderUnlinkedAt :: (MonadFlow m, CacheFlow m r) => StagedTakeoverVerification -> Maybe UTCTime -> m ()
setHolderUnlinkedAt staged unlinkedAt = do
  let key = takeoverKey staged.driverId staged.rcId
  void . withTryCatch "setHolderUnlinkedAt" $ do
    remaining <- Redis.ttl key
    when (remaining > 0) $ Redis.setExp key staged {holderUnlinkedAt = unlinkedAt} (fromInteger remaining)

-- | The staged photo check for this driver and RC, if any. Used after a successful activation that found no
--   clash: the holder may have been unlinked by an earlier attempt whose activateRC threw (no rollback).
findStagedTakeoverVerification :: (MonadFlow m, CacheFlow m r) => Id DP.Person -> Id DVRC.VehicleRegistrationCertificate -> m (Maybe StagedTakeoverVerification)
findStagedTakeoverVerification driverId rcId = Redis.safeGet (takeoverKey driverId rcId)

-- | The failed attempt is the activating driver's, so the readable message goes on their link.
rejectTakeover :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DP.Person -> DVRC.VehicleRegistrationCertificate -> Text -> DriverOnboardingError -> m a
rejectTakeover driverId rc message err = do
  DAQuery.updateRcErrorMessage driverId rc.id message
  throwError err

-- | Called only after the takeover activation succeeded, and never fails it.
--
--   The VALID photo is stored at verify time ('storeTakeoverPhoto'). (to build later) An audit row for
--   the takeover itself: until then a masked log line (ids and scores; no image, no RC number) is its only record.
--
--   holderUnlinkedEarlier: this activation found no clash, and the record is written from the staged holder
--   snapshot (a retry after activateRC threw, or the holder lost the RC some other way within the TTL).
persistTakeoverAudit :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) => DVRC.VehicleRegistrationCertificate -> Maybe (Id DP.Person) -> Bool -> StagedTakeoverVerification -> m ()
persistTakeoverAudit rc mbPreviousHolderId holderUnlinkedEarlier staged = do
  res <- withTryCatch "persistTakeoverAudit" $ do
    rcNumber <- decrypt rc.certificateNumber
    logInfo $
      "RC takeover verified (audit storage pending): verificationId=" <> staged.verificationId
        <> ", rcId="
        <> rc.id.getId
        <> ", rcNumber="
        <> maskText rcNumber
        <> ", driverId="
        <> staged.driverId.getId
        <> ", previousHolderId="
        <> maybe "none" (.getId) mbPreviousHolderId
        <> ", holderUnlinkedEarlier="
        <> show holderUnlinkedEarlier
        <> ", vehicleType="
        <> staged.vehicleType
        <> ", inputs="
        <> show staged.inputs
        <> ", takeoverScore="
        <> show staged.takeoverScore
        <> ", scoring="
        <> show staged.scoring
  linkRes <- withTryCatch "persistTakeoverAudit:link" $ recordVerdictOnLink rc.id staged
  case linkRes of
    Left err -> logError $ "RC takeover verdict not stored on the new link: verificationId=" <> staged.verificationId <> ", error=" <> show err
    Right () -> pure ()
  -- Single use, even when the log above failed: a leftover key could be picked up by a later activation.
  -- Its own try: the activation has already happened, so a Redis error here must not fail the request.
  delRes <- withTryCatch "persistTakeoverAudit:del" $ Redis.del (takeoverKey staged.driverId rc.id)
  case delRes of
    Left err -> logError $ "RC takeover staged key not deleted: verificationId=" <> staged.verificationId <> ", error=" <> show err
    Right () -> pure ()
  case res of
    Right () -> pure ()
    Left err ->
      logError $
        "RC_TAKEOVER_AUDIT_FAILED: verificationId=" <> staged.verificationId <> ", rcId=" <> rc.id.getId <> ", driverId=" <> staged.driverId.getId
          <> ", previousHolderId="
          <> maybe "none" (.getId) mbPreviousHolderId
          <> ", takeoverScore="
          <> show staged.takeoverScore
          <> ", error="
          <> show err
