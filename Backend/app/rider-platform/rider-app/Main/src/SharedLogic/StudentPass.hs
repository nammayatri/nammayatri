module SharedLogic.StudentPass
  ( RoutePair (..),
    RoutePairCheck (..),
    studentPassIntegratedBPPConfig,
    checkRoutePair,
    processRoutePairs,
    uniqueRoutePairs,
    studentPassAmount,
    loadStudentPass,
    isAllowedStudentStatus,
    checkStudentPassRoute,
    saveStudentPassRoutes,
    studentPassConfigFromPass,
    verifyStudentPass,
  )
where

import qualified API.Types.UI.Pass as PassAPI
import qualified BecknV2.OnDemand.Enums as Enums
import qualified Data.List as L
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Domain.Types.FRFSStageFare as DFRFSStageFare
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Pass as DPass
import qualified Domain.Types.PassOverrideConfig as DPassOverrideConfig
import qualified Domain.Types.PassType as DPassType
import qualified Domain.Types.PassVerifyTransaction as DPassVerifyTransaction
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RouteStopMapping as Fields
import qualified Domain.Types.Station as Fields
import Domain.Types.StudentPassDetails (RoutePair (..))
import qualified Domain.Types.StudentPassDetails as DSPD
import qualified Environment
import EulerHS.Prelude hiding (id, pass)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Types.Common (HighPrecMoney, Meters (..), highPrecMetersToMeters)
import qualified Kernel.Types.Id as Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common (fromMaybeM, getCurrentTime, throwError)
import qualified Kernel.Utils.Common as Utils
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.CachedQueries.Pass as CQPass
import qualified Storage.CachedQueries.PassType as CQPassType
import qualified Storage.Queries.FRFSStageFare as QFRFSStageFare
import qualified Storage.Queries.StudentPassDetails as QStudentPassDetails
import Tools.Error

data RoutePairCheck = RoutePairCheck
  { forwardRouteCodes :: [Text],
    reverseRouteCodes :: [Text],
    numberOfStages :: Int
  }
  deriving (Show, Eq)

studentPassConfigFromPass :: Utils.MonadFlow m => DPass.Pass -> m DPassOverrideConfig.StudentPassConfig
studentPassConfigFromPass pass =
  (pass.passExtraConfig >>= DPassOverrideConfig.extraStudentPassConfig)
    & fromMaybeM (InvalidRequest $ "Pass has no student pass config: " <> pass.id.getId)

studentPassIntegratedBPPConfig :: Id.Id DMOC.MerchantOperatingCity -> Environment.Flow DIBC.IntegratedBPPConfig
studentPassIntegratedBPPConfig moid = SIBC.findIntegratedBPPConfig Nothing moid Enums.BUS DIBC.MULTIMODAL

-- Direct routes only, the same check route pass uses; Nothing when no bus runs from src to dest.
checkRoutePair :: DIBC.IntegratedBPPConfig -> Text -> Text -> Environment.Flow (Maybe RoutePairCheck)
checkRoutePair integratedBPPConfig srcStopCode destStopCode
  | srcStopCode == destStopCode = throwError (InvalidRequest "Source and destination stops must be different")
  | otherwise = do
    forwardSpans <- FRFSUtils.stopPairStageSpans integratedBPPConfig srcStopCode destStopCode
    case FRFSUtils.mostCommonStage forwardSpans of
      Nothing -> pure Nothing
      Just stage -> do
        reverseSpans <- FRFSUtils.stopPairStageSpans integratedBPPConfig destStopCode srcStopCode
        pure . Just $
          RoutePairCheck
            { forwardRouteCodes = L.nub (map (.routeCode) forwardSpans),
              reverseRouteCodes = L.nub (map (.routeCode) reverseSpans),
              numberOfStages = max 1 stage
            }

uniqueRoutePairs :: [RoutePair] -> [RoutePair]
uniqueRoutePairs = L.nubBy (\a b -> a.srcStopId == b.srcStopId && a.destStopId == b.destStopId)

processRoutePairs :: DIBC.IntegratedBPPConfig -> [RoutePair] -> Environment.Flow ([Text], [RoutePair], Int)
processRoutePairs integratedBPPConfig routePairs = do
  results <- forM (uniqueRoutePairs routePairs) $ \pair -> do
    pairCheck <-
      checkRoutePair integratedBPPConfig pair.srcStopId pair.destStopId
        >>= fromMaybeM (StudentPassRouteUnserviceable pair.srcStopId pair.destStopId)
    srcLatLong <- stopLatLong integratedBPPConfig pair.srcStopId
    destLatLong <- stopLatLong integratedBPPConfig pair.destStopId
    let forwardPair =
          RoutePair
            { srcStopName = pair.srcStopName,
              srcStopId = pair.srcStopId,
              destStopName = pair.destStopName,
              destStopId = pair.destStopId,
              srcLatLong = Just srcLatLong,
              destLatLong = Just destLatLong
            }
        reversePair =
          RoutePair
            { srcStopName = pair.destStopName,
              srcStopId = pair.destStopId,
              destStopName = pair.srcStopName,
              destStopId = pair.srcStopId,
              srcLatLong = Just destLatLong,
              destLatLong = Just srcLatLong
            }
        savedPairs = forwardPair : [reversePair | not (null pairCheck.reverseRouteCodes)]
    pure (pairCheck.forwardRouteCodes <> pairCheck.reverseRouteCodes, savedPairs, pairCheck.numberOfStages)
  pure
    ( L.nub (concatMap (\(routeCodes, _, _) -> routeCodes) results),
      concatMap (\(_, pairs, _) -> pairs) results,
      sum (map (\(_, _, stages) -> stages) results)
    )

stopLatLong :: DIBC.IntegratedBPPConfig -> Text -> Environment.Flow LatLong
stopLatLong integratedBPPConfig stopCode = do
  mbStation <- OTPRest.getStationByGtfsIdAndStopCode stopCode integratedBPPConfig
  let mbStationLatLong = do
        station <- mbStation
        lat <- station.lat
        lon <- station.lon
        pure LatLong {lat, lon}
  case mbStationLatLong of
    Just latLong -> pure latLong
    Nothing -> do
      mappings <- OTPRest.getRouteStopMappingByStopCode stopCode integratedBPPConfig
      ((.stopPoint) <$> listToMaybe mappings) & fromMaybeM (InvalidRequest $ "Missing coordinates for stop " <> stopCode)

loadStudentPass :: Id.Id DM.Merchant -> Id.Id DPass.Pass -> Environment.Flow DPass.Pass
loadStudentPass merchantId passId = do
  pass <- CQPass.findById passId >>= fromMaybeM (PassNotFound passId.getId)
  unless (pass.merchantId == merchantId) $ throwError (PassNotFound passId.getId)
  passType <- CQPassType.findById pass.passTypeId >>= fromMaybeM (PassTypeNotFound pass.passTypeId.getId)
  unless (passType.passEnum == Just DPassType.StudentPass) $ throwError (InvalidRequest $ "Not a student pass: " <> passId.getId)
  pure pass

isAllowedStudentStatus :: DPassOverrideConfig.StudentPassConfig -> Maybe Text -> Bool
isAllowedStudentStatus config = maybe False (\status -> normalise status `elem` map normalise config.allowedStudentStatuses)
  where
    normalise = T.toLower . T.strip

checkStudentPassRoute ::
  (Maybe (Id.Id DP.Person), Id.Id DM.Merchant) ->
  PassAPI.StudentPassRouteCheckReq ->
  Environment.Flow PassAPI.StudentPassRouteCheckResp
checkStudentPassRoute (mbPersonId, merchantId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "personId")
  rateLimitOptions <- asks (.searchRateLimitOptions)
  checkSlidingWindowLimitWithOptions ("StudentPassRouteCheck:PersonId:" <> personId.getId) rateLimitOptions
  pass <- loadStudentPass merchantId req.passId
  integratedBPPConfig <- studentPassIntegratedBPPConfig pass.merchantOperatingCityId
  checkRoutePair integratedBPPConfig req.sourceStopCode req.destinationStopCode <&> \case
    Nothing ->
      PassAPI.StudentPassRouteCheckResp
        { serviceable = False,
          numberOfStages = Nothing,
          routeCodes = [],
          reverseServiceable = False
        }
    Just pairCheck ->
      PassAPI.StudentPassRouteCheckResp
        { serviceable = True,
          numberOfStages = Just pairCheck.numberOfStages,
          routeCodes = pairCheck.forwardRouteCodes,
          reverseServiceable = not (null pairCheck.reverseRouteCodes)
        }

saveStudentPassRoutes ::
  (Maybe (Id.Id DP.Person), Id.Id DM.Merchant) ->
  Id.Id DSPD.StudentPassDetails ->
  PassAPI.StudentPassRoutesReq ->
  Environment.Flow PassAPI.StudentPassRoutesResp
saveStudentPassRoutes (mbPersonId, merchantId) detailsId req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "personId")
  rateLimitOptions <- asks (.searchRateLimitOptions)
  checkSlidingWindowLimitWithOptions ("StudentPassRoutes:PersonId:" <> personId.getId) rateLimitOptions
  details <- QStudentPassDetails.findById detailsId >>= fromMaybeM (StudentPassDetailsNotFound detailsId.getId)
  unless (details.merchantId == merchantId) $ throwError (StudentPassDetailsNotFound detailsId.getId)
  unless (details.personId == personId) $
    throwError $
      if details.lookupStatus == DSPD.LINKED
        then StudentPassRecordAlreadyLinked
        else StudentPassDetailsNotFound detailsId.getId
  unless (details.lookupStatus `elem` [DSPD.FOUND, DSPD.LINKED]) $ throwError StudentNotEligible
  pass <- loadStudentPass merchantId req.passId
  config <- studentPassConfigFromPass pass
  unless (isAllowedStudentStatus config details.currentStatusOfStudent) $ do
    QStudentPassDetails.updateLookupStatus DSPD.INELIGIBLE detailsId
    throwError StudentNotEligible
  let pairs = uniqueRoutePairs req.routePairs
  when (null pairs || length pairs > config.maxRoutePairs) $
    throwError (StudentPassTooManyRoutePairs config.maxRoutePairs)
  integratedBPPConfig <- studentPassIntegratedBPPConfig details.merchantOperatingCityId
  (routeIds, savedPairs, stages) <- processRoutePairs integratedBPPConfig pairs
  otherLinked <- QStudentPassDetails.findAllByPersonIdAndLookupStatus personId DSPD.LINKED
  forM_ (filter ((/= detailsId) . (.id)) otherLinked) $ \row ->
    QStudentPassDetails.updateLookupStatus DSPD.FOUND row.id
  now <- getCurrentTime
  QStudentPassDetails.updateByPrimaryKey
    details
      { DSPD.routePairs = savedPairs,
        DSPD.applicableRouteIds = Just routeIds,
        DSPD.numberOfStages = Just stages,
        DSPD.lookupStatus = DSPD.LINKED,
        DSPD.updatedAt = now
      }
  amount <- studentPassAmount config stages
  pure PassAPI.StudentPassRoutesResp {amount, numberOfStages = stages}

-- The row with the highest stage not above numberOfStages; above every row, the highest row applies.
studentPassAmount :: DPassOverrideConfig.StudentPassConfig -> Int -> Environment.Flow HighPrecMoney
studentPassAmount config numberOfStages = do
  stageFares <- QFRFSStageFare.findAllByFarePolicyId (Id.Id config.stageFarePolicyId)
  let applicable = reverse (L.sortOn (.stage) (filter ((<= numberOfStages) . (.stage)) stageFares))
  ((.amount) <$> listToMaybe applicable :: Maybe HighPrecMoney)
    & fromMaybeM (InvalidRequest $ "No student pass fare for " <> show numberOfStages <> " stages")

verifyStudentPass ::
  Meters ->
  Int ->
  [Text] ->
  [LatLong] ->
  Maybe Text ->
  [NandiTypes.RouteStopMappingInMemoryServer] ->
  DPassVerifyTransaction.PassVerifiedStatus
verifyStudentPass thresholdMeters minMatchingStops studentRouteIds studentStops mbBusRouteCode routeStopMapping =
  let applicableRouteIds = filter (not . T.null) (map T.strip studentRouteIds)
      primaryMatch = case T.strip <$> mbBusRouteCode of
        Just rc | not (T.null rc) -> rc `elem` applicableRouteIds
        _ -> False
   in if primaryMatch
        then DPassVerifyTransaction.FULLY_VERIFIED
        else
          let busStops = map (.stopPoint) routeStopMapping
              isWithinThreshold bus user =
                getMeters (highPrecMetersToMeters (distanceBetweenInMeters bus user)) <= getMeters thresholdMeters
              matchingStopCount = length [() | bus <- busStops, user <- studentStops, isWithinThreshold bus user]
           in if matchingStopCount >= minMatchingStops
                then DPassVerifyTransaction.PARTIALLY_VERIFIED
                else DPassVerifyTransaction.NOT_VERIFIED
