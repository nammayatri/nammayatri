module Storage.Queries.SearchRequestExtra where

import Control.Applicative ((<|>))
import Data.List (nubBy)
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationMapping as DLM
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import Domain.Types.Person (Person)
import qualified Domain.Types.RiderPreferredOption as DRPO
import Domain.Types.SearchRequest
import Domain.Utils (runConcurrentlyInChunks)
import EulerHS.Prelude (whenNothingM_)
import Kernel.Beam.Functions
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified SharedLogic.LocationMapping as SLM
import qualified Storage.Beam.SearchRequest as BeamSR
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import Storage.Queries.OrphanInstances.SearchRequest ()

createDSReq' :: (MonadFlow m, EsqDBFlow m r) => SearchRequest -> m ()
createDSReq' searchReq = do
  if fromMaybe False searchReq.isMultimodalSearch then createWithKVWithOptions (Just 21600) True searchReq else createWithKV searchReq

create :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => SearchRequest -> m ()
create dsReq = do
  _ <- whenNothingM_ (QL.findById dsReq.fromLocation.id) $ do QL.create dsReq.fromLocation
  _ <- whenJust dsReq.toLocation $ \location -> processLocation location
  createDSReq' dsReq
  where
    processLocation location = whenNothingM_ (QL.findById location.id) $ do QL.create location

createStopsLocation :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [DL.Location] -> m ()
createStopsLocation = QL.createMany

createDSReq :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => SearchRequest -> m ()
createDSReq = createDSReqWith (\location -> whenNothingM_ (QL.findById location.id) $ QL.create location)

createDSReqWithNewLocations :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => SearchRequest -> m ()
createDSReqWithNewLocations = createDSReqWith QL.create

createDSReqWith :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => (DL.Location -> m ()) -> SearchRequest -> m ()
createDSReqWith createEndpoint searchRequest = do
  mappings <-
    SLM.buildFreshLocationMappings searchRequest.id.getId DLM.SEARCH_REQUEST (Just searchRequest.merchantId) (Just searchRequest.merchantOperatingCityId) $
      [searchRequest.fromLocation.id] <> map (.id) searchRequest.stops <> maybeToList ((.id) <$> searchRequest.toLocation)
  let stopIds = map (.id) searchRequest.stops
      endpoints = nubBy (\a b -> a.id == b.id) $ filter (\location -> location.id `notElem` stopIds) (searchRequest.fromLocation : maybeToList searchRequest.toLocation)
  runConcurrentlyInChunks 5 "createSearchRequestLocations" $
    map QL.create searchRequest.stops
      <> map QLM.create mappings
      <> map createEndpoint endpoints
  createDSReq' searchRequest

findById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id SearchRequest -> m (Maybe SearchRequest)
findById (Id searchRequestId) = findOneWithKV [Se.Is BeamSR.id $ Se.Eq searchRequestId]

findAllByPerson :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m [SearchRequest]
findAllByPerson (Id personId) = findAllWithKV [Se.Is BeamSR.riderId $ Se.Eq personId]

-- | Marks a parent as having a walk-and-save suggestion, so the readers can tell without
-- going looking. One write on the uncommon path in exchange for no read on the common one.
updateHasBetterPointSuggestion :: (MonadFlow m, EsqDBFlow m r) => Id SearchRequest -> m ()
updateHasBetterPointSuggestion (Id searchRequestId) =
  updateOneWithKV
    [Se.Set BeamSR.hasBetterPointSuggestion (Just True)]
    [Se.Is BeamSR.id (Se.Eq searchRequestId)]

-- | The rider's latest ride search. A corporate shuttle seat is a search request too (SharedLogic.CorporateShuttle.Trips),
-- made ahead by a job and never one the rider typed, so it is left out by its preferred option.
findLatestSearchRequest :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m (Maybe SearchRequest)
findLatestSearchRequest (Id riderId) = findAllWithOptionsKV [Se.And [Se.Is BeamSR.riderId $ Se.Eq riderId, Se.Or [Se.Is BeamSR.riderPreferredOption $ Se.Eq Nothing, Se.Is BeamSR.riderPreferredOption $ Se.Not $ Se.Eq (Just DRPO.SharedRoute)]]] (Se.Desc BeamSR.createdAt) (Just 1) Nothing <&> listToMaybe

-- | The rider's last ride search in KV; a corporate shuttle trip is not one (see 'findLatestSearchRequest').
findLastSearchRequestInKV :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> m (Maybe SearchRequest)
findLastSearchRequestInKV (Id riderId) = findAllFromKvRedis [Se.And [Se.Is BeamSR.riderId $ Se.Eq riderId, Se.Or [Se.Is BeamSR.riderPreferredOption $ Se.Eq Nothing, Se.Is BeamSR.riderPreferredOption $ Se.Not $ Se.Eq (Just DRPO.SharedRoute)]]] (Just $ Se.Desc BeamSR.createdAt) <&> listToMaybe

updateCustomerExtraFeeAndPaymentMethod :: (MonadFlow m, EsqDBFlow m r) => Id SearchRequest -> Maybe Price -> Maybe Price -> Maybe Payment.PaymentMethodId -> Maybe DMPM.PaymentInstrument -> m ()
updateCustomerExtraFeeAndPaymentMethod (Id searchReqId) customerExtraFee negativeFareAdjustment paymentMethodId paymentInstrument =
  updateOneWithKV
    [ Se.Set BeamSR.customerExtraFee $ customerExtraFee <&> (.amountInt),
      Se.Set BeamSR.customerExtraFeeAmount $ customerExtraFee <&> (.amount),
      Se.Set BeamSR.negativeFareAdjustment $ negativeFareAdjustment <&> (.amountInt),
      Se.Set BeamSR.negativeFareAdjustmentAmount $ negativeFareAdjustment <&> (.amount),
      Se.Set BeamSR.currency $ (customerExtraFee <&> (.currency)) <|> (negativeFareAdjustment <&> (.currency)),
      Se.Set BeamSR.selectedPaymentMethodId paymentMethodId,
      Se.Set BeamSR.selectedPaymentInstrument paymentInstrument
    ]
    [Se.Is BeamSR.id (Se.Eq searchReqId)]

updateAutoAssign :: (MonadFlow m, EsqDBFlow m r) => Id SearchRequest -> Bool -> Bool -> m ()
updateAutoAssign (Id searchRequestId) autoAssignedEnabled autoAssignedEnabledV2 = do
  updateOneWithKV
    [ Se.Set BeamSR.autoAssignEnabled $ Just autoAssignedEnabled,
      Se.Set BeamSR.autoAssignEnabledV2 $ Just autoAssignedEnabledV2
    ]
    [Se.Is BeamSR.id (Se.Eq searchRequestId)]

updateMultipleByRequestId :: (MonadFlow m, EsqDBFlow m r) => Id SearchRequest -> Bool -> Bool -> Maybe Bool -> m ()
updateMultipleByRequestId (Id searchRequestId) autoAssignedEnabled autoAssignedEnabledV2 isAdvanceBookingEnabled = do
  updateOneWithKV
    [ Se.Set BeamSR.autoAssignEnabled $ Just autoAssignedEnabled,
      Se.Set BeamSR.autoAssignEnabledV2 $ Just autoAssignedEnabledV2,
      Se.Set BeamSR.isAdvanceBookingEnabled isAdvanceBookingEnabled
    ]
    [Se.Is BeamSR.id (Se.Eq searchRequestId)]

updateDisability :: (MonadFlow m, EsqDBFlow m r) => Id SearchRequest -> Maybe Text -> m ()
updateDisability (Id searchRequestId) disability = do
  updateOneWithKV
    [Se.Set BeamSR.disabilityTag disability]
    [Se.Is BeamSR.id (Se.Eq searchRequestId)]

-- | A rider's shared-route searches (a seat on a corporate shuttle run each) whose start time falls in the window.
findAllSharedRouteByRiderIdInWindow :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id Person -> UTCTime -> UTCTime -> m [SearchRequest]
findAllSharedRouteByRiderIdInWindow (Id personId) from to =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamSR.riderId $ Se.Eq personId,
          Se.Is BeamSR.riderPreferredOption $ Se.Eq (Just DRPO.SharedRoute),
          Se.Is BeamSR.startTime $ Se.GreaterThanOrEq from,
          Se.Is BeamSR.startTime $ Se.LessThan to
        ]
    ]

-- | A city's shared-route searches whose start time falls in the window: the seats of one shuttle session. The city is
-- not a KV secondary key, so this reads Postgres: a search written a moment ago is missing and one changed a moment ago
-- is as it was, until the drainer writes them (SharedLogic.CorporateShuttle.Trips re-reads each by id, and reads the
-- seats a request has just written by their ids).
findAllSharedRouteByCityInWindow :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id MerchantOperatingCity -> UTCTime -> UTCTime -> m [SearchRequest]
findAllSharedRouteByCityInWindow (Id cityId) from to =
  findAllWithKVAndConditionalDB
    [ Se.And
        [ Se.Is BeamSR.merchantOperatingCityId $ Se.Eq (Just cityId),
          Se.Is BeamSR.riderPreferredOption $ Se.Eq (Just DRPO.SharedRoute),
          Se.Is BeamSR.startTime $ Se.GreaterThanOrEq from,
          Se.Is BeamSR.startTime $ Se.LessThan to
        ]
    ]
    Nothing

findAllById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => [Text] -> m [SearchRequest]
findAllById srids = findAllWithKV [Se.Is BeamSR.id $ Se.In srids]

updateStartTime :: (MonadFlow m, EsqDBFlow m r) => Id SearchRequest -> UTCTime -> m ()
updateStartTime (Id searchRequestId) startTime = do
  updateOneWithKV
    [Se.Set BeamSR.startTime startTime]
    [Se.Is BeamSR.id (Se.Eq searchRequestId)]

updateOffersFraudCheckFailureReason :: (MonadFlow m, EsqDBFlow m r) => Id SearchRequest -> Text -> m ()
updateOffersFraudCheckFailureReason (Id searchRequestId) failureReason = do
  updateOneWithKV
    [Se.Set BeamSR.offersFraudCheckFailureReason (Just failureReason)]
    [ Se.Is BeamSR.id (Se.Eq searchRequestId),
      Se.Is BeamSR.offersFraudCheckFailureReason (Se.Eq Nothing)
    ]

updateFromSpecialLocationId :: (MonadFlow m, EsqDBFlow m r) => Id SearchRequest -> Maybe Text -> m ()
updateFromSpecialLocationId (Id searchRequestId) fromSpecialLocationId =
  updateOneWithKV
    [Se.Set BeamSR.fromSpecialLocationId fromSpecialLocationId]
    [Se.Is BeamSR.id (Se.Eq searchRequestId)]
