{-# OPTIONS_GHC -Wwarn=x-partial #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Domain.Action.UI.MultimodalConfirm
  ( postMultimodalInitiate,
    postMultimodalInitiateSimpl,
    postMultimodalConfirm,
    getMultimodalBookingInfo,
    getMultimodalBookingList,
    postMultimodalOrderSwitchTaxi,
    getMultimodalBookingPaymentStatus,
    postMultimodalSwitch,
    postMultimodalRiderLocation,
    postMultimodalJourneyCancel,
    postMultimodalExtendLeg,
    postMultimodalJourneyLegSkip,
    postMultimodalJourneyLegAddSkippedLeg,
    getMultimodalJourneyStatus,
    postMultimodalExtendLegGetfare,
    postMultimodalJourneyFeedback,
    getMultimodalFeedback,
    getMultimodalUserPreferences,
    postMultimodalUserPreferences,
    postMultimodalTransitOptionsLite,
    postMultimodalOrderSwitchFRFSTier,
    getPublicTransportData,
    getPublicTransportVehicleData,
    postPublicTransportVehicleDataBlock,
    getPublicTransportBlockedVehicles,
    getMultimodalOrderGetLegTierOptions,
    postMultimodalPaymentUpdateOrder,
    postMultimodalOrderSublegSetStatus,
    postMultimodalOrderSublegSetTrackingStatus,
    postMultimodalTicketVerify,
    postMultimodalComplete,
    postMultimodalOrderSoftCancel,
    postMultimodalOrderSoftCancel',
    getMultimodalOrderCancelStatus,
    postMultimodalOrderCancel,
    postMultimodalOrderCancel',
    postMultimodalOrderReschedule,
    postMultimodalOrderReschedule',
    getMultimodalOrderSimilarJourneyLegs,
    postMultimodalOrderSwitchJourneyLeg,
    postMultimodalOrderChangeStops,
    postMultimodalRouteServiceability,
    postMultimodalRouteAvailability,
    postMultimodalSwitchRoute,
    postMultimodalOrderSublegSetOnboardedVehicleDetails,
    postMultimodalSetRouteName,
    postMultimodalUpdateBusLocation,
    postStoreTowerInfo,
    getMultimodalTrackStopRoutes,
    postMultimodalFavouriteBusUpcoming,
  )
where

import qualified API.Types.UI.FRFSTicketService as FRFSTicketService
import qualified API.Types.UI.FRFSTicketService as FRFSTicketServiceAPI
import qualified API.Types.UI.MultimodalConfirm
import qualified API.Types.UI.MultimodalConfirm as ApiTypes
import qualified API.Types.UI.MultimodalConfirm as RouteWithLiveVehicle (RouteWithLiveVehicle (..))
import qualified API.UI.CancelSearch as CancelSearch
import qualified API.UI.Rating as Rating
import BecknV2.FRFS.Enums
import qualified BecknV2.FRFS.Enums as Spec
import qualified BecknV2.FRFS.Utils as Utils
import qualified BecknV2.OnDemand.Enums as Enums
import Control.Concurrent (modifyMVar)
import Control.Monad.Extra (mapMaybeM)
import Data.Aeson (defaultOptions)
import qualified Data.HashMap.Strict as HashMap
import Data.Int ()
import Data.List (nub, nubBy, partition)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day, defaultTimeLocale, formatTime, parseTimeM, utctDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import qualified Domain.Action.UI.BBPS as BBPS
import qualified Domain.Action.UI.Dispatcher as Dispatcher
import qualified Domain.Action.UI.FRFSTicketService as FRFSTicketService
import qualified Domain.Action.UI.Feedback as DFeedback
import qualified Domain.Action.UI.ParkingBooking as ParkingBooking
import qualified Domain.Action.UI.Pass as Pass
import qualified Domain.Action.UI.Person as Fields
import qualified Domain.Action.UI.SavedReqLocation as DSavedReqLocation
import qualified Domain.Types.CancellationReason as SCR
import qualified Domain.Types.Common as DTrip
import qualified Domain.Types.DepotManager as Fields
import qualified Domain.Types.DeviceVehicleMapping as Fields
import qualified Domain.Types.Estimate as DEstimate
import qualified Domain.Types.EstimateStatus as DEst
import qualified Domain.Types.FRFSQuote as DFRFSQuote
import qualified Domain.Types.FRFSQuoteCategory as Fields
import Domain.Types.FRFSQuoteCategoryType (FRFSQuoteCategoryType (..))
import qualified Domain.Types.FRFSRouteDetails
import qualified Domain.Types.FRFSSearch as DFRFSSearch
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketBookingFeedback as Fields
import qualified Domain.Types.FRFSTicketBookingPayment as DFRFSTicketBookingPayment
import qualified Domain.Types.FRFSTicketStatus as DFRFSTicketStatus
import qualified Domain.Types.FRFSVehicleServiceTier as Fields
import qualified Domain.Types.FeedbackForm as DFeedbackForm
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Journey
import qualified Domain.Types.JourneyFeedback as JFB
import qualified Domain.Types.JourneyLeg as DJourneyLeg
import qualified Domain.Types.JourneyLegMapping as Fields
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.MultimodalPreferences as DMP
import qualified Domain.Types.Person
import qualified Domain.Types.PersonPTStats as DPUS
import qualified Domain.Types.PurchasedPassPayment as DPurchasedPassPayment
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.RouteDetails as RD
import qualified Domain.Types.RouteStopMapping as DRSM
import Domain.Types.RouteStopTimeTable (SourceType (..))
import qualified Domain.Types.SavedReqLocation as DSRL
import qualified Domain.Types.Station as DStation
import qualified Domain.Types.VehicleActionHistory
import qualified Domain.Types.VehicleSeatLayoutMapping as Fields
import Domain.Utils (castTravelModeToVehicleCategory, mapConcurrently)
import Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (all, any, catMaybes, concatMap, elem, find, forM_, groupBy, id, length, map, mapM_, null, readMaybe, sum, toList, whenJust)
import qualified ExternalBPP.CallAPI as CallExternalBPP
import qualified ExternalBPP.ExternalAPI.CallAPI as DirectExternalBPP
import qualified ExternalBPP.ExternalAPI.Types
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps.Google.MapsClient.Types (LatLngV2 (..), LocationV2 (..), WayPointV2 (..))
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.MultiModal.Interface as MultiModal
import Kernel.External.MultiModal.Interface.Types as MultiModalTypes
import Kernel.Prelude hiding (foldl')
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer (produceMessage)
import Kernel.Streaming.Kafka.Producer.Types
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Id
import qualified Kernel.Types.TimeBound as DTB
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTimeAPI)
import Kernel.Utils.TH
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.JourneyLeg.Common.FRFSJourneyUtils as JLCF
import qualified Lib.JourneyLeg.Types as JL
import Lib.JourneyLeg.Types.Taxi
import Lib.JourneyModule.Base
import qualified Lib.JourneyModule.Base as JM
import Lib.JourneyModule.Location
import qualified Lib.JourneyModule.RouteServiceability as JMRouteServiceability
import qualified Lib.JourneyModule.State.Types as JMState
import qualified Lib.JourneyModule.Types as JMTypes
import qualified Lib.JourneyModule.Utils as JLU
import qualified Lib.JourneyModule.Utils as JMU
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import qualified SharedLogic.Cancel as SharedCancel
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.Finance.PassPoints as PassPoints
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.OnePass as OnePass
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.PersonPTStats as SPUS
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.BecknConfig as CQBC
import qualified Storage.CachedQueries.FRFSVehicleServiceTier as CQFRFSVehicleServiceTier
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MultiModalBus as CQMMB
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.CachedQueries.VehicleSeatLayoutMappingExtra as CQVehicleSeatLayoutMapping
import Storage.ConfigPilot.Config.BecknConfig (BecknConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.DepotManager as QDepotManager
import qualified Storage.Queries.DeviceVehicleMapping as QDeviceVehicleMapping
import qualified Storage.Queries.Estimate as QEstimate
import qualified Storage.Queries.FRFSQuote as QFRFSQuote
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory
import qualified Storage.Queries.FRFSTicket as QFRFSTicket
import Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import qualified Storage.Queries.FRFSTicketBookingFeedback as QFRFSTicketBookingFeedback
import qualified Storage.Queries.FRFSTicketBookingPayment as QFRFSTicketBookingPayment
import qualified Storage.Queries.Journey as QJourney
import Storage.Queries.JourneyFeedback as SQJFB
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Storage.Queries.JourneyLegExtra as QJourneyLegExtra
import qualified Storage.Queries.JourneyLegMapping as QJourneyLegMapping
import Storage.Queries.MultimodalPreferences as QMP
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSearchRequestLite
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RouteDetails as QRouteDetails
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import qualified Storage.Queries.VehicleActionHistory as QVAH
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Tools.Error
import qualified Tools.Error as StationError
import qualified Tools.EventTracking as ET
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import qualified Tools.Metrics.BAPMetrics as BAPMetrics
import Tools.MultiModal as MM
import qualified Tools.MultiModal as TMultiModal
import qualified Tools.Payment as Payment

-- Custom JSON instance for PublicTransportData with omitNothingFields
-- Type of these fields are Defined in Backend/app/rider-platform/rider-app/Main/src-read-only/API/Types/UI/MultimodalConfirm.hs
$(deriveJSONOmitNothing ''API.Types.UI.MultimodalConfirm.TransportRoute)
$(deriveJSONOmitNothing ''API.Types.UI.MultimodalConfirm.TransportStation)
$(deriveJSONOmitNothing ''API.Types.UI.MultimodalConfirm.TransportRouteStopMapping)
$(deriveJSONOmitNothing ''API.Types.UI.MultimodalConfirm.PublicTransportData)

runAction :: Id Domain.Types.Journey.Journey -> Environment.Flow a -> Environment.Flow a
runAction = runActionOn "infoLock-" 10

-- | A longer, leg-count-scaled lease than 'runAction''s flat 10s default (each leg can run its own
-- 60s-budgeted BPP confirm), and its own lock key so a slow confirm doesn't block info/initiate polling.
runMultimodalConfirmAction :: Int -> Id Domain.Types.Journey.Journey -> Environment.Flow a -> Environment.Flow a
runMultimodalConfirmAction = runActionOn "confirmLock-"

-- | Floored for a short journey's own margin, capped so a pathological leg count can't hold the
-- lock indefinitely.
multimodalConfirmLockTtlSec :: Int -> Int
multimodalConfirmLockTtlSec legCount = min 600 (max 120 (legCount * 70))

runActionOn :: Text -> Int -> Id Domain.Types.Journey.Journey -> Environment.Flow a -> Environment.Flow a
runActionOn lockKeyPrefix ttlSec journeyId action = do
  if journeyId.getId == ""
    then action
    else do
      t0 <- getCurrentTime
      JMU.measureLatency
        ( Redis.withWaitAndLockRedis lockKey ttlSec 5000 $ do
            t1 <- getCurrentTime
            logInfo $ "[MMLatency] runAction lockWait Latency: " <> show (diffUTCTime t1 t0) <> " seconds"
            action
        )
        ("runAction withWaitAndLockRedis journeyId: " <> journeyId.getId)
  where
    lockKey = lockKeyPrefix <> journeyId.getId

postMultimodalInitiate ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe [ServiceTierType] ->
    Environment.Flow ApiTypes.JourneyInfoResp
  )
postMultimodalInitiate (mbPersonId, _merchantId) journeyId mbEnforceFRFSPass filterServiceAndJrnyType mbHasPasses mbNewServiceTiers = withTimeAPI "multimodalInitiate" "total" $ do
  runAction journeyId $ do
    journeyLegs <- JMU.measureLatency (QJourneyLeg.getJourneyLegs journeyId) "QJourneyLeg.getJourneyLegs postMultimodalInitiate"
    journey <- JMU.measureLatency (JM.getJourney journeyId) "JM.getJourney postMultimodalInitiate"
    checkJourneyOwner mbPersonId journey
    let alreadyInitiated = journey.status >= Domain.Types.Journey.INITIATED && all (isJust . (.legSearchId)) journeyLegs
    legs <-
      if alreadyInitiated
        then JMU.measureLatency (JM.getAllLegsInfoFromLegs journey.riderId journey.id journeyLegs) "JM.getAllLegsInfoFromLegs"
        else do
          let (blacklistedServiceTiers, blacklistedFareQuoteTypes) = JMU.getBlacklistedFilters filterServiceAndJrnyType mbNewServiceTiers
          JMU.measureLatency (addAllLegs journey (Just journeyLegs) journeyLegs blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass) "addAllLegs"
          JM.updateJourneyStatus journey Domain.Types.Journey.INITIATED
          JMU.measureLatency (JM.getAllLegsInfo journey.riderId journey.id) "JM.getAllLegsInfo"
    JMU.measureLatency (generateJourneyInfoResponse journey legs) "generateJourneyInfoResponse"

postMultimodalInitiateSimpl ::
  [DJourneyLeg.JourneyLeg] ->
  Domain.Types.Journey.Journey ->
  [Spec.ServiceTierType] ->
  [DFRFSQuote.FRFSQuoteType] ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Environment.Flow ApiTypes.JourneyInfoResp
postMultimodalInitiateSimpl journeyLegs journey blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass = do
  runAction journey.id $ do
    JMU.measureLatency (addAllLegs journey (Just journeyLegs) journeyLegs blacklistedServiceTiers blacklistedFareQuoteTypes mbHasPasses mbEnforceFRFSPass) "addAllLegs"
    JMU.measureLatency (JM.updateJourneyStatus journey Domain.Types.Journey.INITIATED) "initiateSimpl updateJourneyStatus"
    legs <- JMU.measureLatency (JM.getAllLegsInfo journey.riderId journey.id) "JM.getAllLegsInfo"
    JMU.measureLatency (generateJourneyInfoResponse journey legs) "generateJourneyInfoResponse"

postMultimodalConfirm ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    API.Types.UI.MultimodalConfirm.JourneyConfirmReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.JourneyConfirmResp
  )
postMultimodalConfirm (mbPersonId, merchantId) journeyId forcedBookLegOrder mbIsMockPayment mbSkipCreateOrderCall journeyConfirmReq =
  withTimeAPI "multimodalConfirm" "total" $ do
    -- Only to size the lock below (each leg can run its own up-to-60s BPP confirm); the confirm
    -- logic re-reads journey/legs inside the lock rather than acting on a pre-lock snapshot.
    legCountForLockSizing <- length <$> QJourneyLeg.getJourneyLegs journeyId
    runMultimodalConfirmAction (multimodalConfirmLockTtlSec legCountForLockSizing) journeyId $ do
      journey <- JM.getJourney journeyId
      checkJourneyOwner mbPersonId journey
      legs <- QJourneyLeg.getJourneyLegs journey.id
      let confirmElements = journeyConfirmReq.journeyConfirmReqElements
          isMockPayment = fromMaybe False mbIsMockPayment
          skipCreateOrderCall = fromMaybe False mbSkipCreateOrderCall
      when (journey.skipCreateOrderCall /= Just skipCreateOrderCall) $
        QJourney.updateSkipCreateOrderCall (Just skipCreateOrderCall) journeyId

      reservedOnePassLegs <- reserveOnePassLegs legs confirmElements
      void (JM.startJourney journey.riderId confirmElements forcedBookLegOrder journey journeyConfirmReq.enableOffer (Just isMockPayment))
        `catch` \(e :: SomeException) -> do
          releaseUnbookedHolds reservedOnePassLegs
          throwM e
      -- If all FRFS legs are skipped, update journey status to INPROGRESS. Otherwise, update journey status to CONFIRMED and it would be marked as INPROGRESS on Payment Success in `markJourneyPaymentSuccess`, unless the trip departs later, in which case it stays CONFIRMED until the rider checks in.
      -- Note: INPROGRESS journey status indicates that the tracking has started.
      if isAllFRFSLegSkipped legs confirmElements
        then do
          JM.updateJourneyStatus journey Domain.Types.Journey.INPROGRESS
          fork "Analytics - Journey Skip Without Booking Update" $ QJourney.updateHasStartedTrackingWithoutBooking (Just True) journeyId
        else JM.updateJourneyStatus journey Domain.Types.Journey.CONFIRMED
      fork "Caching recent location" $ JLU.createRecentLocationForMultimodal journey
      updatedJourney <- JM.getJourney journeyId
      journeyFrfsBookings <- mapMaybeM (QFRFSTicketBooking.findBySearchId . Id) (mapMaybe (.legSearchId) legs)
      paymentGateWayId <- getJourneyGatewayReferenceId journey.merchantId journey.merchantOperatingCityId journeyFrfsBookings
      (sdkPayload, orderCreationReq) <-
        case updatedJourney.paymentOrderShortId of
          Just paymentOrderShortId -> do
            QOrder.findByShortId paymentOrderShortId
              >>= \case
                Just paymentOrder -> do
                  person <- QP.findById journey.riderId >>= fromMaybeM (InvalidRequest "Person not found")
                  let isSingleMode = fromMaybe False journey.isSingleMode
                  let frfsLegs = filter (\leg -> leg.mode `elem` [DTrip.Bus, DTrip.Metro, DTrip.Subway]) legs
                      mbQuoteId
                        | isSingleMode = case frfsLegs of
                          [leg] -> Id <$> leg.legPricingId
                          _ -> Nothing
                        | otherwise = Nothing
                  if paymentOrder.isExternalOrder == Just True
                    then do
                      orderCreationReq' <- JMU.buildExternalOrderCreationReq paymentOrder journeyFrfsBookings person Payment.FRFSMultiModalBooking journeyConfirmReq.enableOffer
                      return (Nothing, Just orderCreationReq')
                    else do
                      mbSdkPayload <- buildCreateOrderResp paymentOrder journey.riderId journey.merchantOperatingCityId person Payment.FRFSMultiModalBooking isSingleMode mbQuoteId
                      return (mbSdkPayload, Nothing)
                Nothing -> return (Nothing, Nothing)
          Nothing -> return (Nothing, Nothing)
      pure ApiTypes.JourneyConfirmResp {ApiTypes.orderSdkPayload = sdkPayload, ApiTypes.gatewayReferenceId = paymentGateWayId, ApiTypes.orderCreationReq = orderCreationReq, result = "Success"}
  where
    -- Returns what it reserved -- (term, searchId) per leg -- so a caller whose later step fails can
    -- release exactly these holds instead of leaving them stranded with no booking behind them.
    reserveOnePassLegs ::
      [DJourneyLeg.JourneyLeg] ->
      [ApiTypes.JourneyConfirmReqElement] ->
      Environment.Flow [(DPurchasedPassPayment.PurchasedPassPayment, Id DFRFSSearch.FRFSSearch)]
    reserveOnePassLegs legs confirmElements = do
      let bookable = filter (\el -> not el.skipBooking && isJust el.purchasedPassPaymentId) confirmElements
      costs <- forM bookable $ \el -> do
        let mbLeg = find (\leg -> leg.sequenceNumber == el.journeyLegOrder && DTrip.isFrfsTransitMode leg.mode) legs
        case (el.purchasedPassPaymentId, mbLeg >>= (.legSearchId), mbLeg >>= (.legPricingId)) of
          (Just termId, Just searchId, Just pricingId) -> do
            quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId (Id pricingId)
            let requestedSelection = fromMaybe [] el.categorySelectionReq
                selection
                  | null requestedSelection =
                    [ FRFSTicketServiceAPI.FRFSCategorySelectionReq {quoteCategoryId = category.id, quantity, seatIds = category.seatIds}
                      | category <- quoteCategories,
                        let quantity = fromMaybe category.selectedQuantity $ case category.category of
                              ADULT -> el.ticketQuantity
                              CHILD -> el.childTicketQuantity
                              _ -> Just category.selectedQuantity
                    ]
                  | otherwise = requestedSelection
                cost = FRFSPassOverride.categorySelectionCost selection quoteCategories
            pure (Just (termId, Id searchId, cost))
          _ -> pure Nothing
      fmap concat . forM (groupByTerm (catMaybes costs)) $ \(termId, legCosts) ->
        QPurchasedPassPayment.findByPrimaryKey termId >>= \case
          Nothing -> pure []
          Just term -> do
            unless (Just term.personId == mbPersonId && term.merchantId == merchantId) $ throwError AccessDenied
            FRFSPassOverride.pointsConfigForPayment term >>= \case
              Nothing -> pure []
              Just _ ->
                OnePass.reserveForSearches term legCosts >>= \case
                  Right () -> pure [(term, searchId) | (searchId, _) <- legCosts]
                  Left (OnePass.HoldShortOfPoints available required) ->
                    throwError (InvalidRequest $ "This pass has " <> show available <> " points left and this journey needs " <> show required <> ".")
                  Left err -> do
                    logError $ "MultimodalConfirm: could not reserve One Pass points termId=" <> termId.getId <> " err=" <> show err
                    throwError (InvalidRequest "This pass could not be used for this journey.")

    -- Only legs with no booking yet: one that does have a booking may still get a ticket, and voiding
    -- its hold now would let the purse spend those points again while a ticket is still in flight.
    releaseUnbookedHolds :: [(DPurchasedPassPayment.PurchasedPassPayment, Id DFRFSSearch.FRFSSearch)] -> Environment.Flow ()
    releaseUnbookedHolds reservedLegs =
      forM_ reservedLegs $ \(term, searchId) -> do
        mbBooking <- QFRFSTicketBooking.findBySearchId searchId
        when (isNothing mbBooking) $
          void . withTryCatch "MultimodalConfirm:releaseStrandedHold" $
            PassPoints.voidHold term searchId "startJourney failed before a booking existed"

    groupByTerm ::
      [(Kernel.Types.Id.Id DPurchasedPassPayment.PurchasedPassPayment, Kernel.Types.Id.Id DFRFSSearch.FRFSSearch, HighPrecMoney)] ->
      [(Kernel.Types.Id.Id DPurchasedPassPayment.PurchasedPassPayment, [(Kernel.Types.Id.Id DFRFSSearch.FRFSSearch, HighPrecMoney)])]
    groupByTerm entries =
      [ (termId, [(searchId, cost) | (t, searchId, cost) <- entries, t == termId])
        | termId <- nub [t | (t, _, _) <- entries]
      ]

    isAllFRFSLegSkipped legs journeyConfirmReqElements =
      all
        ( \leg -> maybe True (.skipBooking) (find (\r -> r.journeyLegOrder == leg.sequenceNumber && DTrip.isFrfsTransitMode leg.mode) journeyConfirmReqElements)
        )
        legs

getMultimodalBookingInfo ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Environment.Flow ApiTypes.JourneyInfoResp
  )
getMultimodalBookingInfo (mbPersonId, _) journeyId = do
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  legs <- JM.getAllLegsInfo journey.riderId journeyId
  generateJourneyInfoResponse journey legs

getMultimodalBookingList ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Kernel.Prelude.Maybe Kernel.Prelude.Integer ->
    Kernel.Prelude.Maybe Kernel.Prelude.Int ->
    Kernel.Prelude.Maybe ApiTypes.TicketListScope ->
    Kernel.Prelude.Maybe Kernel.Prelude.Integer ->
    Environment.Flow ApiTypes.MultimodalBookingListRes
  )
getMultimodalBookingList (mbPersonId, _) mbCursor mbFromDate mbLimit mbScope mbToDate = do
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  now <- getCurrentTime
  let mbFromTime = millisecondsToUTC <$> mbFromDate
      mbToTime = millisecondsToUTC <$> mbToDate
  mbCursorValue <- mapM decodeCursor mbCursor
  let includeCurrent = mbScope /= Just ApiTypes.PAST
      includePast = mbScope /= Just ApiTypes.CURRENT
      limit = max 1 . min ticketListMaxRows $ fromMaybe 10 mbLimit
  case (mbScope, mbCursorValue) of
    (Just ApiTypes.CURRENT, Just (JMTypes.PastAfter _ _)) -> throwError $ InvalidRequest "Cursor does not belong to scope CURRENT"
    (Just ApiTypes.PAST, Just (JMTypes.UpcomingAfter _ _)) -> throwError $ InvalidRequest "Cursor does not belong to scope PAST"
    _ -> pure ()
  liveQueryFork <-
    awaitableFork "getMultimodalBookingList->liveQuery" $
      if includeCurrent && isNothing mbCursorValue
        then sortOn (Down . tripSortKey) . nubBy sameJourney <$> QJourney.findLiveTicketsByRiderId personId now ticketListMaxRows
        else pure []
  upcomingQueryFork <-
    awaitableFork "getMultimodalBookingList->upcomingQuery" $
      case mbCursorValue of
        Nothing | includeCurrent -> pageUpcoming personId mbFromTime mbToTime now limit Nothing
        Just (JMTypes.UpcomingAfter afterTime afterId) -> pageUpcoming personId mbFromTime mbToTime now limit (Just (afterTime, afterId))
        _ -> pure ([], False)
  liveJourneys <-
    L.await Nothing liveQueryFork >>= \case
      Left err -> throwError $ InternalError $ "getMultimodalBookingList live query fork failed: " <> show err
      Right result -> pure result
  (upcomingJourneys, hasMoreUpcoming) <-
    L.await Nothing upcomingQueryFork >>= \case
      Left err -> throwError $ InternalError $ "getMultimodalBookingList upcoming query fork failed: " <> show err
      Right result -> pure result
  let remaining = limit - length upcomingJourneys
      mbPastAfter = case mbCursorValue of
        Just (JMTypes.PastAfter afterTime afterId) -> Just (afterTime, afterId)
        _ -> Nothing
  (pastJourneys, hasMorePast) <-
    if includePast && not hasMoreUpcoming
      then do
        fetchedPast <- QJourney.findPastTicketsByRiderId personId now mbFromTime mbToTime mbPastAfter (remaining + 1)
        pure (take remaining (sortOn pastSortKey (nubBy sameJourney fetchedPast)), length fetchedPast > remaining)
      else pure ([], False)
  liveFork <-
    awaitableFork "getMultimodalBookingList->live" $
      catMaybes <$> mapConcurrently buildCurrentJourney liveJourneys
  upcomingFork <-
    awaitableFork "getMultimodalBookingList->upcoming" $
      catMaybes <$> mapConcurrently buildCurrentJourney upcomingJourneys
  pastFork <-
    awaitableFork "getMultimodalBookingList->past" $
      catMaybes <$> mapConcurrently buildPastSummary pastJourneys
  live <-
    L.await Nothing liveFork >>= \case
      Left err -> throwError $ InternalError $ "getMultimodalBookingList live fork failed: " <> show err
      Right result -> pure result
  upcoming <-
    L.await Nothing upcomingFork >>= \case
      Left err -> throwError $ InternalError $ "getMultimodalBookingList upcoming fork failed: " <> show err
      Right result -> pure result
  past <-
    L.await Nothing pastFork >>= \case
      Left err -> throwError $ InternalError $ "getMultimodalBookingList past fork failed: " <> show err
      Right result -> pure result
  let nextCursor
        | hasMoreUpcoming = upcomingCursor
        | hasMorePast = maybe upcomingCursor (\journey -> Just . encodeCursor $ JMTypes.PastAfter journey.createdAt journey.id) (lastMay pastJourneys)
        | otherwise = Nothing
      upcomingCursor = encodeCursor . uncurry JMTypes.UpcomingAfter . tripSortKey <$> lastMay upcomingJourneys
  pure
    ApiTypes.MultimodalBookingListRes
      { live,
        upcoming,
        past,
        nextCursor
      }
  where
    pastSortKey journey = (Down journey.createdAt, Down journey.id)

    sameJourney a b = a.id == b.id

    tripSortKey journey = (fromMaybe journey.createdAt journey.startTime, journey.id)

    encodeCursor cursor =
      let stamp = T.pack . iso8601Show
       in case cursor of
            JMTypes.UpcomingAfter time journeyId -> "U|" <> stamp time <> "|" <> journeyId.getId
            JMTypes.PastAfter time journeyId -> "P|" <> stamp time <> "|" <> journeyId.getId

    decodeCursor cursor =
      let parse mkCursor stamp journeyId = (\time -> mkCursor time (Id journeyId)) <$> iso8601ParseM (T.unpack stamp)
       in maybe (throwError $ InvalidRequest "Invalid cursor") pure $ case T.splitOn "|" cursor of
            ["U", stamp, journeyId] | not (T.null journeyId) -> parse JMTypes.UpcomingAfter stamp journeyId
            ["P", stamp, journeyId] | not (T.null journeyId) -> parse JMTypes.PastAfter stamp journeyId
            _ -> Nothing

    pageUpcoming personId mbFromTime mbToTime now limit mbAfter = do
      fetched <- QJourney.findUpcomingTicketsByRiderId personId now mbFromTime mbToTime mbAfter Nothing (limit + 1)
      boundaryTies <- case drop (limit - 1) (sortOn tripSortKey fetched) of
        boundary : next : _ | next.startTime == boundary.startTime -> QJourney.findUpcomingTicketsByRiderId personId now mbFromTime mbToTime mbAfter boundary.startTime limit
        _ -> pure []
      let candidates = sortOn tripSortKey (nubBy sameJourney (fetched <> boundaryTies))
      pure (take limit candidates, length candidates > limit)

    buildCurrentJourney journey =
      withTryCatch "getAllLegsInfo:getMultimodalBookingList" (getAllLegsInfo journey.riderId journey.id)
        >>= \case
          Left err -> do
            logError $ "Error getting legs info for journeyId: " <> show journey.id <> ", skipping from ticket list : " <> show err
            pure Nothing
          Right [] -> do
            logError $ "No legs info for journeyId: " <> show journey.id <> ", skipping from ticket list"
            pure Nothing
          Right legsInfo ->
            withTryCatch "generateJourneyInfoResponse:getMultimodalBookingList" (generateJourneyInfoResponse journey legsInfo)
              >>= \case
                Left err -> do
                  logError $ "Error generating journey info for journeyId: " <> show journey.id <> ", skipping from ticket list : " <> show err
                  pure Nothing
                Right journeyInfo -> pure (Just journeyInfo)

    buildPastSummary journey =
      withTryCatch "buildPastTicketSummary:getMultimodalBookingList" (buildPastTicketSummary journey)
        >>= \case
          Left err -> do
            logError $ "Error building past journey for journeyId: " <> show journey.id <> ", skipping from ticket list : " <> show err
            pure Nothing
          Right mbSummary -> pure mbSummary

ticketListMaxRows :: Int
ticketListMaxRows = 100

getMultimodalBookingPaymentStatus ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Environment.Flow ApiTypes.JourneyBookingPaymentStatus
  )
getMultimodalBookingPaymentStatus (mbPersonId, merchantId) journeyId = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  person <- QP.findById personId >>= fromMaybeM (InvalidRequest "Person not found")
  legs <- QJourneyLeg.getJourneyLegs journeyId
  allJourneyFrfsBookings <- mapMaybeM (QFRFSTicketBooking.findBySearchId . Id) (mapMaybe (.legSearchId) legs)
  let isSingleMode = case allJourneyFrfsBookings of
        [_] -> True
        _ -> False
  bookingsPaymentOrders <-
    mapM
      ( \booking -> do
          QFRFSTicketBookingPayment.findTicketBookingPayment booking
            >>= \case
              Just paymentBooking -> do
                QPaymentOrder.findById paymentBooking.paymentOrderId
                  >>= \case
                    Just paymentOrder -> do
                      let paymentServiceType = fromMaybe Payment.FRFSMultiModalBooking paymentOrder.paymentServiceType
                          merchantOperatingCityId = fromMaybe booking.merchantOperatingCityId (cast <$> paymentOrder.merchantOperatingCityId)
                          orderStatusCall = Payment.orderStatus merchantId merchantOperatingCityId Nothing paymentServiceType (Just person.id.getId) person.clientSdkVersion paymentOrder.isMockPayment
                          fulfillmentHandler = mkFulfillmentHandler paymentServiceType paymentOrder.id
                      void $ SPayment.orderStatusHandler merchantOperatingCityId fulfillmentHandler paymentServiceType paymentOrder orderStatusCall
                      createOrderResp <- buildCreateOrderResp paymentOrder personId merchantOperatingCityId person paymentServiceType isSingleMode (Just booking.quoteId)
                      return (createOrderResp, Just paymentBooking.status, paymentOrder.isExternalOrder == Just True)
                    Nothing -> return (Nothing, Nothing, False)
              Nothing -> return (Nothing, Nothing, False)
      )
      allJourneyFrfsBookings
  paymentGateWayId <- getJourneyGatewayReferenceId merchantId person.merchantOperatingCityId allJourneyFrfsBookings
  let anyFirstBookingPaymentOrder = listToMaybe bookingsPaymentOrders
      -- An external order never produces an SDK payload, so a missing payload cannot be what
      -- withholds the response: the rider still has to be told whether the payment succeeded, and
      -- the status above was just refreshed from the gateway. Every other order is gated as before.
      paymentOrder =
        case anyFirstBookingPaymentOrder of
          Just (mbSdkPayload, Just paymentBookingStatus, isExternalOrder)
            | isJust mbSdkPayload || isExternalOrder ->
              Just $
                ApiTypes.PaymentOrder
                  { sdkPayload = mbSdkPayload,
                    status = mkDomainPaymentStatusToAPIStatus paymentBookingStatus
                  }
          _ -> Nothing
      allPaymentOrders = all (\(mbSdkPayload, _, isExternalOrder) -> isJust mbSdkPayload || isExternalOrder) bookingsPaymentOrders
  if allPaymentOrders
    then do
      return $
        ApiTypes.JourneyBookingPaymentStatus
          { journeyId,
            paymentOrder,
            gatewayReferenceId = paymentGateWayId
          }
    else do
      return $
        ApiTypes.JourneyBookingPaymentStatus
          { journeyId,
            paymentOrder = Nothing,
            gatewayReferenceId = paymentGateWayId
          }
  where
    mkDomainPaymentStatusToAPIStatus :: DFRFSTicketBookingPayment.FRFSTicketBookingPaymentStatus -> FRFSTicketServiceAPI.FRFSBookingPaymentStatusAPI
    mkDomainPaymentStatusToAPIStatus = \case
      DFRFSTicketBookingPayment.PENDING -> FRFSTicketServiceAPI.PENDING
      DFRFSTicketBookingPayment.SUCCESS -> FRFSTicketServiceAPI.SUCCESS
      DFRFSTicketBookingPayment.FAILED -> FRFSTicketServiceAPI.FAILURE
      DFRFSTicketBookingPayment.REFUND_PENDING -> FRFSTicketServiceAPI.REFUND_PENDING
      DFRFSTicketBookingPayment.REFUNDED -> FRFSTicketServiceAPI.REFUNDED
      DFRFSTicketBookingPayment.REFUND_FAILED -> FRFSTicketServiceAPI.REFUND_FAILED
      DFRFSTicketBookingPayment.REFUND_INITIATED -> FRFSTicketServiceAPI.REFUND_INITIATED

    mkFulfillmentHandler paymentServiceType orderId paymentStatusResp = case paymentServiceType of
      DOrder.FRFSBooking -> FRFSTicketService.frfsOrderStatusHandler merchantId paymentStatusResp JMU.switchFRFSQuoteTierUtil
      DOrder.FRFSBusBooking -> FRFSTicketService.frfsOrderStatusHandler merchantId paymentStatusResp JMU.switchFRFSQuoteTierUtil
      DOrder.FRFSMultiModalBooking -> FRFSTicketService.frfsOrderStatusHandler merchantId paymentStatusResp JMU.switchFRFSQuoteTierUtil
      DOrder.FRFSPassPurchase -> do
        status <- DPayment.getTransactionStatus paymentStatusResp
        Pass.passOrderStatusHandler orderId merchantId status
      DOrder.ParkingBooking -> do
        status <- DPayment.getTransactionStatus paymentStatusResp
        ParkingBooking.parkingBookingOrderStatusHandler orderId merchantId status
      DOrder.BBPS -> do
        paymentFulfillStatus <- BBPS.bbpsOrderStatusHandler merchantId paymentStatusResp
        pure (paymentFulfillStatus, Nothing, Nothing)
      _ -> pure (DPayment.FulfillmentPending, Nothing, Nothing)

-- | The gateway the journey's order is opened on (see FRFSUtils.createPaymentOrder), so the app
-- initiates the payment on the same one.
--
-- Looks at the same bookings the order is opened for (OnInit drops the ones with no payment due).
-- A single booking uses its integrated BPP config's gateway, falling back to the merchant service
-- config's; several bookings go straight to the merchant service config's. The fallback is read in
-- the bookings' city, as the order is, not the rider's current one.
getJourneyGatewayReferenceId :: Id Domain.Types.Merchant.Merchant -> Id DMOC.MerchantOperatingCity -> [DFRFSTicketBooking.FRFSTicketBooking] -> Environment.Flow (Maybe Text)
getJourneyGatewayReferenceId merchantId defaultMerchantOperatingCityId bookings = do
  payableBookings <- filterM (fmap not . FRFSUtils.noPaymentDue) bookings
  let merchantOperatingCityId = maybe defaultMerchantOperatingCityId (.merchantOperatingCityId) (listToMaybe payableBookings)
      merchantServiceConfigGateway = Payment.fetchGatewayReferenceId merchantId merchantOperatingCityId Nothing Payment.FRFSMultiModalBooking
  case payableBookings of
    [booking] -> SIBC.findGatewayReferenceId [booking.integratedBppConfigId] |<|>| merchantServiceConfigGateway
    _ -> merchantServiceConfigGateway

buildCreateOrderResp :: DOrder.PaymentOrder -> Kernel.Types.Id.Id Domain.Types.Person.Person -> Id DMOC.MerchantOperatingCity -> Domain.Types.Person.Person -> Payment.PaymentServiceType -> Bool -> Maybe (Id DFRFSQuote.FRFSQuote) -> Environment.Flow (Maybe Payment.CreateOrderResp)
buildCreateOrderResp paymentOrder personId merchantOperatingCityId person paymentServiceType isSingleMode mbQuoteId
  -- Nothing to build for an order we never opened a session for: there is no SDK payload to hand
  -- the client, and going on would call the gateway's offer APIs -- and, through createOrderService,
  -- expire the order -- for an order another system owns.
  | paymentOrder.isExternalOrder == Just True = return Nothing
  | otherwise = do
    personEmail <- mapM decrypt person.email
    personPhone <- person.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
    isSplitEnabled_ <- Payment.getIsSplitEnabled (cast paymentOrder.merchantId) merchantOperatingCityId Nothing Payment.FRFSMultiModalBooking
    isPercentageSplitEnabled <- Payment.getIsPercentageSplit (cast paymentOrder.merchantId) merchantOperatingCityId Nothing Payment.FRFSMultiModalBooking
    splitSettlementDetails <- Payment.mkSplitSettlementDetails isSplitEnabled_ paymentOrder.amount [] isPercentageSplitEnabled isSingleMode
    staticCustomerId <- SLUtils.getStaticCustomerId person personPhone
    nwAddress <- asks (.nwAddress)
    udf1 <- SLUtils.getPersonUdf1 person
    udf2 <- FRFSUtils.getOfferSegmentUdf2 isSingleMode mbQuoteId
    mbVehicleCategory <- if isSingleMode then fmap (.vehicleType) . join <$> mapM QFRFSQuote.findById mbQuoteId else pure Nothing
    let udf3 = FRFSUtils.mkTicketingTypeUdf3 isSingleMode mbVehicleCategory
    offerBasket <- Payment.mkOfferBasket (cast paymentOrder.merchantId) merchantOperatingCityId Nothing paymentServiceType paymentOrder.amount 1
    let createOrderReq =
          Payment.CreateOrderReq
            { orderId = paymentOrder.id.getId,
              orderShortId = paymentOrder.shortId.getShortId,
              amount = paymentOrder.amount,
              customerId = staticCustomerId,
              customerEmail = fromMaybe "growth@nammayatri.in" personEmail,
              customerPhone = personPhone,
              customerFirstName = person.firstName,
              customerLastName = person.lastName,
              createMandate = Nothing,
              mandateMaxAmount = Nothing,
              mandateFrequency = Nothing,
              mandateEndDate = Nothing,
              mandateStartDate = Nothing,
              optionsGetUpiDeepLinks = Nothing,
              metadataExpiryInMins = Nothing,
              metadataGatewayReferenceId = Nothing, --- assigned in shared kernel
              webhookUrl = Just nwAddress,
              splitSettlementDetails = splitSettlementDetails,
              basket = offerBasket,
              paymentRules = Nothing,
              autoRefundPostSuccess = Nothing,
              paymentFilter = Nothing,
              udf1 = udf1,
              udf2 = udf2,
              udf3 = udf3
            }
    mbPaymentOrderValidTill <- Payment.getPaymentOrderValidity (cast paymentOrder.merchantId) merchantOperatingCityId Nothing paymentServiceType
    isMetroTestTransaction <- asks (.isMetroTestTransaction)
    mbGatewayReferenceId <- FRFSUtils.findGatewayReferenceIdForPaymentOrder paymentOrder.id
    let createOrderCall = Payment.createOrderWithGatewayReferenceId mbGatewayReferenceId (cast paymentOrder.merchantId) merchantOperatingCityId Nothing paymentServiceType (Just personId.getId) person.clientSdkVersion paymentOrder.isMockPayment
    DPayment.createOrderService paymentOrder.merchantId (Just $ cast merchantOperatingCityId) (cast personId) mbPaymentOrderValidTill Nothing paymentServiceType isMetroTestTransaction createOrderReq createOrderCall (fromMaybe False paymentOrder.isMockPayment) Nothing False

-- TODO :: To be deprecated @Kavyashree
postMultimodalPaymentUpdateOrder ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    API.Types.UI.MultimodalConfirm.UpdatePaymentOrderReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.UpdatePaymentOrderResp
  )
postMultimodalPaymentUpdateOrder (_, _) _ _req = throwError $ InvalidRequest "Not implemented"

postMultimodalOrderSwitchTaxi ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    API.Types.UI.MultimodalConfirm.SwitchTaxiReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.JourneyInfoResp
  )
postMultimodalOrderSwitchTaxi (mbPersonId, _) journeyId legOrder req = do
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  legs <- QJourneyLeg.getJourneyLegs journeyId
  journeyLeg <- find (\leg -> leg.sequenceNumber == legOrder) legs & fromMaybeM (InvalidRequest "No matching journey leg found for the given legOrder")
  unless (journeyLeg.mode == DTrip.Taxi) $
    throwError (JourneyLegCannotBeCancelled (show journeyLeg.sequenceNumber))

  whenJust journeyLeg.legSearchId $ \legSearchId -> do
    searchReq <- QSearchRequestLite.findByIdLite (Id legSearchId) >>= fromMaybeM (SearchRequestNotFound $ "searchRequestId-" <> legSearchId)
    mbEstimate <- maybe (pure Nothing) (QEstimate.findById . Id) journeyLeg.legPricingId
    whenJust mbEstimate $ \estimate -> do
      when (estimate.status `elem` [DEst.COMPLETED, DEst.CANCELLED, DEst.GOT_DRIVER_QUOTE, DEst.DRIVER_QUOTE_CANCELLED]) $
        throwError $ InvalidRequest "Can't switch vehicle if driver has already being assigned"
      QJourneyLeg.updateLegPricingIdByLegSearchId (Just req.estimateId.getId) journeyLeg.legSearchId
      when (estimate.status == DEst.DRIVER_QUOTE_REQUESTED) $ do
        cancelPrevSearch searchReq legSearchId estimate.id
        JMTypes.confirm (mkTaxiLegConfirmReq searchReq req.estimateId)

  updatedLegs <- JM.getAllLegsInfo journey.riderId journeyId
  generateJourneyInfoResponse journey updatedLegs
  where
    mkTaxiLegConfirmReq :: QSearchRequestLite.SearchRequestLite -> Id DEstimate.Estimate -> TaxiLegRequest
    mkTaxiLegConfirmReq searchReq estimateId = do
      TaxiLegRequestConfirm $
        TaxiLegRequestConfirmData
          { bookLater = False,
            forcedBooked = True,
            searchId = searchReq.id.getId,
            estimateId = Just estimateId,
            startTime = searchReq.startTime,
            personId = searchReq.riderId,
            merchantId = searchReq.merchantId
          }
    cancelPrevSearch searchReq legSearchId estimateId = do
      cancelResponse <- CancelSearch.cancelSearch' (searchReq.riderId, searchReq.merchantId) estimateId
      case cancelResponse of
        SharedCancel.Success -> return ()
        SharedCancel.BookingAlreadyCreated -> throwError (InternalError $ "Cannot cancel search as booking is already created for searchId: " <> show legSearchId)
        SharedCancel.FailedToCancel -> throwError (InvalidRequest $ "Failed to cancel search for searchId: " <> show legSearchId)

postMultimodalOrderSwitchFRFSTier ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    API.Types.UI.MultimodalConfirm.SwitchFRFSTierReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.JourneyInfoResp
  )
postMultimodalOrderSwitchFRFSTier (mbPersonId, _merchantId) journeyId legOrder req = do
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  legs <- QJourneyLeg.getJourneyLegs journeyId
  journeyLeg <- find (\leg -> leg.sequenceNumber == legOrder) legs & fromMaybeM (InvalidRequest "No matching journey leg found for the given legOrder")
  JMU.switchFRFSQuoteTierUtil journeyLeg req.quoteId
  updatedLegs <- JM.getAllLegsInfo journey.riderId journeyId
  generateJourneyInfoResponse journey updatedLegs

postMultimodalSwitch ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe [ServiceTierType] ->
  ApiTypes.SwitchLegReq ->
  Environment.Flow ApiTypes.JourneyInfoResp
postMultimodalSwitch userInfo@(mbPersonId, _) journeyId filterServiceAndJrnyType mbNewServiceTiers req = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Invalid person id")
  JM.switchLeg journeyId personId req filterServiceAndJrnyType mbNewServiceTiers
  getMultimodalBookingInfo userInfo journeyId

postMultimodalRiderLocation ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  ApiTypes.RiderLocationReq ->
  Environment.Flow ApiTypes.JourneyStatusResp
postMultimodalRiderLocation (mbPersonId, merchantId) journeyId mbFleetNo req = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  (journeyStatus, legs) <- getMultimodalJourneyStatusAndLegs journeyId mbFleetNo
  let concatLegs =
        concatMap
          ( \leg -> case leg of
              JMTypes.Transit transitLegs -> transitLegs
              JMTypes.Single singleLeg -> [singleLeg]
          )
          legs
  let busLeg = find (\leg -> leg.mode == DTrip.Bus && leg.status == JL.Ongoing) concatLegs
  let vehicleLeg = find (\leg -> leg.mode `elem` [DTrip.Bus, DTrip.SharedCab] && leg.status == JL.Ongoing) concatLegs
  -- Check if there's an ongoing bus leg but no live vehicle position or no ETA data
  case busLeg of
    Just leg -> do
      let hasVehiclePosition = any (\vp -> isJust vp.position) leg.vehiclePositions
      let hasETA = any (\vp -> not (null vp.upcomingStops)) leg.vehiclePositions
      when (not hasVehiclePosition || not hasETA) $ do
        logDebug "postMultimodalRiderLocation: Ongoing bus leg has no position or no ETA, incrementing empty vehicles counter"
        forM_ leg.serviceTierType $ \tierType ->
          BAPMetrics.incrementEmptyVehiclesCounter (merchantId.getId) leg.merchantOperatingCityId.getId (show tierType)
    Nothing -> pure ()
  addPoint journeyId req ((.fleetNo) =<< vehicleLeg)
  return journeyStatus

postMultimodalJourneyCancel ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postMultimodalJourneyCancel (_, _) _ = throwError $ InvalidRequest "Not implemented"

postMultimodalExtendLeg ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  ApiTypes.ExtendLegReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postMultimodalExtendLeg (mbPersonId, _) journeyId req = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  JM.extendLeg journeyId req.startLocation req.endLocation Nothing req.fare req.distance req.duration req.bookingUpdateRequestId [] []
  return Kernel.Types.APISuccess.Success

postMultimodalExtendLegGetfare ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  ApiTypes.ExtendLegGetFareReq ->
  Environment.Flow ApiTypes.ExtendLegGetFareResp
postMultimodalExtendLegGetfare (mbPersonId, _) journeyId req = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  JM.extendLegEstimatedFare journeyId req.startLocation req.endLocation Nothing

-- TODO :: To be deprecated from UI @Khuzema: Call cancel instead of this API
postMultimodalJourneyLegSkip ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Int ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postMultimodalJourneyLegSkip (mbPersonId, _) journeyId legOrder = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  journeyLeg <- QJourneyLeg.getJourneyLeg journeyId legOrder
  -- Skip runs the same CONFIRM_CANCEL as cancel, so it is capped too. Checked here because
  -- cancelLeg reaches CallExternalBPP.cancel with enforceCap = False. Design notes: scripts/testing/cancel/DESIGN.md
  mbLegBooking <- maybe (pure Nothing) (QFRFSTicketBooking.findBySearchId . Id) journeyLeg.legSearchId
  whenJust mbLegBooking FRFSUtils.checkCancellationQuota
  JM.cancelLeg journeyLeg (SCR.CancellationReasonCode "") False Nothing
  pure Kernel.Types.APISuccess.Success

-- TODO :: To be deprecated from UI @Khuzema: Call confirm instead of this API
postMultimodalJourneyLegAddSkippedLeg ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Int ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postMultimodalJourneyLegAddSkippedLeg (mbPersonId, _) journeyId legOrder = do
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  legs <- JM.getAllLegsInfo journey.riderId journeyId
  leg <- find (\leg -> leg.order == legOrder) legs & fromMaybeM (InvalidRequest "No matching journey leg found for the given legOrder")
  void $ JM.startJourneyLeg leg journey.isSingleMode
  pure Kernel.Types.APISuccess.Success

getMultimodalJourneyStatus ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Environment.Flow ApiTypes.JourneyStatusResp
getMultimodalJourneyStatus (mbPersonId, _) journeyId = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  (journeyStatusResp, _) <- getMultimodalJourneyStatusAndLegs journeyId Nothing
  return journeyStatusResp

getMultimodalJourneyStatusAndLegs ::
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Environment.Flow (ApiTypes.JourneyStatusResp, [JMTypes.JourneyLegState])
getMultimodalJourneyStatusAndLegs journeyId mbFleetNo = do
  journey <- JM.getJourney journeyId
  legs <- JM.getAllLegsStatus journey mbFleetNo
  (,legs) <$> generateJourneyStatusResponse journey legs

postMultimodalJourneyFeedback :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id Domain.Types.Journey.Journey -> API.Types.UI.MultimodalConfirm.JourneyFeedBackForm -> Environment.Flow Kernel.Types.APISuccess.APISuccess
postMultimodalJourneyFeedback (mbPersonId, merchantId) journeyId journeyFeedbackForm = do
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  riderId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  now <- getCurrentTime
  whenJust journeyFeedbackForm.rating $ \rating -> do
    let mkJourneyfeedbackForm =
          JFB.JourneyFeedback
            { additionalFeedBack = journeyFeedbackForm.additionalFeedBack,
              journeyId = journeyId,
              rating = Just rating,
              riderId = riderId,
              merchantId = Just merchantId,
              merchantOperatingCityId = Just journey.merchantOperatingCityId,
              createdAt = now,
              updatedAt = now
            }
    SQJFB.create mkJourneyfeedbackForm
    unless (journey.status == Domain.Types.Journey.CANCELLED) $
      JM.updateJourneyStatus journey Domain.Types.Journey.COMPLETED

  legs <- QJourneyLeg.getJourneyLegs journeyId
  mapM_
    ( \legFeedback -> do
        journeyLeg <- find (\leg -> leg.sequenceNumber == legFeedback.legOrder) legs & fromMaybeM (InvalidRequest "No matching journey leg found for the given legOrder")
        case journeyLeg.mode of
          DTrip.Taxi -> do
            mbBooking <- maybe (pure Nothing) QBooking.findByTransactionId journeyLeg.legSearchId
            mbRide <- maybe (pure Nothing) (QRide.findOneByBookingId . (.id)) mbBooking
            let mbRatingValue = legFeedback.rating <|> maybe Nothing (bool (Just 1) (Just 5)) legFeedback.isExperienceGood
            case (mbRide, mbRatingValue) of
              (Just ride, Just ratingValue) -> do
                let feedbackReq = Rating.FeedbackReq {rideId = ride.id, rating = ratingValue, wasRideSafe = Nothing, shouldFavDriver = Nothing, shouldBlacklistDriver = Nothing, wasOfferedAssistance = Nothing, feedbackDetails = journeyFeedbackForm.additionalFeedBack, mbAudio = Nothing, feedbackAnswers = map (\(legAnswer :: DFeedbackForm.FeedbackAnswer) -> DFeedback.FeedbackAnswer {questionId = legAnswer.questionId, answer = legAnswer.answer}) <$> legFeedback.feedbackAnswers}
                withTryCatch "processRating:postFeedbackJourney" (Rating.processRating (riderId, merchantId) feedbackReq)
                  >>= \case
                    Right _ -> pure ()
                    Left err -> do
                      logError $ "Error in rating the ride: " <> show err
                      pure ()
              _ -> pure ()
          DTrip.Metro -> frfsFeedback journeyLeg legFeedback
          DTrip.Subway -> frfsFeedback journeyLeg legFeedback
          DTrip.Bus -> frfsFeedback journeyLeg legFeedback
          DTrip.SharedCab -> frfsFeedback journeyLeg legFeedback
          _ -> pure ()
    )
    journeyFeedbackForm.rateTravelMode
  pure Kernel.Types.APISuccess.Success
  where
    frfsFeedback journeyLeg legFeedback = do
      mbBooking <- maybe (pure Nothing) (QFRFSTicketBooking.findBySearchId . Id) journeyLeg.legSearchId
      case mbBooking of
        Just booking -> do
          withTryCatch "postFrfsBookingFeedback:postFeedbackJourney" (FRFSTicketService.postFrfsBookingFeedback (mbPersonId, merchantId) booking.id (mkFrfsFeedbackReq journeyFeedbackForm.additionalFeedBack legFeedback))
            >>= \case
              Right _ -> pure ()
              Left err -> do
                logError $ "Error in rating the frfs booking: " <> show err
                pure ()
        _ -> pure ()

mkFrfsFeedbackReq :: Maybe Text -> ApiTypes.RateMultiModelTravelModes -> FRFSTicketService.FRFSBookingFeedbackReq
mkFrfsFeedbackReq mbComment legFeedback = do
  let mbExperience = (\isGood -> if isGood then "Good Experience" else "Bad Experience") <$> legFeedback.isExperienceGood
      mbRiderComment = mfilter (not . T.null . T.strip) mbComment
      mbFeedbackDetails = case (mbExperience, mbRiderComment) of
        (Just experience, Just riderComment) -> Just (experience <> ": " <> riderComment)
        _ -> mbRiderComment <|> mbExperience
  if isJust legFeedback.driverRating || isJust legFeedback.fleetRating || maybe False (not . null) legFeedback.feedbackAnswers
    then
      FRFSTicketService.BookingRating
        FRFSTicketService.BookingRatingReq
          { driverRating = legFeedback.driverRating,
            fleetRating = legFeedback.fleetRating,
            feedbackDetails = mbFeedbackDetails,
            feedbackAnswers = legFeedback.feedbackAnswers
          }
    else
      FRFSTicketService.BookingFeedback
        FRFSTicketService.BookingFeedbackReq {feedbackDetails = fromMaybe "Bad Experience" mbFeedbackDetails}

getMultimodalFeedback :: (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person), Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Kernel.Types.Id.Id Domain.Types.Journey.Journey -> Environment.Flow (Kernel.Prelude.Maybe ApiTypes.JourneyFeedBackForm)
getMultimodalFeedback (mbPersonId, _) journeyId = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  _ <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  mbFeedBackForjourney <- SQJFB.findByJourneyId journeyId
  legs <- QJourneyLeg.getJourneyLegs journeyId
  ratingForLegs <- mapM mkRatingForLegs legs
  let hasLegRating = any (\legRating -> isJust legRating.driverRating || isJust legRating.fleetRating) ratingForLegs
  return $
    if isNothing mbFeedBackForjourney && not hasLegRating
      then Nothing
      else Just (mkFeedbackFormData mbFeedBackForjourney ratingForLegs)
  where
    mkFeedbackFormData :: Maybe JFB.JourneyFeedback -> [ApiTypes.RateMultiModelTravelModes] -> ApiTypes.JourneyFeedBackForm
    mkFeedbackFormData mbFeedBackForjourney ratingForLegs =
      ApiTypes.JourneyFeedBackForm
        { rating = mbFeedBackForjourney >>= (.rating),
          additionalFeedBack = mbFeedBackForjourney >>= (.additionalFeedBack),
          rateTravelMode = ratingForLegs
        }

    mkRatingForLegs :: DJourneyLeg.JourneyLeg -> Environment.Flow ApiTypes.RateMultiModelTravelModes
    mkRatingForLegs journeyLeg = do
      mbFeedback <- case journeyLeg.mode of
        DTrip.Taxi -> pure Nothing
        DTrip.Walk -> pure Nothing
        _ -> do
          mbBooking <- maybe (pure Nothing) (QFRFSTicketBooking.findBySearchId . Id) journeyLeg.legSearchId
          maybe (pure Nothing) (QFRFSTicketBookingFeedback.findByBookingId . (.id)) mbBooking
      pure $
        ApiTypes.RateMultiModelTravelModes
          { isExperienceGood = Nothing, -- fix this
            legOrder = journeyLeg.sequenceNumber,
            travelMode = Just journeyLeg.mode,
            rating = Nothing,
            driverRating = mbFeedback >>= (.driverRating),
            fleetRating = mbFeedback >>= (.fleetRating),
            feedbackAnswers = Nothing
          }

getMultimodalUserPreferences ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Environment.Flow API.Types.UI.MultimodalConfirm.MultimodalUserPreferences
  )
getMultimodalUserPreferences (mbPersonId, _merchantId) = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  withTryCatch "getMultimodalUserPreferences:cacheRead" (Redis.get (multimodalUserPreferencesCacheKey personId)) >>= \case
    Right (Just cachedPreferences) -> pure cachedPreferences
    _ -> do
      preferences <- fetchMultimodalUserPreferences personId
      void $ withTryCatch "getMultimodalUserPreferences:cacheWrite" (Redis.setExp (multimodalUserPreferencesCacheKey personId) preferences multimodalUserPreferencesCacheExpiry)
      pure preferences

multimodalUserPreferencesCacheKey :: Kernel.Types.Id.Id Domain.Types.Person.Person -> Text
multimodalUserPreferencesCacheKey personId = "multimodal:userPreferences:" <> personId.getId

multimodalUserPreferencesCacheExpiry :: Redis.ExpirationTime
multimodalUserPreferencesCacheExpiry = 300

fetchMultimodalUserPreferences :: Kernel.Types.Id.Id Domain.Types.Person.Person -> Environment.Flow API.Types.UI.MultimodalConfirm.MultimodalUserPreferences
fetchMultimodalUserPreferences personId = do
  multimodalUserPreferences <- QMP.findByPersonId personId
  --TODO: handle case when post updates this to almost blank case
  case multimodalUserPreferences of
    Just multimodalUserPreferences' ->
      return $
        ApiTypes.MultimodalUserPreferences
          { allowedTransitModes = multimodalUserPreferences'.allowedTransitModes,
            journeyOptionsSortingType = Just multimodalUserPreferences'.journeyOptionsSortingType,
            busTransitTypes = multimodalUserPreferences'.busTransitTypes,
            subwayTransitTypes = multimodalUserPreferences'.subwayTransitTypes
          }
    Nothing -> do
      personCityInfo <- QP.findCityInfoById personId >>= fromMaybeM (PersonNotFound personId.getId)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = personCityInfo.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound personCityInfo.merchantOperatingCityId.getId)
      let convertedModes = mapMaybe generalVehicleTypeToAllowedTransitMode (fromMaybe [] riderConfig.permissibleModes)
          journeyOptionsSortingType = fromMaybe DMP.MOST_RELEVANT riderConfig.journeyOptionsSortingType
          busTransitTypes = fromMaybe [Spec.ORDINARY, Spec.EXPRESS, Spec.SPECIAL, Spec.AC, Spec.NON_AC, Spec.EXECUTIVE] riderConfig.busTransitTypes
          subwayTransitTypes = fromMaybe [Spec.FIRST_CLASS, Spec.SECOND_CLASS] riderConfig.subwayTransitTypes
      return $
        ApiTypes.MultimodalUserPreferences
          { allowedTransitModes = convertedModes <> [DTrip.Taxi],
            journeyOptionsSortingType = Just journeyOptionsSortingType,
            busTransitTypes = Just busTransitTypes,
            subwayTransitTypes = Just subwayTransitTypes
          }
  where
    generalVehicleTypeToAllowedTransitMode :: GeneralVehicleType -> Maybe DTrip.MultimodalTravelMode
    generalVehicleTypeToAllowedTransitMode vehicleType = case vehicleType of
      MultiModalTypes.Bus -> Just DTrip.Bus
      MultiModalTypes.MetroRail -> Just DTrip.Metro
      MultiModalTypes.Subway -> Just DTrip.Subway
      MultiModalTypes.Walk -> Just DTrip.Walk
      _ -> Nothing

postMultimodalUserPreferences ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    API.Types.UI.MultimodalConfirm.MultimodalUserPreferences ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postMultimodalUserPreferences (mbPersonId, merchantId) multimodalUserPreferences = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  personCityInfo <- QP.findCityInfoById personId >>= fromMaybeM (PersonNotFound personId.getId)
  existingPreferences <- QMP.findByPersonId personId
  let updatedAllowedModes =
        if DTrip.Walk `elem` multimodalUserPreferences.allowedTransitModes
          then multimodalUserPreferences.allowedTransitModes
          else DTrip.Walk : multimodalUserPreferences.allowedTransitModes
  case existingPreferences of
    Just _ -> do
      QMP.updateUserPreferences updatedAllowedModes (fromMaybe DMP.FASTEST multimodalUserPreferences.journeyOptionsSortingType) multimodalUserPreferences.busTransitTypes multimodalUserPreferences.subwayTransitTypes personId
    Nothing -> do
      now <- getCurrentTime
      let newPreferences =
            MultimodalPreferences
              { allowedTransitModes = updatedAllowedModes,
                journeyOptionsSortingType = fromMaybe DMP.FASTEST multimodalUserPreferences.journeyOptionsSortingType,
                busTransitTypes = multimodalUserPreferences.busTransitTypes,
                subwayTransitTypes = multimodalUserPreferences.subwayTransitTypes,
                personId = personId,
                merchantId = Just merchantId,
                merchantOperatingCityId = Just personCityInfo.merchantOperatingCityId,
                createdAt = now,
                updatedAt = now
              }
      QMP.create newPreferences
  Redis.del (multimodalUserPreferencesCacheKey personId)
  pure Kernel.Types.APISuccess.Success

-- TODO :: To be deprecated from UI @Khuzema
postMultimodalTransitOptionsLite ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    API.Types.UI.MultimodalConfirm.MultimodalTransitOptionsReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.MultimodalTransitOptionsResp
  )
postMultimodalTransitOptionsLite (mbPersonId, merchantId) req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  personCityInfo <- QP.findCityInfoById personId >>= fromMaybeM (PersonNotFound personId.getId)
  userPreferences <- getMultimodalUserPreferences (mbPersonId, merchantId)
  JM.getMultiModalTransitOptions userPreferences merchantId personCityInfo.merchantOperatingCityId req

getPublicTransportVehicleData ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    VehicleCategory ->
    Kernel.Prelude.Text ->
    Kernel.Prelude.Maybe [ServiceTierType] ->
    Environment.Flow API.Types.UI.MultimodalConfirm.PublicTransportData
  )
getPublicTransportVehicleData (mbPersonId, merchantId) vehicleType vehicleNumber mbNewServiceTiers = do
  case vehicleType of
    BUS -> getPublicTransportDataImpl (mbPersonId, merchantId) Nothing (Just True) Nothing (Just vehicleNumber) (Just BUS) True mbNewServiceTiers
    _ -> throwError (InvalidRequest $ "Invalid vehicle type: " <> show vehicleType)

-- Bus block/unblock helpers (Redis-backed, TTL'd). Bus-only, so kept local to this module.

defaultBusBlockExpiry :: Seconds
defaultBusBlockExpiry = Seconds 600

getBusBlockExpiry :: DIBC.ProviderConfig -> Seconds
getBusBlockExpiry = \case
  DIBC.DIRECT c -> fromMaybe defaultBusBlockExpiry c.busBlockExpiryTime
  DIBC.ONDC c -> fromMaybe defaultBusBlockExpiry c.busBlockExpiryTime
  _ -> defaultBusBlockExpiry

-- Max number of buses a single checker may have blocked at once.
defaultBusBlockMaxLimit :: Int
defaultBusBlockMaxLimit = 1

getBusBlockMaxLimit :: DIBC.ProviderConfig -> Int
getBusBlockMaxLimit = \case
  DIBC.DIRECT c -> fromMaybe defaultBusBlockMaxLimit c.busBlockMaxLimit
  DIBC.ONDC c -> fromMaybe defaultBusBlockMaxLimit c.busBlockMaxLimit
  _ -> defaultBusBlockMaxLimit

mkBusBlockKey :: Kernel.Types.Id.Id DIBC.IntegratedBPPConfig -> Text -> Text
mkBusBlockKey cfgId vehicleNumber = cfgId.getId <> ":blocked:" <> vehicleNumber

-- Where driver-app's blocks land: scoped by GTFS feed since its config row ids differ from ours.
mkSharedBusBlockKey :: Text -> Text -> Text
mkSharedBusBlockKey feedKey vehicleNumber = "shared:busBlock:" <> feedKey <> ":" <> vehicleNumber

mkCheckerBlockedListKey :: Kernel.Types.Id.Id Domain.Types.Person.Person -> Text
mkCheckerBlockedListKey personId = "blocked:checker:" <> personId.getId

blockVehicle :: (CacheFlow m r, MonadFlow m) => Kernel.Types.Id.Id Domain.Types.Person.Person -> [DIBC.IntegratedBPPConfig] -> Text -> m ()
blockVehicle personId configs vehicleNumber = do
  mapM_ (\cfg -> Hedis.setExp (mkBusBlockKey cfg.id vehicleNumber) personId.getId (getBusBlockExpiry cfg.providerConfig).getSeconds) configs
  addToCheckerBlockedList personId vehicleNumber

unblockVehicle :: (CacheFlow m r, MonadFlow m) => Kernel.Types.Id.Id Domain.Types.Person.Person -> [DIBC.IntegratedBPPConfig] -> Text -> m ()
unblockVehicle personId configs vehicleNumber = do
  mapM_ (\cfg -> Hedis.del (mkBusBlockKey cfg.id vehicleNumber)) configs
  removeFromCheckerBlockedList personId vehicleNumber

isVehicleBlocked :: (CacheFlow m r, MonadFlow m) => [DIBC.IntegratedBPPConfig] -> Text -> m Bool
isVehicleBlocked configs vehicleNumber = do
  flags <-
    mapM
      ( \cfg -> do
          mbVal <- Hedis.safeGet (mkBusBlockKey cfg.id vehicleNumber)
          pure (isJust (mbVal :: Maybe Text))
      )
      configs
  sharedFlags <-
    Hedis.withCrossAppRedis $
      mapM
        ( \feedKey -> do
            mbVal <- Hedis.safeGet (mkSharedBusBlockKey feedKey vehicleNumber)
            pure (isJust (mbVal :: Maybe Text))
        )
        (nub $ map (.feedKey) configs)
  pure (Kernel.Prelude.or (flags <> sharedFlags))

addToCheckerBlockedList :: (CacheFlow m r, MonadFlow m) => Kernel.Types.Id.Id Domain.Types.Person.Person -> Text -> m ()
addToCheckerBlockedList personId vehicleNumber = do
  let key = mkCheckerBlockedListKey personId
  existing <- fromMaybe [] <$> Hedis.safeGet key
  unless (vehicleNumber `elem` existing) $ Hedis.set key (vehicleNumber : existing)

removeFromCheckerBlockedList :: (CacheFlow m r, MonadFlow m) => Kernel.Types.Id.Id Domain.Types.Person.Person -> Text -> m ()
removeFromCheckerBlockedList personId vehicleNumber = do
  let key = mkCheckerBlockedListKey personId
  existing <- fromMaybe [] <$> Hedis.safeGet key
  Hedis.set key (filter (/= vehicleNumber) existing)

reconcileCheckerBlockedList :: (CacheFlow m r, MonadFlow m) => Kernel.Types.Id.Id Domain.Types.Person.Person -> [DIBC.IntegratedBPPConfig] -> m [Text]
reconcileCheckerBlockedList personId configs = do
  let key = mkCheckerBlockedListKey personId
  vehicles <- fromMaybe [] <$> Hedis.safeGet key
  flagged <-
    mapM
      ( \vn -> do
          blocked <- isVehicleBlocked configs vn
          pure (vn, blocked)
      )
      vehicles
  let stillBlocked = map fst (filter snd flagged)
  when (stillBlocked /= vehicles) $ Hedis.set key stillBlocked
  pure stillBlocked

postPublicTransportVehicleDataBlock ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Prelude.Text ->
    Kernel.Prelude.Bool ->
    Environment.Flow API.Types.UI.MultimodalConfirm.BlockedVehiclesResp
  )
postPublicTransportVehicleDataBlock (mbPersonId, _merchantId) vehicleNumber isBlock = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- Authorization: only depot managers explicitly allowed may block/unblock buses
  depotManager <- QDepotManager.findByPersonId personId >>= fromMaybeM (BusBlockNotAllowed personId.getId)
  unless (depotManager.isBlockAllowed == Just True) $ throwError (BusBlockNotAllowed personId.getId)
  configs <- SIBC.findAllIntegratedBPPConfig person.merchantOperatingCityId Enums.BUS DIBC.MULTIMODAL
  blockedVehicleNumbers <-
    if isBlock
      then do
        currentlyBlocked <- reconcileCheckerBlockedList personId configs
        let maxLimit = maybe defaultBusBlockMaxLimit (\cfg -> getBusBlockMaxLimit cfg.providerConfig) (listToMaybe configs)
        when (not (vehicleNumber `elem` currentlyBlocked) && length currentlyBlocked >= maxLimit) $
          throwError (BusBlockLimitExceeded maxLimit)
        blockVehicle personId configs vehicleNumber
        reconcileCheckerBlockedList personId configs
      else do
        let key = mkCheckerBlockedListKey personId
        vehicles <- fromMaybe [] <$> Hedis.safeGet key
        when (vehicleNumber `Kernel.Prelude.notElem` vehicles) $
          throwError (BusBlockNotAllowed personId.getId)
        unblockVehicle personId configs vehicleNumber
        reconcileCheckerBlockedList personId configs
  historyId <- generateGUID
  now <- getCurrentTime
  QVAH.create
    Domain.Types.VehicleActionHistory.VehicleActionHistory
      { id = historyId,
        dispatcherId = personId,
        action = Domain.Types.VehicleActionHistory.BLOCKER,
        currentVehicle = vehicleNumber,
        replacedVehicle = Kernel.Prelude.Nothing,
        driverCode = Kernel.Prelude.Nothing,
        conductorCode = Kernel.Prelude.Nothing,
        merchantId = person.merchantId,
        merchantOperatingCityId = person.merchantOperatingCityId,
        depotId = Kernel.Prelude.Nothing,
        reasonTag = if isBlock then "BLOCK" else "UNBLOCK",
        reasonContent = Kernel.Prelude.Nothing,
        createdAt = now,
        updatedAt = now,
        waybillNo = Kernel.Prelude.Nothing
      }
  pure $ API.Types.UI.MultimodalConfirm.BlockedVehiclesResp blockedVehicleNumbers

getPublicTransportBlockedVehicles ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Environment.Flow API.Types.UI.MultimodalConfirm.BlockedVehiclesResp
  )
getPublicTransportBlockedVehicles (mbPersonId, _merchantId) = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- Authorization: only depot managers explicitly allowed may view blocked buses
  depotManager <- QDepotManager.findByPersonId personId >>= fromMaybeM (BusBlockNotAllowed personId.getId)
  unless (depotManager.isBlockAllowed == Just True) $ throwError (BusBlockNotAllowed personId.getId)
  configs <- SIBC.findAllIntegratedBPPConfig person.merchantOperatingCityId Enums.BUS DIBC.MULTIMODAL
  blockedVehicleNumbers <- reconcileCheckerBlockedList personId configs
  pure $ API.Types.UI.MultimodalConfirm.BlockedVehiclesResp blockedVehicleNumbers

type CacheKey = (Text, Maybe Text, Maybe Bool, Maybe Text, Maybe Text, Bool, Maybe [ServiceTierType])

-- ServiceTierType enum has no Hashable instance, so derive via Show.
instance Hashable ServiceTierType where
  hashWithSalt salt st = hashWithSalt salt (show st :: String)

type CacheValue = (Text, ApiTypes.PublicTransportData)

type PublicTransportCache = MVar (HashMap.HashMap CacheKey CacheValue)

{-# NOINLINE publicTransportCache #-}
publicTransportCache :: PublicTransportCache
publicTransportCache = unsafePerformIO $ newMVar HashMap.empty

computeCacheKey ::
  Id DMOC.MerchantOperatingCity ->
  Maybe Kernel.Types.Beckn.Context.City ->
  Maybe Bool ->
  Maybe Text ->
  Maybe VehicleCategory ->
  Bool ->
  Maybe [ServiceTierType] ->
  CacheKey
computeCacheKey merchantOperatingCityId mbCity mbEnableSwitchRoute mbVehicleNumber mbVehicleType isPublicVehicleData mbNewServiceTiers =
  ( merchantOperatingCityId.getId,
    show <$> mbCity,
    mbEnableSwitchRoute,
    mbVehicleNumber,
    show <$> mbVehicleType,
    isPublicVehicleData,
    mbNewServiceTiers
  )

computeVersionFromConfigs ::
  [DIBC.IntegratedBPPConfig] ->
  Maybe DRC.RiderConfig ->
  Environment.Flow Text
computeVersionFromConfigs integratedBPPConfigs mbRiderConfig = do
  gtfsVersion <-
    withTryCatch "getGtfsVersion:computeVersionFromConfigs" (mapM OTPRest.getGtfsVersion integratedBPPConfigs) >>= \case
      Left _ -> return (map (.feedKey) integratedBPPConfigs)
      Right gtfsVersions -> return gtfsVersions
  return $ T.intercalate (T.pack "#") gtfsVersion <> (maybe "" (\version -> "#" <> show version) (mbRiderConfig >>= (.domainPublicTransportDataVersion)))

getCachedPublicTransportData ::
  CacheKey ->
  Text ->
  Environment.Flow ApiTypes.PublicTransportData ->
  Environment.Flow ApiTypes.PublicTransportData
getCachedPublicTransportData cacheKey currentVersion computeData = do
  cacheMap <- liftIO $ readMVar publicTransportCache
  case HashMap.lookup cacheKey cacheMap of
    Just (cachedVersion, cachedData)
      | cachedVersion == currentVersion ->
        return cachedData
    _ -> do
      _ <- liftIO $
        modifyMVar publicTransportCache $ \cacheMap' ->
          return (HashMap.delete cacheKey cacheMap', ())

      newData <- computeData

      _ <- liftIO $
        modifyMVar publicTransportCache $ \cacheMap' ->
          return (HashMap.insert cacheKey (currentVersion, newData) cacheMap', ())

      return newData

-- todo: segregate these APIs properly.

getPublicTransportData ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe [ServiceTierType] ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Kernel.Prelude.Maybe VehicleCategory ->
    Environment.Flow API.Types.UI.MultimodalConfirm.PublicTransportData
  )
getPublicTransportData (mbPersonId, merchantId) mbCity mbEnableSwitchRoute mbNewServiceTiers _mbConfigVersion mbVehicleNumber mbVehicleType = do
  -- Get parameters needed for cache key and version computation
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  mbRequestCity <- maybe (pure Nothing) (CQMOC.findByMerchantIdAndCity merchantId) mbCity
  let merchantOperatingCityId = maybe person.merchantOperatingCityId (.id) mbRequestCity
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
  let vehicleTypes =
        case mbVehicleType of
          Just BUS -> [Enums.BUS]
          Just METRO -> [Enums.METRO]
          Just SUBWAY -> [Enums.SUBWAY]
          _ -> [Enums.BUS, Enums.METRO, Enums.SUBWAY]

  -- Get integratedBPPConfigs to compute version
  integratedBPPConfigs <-
    concatMapM
      ( \vType ->
          SIBC.findAllIntegratedBPPConfig merchantOperatingCityId vType DIBC.MULTIMODAL
      )
      vehicleTypes

  -- Compute version from integratedBPPConfigs
  currentVersion <- computeVersionFromConfigs integratedBPPConfigs riderConfig

  -- Compute cache key
  let cacheKey = computeCacheKey merchantOperatingCityId mbCity mbEnableSwitchRoute mbVehicleNumber mbVehicleType False mbNewServiceTiers

  -- Get from cache or compute and store
  getCachedPublicTransportData cacheKey currentVersion $
    getPublicTransportDataImpl (mbPersonId, merchantId) mbCity mbEnableSwitchRoute _mbConfigVersion mbVehicleNumber mbVehicleType False mbNewServiceTiers

getPublicTransportDataImpl ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Kernel.Prelude.Maybe Kernel.Prelude.Text ->
    Kernel.Prelude.Maybe VehicleCategory ->
    Kernel.Prelude.Bool ->
    Kernel.Prelude.Maybe [ServiceTierType] ->
    Environment.Flow API.Types.UI.MultimodalConfirm.PublicTransportData
  )
getPublicTransportDataImpl (mbPersonId, merchantId) mbCity mbEnableSwitchRoute _mbConfigVersion mbVehicleNumber mbVehicleType isPublicVehicleData mbNewServiceTiers = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  mbRequestCity <- maybe (pure Nothing) (CQMOC.findByMerchantIdAndCity merchantId) mbCity
  let merchantOperatingCityId = maybe person.merchantOperatingCityId (.id) mbRequestCity
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
  let vehicleTypes =
        case mbVehicleType of
          Just BUS -> [Enums.BUS]
          Just METRO -> [Enums.METRO]
          Just SUBWAY -> [Enums.SUBWAY]
          _ -> [Enums.BUS, Enums.METRO, Enums.SUBWAY]
  fork "incrementBusScannetCounterMetric" $
    whenJust mbVehicleNumber $ \vehicleNumber -> do
      Metrics.incrementBusScannetCounterMetric merchant.shortId.getShortId merchantOperatingCityId.getId vehicleNumber

  integratedBPPConfigs <-
    concatMapM
      ( \vType ->
          SIBC.findAllIntegratedBPPConfig merchantOperatingCityId vType DIBC.MULTIMODAL
      )
      vehicleTypes
  whenJust mbVehicleNumber $ \vehicleNumber -> do
    blocked <- isVehicleBlocked integratedBPPConfigs vehicleNumber
    when blocked $ throwError (BusBlocked vehicleNumber)
  mbVehicleLiveRouteInfo <-
    case mbVehicleNumber of
      Just vehicleNumber -> do
        mbVehicleOverrideInfo <- Dispatcher.getFleetOverrideInfo vehicleNumber
        case mbVehicleOverrideInfo of
          Just (overrideScope, (sourceVehicleNumber, overrideWaybillNo)) -> do
            mbSourceRouteInfo <- JLU.getVehicleLiveRouteInfo integratedBPPConfigs sourceVehicleNumber Nothing
            case JLU.classifyFleetOverride overrideWaybillNo (snd <$> mbSourceRouteInfo) of
              JLU.FleetOverrideUsable -> pure mbSourceRouteInfo
              JLU.FleetOverrideFinished -> do
                Dispatcher.delFleetOverrideInfo overrideScope vehicleNumber
                getVehicleLiveRouteInfo vehicleNumber integratedBPPConfigs
              JLU.FleetOverrideNotYetUsable -> getVehicleLiveRouteInfo vehicleNumber integratedBPPConfigs
          Nothing -> getVehicleLiveRouteInfo vehicleNumber integratedBPPConfigs
      Nothing -> return Nothing

  -- Increment metrics for vehicle data fields
  fork "incrementVehicleDataMetrics" $
    whenJust mbVehicleLiveRouteInfo $ \(_, vehicleInfo) -> do
      when (fromMaybe False vehicleInfo.isHistoric) $ Metrics.incrementVehicleHistoricCounter merchant.shortId.getShortId merchantOperatingCityId.getId
      when (fromMaybe False vehicleInfo.scheduleBasedActiveTrip) $ Metrics.incrementVehicleScheduleBasedActiveTripCounter merchant.shortId.getShortId merchantOperatingCityId.getId
      whenJust vehicleInfo.waybillStatus $ \status -> Metrics.incrementVehicleWaybillStatusCounter merchant.shortId.getShortId merchantOperatingCityId.getId (show status)

  -- eligiblePassIds are vehicle-level data.
  -- They must be present only when live vehicle info exists.
  let mbEligiblePassIds =
        mbVehicleLiveRouteInfo >>= (JMU.eligiblePassIds . snd)

  let mbActiveTrip = do
        (activeIntegratedBPPConfig, vehicleLiveRouteInfo) <- mbVehicleLiveRouteInfo
        routeCode <- vehicleLiveRouteInfo.routeCode
        waybillNo <- vehicleLiveRouteInfo.waybillNo
        tripNumber <- vehicleLiveRouteInfo.tripNumber
        pure (activeIntegratedBPPConfig.id, routeCode, JMU.makeTripIdFromWaybillNoAndTripNo waybillNo tripNumber)

  let mbOppositeTripDetails :: Maybe [NandiTypes.BusScheduleTrip] =
        case (mbEnableSwitchRoute, isPublicVehicleData) of
          (Just True, False) -> do
            mbVehicleLiveRouteInfo
              <&> \(_, vehicleLiveRouteInfo) -> do
                ( \tripsSortedOnStopCount ->
                    if vehicleLiveRouteInfo.tripNumber == Just 1
                      then do
                        let nextTrip = take 1 tripsSortedOnStopCount
                        let nextUniqueTrip = take 1 $ filter (\t -> not $ t.route_id `elem` map (.route_id) nextTrip) tripsSortedOnStopCount
                        nextTrip ++ nextUniqueTrip
                      else take 1 tripsSortedOnStopCount
                  )
                  $ sortOn (Down . (.stops_count)) $ filter (\remainingTrip -> remainingTrip.route_number == vehicleLiveRouteInfo.routeNumber && Just remainingTrip.route_id /= vehicleLiveRouteInfo.routeCode) (fromMaybe [] vehicleLiveRouteInfo.remaining_trip_details)
          (Just True, True) -> mbVehicleLiveRouteInfo >>= \(_, vehicleLiveRouteInfo) -> vehicleLiveRouteInfo.remaining_trip_details
          _ -> Nothing

  busStationListHackEnabled <- liftIO $ fromMaybe False . (>>= readMaybe) <$> lookupEnv "BUS_STATION_LIST_HACK_ENABLED"

  let mkResponse stations routes routeStops bppConfig mbServiceType = do
        frfsServiceTier <- maybe (pure Nothing) (\serviceType -> CQFRFSVehicleServiceTier.findByServiceTierAndMerchantOperatingCityIdAndIntegratedBPPConfigId serviceType person.merchantOperatingCityId bppConfig.id) mbServiceType
        gtfsVersion <-
          withTryCatch "getGtfsVersion:mkResponse" (OTPRest.getGtfsVersion bppConfig) >>= \case
            Left _ -> return bppConfig.feedKey
            Right gtfsVersion -> return gtfsVersion
        -- Get service subtypes from external API for specific vehicle
        let mbServiceSubTypes = do
              vehicleRouteInfo <- mbVehicleLiveRouteInfo
              let vehicleLiveInfo = snd vehicleRouteInfo
              vehicleLiveInfo.serviceSubTypes
        pure
          ApiTypes.PublicTransportData
            { ss =
                mapMaybe
                  ( \s -> case (s.lat, s.lon) of
                      (Just lat, Just lon) ->
                        Just
                          ApiTypes.TransportStation
                            { cd = s.code,
                              nm = s.name,
                              lt = lat,
                              ln = lon,
                              ad = s.address,
                              vt = show s.vehicleType,
                              rgn = s.regionalName,
                              sgstdDest = s.suggestedDestinations,
                              hin = s.hindiName,
                              gj = s.geoJson,
                              gi = s.gates,
                              ibc = bppConfig.id,
                              -- The app lists stations and folds platforms under
                              -- them, so it needs to know which kind each stop is
                              -- and, for a platform, which station owns it.
                              lty = s.locationType,
                              psc = s.parentStopCode,
                              pf = s.platform
                            }
                      _ -> Nothing
                  )
                  stations,
              rs =
                map
                  ( \r ->
                      ApiTypes.TransportRoute
                        { cd = r.code,
                          sN = r.shortName,
                          lN = r.longName,
                          dTC = r.dailyTripCount,
                          stC = r.stopCount,
                          st = mbServiceType <|> r.serviceTierType,
                          stn = frfsServiceTier <&> (.shortName),
                          sst = mbServiceSubTypes,
                          vt = show r.vehicleType,
                          clr = r.color,
                          tid =
                            mbActiveTrip >>= \(activeIntegratedBPPConfigId, activeRouteCode, activeTripId) ->
                              if activeIntegratedBPPConfigId == bppConfig.id && activeRouteCode == r.code then Just activeTripId else Nothing,
                          ibc = bppConfig.id
                        }
                  )
                  routes,
              rsm =
                map
                  ( \rsm ->
                      ApiTypes.TransportRouteStopMapping
                        { rc = rsm.routeCode,
                          sc = rsm.stopCode,
                          sn = rsm.sequenceNum,
                          ibc = bppConfig.id
                        }
                  )
                  routeStops,
              ptcv = gtfsVersion,
              eligiblePassIds = Nothing,
              isHistoric = False,
              scheduleBasedActiveTrip = False,
              waybillStatus = Nothing
            }

  let fetchData mbRouteCodeAndServiceType bppConfig = do
        case mbRouteCodeAndServiceType of
          Just (routeCode, mbServiceType) -> do
            withTryCatch
              "getPublicTransportData:fetchData"
              ( do
                  routes <- maybeToList <$> OTPRest.getRouteByRouteId bppConfig routeCode
                  routeStopMappingInMem <- OTPRest.getRouteStopMappingByRouteCodeInMem routeCode bppConfig
                  routeStops <- OTPRest.parseRouteStopMappingInMemoryServer routeStopMappingInMem bppConfig bppConfig.merchantId bppConfig.merchantOperatingCityId
                  stations <- OTPRest.parseStationsFromInMemoryServer routeStopMappingInMem bppConfig (not isPublicVehicleData)
                  mkResponse stations routes routeStops bppConfig mbServiceType
              )
              >>= \case
                Left err -> throwError (PublicTransportDataUnavailable $ "Public transport data unavailable: " <> show err)
                Right response -> return response
          Nothing -> do
            stations <- OTPRest.getStationsByGtfsId Nothing bppConfig
            routes <- OTPRest.getRoutesByGtfsId bppConfig
            let (finalStations, finalRoutes) =
                  -- hack to solve the dummy trips and stations, route added for spot booking in GTFS to not appear in single mode search.
                  if bppConfig.vehicleCategory == Enums.BUS && busStationListHackEnabled
                    then (filter (\s -> isJust s.address) stations, routes)
                    else (stations, routes)
            mkResponse finalStations finalRoutes ([] :: [DRSM.RouteStopMapping]) bppConfig Nothing

  let dedupScheduleRouteCodes mbRouteCodeAndServiceType =
        nub $
          filter (\rid -> Just rid /= (fst <$> mbRouteCodeAndServiceType)) $
            maybe [] (map (.route_id)) mbOppositeTripDetails

  transportDataList <-
    withTryCatch
      "getOTPRestServiceReq:getPublicTransportData"
      ( mapM
          ( \config -> do
              baseUrl <- MM.getOTPRestServiceReq config.merchantId config.merchantOperatingCityId
              return (config, (config.feedKey, baseUrl))
          )
          integratedBPPConfigs
      )
      >>= \case
        Left _ -> do
          mbRouteCodeAndServiceType :: Maybe (Kernel.Prelude.Text, Maybe Spec.ServiceTierType) <- getRouteCodeAndServiceType mbVehicleLiveRouteInfo merchant merchantOperatingCityId
          lst1 <- mapConcurrently (fetchData mbRouteCodeAndServiceType) integratedBPPConfigs
          let scheduleRouteCodes = dedupScheduleRouteCodes mbRouteCodeAndServiceType
          lst2 <- concat <$> mapConcurrently (\rid -> mapConcurrently (fetchData (Just (rid, snd =<< mbRouteCodeAndServiceType))) integratedBPPConfigs) scheduleRouteCodes
          return (lst1 <> lst2)
        Right configsWithFeedInfo -> do
          -- Group configs by feed_id and take first config for each feed_id
          let configsByFeedId = HashMap.fromListWith (++) $ map (\(config, (feedKey, _)) -> (feedKey, [config])) configsWithFeedInfo
              uniqueConfigs = map (head . snd) $ HashMap.toList configsByFeedId
          mbRouteCodeAndServiceType <- getRouteCodeAndServiceType mbVehicleLiveRouteInfo merchant merchantOperatingCityId
          lst1 <- mapConcurrently (fetchData mbRouteCodeAndServiceType) uniqueConfigs
          let scheduleRouteCodes = dedupScheduleRouteCodes mbRouteCodeAndServiceType
          lst2 <- concat <$> mapConcurrently (\rid -> mapConcurrently (fetchData (Just (rid, snd =<< mbRouteCodeAndServiceType))) uniqueConfigs) scheduleRouteCodes
          return (lst1 <> lst2)

  gtfsVersion <-
    withTryCatch "getGtfsVersion:getPublicTransportData" (mapM OTPRest.getGtfsVersion integratedBPPConfigs) >>= \case
      Left _ -> return (map (.feedKey) integratedBPPConfigs)
      Right gtfsVersions -> return gtfsVersions
  let (blacklistedServiceTiers, _) = JMU.getBlacklistedFilters Nothing mbNewServiceTiers
      allRoutes = concatMap (.rs) transportDataList
      filteredRoutes = filter (\r -> maybe True (\st -> st `Kernel.Prelude.notElem` blacklistedServiceTiers) r.st) allRoutes
      transportData =
        ApiTypes.PublicTransportData
          { ss = concatMap (.ss) transportDataList,
            rs = filteredRoutes,
            rsm = concatMap (.rsm) transportDataList,
            ptcv = T.intercalate (T.pack "#") gtfsVersion <> (maybe "" (\version -> "#" <> show version) (riderConfig >>= (.domainPublicTransportDataVersion))),
            eligiblePassIds = mbEligiblePassIds,
            isHistoric = fromMaybe False $ mbVehicleLiveRouteInfo >>= (JMU.isHistoric . snd),
            scheduleBasedActiveTrip = fromMaybe False $ mbVehicleLiveRouteInfo >>= (JMU.scheduleBasedActiveTrip . snd),
            waybillStatus = mbVehicleLiveRouteInfo >>= (JMU.waybillStatus . snd)
          }
  return transportData
  where
    getVehicleLiveRouteInfo vehicleNumber integratedBPPConfigs = do
      vehicleRouteInfo <- JLU.getVehicleLiveRouteInfo integratedBPPConfigs vehicleNumber Nothing >>= fromMaybeM (InvalidVehicleNumber $ "Vehicle " <> vehicleNumber <> ", not found on any route")
      pure $ Just vehicleRouteInfo

    getRouteCodeAndServiceType Nothing _ _ = return Nothing
    getRouteCodeAndServiceType (Just vehicleLiveRouteInfo) merchant merchantOperatingCityId = do
      let mbRouteCode = (snd vehicleLiveRouteInfo).routeCode
      case mbRouteCode of
        Just routeCode -> return $ Just (routeCode, Just ((snd vehicleLiveRouteInfo).serviceType))
        Nothing -> do
          let vehicleNumber = (snd vehicleLiveRouteInfo).vehicleNumber
          fork "incrementFleetRouteMapMissingCounter" $
            Metrics.incrementFleetRouteMapMissingCounter merchant.shortId.getShortId merchantOperatingCityId.getId vehicleNumber
          throwError (FleetRouteMapMissing $ "Route code not found for fleetId: " <> show vehicleNumber)

getMultimodalOrderGetLegTierOptions ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Environment.Flow ApiTypes.LegServiceTierOptionsResp
getMultimodalOrderGetLegTierOptions (mbPersonId, _merchantId) journeyId legOrder mbEnableSuburbanRoundTrip = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  legs <- QJourneyLeg.getJourneyLegs journeyId
  journeyLegInfo <- find (\leg -> leg.sequenceNumber == legOrder) legs & fromMaybeM (InvalidRequest "No matching journey leg found for the given legOrder")
  let enableSuburbanRoundTrip = fromMaybe False mbEnableSuburbanRoundTrip
  options <- getLegTierOptions journeyLegInfo enableSuburbanRoundTrip
  return $ ApiTypes.LegServiceTierOptionsResp {options}

-- TODO :: For Backward compatibility, remove this post `postMultimodalOrderSublegSetTrackingStatus` release
postMultimodalOrderSublegSetStatus ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Kernel.Prelude.Int ->
  JL.JourneyLegStatus ->
  Environment.Flow ApiTypes.JourneyStatusResp
postMultimodalOrderSublegSetStatus (mbPersonId, _) journeyId legOrder subLegOrder newStatus = do
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  now <- getCurrentTime

  legs <- QJourneyLeg.getJourneyLegs journeyId

  journeyLeg <- find (\leg -> leg.sequenceNumber == legOrder) legs & fromMaybeM (InvalidRequest "No matching journey leg found for the given legOrder")

  markLegStatus (Just newStatus) Nothing journeyLeg (Just subLegOrder) now

  -- refetch updated legs and journey
  updatedLegStatus <- JM.getAllLegsStatus journey Nothing
  checkAndMarkTerminalJourneyStatus journey updatedLegStatus
  updatedJourney <- JM.getJourney journeyId
  generateJourneyStatusResponse updatedJourney updatedLegStatus

postMultimodalOrderSublegSetTrackingStatus ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Kernel.Prelude.Int ->
  JMState.TrackingStatus ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Environment.Flow ApiTypes.JourneyStatusResp
postMultimodalOrderSublegSetTrackingStatus (mbPersonId, _) journeyId legOrder subLegOrder trackingStatus mbTrackingStatusUpdateTime = do
  now <- getCurrentTime
  -- In case user device time is of future, consider the updated time to be of now to avoid backend update miss
  let trackingStatusUpdateTime =
        case mbTrackingStatusUpdateTime of
          Just t
            | t > now -> now
            | otherwise -> t
          Nothing -> now
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey

  legs <- QJourneyLeg.getJourneyLegs journeyId

  journeyLeg <- find (\leg -> leg.sequenceNumber == legOrder) legs & fromMaybeM (InvalidRequest "No matching journey leg found for the given legOrder")

  markLegStatus Nothing (Just trackingStatus) journeyLeg (Just subLegOrder) trackingStatusUpdateTime

  -- refetch updated legs and journey
  updatedLegStatus <- JM.getAllLegsStatus journey Nothing
  checkAndMarkTerminalJourneyStatus journey updatedLegStatus
  updatedJourney <- JM.getJourney journeyId
  generateJourneyStatusResponse updatedJourney updatedLegStatus

postMultimodalTicketVerify ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Beckn.Context.City ->
  API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyReq ->
  Environment.Flow API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyResp
postMultimodalTicketVerify (_mbPersonId, merchantId) opCity req = do
  merchantOperatingCity <- CQMOC.findByMerchantIdAndCity merchantId opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchant-Id-" <> merchantId.getId <> "-city-" <> show opCity)
  bapConfig <- getOneConfig (BecknConfigDimensions {merchantOperatingCityId = merchantOperatingCity.id.getId, merchantId = merchantId.getId, domain = Just (show Spec.FRFS), vehicleCategory = Just (Utils.frfsVehicleCategoryToBecknVehicleCategory BUS), becknProtocol = Nothing}) (Just (maybeToList <$> CQBC.findByMerchantIdDomainVehicleAndMerchantOperatingCityIdWithFallback merchantOperatingCity.id merchantId (show Spec.FRFS) (Utils.frfsVehicleCategoryToBecknVehicleCategory BUS))) >>= fromMaybeM (InternalError "Beckn Config not found")
  let verifyTicketsAndBuildResponse provider tickets = do
        legInfoList <- forM tickets $ \ticketQR -> do
          ticket <- CallExternalBPP.verifyTicket merchantId merchantOperatingCity bapConfig BUS ticketQR DIBC.MULTIMODAL
          booking <- QFRFSTicketBooking.findById ticket.frfsTicketBookingId >>= fromMaybeM (BookingNotFound ticket.frfsTicketBookingId.getId)
          journeyLeg <- QJourneyLeg.findByLegSearchId (Just booking.searchId.getId) >>= fromMaybeM (JourneyLegNotFound booking.searchId.getId)
          JMTypes.mkLegInfoFromFrfsBooking booking journeyLeg
        return $
          API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyResp
            { provider = provider,
              legInfo = legInfoList
            }

  case req of
    ApiTypes.IntegratedQR integratedQRData -> do
      case integratedQRData.provider of
        JMTypes.MTC -> do
          let allTickets = concatMap (.ticketData) integratedQRData.integratedQR.mtc
          verifyTicketsAndBuildResponse integratedQRData.provider allTickets
        JMTypes.CMRL -> throwError $ InvalidRequest "CMRL provider not implemented yet"
        JMTypes.CRIS -> throwError $ InvalidRequest "CRIS provider not implemented yet"
        _ -> throwError $ InvalidRequest "Invalid provider"
    ApiTypes.SingleQR singleQRData -> do
      case singleQRData.provider of
        JMTypes.MTC -> verifyTicketsAndBuildResponse singleQRData.provider singleQRData.tickets
        JMTypes.CMRL -> throwError $ InvalidRequest "CMRL provider not implemented yet"
        JMTypes.CRIS -> throwError $ InvalidRequest "CRIS provider not implemented yet"
        _ -> throwError $ InvalidRequest "Invalid provider"

postMultimodalComplete ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Environment.Flow ApiTypes.JourneyStatusResp
postMultimodalComplete (mbPersonId, _) journeyId = do
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  legs <- QJourneyLeg.getJourneyLegs journeyId
  updatedLegStatus <- JM.markJourneyComplete journey legs
  updatedJourney <- JM.getJourney journeyId
  generateJourneyStatusResponse updatedJourney updatedLegStatus

postMultimodalOrderSoftCancel ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postMultimodalOrderSoftCancel userInfo journeyId legOrder = postMultimodalOrderSoftCancel' userInfo False journeyId legOrder

postMultimodalOrderSoftCancel' ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Prelude.Bool ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postMultimodalOrderSoftCancel' (mbPersonId, _) isDashboard journeyId legOrder = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  legs <- QJourneyLeg.getJourneyLegs journeyId
  checkIfAnyTaxiLegOngoing legs -- check for any ongoing taxi legs, remove this once handled properly from UI
  journeyLeg <- find (\leg -> leg.sequenceNumber == legOrder) legs & fromMaybeM (InvalidRequest "No matching journey leg found for the given legOrder")
  JM.softCancelLeg' journeyLeg (SCR.CancellationReasonCode "") False Nothing isDashboard
  return Kernel.Types.APISuccess.Success

getMultimodalOrderCancelStatus ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    Environment.Flow API.Types.UI.MultimodalConfirm.MultimodalCancelStatusResp
  )
getMultimodalOrderCancelStatus (mbPersonId, __) journeyId legOrder = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  journeyLeg <- QJourneyLeg.getJourneyLeg journeyId legOrder
  -- TODO: Move to the JourneyLeg class
  ticketBooking <- maybe (pure Nothing) (QFRFSTicketBooking.findBySearchId . Id) journeyLeg.legSearchId >>= fromMaybeM (InvalidRequest "No FRFS booking found for the leg")
  return $
    ApiTypes.MultimodalCancelStatusResp
      { cancellationCharges = getAbsoluteValue ticketBooking.cancellationCharges,
        refundAmount = getAbsoluteValue ticketBooking.refundAmount,
        isCancellable = ticketBooking.isBookingCancellable,
        bookingStatus = ticketBooking.status
      }

postMultimodalOrderCancel ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postMultimodalOrderCancel userInfo journeyId legOrder = postMultimodalOrderCancel' userInfo False journeyId legOrder

-- | Dashboard-aware variant. `isDashboard = True` marks the call as originating from the ops
-- dashboard, letting a FRFS leg's cancel proceed inside its city/provider's grace window even
-- after the rider's own app would already be blocked. A rider-facing caller can never set this.
postMultimodalOrderCancel' ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Prelude.Bool ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postMultimodalOrderCancel' (mbPersonId, _) isDashboard journeyId legOrder = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  journeyLeg <- QJourneyLeg.getJourneyLeg journeyId legOrder
  -- Rider-facing, so the cap applies. Checked here because cancelLeg reaches
  -- CallExternalBPP.cancel with enforceCap = False. Design notes: scripts/testing/cancel/DESIGN.md
  mbLegBooking <- maybe (pure Nothing) (QFRFSTicketBooking.findBySearchId . Id) journeyLeg.legSearchId
  whenJust mbLegBooking FRFSUtils.checkCancellationQuota
  legs <- QJourneyLeg.getJourneyLegs journeyId
  cancelOngoingTaxiLegs legs -- shouldn't be there once we have leg wise cancellation
  JM.cancelLeg' journeyLeg (SCR.CancellationReasonCode "") False Nothing isDashboard
  return Kernel.Types.APISuccess.Success

-- | Journey-keyed endpoints act only on the caller's own journey.
checkJourneyOwner :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person) -> Domain.Types.Journey.Journey -> Environment.Flow ()
checkJourneyOwner mbPersonId journey =
  unless (mbPersonId == Just journey.riderId) $ throwError (JourneyNotFound journey.id.getId)

postMultimodalOrderReschedule ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    FRFSTicketServiceAPI.FRFSRescheduleReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postMultimodalOrderReschedule userInfo journeyId legOrder req = postMultimodalOrderReschedule' userInfo False journeyId legOrder req

-- | Dashboard-aware variant. `isDashboard = True` marks the call as originating from the ops
-- dashboard, letting the reschedule proceed inside its city/provider's grace window even after the
-- rider's own app would already be blocked. A rider-facing caller can never set this.
postMultimodalOrderReschedule' ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Prelude.Bool ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    FRFSTicketServiceAPI.FRFSRescheduleReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postMultimodalOrderReschedule' userInfo@(mbPersonId, _) isDashboard journeyId legOrder req = do
  JM.getJourney journeyId >>= checkJourneyOwner mbPersonId
  journeyLeg <- QJourneyLeg.getJourneyLeg journeyId legOrder
  legSearchId <- journeyLeg.legSearchId & fromMaybeM (InvalidRequest "No search found for the given leg")
  booking <- QFRFSTicketBooking.findBySearchId (Id legSearchId) >>= fromMaybeM (InvalidRequest "No FRFS booking found for the leg")
  void $ FRFSTicketService.postFrfsBookingReschedule' userInfo isDashboard booking.id req
  return Kernel.Types.APISuccess.Success

getAbsoluteValue :: Maybe HighPrecMoney -> Maybe HighPrecMoney
getAbsoluteValue mbRefundAmount = case mbRefundAmount of
  Nothing -> Nothing
  Just rfValue -> do
    let HighPrecMoney value = rfValue
    Just (HighPrecMoney $ abs value)

getMultimodalOrderSimilarJourneyLegs ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    Environment.Flow API.Types.UI.MultimodalConfirm.SimilarJourneyLegsResp
  )
getMultimodalOrderSimilarJourneyLegs (mbPersonId, merchantId) journeyId legOrder = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  legs <- QJourneyLeg.getJourneyLegs journeyId
  mbSearchRequest <- QSearchRequestLite.findByIdLite (Id journey.searchRequestId)
  journeyLeg <- find (\leg -> leg.sequenceNumber == legOrder) legs & fromMaybeM (InvalidRequest "No matching journey leg found for the given legOrder")
  let groupCode = JMTypes.mkJourneyLegGroupCode (Id journey.searchRequestId) journeyLeg.mode journeyLeg.fromStopDetails journeyLeg.toStopDetails
  journeyLegs <- QJourneyLeg.findByGroupCode groupCode
  let allLegsLoaded = fromMaybe True (mbSearchRequest >>= (.allJourneysLoaded))
  let journeyLegsWithTransits = map (\leg -> (mkStationCodesFromRouteDetails leg.routeDetails, leg)) journeyLegs
      sortedJourneyLegsWithTransits = sortBy (\a b -> compare (fst a) (fst b)) journeyLegsWithTransits
      uniqueJourneyLegsWithTransits = nubBy (\a b -> fst a == fst b) sortedJourneyLegsWithTransits
  openedLegQuoteFare <- getQuoteAdultFare journeyLeg.legPricingId
  journeyLegsInfo <- mapMaybeM (createLegOption person openedLegQuoteFare . snd) uniqueJourneyLegsWithTransits
  return $ API.Types.UI.MultimodalConfirm.SimilarJourneyLegsResp {journeyLegsInfo, allLegsLoaded}
  where
    mkStationCodesFromRouteDetails :: [RD.RouteDetails] -> Text
    mkStationCodesFromRouteDetails routeDetails =
      let stationCodes = catMaybes (map (.fromStopCode) routeDetails <> maybe [] (\el -> [el.toStopCode]) (JMTypes.safeTail routeDetails))
       in T.intercalate "-" stationCodes

    getQuoteAdultFare = \case
      Nothing -> pure Nothing
      Just quoteId -> do
        quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId (Id quoteId)
        pure $ find (\quoteCategory -> quoteCategory.category == ADULT) quoteCategories <&> (.price.amount)

    createLegOption person openedLegQuoteFare leg = do
      now <- getCurrentTime
      let vehicleCategory = castTravelModeToVehicleCategory leg.mode
      let mbAgencyId = leg.agency >>= (.gtfsId)
      mbIntegratedBPPConfig <- SIBC.findMaybeIntegratedBPPConfigFromAgency mbAgencyId person.merchantOperatingCityId vehicleCategory DIBC.MULTIMODAL
      let mbRouteDetail = leg.routeDetails & listToMaybe
      let mbFomStopCode = mbRouteDetail >>= (.fromStopCode)
      let mbToStopCode = mbRouteDetail >>= (.toStopCode)
      let mbArrivalTime = mbRouteDetail >>= (.fromArrivalTime)
      let arrivalTime = fromMaybe now mbArrivalTime
      let changeOverStationCodes = nub $ concat $ mapMaybe (\rd -> (\x y -> [x, y]) <$> rd.fromStopCode <*> rd.toStopCode) leg.routeDetails
          changeOverPoints = case changeOverStationCodes of
            [] -> []
            [_] -> []
            xs -> nub $ drop 1 (take (length xs - 1) xs)
      mbAvailableTier <-
        case (mbFomStopCode, mbToStopCode, mbIntegratedBPPConfig) of
          (Just fromStopCode, Just toStopCode, Just integratedBPPConfig) -> do
            (_, tiers, _) <- JLU.findPossibleRoutes Nothing fromStopCode toStopCode arrivalTime integratedBPPConfig merchantId person.merchantOperatingCityId vehicleCategory True False False False
            return $ listToMaybe tiers
          _ -> return Nothing
      return $
        (leg.estimatedMinFare <|> (if leg.mode == DTrip.Metro then openedLegQuoteFare else Nothing)) <&> \fare ->
          JLU.JourneyLegOption
            { viaPoints = changeOverPoints,
              routeDetails = mapMaybe mkJourneyLegRouteDetails leg.routeDetails,
              arrivalTimes = maybe [] (.nextAvailableBuses) mbAvailableTier,
              availableRoutes = maybe [] (.availableRoutes) mbAvailableTier,
              fare,
              duration = leg.duration,
              distance = leg.distance,
              journeyLegId = leg.id,
              providerRouteId = leg.providerRouteId
            }

    mkJourneyLegRouteDetails :: RD.RouteDetails -> Maybe JLU.JourneyLegRouteDetails
    mkJourneyLegRouteDetails detail = do
      fromStopCode <- detail.fromStopCode
      toStopCode <- detail.toStopCode
      subLegOrder <- detail.subLegOrder
      return $ JLU.JourneyLegRouteDetails {fromStopCode, toStopCode, subLegOrder}

postMultimodalOrderSwitchJourneyLeg ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    API.Types.UI.MultimodalConfirm.SwitchJourneyLegReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.JourneyInfoResp
  )
postMultimodalOrderSwitchJourneyLeg (mbPersonId, _) journeyId legOrder req = do
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  currentLegs <- QJourneyLeg.getJourneyLegs journeyId
  currentJourneyLeg <- find (\leg -> leg.sequenceNumber == legOrder) currentLegs & fromMaybeM (InvalidRequest "No matching journey leg found for the given legOrder")
  switchJourneyLeg <- QJourneyLeg.findById req.journeyLegId >>= fromMaybeM (InvalidRequest "No matching journey leg found for the given journeyLegId")
  -- The leg may sit in a sibling journey of the same search (similar legs); it must be the caller's own.
  JM.getJourney switchJourneyLeg.journeyId >>= checkJourneyOwner mbPersonId
  interchangeJourneyLeg currentLegs currentJourneyLeg switchJourneyLeg
  updatedLegs <- JM.getAllLegsInfo journey.riderId journeyId
  generateJourneyInfoResponse journey updatedLegs
  where
    interchangeJourneyLeg currentLegs currentJourneyLeg switchJourneyLeg = do
      currentJourneyLegMapping <- QJourneyLegMapping.findByJourneyLegId currentJourneyLeg.id >>= fromMaybeM (InvalidRequest "Journey Leg Mapping Not Found.")
      switchJourneyLegMapping <- QJourneyLegMapping.findByJourneyLegId switchJourneyLeg.id >>= fromMaybeM (InvalidRequest "Journey Leg Mapping Not Found.")
      switchLegs <- QJourneyLeg.getJourneyLegs journeyId
      QJourneyLegMapping.updateJourneyLegId switchJourneyLeg.id currentJourneyLegMapping.id
      QJourneyLegMapping.updateJourneyLegId currentJourneyLeg.id switchJourneyLegMapping.id
      updateTimings currentLegs switchJourneyLeg
      updateTimings switchLegs currentJourneyLeg
      where
        updateTimings legs journeyLeg = do
          void $
            foldrM
              ( \leg mbPrevLeg -> do
                  updatedJourneyLeg <-
                    if leg.sequenceNumber > journeyLeg.sequenceNumber
                      then do
                        let prevLegArrToArrivalTime = mbPrevLeg >>= (.toArrivalTime)
                            mbCurrentLegFromArrivalTime = prevLegArrToArrivalTime
                            mbCurrentLegFromDepartureTime =
                              ((,,) <$> leg.fromArrivalTime <*> leg.fromDepartureTime <*> mbCurrentLegFromArrivalTime) <&> \(fromArrivalTime, fromDepartureTime, currentLegFromArrivalTime) -> addUTCTime (diffUTCTime fromArrivalTime fromDepartureTime) currentLegFromArrivalTime
                            mbCurrentLegToArrivalTime =
                              ((,,) <$> leg.fromDepartureTime <*> leg.toArrivalTime <*> mbCurrentLegFromDepartureTime) <&> \(fromDepartureTime, toArrivalTime, currentLegFromDepartureTime) -> addUTCTime (diffUTCTime fromDepartureTime toArrivalTime) currentLegFromDepartureTime
                            mbCurrentLegToDepartureTime =
                              ((,,) <$> leg.toArrivalTime <*> leg.toDepartureTime <*> mbCurrentLegToArrivalTime) <&> \(toArrivalTime, toDepartureTime, currentLegToArrivalTime) -> addUTCTime (diffUTCTime toArrivalTime toDepartureTime) currentLegToArrivalTime
                            journeyLeg' =
                              leg{DJourneyLeg.fromArrivalTime = mbCurrentLegFromArrivalTime,
                                  DJourneyLeg.fromDepartureTime = mbCurrentLegFromDepartureTime,
                                  DJourneyLeg.toArrivalTime = mbCurrentLegToArrivalTime,
                                  DJourneyLeg.toDepartureTime = mbCurrentLegToDepartureTime
                                 }
                        QJourneyLeg.updateByPrimaryKey journeyLeg'
                        return journeyLeg'
                      else return leg
                  return (Just updatedJourneyLeg)
              )
              Nothing
              legs

postMultimodalSetRouteName ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    API.Types.UI.MultimodalConfirm.SetRouteNameReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.JourneyInfoResp
  )
postMultimodalSetRouteName userInfo req =
  setRouteByShortName userInfo req.journeyId req.legOrder req.shortName
  where
    setRouteByShortName userInfo' journeyId legOrder shortName = do
      journey <- JM.getJourney journeyId
      journeyLeg <- QJourneyLeg.getJourneyLeg journeyId legOrder
      unless (journeyLeg.mode == DTrip.Bus) $ throwError $ InvalidRequest "Only Bus legs supported for route name update"

      options <- getMultimodalOrderGetLegTierOptions userInfo' journeyId legOrder Nothing
      let mbMatch =
            listToMaybe $ do
              option <- options.options
              routeInfo <- option.availableRoutesInfo
              if routeInfo.shortName == shortName then [routeInfo] else []

      case mbMatch of
        Nothing -> throwError $ InvalidRequest "Invalid route short name for the leg"
        Just routeInfo -> do
          QRouteDetails.updateRoute (Just routeInfo.routeCode) (Just routeInfo.routeCode) (Just routeInfo.longName) (Just routeInfo.shortName) journeyLeg.id.getId
          updatedLegs <- JM.getAllLegsInfo journey.riderId journeyId
          generateJourneyInfoResponse journey updatedLegs

postMultimodalOrderChangeStops ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    API.Types.UI.MultimodalConfirm.ChangeStopsReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.ChangeStopsResp
  )
postMultimodalOrderChangeStops (mbPersonId, _) journeyId legOrder req = do
  when (isNothing req.newSourceStation && isNothing req.newDestinationStation) $
    throwError $ InvalidStationChange "" "At least one of newSourceStation or newDestinationStation must be provided"
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  allLegs <- QJourneyLeg.getJourneyLegs journeyId
  reqJourneyLeg <- find (\leg -> leg.sequenceNumber == legOrder) allLegs & fromMaybeM (InvalidLegOrder legOrder)
  validateChangeNeededForStop reqJourneyLeg req.newSourceStation req.newDestinationStation
  integratedBPPConfig <- SIBC.findIntegratedBPPConfig Nothing reqJourneyLeg.merchantOperatingCityId (fromMaybe Enums.METRO $ JM.multiModalTravelModeToBecknVehicleCategory reqJourneyLeg.mode) DIBC.MULTIMODAL
  riderConfig <-
    getConfig (RiderConfigDimensions {merchantOperatingCityId = reqJourneyLeg.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (RiderConfigDoesNotExist reqJourneyLeg.merchantOperatingCityId.getId)

  (newLeg, mbSourceStation, mbDestStation) <- processChangeStops journey reqJourneyLeg integratedBPPConfig riderConfig

  let (prevLeg, nextLeg) = JMU.findAdjacentLegs reqJourneyLeg.sequenceNumber allLegs
  mbGates <- updateLegsWithGates riderConfig prevLeg nextLeg reqJourneyLeg newLeg journey.merchantId reqJourneyLeg.merchantOperatingCityId mbSourceStation mbDestStation

  let finalBoardedBus =
        JMTypes.FinalBoardedBusData
          { busNumber = reqJourneyLeg.finalBoardedBusNumber,
            depotNo = reqJourneyLeg.finalBoardedDepotNo,
            waybillId = reqJourneyLeg.finalBoardedWaybillId,
            scheduleNo = reqJourneyLeg.finalBoardedScheduleNo,
            updateSource = reqJourneyLeg.finalBoardedBusNumberSource,
            serviceTierType = reqJourneyLeg.finalBoardedBusServiceTierType,
            busConductorId = reqJourneyLeg.busConductorId,
            busDriverId = reqJourneyLeg.busDriverId,
            busTagNumber = reqJourneyLeg.busTagNumber,
            busVehicleVariant = reqJourneyLeg.busVehicleVariant
          }
  newJourneyLeg <-
    JMTypes.mkJourneyLeg
      legOrder
      (Nothing, newLeg, Nothing)
      journey.fromLocation journey.toLocation
      journey.merchantId reqJourneyLeg.merchantOperatingCityId
      journeyId
      (Id journey.searchRequestId)
      riderConfig.maximumWalkDistance
      Nothing
      mbGates
      (Just finalBoardedBus)
      reqJourneyLeg.userBookedBusServiceTierType
      []
      reqJourneyLeg.userPreferredServiceTier

  QJourneyLegMapping.updateIsDeleted True reqJourneyLeg.id
  QJourneyLegExtra.create newJourneyLeg

  return $ API.Types.UI.MultimodalConfirm.ChangeStopsResp {stationsChanged = True}
  where
    validateChangeNeededForStop reqJourneyLeg mbSourceStation mbDestStation = do
      let currentSrc = reqJourneyLeg.fromStopDetails >>= (.stopCode)
          currentDest = reqJourneyLeg.toStopDetails >>= (.stopCode)
          newSrc = (.stopCode) <$> mbSourceStation
          newDest = (.stopCode) <$> mbDestStation
      when (currentSrc == newSrc && currentDest == newDest) $
        throwError $ InvalidStationChange "" "No change needed for the stop"

    processChangeStops ::
      (CacheFlow m r, EncFlow m r, EsqDBFlow m r, MonadFlow m, HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools], HasShortDurationRetryCfg r c) =>
      Domain.Types.Journey.Journey ->
      DJourneyLeg.JourneyLeg ->
      DIBC.IntegratedBPPConfig ->
      DRC.RiderConfig ->
      m (MultiModalTypes.MultiModalLeg, Maybe DStation.Station, Maybe DStation.Station)
    processChangeStops journey reqJourneyLeg integratedBPPConfig riderConfig = do
      case (req.newSourceStation, req.newDestinationStation) of
        (Just sourceStation, Just destStation) -> do
          sourceStationData <-
            OTPRest.getStationByGtfsIdAndStopCode sourceStation.stopCode integratedBPPConfig
              >>= fromMaybeM (StationError.StationNotFound sourceStation.stopCode)
          destStationData <-
            OTPRest.getStationByGtfsIdAndStopCode destStation.stopCode integratedBPPConfig
              >>= fromMaybeM (StationError.StationNotFound destStation.stopCode)

          sourceLat <- sourceStationData.lat & fromMaybeM (StationError.InvalidStationData "Source station latitude not found")
          sourceLon <- sourceStationData.lon & fromMaybeM (StationError.InvalidStationData "Source station longitude not found")
          destLat <- destStationData.lat & fromMaybeM (StationError.InvalidStationData "Destination station latitude not found")
          destLon <- destStationData.lon & fromMaybeM (StationError.InvalidStationData "Destination station longitude not found")
          let sourceLatLong = LatLong sourceLat sourceLon
              destLatLong = LatLong destLat destLon

          multiModalLeg <- getUpdatedMultiModalLeg sourceLatLong destLatLong sourceStation.stopCode destStation.stopCode journey reqJourneyLeg riderConfig

          return (multiModalLeg, Just sourceStationData, Just destStationData)
        (Just sourceStation, Nothing) -> do
          destStopCode <- reqJourneyLeg.toStopDetails >>= (.stopCode) & fromMaybeM (StationError.InvalidStationData "Current destination station not found")
          sourceStationData <-
            OTPRest.getStationByGtfsIdAndStopCode sourceStation.stopCode integratedBPPConfig
              >>= fromMaybeM (StationError.StationNotFound sourceStation.stopCode)
          sourceLat <- sourceStationData.lat & fromMaybeM (StationError.InvalidStationData "Source station latitude not found")
          sourceLon <- sourceStationData.lon & fromMaybeM (StationError.InvalidStationData "Source station longitude not found")
          let sourceLatLong = LatLong sourceLat sourceLon
              destLatLong = LatLong reqJourneyLeg.endLocation.latitude reqJourneyLeg.endLocation.longitude
          multiModalLeg <- getUpdatedMultiModalLeg sourceLatLong destLatLong sourceStation.stopCode destStopCode journey reqJourneyLeg riderConfig

          return (multiModalLeg, Just sourceStationData, Nothing)
        (Nothing, Just destStation) -> do
          sourceStopCode <- reqJourneyLeg.fromStopDetails >>= (.stopCode) & fromMaybeM (StationError.InvalidStationData "Current source station not found")
          destStationData <-
            OTPRest.getStationByGtfsIdAndStopCode destStation.stopCode integratedBPPConfig
              >>= fromMaybeM (StationError.StationNotFound destStation.stopCode)
          let sourceLatLong = LatLong reqJourneyLeg.startLocation.latitude reqJourneyLeg.startLocation.longitude
          destLat <- destStationData.lat & fromMaybeM (StationError.InvalidStationData "Destination station latitude not found")
          destLon <- destStationData.lon & fromMaybeM (StationError.InvalidStationData "Destination station longitude not found")
          let destLatLong = LatLong destLat destLon
          multiModalLeg <- getUpdatedMultiModalLeg sourceLatLong destLatLong sourceStopCode destStation.stopCode journey reqJourneyLeg riderConfig

          return (multiModalLeg, Nothing, Just destStationData)
        (Nothing, Nothing) ->
          throwError $ InvalidStationChange "" "No stations provided for change"

    getUpdatedMultiModalLeg ::
      (CacheFlow m r, EncFlow m r, EsqDBFlow m r, MonadFlow m, HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools], HasShortDurationRetryCfg r c) =>
      LatLong -> -- Source location
      LatLong -> -- Destination location
      Text -> -- Source stop code
      Text -> -- Destination stop code
      Domain.Types.Journey.Journey ->
      DJourneyLeg.JourneyLeg ->
      DRC.RiderConfig ->
      m MultiModalTypes.MultiModalLeg
    getUpdatedMultiModalLeg sourceLatLong destLatLong sourceStopCode destStopCode journey reqJourneyLeg riderConfig = do
      case reqJourneyLeg.mode of
        DTrip.Metro -> validateAndGetTransitLeg MultiModalTypes.MetroRail sourceLatLong destLatLong sourceStopCode destStopCode journey reqJourneyLeg riderConfig
        DTrip.Subway -> validateAndGetTransitLeg MultiModalTypes.Subway sourceLatLong destLatLong sourceStopCode destStopCode journey reqJourneyLeg riderConfig
        _ -> throwError $ InvalidRequest "Mode not implemented for station changes"

    validateAndGetTransitLeg ::
      (CacheFlow m r, EncFlow m r, EsqDBFlow m r, MonadFlow m, HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools], HasShortDurationRetryCfg r c) =>
      GeneralVehicleType -> -- Transit mode (MetroRail or Subway)
      LatLong -> -- Source location
      LatLong -> -- Destination location
      Text -> -- Source stop code
      Text -> -- Destination stop code
      Domain.Types.Journey.Journey ->
      DJourneyLeg.JourneyLeg ->
      DRC.RiderConfig ->
      m MultiModalTypes.MultiModalLeg
    validateAndGetTransitLeg transitMode sourceLatLong destLatLong sourceStopCode destStopCode journey reqJourneyLeg riderConfig = do
      let transitRoutesReq =
            GetTransitRoutesReq
              { origin = WayPointV2 {location = LocationV2 {latLng = LatLngV2 {latitude = sourceLatLong.lat, longitude = sourceLatLong.lon}}},
                destination = WayPointV2 {location = LocationV2 {latLng = LatLngV2 {latitude = destLatLong.lat, longitude = destLatLong.lon}}},
                arrivalTime = Nothing,
                departureTime = Nothing,
                mode = Nothing,
                transitPreferences = Nothing,
                transportModes = Nothing,
                minimumWalkDistance = riderConfig.minimumWalkDistance,
                permissibleModes = fromMaybe [] riderConfig.permissibleModes,
                maxAllowedPublicTransportLegs = riderConfig.maxAllowedPublicTransportLegs,
                sortingType = MultiModal.Fastest,
                walkSpeed = if fromMaybe False journey.isSingleMode then riderConfig.singleModeWalkSpeed else Nothing
              }

      transitServiceReq <- TMultiModal.getTransitServiceReq journey.merchantId reqJourneyLeg.merchantOperatingCityId
      otpResponse <- JMU.measureLatency (MultiModal.getTransitRoutes (Just journeyId.getId) (Just reqJourneyLeg.merchantOperatingCityId.getId) transitServiceReq transitRoutesReq >>= fromMaybeM (OTPServiceUnavailable "No routes found from OTP")) "getTransitRoutes"

      -- Metro/subway station change: no integrated BPP config in scope to resolve a station's
      -- platforms through, so the codes are matched as they arrive, exactly as before.
      validatedRoute <- JMU.getBestOneWayRoute transitMode otpResponse.routes (Just [sourceStopCode]) (Just [destStopCode]) & fromMaybeM (getRouteNotFoundError transitMode sourceStopCode destStopCode)

      transitLeg <- case filter (\leg -> leg.mode == transitMode) validatedRoute.legs of
        [singleTransitLeg] -> return singleTransitLeg
        _ -> throwError $ getLegNotFoundError transitMode "Multiple transit legs found in route"
      return transitLeg

    getRouteNotFoundError :: GeneralVehicleType -> Text -> Text -> MultimodalError
    getRouteNotFoundError MultiModalTypes.MetroRail source dest = NoValidMetroRoute source dest
    getRouteNotFoundError MultiModalTypes.Subway source dest = NoValidSubwayRoute source dest
    getRouteNotFoundError _ source dest = NoValidMetroRoute source dest -- fallback
    getLegNotFoundError :: GeneralVehicleType -> Text -> MultimodalError
    getLegNotFoundError MultiModalTypes.MetroRail reason = MetroLegNotFound reason
    getLegNotFoundError MultiModalTypes.Subway reason = SubwayLegNotFound reason
    getLegNotFoundError _ reason = MetroLegNotFound reason -- fallback
    updateLegsWithGates ::
      (CacheFlow m r, EncFlow m r, EsqDBFlow m r, MonadFlow m, HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools], HasShortDurationRetryCfg r c) =>
      DRC.RiderConfig ->
      Maybe DJourneyLeg.JourneyLeg ->
      Maybe DJourneyLeg.JourneyLeg ->
      DJourneyLeg.JourneyLeg ->
      MultiModalTypes.MultiModalLeg ->
      Id Domain.Types.Merchant.Merchant ->
      Id DMOC.MerchantOperatingCity ->
      Maybe DStation.Station ->
      Maybe DStation.Station ->
      m (Maybe JMTypes.Gates)
    updateLegsWithGates riderConfig mbPrevLeg mbNextLeg oldJourneyLeg multiModalLeg merchantId merchantOpCityId mbSourceStation mbDestStation = do
      mbEntranceGates <- case (mbPrevLeg, mbSourceStation) of
        (Just prevLeg, Just sourceStation) -> do
          let prevLegStartPoint = LatLong prevLeg.startLocation.latitude prevLeg.startLocation.longitude
          (mbOsmEntrance, mbStraightLineEntrance) <- JMTypes.getNearestGateFromLeg prevLegStartPoint merchantId merchantOpCityId (fromMaybe [] sourceStation.gates)
          let bestEntrance = mbOsmEntrance <|> mbStraightLineEntrance
          -- Use new station coordinates when no gates found
          sourceLat <- sourceStation.lat & fromMaybeM (StationError.InvalidStationData "Source station latitude not found")
          sourceLon <- sourceStation.lon & fromMaybeM (StationError.InvalidStationData "Source station longitude not found")
          let newStationLocation = LatLngV2 sourceLat sourceLon
          let prevLegEndLocation = maybe newStationLocation (\e -> LatLngV2 (fromMaybe sourceLat e.lat) (fromMaybe sourceLon e.lon)) bestEntrance
          -- Log when falling back to station coordinates
          when (isNothing bestEntrance) $ do
            logError $ "No gates found for source station " <> sourceStation.code <> ", using station coordinates: " <> show (sourceLat, sourceLon)
          (mbNewDistance, mbNewDuration) <- JMU.getDistanceAndDuration merchantId merchantOpCityId prevLegStartPoint (LatLong prevLegEndLocation.latitude prevLegEndLocation.longitude)
          let (mode, newDistance, newDuration) = updateLegDistanceAndMode prevLeg mbNewDistance mbNewDuration
              updatedPrevLeg =
                prevLeg
                  { DJourneyLeg.endLocation = prevLegEndLocation,
                    DJourneyLeg.toStopDetails = multiModalLeg.fromStopDetails,
                    DJourneyLeg.osmEntrance = mbOsmEntrance,
                    DJourneyLeg.straightLineEntrance = mbStraightLineEntrance,
                    DJourneyLeg.legSearchId = Nothing,
                    DJourneyLeg.distance = newDistance,
                    DJourneyLeg.duration = newDuration,
                    DJourneyLeg.mode = mode
                  }
          QJourneyLeg.updateByPrimaryKey updatedPrevLeg
          return $ Just (mbOsmEntrance, mbStraightLineEntrance)
        _ -> return Nothing

      mbExitGates <- case (mbNextLeg, mbDestStation) of
        (Just nextLeg, Just destStation) -> do
          let nextLegEndPoint = LatLong nextLeg.endLocation.latitude nextLeg.endLocation.longitude
          (mbOsmExit, mbStraightLineExit) <- JMTypes.getNearestGateFromLeg nextLegEndPoint merchantId merchantOpCityId (fromMaybe [] destStation.gates)
          let bestExit = mbOsmExit <|> mbStraightLineExit
          -- Use new station coordinates when no gates found
          destLat <- destStation.lat & fromMaybeM (StationError.InvalidStationData "Destination station latitude not found")
          destLon <- destStation.lon & fromMaybeM (StationError.InvalidStationData "Destination station longitude not found")
          let newStationLocation = LatLngV2 destLat destLon
          let nextLegStartLocation = maybe newStationLocation (\e -> LatLngV2 (fromMaybe destLat e.lat) (fromMaybe destLon e.lon)) bestExit
          -- Log when falling back to station coordinates
          when (isNothing bestExit) $ do
            logError $ "No gates found for destination station " <> destStation.code <> ", using station coordinates: " <> show (destLat, destLon)
          (mbNewDistance, mbNewDuration) <- JMU.getDistanceAndDuration merchantId merchantOpCityId (LatLong nextLegStartLocation.latitude nextLegStartLocation.longitude) nextLegEndPoint
          let (mode, newDistance, newDuration) = updateLegDistanceAndMode nextLeg mbNewDistance mbNewDuration
          let updatedNextLeg =
                nextLeg
                  { DJourneyLeg.startLocation = nextLegStartLocation,
                    DJourneyLeg.fromStopDetails = multiModalLeg.toStopDetails,
                    DJourneyLeg.osmExit = mbOsmExit,
                    DJourneyLeg.straightLineExit = mbStraightLineExit,
                    DJourneyLeg.legSearchId = Nothing,
                    DJourneyLeg.distance = newDistance,
                    DJourneyLeg.duration = newDuration,
                    DJourneyLeg.mode = mode
                  }
          QJourneyLeg.updateByPrimaryKey updatedNextLeg
          return $ Just (mbOsmExit, mbStraightLineExit)
        _ -> return Nothing

      case (mbEntranceGates, mbExitGates) of
        (Nothing, Nothing) -> return Nothing
        _ ->
          let straightLineEntrance = (mbEntranceGates >>= snd) <|> (oldJourneyLeg.straightLineEntrance)
              straightLineExit = (mbExitGates >>= snd) <|> (oldJourneyLeg.straightLineExit)
              osmEntrance = (mbEntranceGates >>= fst) <|> (oldJourneyLeg.osmEntrance)
              osmExit = (mbExitGates >>= fst) <|> (oldJourneyLeg.osmExit)
           in return $ Just JMTypes.Gates {..}
      where
        updateLegDistanceAndMode ::
          DJourneyLeg.JourneyLeg ->
          Maybe Meters ->
          Maybe Seconds ->
          (DTrip.MultimodalTravelMode, Maybe Distance, Maybe Seconds)
        updateLegDistanceAndMode leg mbNewDistance mbNewDuration =
          case mbNewDistance of
            Just newD
              | newD < riderConfig.maximumWalkDistance ->
                ( DTrip.Walk,
                  Just (convertMetersToDistance Meter newD),
                  Just (calculateWalkDuration (convertMetersToDistance Meter newD))
                )
              | leg.mode == DTrip.Walk && newD >= riderConfig.maximumWalkDistance ->
                ( DTrip.Taxi,
                  Just (convertMetersToDistance Meter newD),
                  mbNewDuration
                )
              | otherwise ->
                ( leg.mode,
                  Just (convertMetersToDistance Meter newD),
                  mbNewDuration
                )
            _ -> (leg.mode, leg.distance, leg.duration)

data RouteServiceabilityContext = RouteServiceabilityContext
  { integratedBPPConfig :: DIBC.IntegratedBPPConfig,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    merchantId :: Id Domain.Types.Merchant.Merchant,
    maxLiveVehiclesPerRoute :: Int,
    maxAlternateRouteVehicles :: Int,
    dropSchedulesPastSourceStop :: Bool,
    allowUpcomingTrips :: Bool,
    selectedDates :: Maybe [Day],
    includeZeroAvailableSeats :: Bool
  }

data ResolvedLeg = ResolvedLeg
  { rlOrder :: Int,
    rlRouteCodes :: [Text],
    rlFromStopCode :: Text,
    rlToStopCode :: Text,
    rlStopsByRoute :: [(Text, (Text, Text))]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

postMultimodalRouteServiceability ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
    API.Types.UI.MultimodalConfirm.RouteServiceabilityReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.RouteServiceabilityResp
  )
postMultimodalRouteServiceability (mbPersonId, merchantId) mbAllPassingRoutes req =
  BAPMetrics.withTimeFRFSMerchant "routeServiceability" "total" merchantId.getId $ do
    person <- authenticate mbPersonId
    -- Piggyback rider-location recording onto this already-frequent poll (the shuttle screen's ETA
    -- poll, ~5s) rather than running a second independent polling loop just to keep the
    -- proximity-check history fresh -- only fires when a caller actually sends both.
    whenJust ((,) <$> req.journeyId <*> req.latLong) $ \(journeyIdText, latLong) -> do
      now <- getCurrentTime
      fork "RouteServiceability: record rider location" $
        addPoint (Id journeyIdText) (ApiTypes.RiderLocationReq {latLong, currTime = fromMaybe now req.timestamp}) req.vehicleNumber
    integratedBPPConfig <- fromMaybeM (InvalidRequest "Integrated BPP config not found") =<< listToMaybe <$> SIBC.findAllIntegratedBPPConfig person.merchantOperatingCityId Enums.BUS DIBC.MULTIMODAL
    riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound person.merchantOperatingCityId.getId)
    let routeServiceabilityContext =
          RouteServiceabilityContext
            { integratedBPPConfig,
              merchantOperatingCityId = person.merchantOperatingCityId,
              merchantId = person.merchantId,
              maxLiveVehiclesPerRoute = riderConfig.maxLiveVehiclesPerRoute,
              maxAlternateRouteVehicles = riderConfig.maxAlternateRouteVehicles,
              dropSchedulesPastSourceStop = fromMaybe False riderConfig.dropSchedulesPastSourceStop,
              allowUpcomingTrips = fromMaybe False req.allowUpcomingTrips,
              selectedDates = case req.selectedDates of
                Just (_ : _) -> req.selectedDates
                _ -> Nothing,
              includeZeroAvailableSeats = fromMaybe False req.includeZeroAvailableSeats
            }
    let userRequestedCodes = maybe [] (concatMap (.routeCodes)) req.routeCodes
    case req.vehicleNumber of
      Just vno -> do
        routeId <- extractRouteCode req.routeCodes
        BAPMetrics.withTimeFRFSMerchant "routeServiceability" "handleSingleVehicleRoute" merchantId.getId $ handleSingleVehicleRoute routeServiceabilityContext vno routeId
      Nothing -> do
        (srcCode, mbDestCode) <- BAPMetrics.withTimeFRFSMerchant "routeServiceability" "resolveSrcAndDestCode" merchantId.getId $ resolveSrcAndDestCode req.sourceStopCode req.destinationStopCode req.routeCodes routeServiceabilityContext
        case mbDestCode of
          Nothing -> BAPMetrics.withTimeFRFSMerchant "routeServiceability" "handleAllPassingRoutes" merchantId.getId $ handleAllPassingRoutes routeServiceabilityContext userRequestedCodes srcCode
          Just destCode -> do
            mbClusterRoutes <-
              if fromMaybe False req.allowClusteredStops
                then BAPMetrics.withTimeFRFSMerchant "routeServiceability" "getClusterRoutesFromTo" merchantId.getId $ JLU.getClusterRoutesFromTo srcCode destCode integratedBPPConfig
                else pure Nothing
            case mbClusterRoutes of
              Just clusterRoutes@(_ : _) ->
                BAPMetrics.withTimeFRFSMerchant "routeServiceability" "handleClusterRoute" merchantId.getId $ handleClusterRoute routeServiceabilityContext userRequestedCodes srcCode destCode clusterRoutes
              _ -> do
                directRouteCodes <- BAPMetrics.withTimeFRFSMerchant "routeServiceability" "getRouteCodesFromTo" merchantId.getId $ JLU.getRouteCodesFromTo srcCode destCode integratedBPPConfig
                if not (null directRouteCodes)
                  then BAPMetrics.withTimeFRFSMerchant "routeServiceability" "handleDirectRoute" merchantId.getId $ handleDirectRoute routeServiceabilityContext userRequestedCodes srcCode destCode directRouteCodes
                  else BAPMetrics.withTimeFRFSMerchant "routeServiceability" "handleOtpRoute" merchantId.getId $ handleOtpRoute routeServiceabilityContext userRequestedCodes srcCode destCode
  where
    authenticate :: Maybe (Id Domain.Types.Person.Person) -> Environment.Flow Domain.Types.Person.Person
    authenticate mbPersonId' = do
      personId <- mbPersonId' & fromMaybeM (InvalidRequest "Person not found")
      QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)

    resolveSrcAndDestCode ::
      Maybe Text ->
      Maybe Text ->
      Maybe [ApiTypes.RouteCodesWithLeg] ->
      RouteServiceabilityContext ->
      Environment.Flow (Text, Maybe Text)
    resolveSrcAndDestCode mSrc mDest routeCodes ctx
      | isJust mSrc && isJust mDest =
        pure (fromJust mSrc, mDest)
      | isJust mSrc && isNothing mDest && null (maybe [] (concatMap (.routeCodes)) routeCodes) && fromMaybe False mbAllPassingRoutes =
        pure (fromJust mSrc, Nothing)
      | otherwise = do
        (firstStop, lastStop) <- BAPMetrics.withTimeFRFSMerchant "routeServiceability" "fetchRouteBoundaryStops" merchantId.getId $ fetchRouteBoundaryStops routeCodes ctx
        pure (fromMaybe firstStop mSrc, Just (fromMaybe lastStop mDest))

    fetchRouteBoundaryStops ::
      Maybe [ApiTypes.RouteCodesWithLeg] ->
      RouteServiceabilityContext ->
      Environment.Flow (Text, Text)
    fetchRouteBoundaryStops routeCodes ctx = do
      routeCode <- extractRouteCode routeCodes
      stops <-
        OTPRest.getRouteStopMappingByRouteCode
          routeCode
          ctx.integratedBPPConfig
      when (null stops) $
        throwError $
          InvalidRequest ("No stops found for route: " <> routeCode)
      let sorted = sortOn (.sequenceNum) stops
      pure ((.stopCode) (head sorted), (.stopCode) (last sorted))

    extractRouteCode ::
      Maybe [ApiTypes.RouteCodesWithLeg] ->
      Environment.Flow Text
    extractRouteCode =
      maybe
        (throwError $ InvalidRequest "routeCodes required when src/dest missing")
        ( maybe
            (throwError $ InvalidRequest "No routeCodes found in legs")
            pure
            . (listToMaybe >=> listToMaybe . (.routeCodes))
        )

    handleSingleVehicleRoute ::
      RouteServiceabilityContext ->
      Text ->
      Text ->
      Environment.Flow API.Types.UI.MultimodalConfirm.RouteServiceabilityResp
    handleSingleVehicleRoute ctx vno routeId = do
      route <-
        OTPRest.getRouteByRouteId ctx.integratedBPPConfig routeId
          >>= fromMaybeM (InvalidRequest $ "Route not found with id: " <> routeId)
      routeWithBuses <- CQMMB.getRoutesBuses routeId ctx.integratedBPPConfig
      let maybeBus = find (\b -> b.vehicleNumber == vno) routeWithBuses.buses
      mbUpcomingBus <-
        if ctx.allowUpcomingTrips && isNothing maybeBus
          then find (\b -> b.vehicleNumber == vno) <$> JMRouteServiceability.getFreshUpcomingBuses routeId ctx.integratedBPPConfig (map (.vehicleNumber) routeWithBuses.buses)
          else pure Nothing
      let mbResolvedBus = maybeBus <|> mbUpcomingBus
      -- Always fetch schedules from bus-route-schedule API (for tripId)
      busScheduleDetails <- OTPRest.getRouteBusSchedule routeId (Just vno) ctx.integratedBPPConfig
      -- Get vehicle metadata for service tier (shared)
      mbVehicleMetadata <- JMU.getVehicleMetadataFromInMem [ctx.integratedBPPConfig] vno
      let mbServiceTier = mbVehicleMetadata <&> (\(_, metadata) -> metadata.serviceType)
          mbServiceSubTypes = mbVehicleMetadata >>= (\(_, metadata) -> metadata.serviceSubTypes)
          mbVehicleTagNumber = mbVehicleMetadata >>= (\(_, metadata) -> metadata.busTagNumber)
          mbVehicleVariant = mbVehicleMetadata >>= (\(_, metadata) -> metadata.vehicleVariant)
      -- Get service tier name from FRFS config (shared)
      frfsServiceTierName <- case mbServiceTier of
        Just serviceTier -> do
          mbTier <-
            CQFRFSVehicleServiceTier.findByServiceTierAndMerchantOperatingCityIdAndIntegratedBPPConfigId
              serviceTier
              ctx.merchantOperatingCityId
              ctx.integratedBPPConfig.id
          return $ (.shortName) <$> mbTier
        Nothing -> return Nothing
      -- Find the current trip ID from the active trip
      let mbCurrentTripId = do
            activeDetail <- find (\d -> d.is_active_trip == Just True) busScheduleDetails
            waybill <- activeDetail.waybill_no
            tNum <- activeDetail.trip_number
            return $ JMU.makeTripIdFromWaybillNoAndTripNo waybill tNum
      -- Build schedules for all trips (always included)
      mbSeatLayoutMapping <-
        CQVehicleSeatLayoutMapping.findByVehicleNoAndGtfsIdCached vno ctx.integratedBPPConfig.feedKey
      let seatSelType = mbSeatLayoutMapping >>= (.seatSelectionType)
      let buildScheduleInfo detail =
            let thisTripId = do
                  waybill <- detail.waybill_no
                  tNum <- detail.trip_number
                  return $ JMU.makeTripIdFromWaybillNoAndTripNo waybill tNum
             in API.Types.UI.MultimodalConfirm.ScheduledVehicleInfo
                  { eta = Just detail.eta,
                    position = Nothing,
                    locationUTCTimestamp = Nothing,
                    serviceTierType = detail.service_tier,
                    serviceTierName = frfsServiceTierName,
                    vehicleNumber = vno,
                    tripId = thisTripId,
                    isActiveTrip = detail.is_active_trip,
                    serviceSubTypes = mbServiceSubTypes,
                    vehicleTagNumber = mbVehicleTagNumber,
                    vehicleVariant = mbVehicleVariant,
                    availableSeats = Nothing,
                    seatSelectionType = seatSelType,
                    vehicleTags = JMRouteServiceability.riderVehicleTagsOf (snd <$> mbVehicleMetadata)
                  }
      let allSchedules = map buildScheduleInfo busScheduleDetails
      -- Build live vehicle info if live data exists
      mbLiveVehicle <- case mbResolvedBus of
        Nothing -> do
          -- No live data on the route hash; fall back to last-known location from the bus_metadata_v2 hash
          mbBusLiveInfo <- JLCF.getBusLiveInfo vno ctx.integratedBPPConfig
          case (mbBusLiveInfo, mbServiceTier) of
            (Just busLiveInfo, Just serviceTier) -> do
              mbServiceTypeResp <- OTPRest.getVehicleServiceType ctx.integratedBPPConfig vno Nothing
              let fallbackTripId = do
                    serviceTypeResp <- mbServiceTypeResp
                    waybill <- serviceTypeResp.waybill_id
                    tNum <- serviceTypeResp.trip_number
                    return $ JMU.makeTripIdFromWaybillNoAndTripNo waybill tNum
              return $
                Just $
                  API.Types.UI.MultimodalConfirm.LiveVehicleInfo
                    { bearing = round <$> busLiveInfo.bearing,
                      eta = Just [],
                      number = vno,
                      position = LatLong busLiveInfo.latitude busLiveInfo.longitude,
                      locationUTCTimestamp = posixSecondsToUTCTime $ fromIntegral busLiveInfo.timestamp,
                      serviceTierType = serviceTier,
                      serviceTierName = frfsServiceTierName,
                      currentTripId = fallbackTripId,
                      serviceSubTypes = mbServiceSubTypes,
                      vehicleTagNumber = mbVehicleTagNumber,
                      vehicleVariant = mbVehicleVariant,
                      seatSelectionType = seatSelType,
                      isUpcomingTrip = Nothing,
                      previousRouteId = Nothing,
                      availableSeats = Nothing,
                      occupiedSeats = Nothing
                    }
            _ -> return Nothing
        Just singleBus -> do
          case mbServiceTier of
            Nothing -> do
              logError $ "handleSingleVehicleRoute: vehicle service type not found for vehicle=" <> vno
              return Nothing
            Just serviceTier -> do
              enrichedEta <-
                mapConcurrently
                  (JMRouteServiceability.enrichBusStopETA ctx.integratedBPPConfig)
                  (fromMaybe [] singleBus.busData.eta_data)
              return $
                Just $
                  API.Types.UI.MultimodalConfirm.LiveVehicleInfo
                    { bearing = round <$> singleBus.busData.bearing,
                      eta = Just enrichedEta,
                      number = vno,
                      position = LatLong singleBus.busData.latitude singleBus.busData.longitude,
                      locationUTCTimestamp = posixSecondsToUTCTime $ fromIntegral singleBus.busData.timestamp,
                      serviceTierType = serviceTier,
                      serviceTierName = frfsServiceTierName,
                      currentTripId = mbCurrentTripId,
                      serviceSubTypes = mbServiceSubTypes,
                      vehicleTagNumber = mbVehicleTagNumber,
                      vehicleVariant = mbVehicleVariant,
                      seatSelectionType = seatSelType,
                      isUpcomingTrip = singleBus.busData.is_upcoming_trip,
                      previousRouteId = singleBus.busData.previous_route_id,
                      availableSeats = Nothing,
                      occupiedSeats = Nothing
                    }
      -- Return response with schedules (always) and live vehicle (if available)
      pure $
        ApiTypes.RouteServiceabilityResp
          Nothing
          Nothing
          Nothing
          [ ApiTypes.LegRouteWithLiveVehicle
              { legOrder = 0,
                routeWithLiveVehicles =
                  [ API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle
                      { routeCode = routeId,
                        routeShortName = route.shortName,
                        routeTag = route.routeTag,
                        liveVehicles = maybeToList mbLiveVehicle,
                        schedules = allSchedules,
                        overrideSourceStopCode = Nothing,
                        overrideDestinationStopCode = Nothing
                      }
                  ]
              }
          ]
          Nothing

    extractSourceDestLatLng :: Text -> Text -> RouteServiceabilityContext -> Environment.Flow (LatLngV2, LatLngV2)
    extractSourceDestLatLng srcCode destCode routeServiceabilityContext = do
      sourceStationData <-
        OTPRest.getStationByGtfsIdAndStopCode srcCode routeServiceabilityContext.integratedBPPConfig
          >>= fromMaybeM (StationError.StationNotFound srcCode)
      destStationData <-
        OTPRest.getStationByGtfsIdAndStopCode destCode routeServiceabilityContext.integratedBPPConfig
          >>= fromMaybeM (StationError.StationNotFound destCode)
      sourceLat <- sourceStationData.lat & fromMaybeM (StationError.InvalidStationData "Source station latitude not found")
      sourceLon <- sourceStationData.lon & fromMaybeM (StationError.InvalidStationData "Source station longitude not found")
      destLat <- destStationData.lat & fromMaybeM (StationError.InvalidStationData "Destination station latitude not found")
      destLon <- destStationData.lon & fromMaybeM (StationError.InvalidStationData "Destination station longitude not found")
      pure (LatLngV2 sourceLat sourceLon, LatLngV2 destLat destLon)

    getValidSingleModeRoute :: RouteServiceabilityContext -> Text -> Text -> Environment.Flow MultiModalTypes.MultiModalRoute
    getValidSingleModeRoute routeServiceabilityContext srcCode' destCode' = do
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = routeServiceabilityContext.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound routeServiceabilityContext.merchantOperatingCityId.getId)
      (sourceLatLong', destLatLong') <- extractSourceDestLatLng srcCode' destCode' routeServiceabilityContext
      let transitRoutesReq =
            MultiModalTypes.GetTransitRoutesReq
              { origin = WayPointV2 {location = LocationV2 {latLng = sourceLatLong'}},
                destination = WayPointV2 {location = LocationV2 {latLng = destLatLong'}},
                arrivalTime = Nothing,
                departureTime = Nothing,
                mode = Nothing,
                transitPreferences = Nothing,
                transportModes = Nothing,
                minimumWalkDistance = riderConfig.minimumWalkDistance,
                permissibleModes = fromMaybe [] riderConfig.permissibleModes,
                maxAllowedPublicTransportLegs = fromMaybe riderConfig.maxAllowedPublicTransportLegs riderConfig.routeServiceabilityMaxPublicTransportLegs,
                sortingType = MultiModal.Fastest,
                walkSpeed = Nothing
              }
      transitServiceReq <- TMultiModal.getTransitServiceReq routeServiceabilityContext.merchantId routeServiceabilityContext.merchantOperatingCityId
      otpResponse <- JMU.measureLatency (MultiModal.getTransitRoutes Nothing (Just routeServiceabilityContext.merchantOperatingCityId.getId) transitServiceReq transitRoutesReq >>= fromMaybeM (OTPServiceUnavailable "No routes found from OTP")) ("MultiModal.getTransitRoutes req=" <> show transitRoutesReq)
      -- OTP names the platform a bus calls at, so a requested station is matched via its platforms.
      srcCodes <- OTPRest.getEquivalentStopCodes srcCode' routeServiceabilityContext.integratedBPPConfig
      destCodes <- OTPRest.getEquivalentStopCodes destCode' routeServiceabilityContext.integratedBPPConfig
      oneWayRouteWithWalkLegs <- JMU.getBestOneWayRoute MultiModalTypes.Bus otpResponse.routes (Just srcCodes) (Just destCodes) & fromMaybeM (getRouteNotFoundError MultiModalTypes.Bus srcCode' destCode')
      pure $ onlyBusLegs oneWayRouteWithWalkLegs

    onlyBusLegs :: MultiModalTypes.MultiModalRoute -> MultiModalTypes.MultiModalRoute
    onlyBusLegs route =
      route {legs = filter (\l -> l.mode == MultiModal.Bus) route.legs}

    getStopGtfsCode :: Maybe MultiModalStopDetails -> Maybe Text
    getStopGtfsCode =
      fmap Domain.Types.FRFSRouteDetails.gtfsIdtoDomainCode . (>>= (.gtfsId))

    getLegRouteCodes :: MultiModalTypes.MultiModalLeg -> DIBC.IntegratedBPPConfig -> Environment.Flow [Text]
    getLegRouteCodes leg integratedBPPConfig = do
      let routeDetails = leg.routeDetails

      when (length routeDetails > 1) $
        logWarning $
          "Bus leg has more than one routeDetail. count="
            <> show (length routeDetails)
            <> ", routeIds="
            <> show (map (.gtfsId) routeDetails)
            <> ", leg="
            <> show leg

      -- Only first routeDetail to be considered since this is bus
      let routeCodeFromLeg =
            maybeToList $
              listToMaybe routeDetails
                >>= \rd ->
                  Domain.Types.FRFSRouteDetails.gtfsIdtoDomainCode <$> rd.gtfsId

      let mSrcCode = getStopGtfsCode leg.fromStopDetails
          mDestCode = getStopGtfsCode leg.toStopDetails

      stopToStopRouteCodes <-
        case (mSrcCode, mDestCode) of
          (Just src, Just dest) ->
            JLU.getRouteCodesFromTo src dest integratedBPPConfig
          _ ->
            pure []

      pure $ nub (routeCodeFromLeg <> stopToStopRouteCodes)

    getRouteNotFoundError :: GeneralVehicleType -> Text -> Text -> MultimodalError
    getRouteNotFoundError MultiModalTypes.MetroRail source dest = NoValidMetroRoute source dest
    getRouteNotFoundError MultiModalTypes.Subway source dest = NoValidSubwayRoute source dest
    getRouteNotFoundError MultiModalTypes.Bus source dest = NoValidBusRoute source dest
    getRouteNotFoundError _ source dest = NoValidMetroRoute source dest -- fallback
    getRouteServiceability ::
      Maybe ApiTypes.EffectiveStops ->
      Maybe [Text] ->
      [Text] ->
      RouteServiceabilityContext ->
      [ResolvedLeg] ->
      Environment.Flow API.Types.UI.MultimodalConfirm.RouteServiceabilityResp
    getRouteServiceability mEffStops mAlternateRouteCodes userRequestedCodes ctx legs = do
      legRoutesWithDates <- JMU.measureLatency (enrichResolvedLegs ctx userRequestedCodes legs) ("enrichResolvedLegs legsCount=" <> show (length legs))
      let availableDates = ctx.selectedDates $> sortNub (concatMap snd legRoutesWithDates)
      pure $ ApiTypes.RouteServiceabilityResp mAlternateRouteCodes availableDates mEffStops (map fst legRoutesWithDates) Nothing

    handleDirectRoute ::
      RouteServiceabilityContext ->
      [Text] ->
      Text ->
      Text ->
      [Text] ->
      Environment.Flow API.Types.UI.MultimodalConfirm.RouteServiceabilityResp
    handleDirectRoute ctx userRequestedCodes srcCode destCode directRouteCodes = do
      let resolvedLegs =
            resolveLegsForDirectRoute srcCode destCode directRouteCodes
      JMU.measureLatency (getRouteServiceability Nothing (Just directRouteCodes) userRequestedCodes ctx resolvedLegs) ("getRouteServiceability legsCount=" <> show (length resolvedLegs))

    handleAllPassingRoutes ::
      RouteServiceabilityContext ->
      [Text] ->
      Text ->
      Environment.Flow API.Types.UI.MultimodalConfirm.RouteServiceabilityResp
    handleAllPassingRoutes ctx userRequestedCodes srcCode = do
      mappings <-
        JMU.measureLatency
          (OTPRest.getRouteStopMappingByStopCode srcCode ctx.integratedBPPConfig)
          ("handleAllPassingRoutes: getRouteStopMappingByStopCode stop=" <> srcCode)
      let routeCodes = nub (map (.routeCode) mappings)
          resolvedLegs =
            [ ResolvedLeg
                { rlOrder = 0,
                  rlRouteCodes = routeCodes,
                  rlFromStopCode = srcCode,
                  rlToStopCode = "",
                  rlStopsByRoute = []
                }
            ]
      JMU.measureLatency (getRouteServiceability Nothing (Just routeCodes) userRequestedCodes ctx resolvedLegs) ("getRouteServiceability legsCount=" <> show (length resolvedLegs))

    handleClusterRoute ::
      RouteServiceabilityContext ->
      [Text] ->
      Text ->
      Text ->
      [NandiTypes.ClusterRouteConnectionNandi] ->
      Environment.Flow API.Types.UI.MultimodalConfirm.RouteServiceabilityResp
    handleClusterRoute ctx userRequestedCodes srcCode destCode connections = do
      let sortedConnections = sortOn (.routeCode) connections
          routeCodes = nub $ map (.routeCode) sortedConnections
          stopsByRoute = map (\c -> (c.routeCode, (c.sourceStopCode, c.destinationStopCode))) sortedConnections
          movedRoutes = filter (\c -> c.sourceStopCode /= srcCode || c.destinationStopCode /= destCode) sortedConnections

      unless (null movedRoutes) $
        logInfo $
          "handleClusterRoute: cluster resolved routes to nearby stops, requested src="
            <> srcCode
            <> " dest="
            <> destCode
            <> " moved="
            <> show (map (\c -> (c.routeCode, c.sourceStopCode, c.destinationStopCode)) movedRoutes)

      let resolvedLegs =
            [ ResolvedLeg
                { rlOrder = 0,
                  rlRouteCodes = routeCodes,
                  rlFromStopCode = srcCode,
                  rlToStopCode = destCode,
                  rlStopsByRoute = stopsByRoute
                }
            ]
      -- effectiveStops stays Nothing: each route carries its own
      -- overrideSourceStopCode/overrideDestinationStopCode, so there is no single
      -- pair to move the whole screen to.
      JMU.measureLatency (getRouteServiceability Nothing (Just routeCodes) userRequestedCodes ctx resolvedLegs) ("getRouteServiceability legsCount=" <> show (length resolvedLegs))

    handleOtpRoute ::
      RouteServiceabilityContext ->
      [Text] ->
      Text ->
      Text ->
      Environment.Flow API.Types.UI.MultimodalConfirm.RouteServiceabilityResp
    handleOtpRoute ctx userRequestedCodes srcCode destCode = do
      (effectiveStops, resolvedLegs) <-
        JMU.measureLatency (resolveLegsViaOtpCached ctx srcCode destCode) ("resolveLegsViaOtpCached src=" <> srcCode <> " dest=" <> destCode)
      clusteredLegs <-
        if fromMaybe False req.allowClusteredStops
          then
            JMU.measureLatency
              (mapConcurrently (applyClusterRoutesToLeg ctx) resolvedLegs)
              ("applyClusterRoutesToLeg legsCount=" <> show (length resolvedLegs))
          else pure resolvedLegs
      JMU.measureLatency (getRouteServiceability effectiveStops Nothing userRequestedCodes ctx clusteredLegs) ("getRouteServiceability legsCount=" <> show (length clusteredLegs))

    applyClusterRoutesToLeg ::
      RouteServiceabilityContext ->
      ResolvedLeg ->
      Environment.Flow ResolvedLeg
    applyClusterRoutesToLeg ctx leg
      | T.null leg.rlFromStopCode || T.null leg.rlToStopCode = pure leg
      | otherwise = do
        mbConnections <-
          JMU.measureLatency
            (JLU.getClusterRoutesFromTo leg.rlFromStopCode leg.rlToStopCode ctx.integratedBPPConfig)
            ("applyClusterRoutesToLeg: getClusterRoutesFromTo legOrder=" <> show leg.rlOrder <> " src=" <> leg.rlFromStopCode <> " dest=" <> leg.rlToStopCode)
        case mbConnections of
          Just connections@(_ : _) -> do
            let sortedConnections = sortOn (.routeCode) connections
                clusterRouteCodes = nub $ map (.routeCode) sortedConnections
                stopsByRoute = map (\c -> (c.routeCode, (c.sourceStopCode, c.destinationStopCode))) sortedConnections
            logInfo $
              "applyClusterRoutesToLeg: legOrder="
                <> show leg.rlOrder
                <> " src="
                <> leg.rlFromStopCode
                <> " dest="
                <> leg.rlToStopCode
                <> " otpRoutes="
                <> show leg.rlRouteCodes
                <> " clusterRoutes="
                <> show clusterRouteCodes
            pure leg {rlRouteCodes = nub (leg.rlRouteCodes <> clusterRouteCodes), rlStopsByRoute = stopsByRoute}
          _ -> pure leg

    makeOtpResolvedRouteKey ::
      RouteServiceabilityContext ->
      Text -> -- src stop
      Text -> -- dest stop
      Text
    makeOtpResolvedRouteKey ctx srcCode destCode =
      "otp-resolved-route-"
        <> show ctx.merchantOperatingCityId.getId
        <> "-"
        <> normalize srcCode
        <> "-"
        <> normalize destCode
        <> "-"
        <> show ctx.integratedBPPConfig.id.getId
      where
        normalize = T.toUpper . T.strip

    resolveLegsViaOtpCached ::
      RouteServiceabilityContext ->
      Text ->
      Text ->
      Environment.Flow (Maybe ApiTypes.EffectiveStops, [ResolvedLeg])
    resolveLegsViaOtpCached ctx srcCode destCode = do
      let key = makeOtpResolvedRouteKey ctx srcCode destCode
      cached <- Hedis.safeGet key
      case cached of
        Just result ->
          pure result
        Nothing -> do
          result@(_, legs) <- JMU.measureLatency (resolveLegsViaOtp srcCode destCode ctx) ("resolveLegsViaOtp src=" <> srcCode <> " dest=" <> destCode)
          -- IMPORTANT: only cache non-empty successful results
          unless (null legs) $
            Hedis.setExp key result 86400
          pure result

    enrichResolvedLegs ::
      RouteServiceabilityContext ->
      [Text] ->
      [ResolvedLeg] ->
      Environment.Flow [(ApiTypes.LegRouteWithLiveVehicle, [Day])]
    enrichResolvedLegs ctx userRequestedCodes =
      mapConcurrently enrichLeg
      where
        enrichLeg ResolvedLeg {..} = do
          -- Resolve source stop LatLong for distance-based sorting
          mbSourceStation <-
            JMU.measureLatency
              (OTPRest.getStationByGtfsIdAndStopCode rlFromStopCode ctx.integratedBPPConfig)
              ("enrichResolvedLegs: getStationByGtfsIdAndStopCode stop=" <> rlFromStopCode)
          let mbSourceLatLong = do
                station <- mbSourceStation
                lat' <- station.lat
                lon' <- station.lon
                pure $ LatLong lat' lon'

          busesForRoutes <-
            JMU.measureLatency
              (CQMMB.getBusesForRoutes rlRouteCodes ctx.integratedBPPConfig)
              ("enrichResolvedLegs: getBusesForRoutes routes=" <> show rlRouteCodes)

          schedulesForRoutes <-
            mapConcurrently
              ( \routeCode ->
                  JMU.measureLatency
                    (OTPRest.getRouteBusSchedule routeCode Nothing ctx.integratedBPPConfig)
                    ("enrichResolvedLegs: getRouteBusSchedule route=" <> routeCode)
              )
              rlRouteCodes

          frfsTierMap <-
            JMU.measureLatency
              (map (\t -> (t._type, t)) <$> CQFRFSVehicleServiceTier.findAllByMerchantOperatingCityIdAndIntegratedBPPConfigId ctx.merchantOperatingCityId ctx.integratedBPPConfig.id)
              ("enrichResolvedLegs: frfsTierMap lookup")
          let boardingStops = nub $ filter (not . T.null) (rlFromStopCode : map (fst . snd) rlStopsByRoute)
          equivalentsByStop <- mapConcurrently (\stop -> (stop,) <$> OTPRest.getEquivalentStopCodes stop ctx.integratedBPPConfig) boardingStops
          let boardingStopFor rc =
                let stop = maybe rlFromStopCode fst (lookup rc rlStopsByRoute)
                 in fromMaybe [stop] (lookup stop equivalentsByStop)
          todayIST <- utctDay . CQMMB.utcToIST <$> getCurrentTime
          (routesWithLiveVehicles, routeDates) <-
            bimap catMaybes concat . unzip
              <$> mapConcurrently
                ( \(r, s) -> do
                    let (routeFromStopCode, routeToStopCode) = fromMaybe (rlFromStopCode, rlToStopCode) (lookup r.routeId rlStopsByRoute)
                        mbOverrideSource = if T.null routeFromStopCode then Nothing else Just routeFromStopCode
                        mbOverrideDest = if T.null routeToStopCode then Nothing else Just routeToStopCode
                    routeSourceLatLong <-
                      if routeFromStopCode == rlFromStopCode
                        then pure mbSourceLatLong
                        else do
                          mbStation <- OTPRest.getStationByGtfsIdAndStopCode routeFromStopCode ctx.integratedBPPConfig
                          pure $ do
                            station <- mbStation
                            lat' <- station.lat
                            lon' <- station.lon
                            pure $ LatLong lat' lon'
                    let (routeSchedules, routeAvailableDates) = JMRouteServiceability.schedulesOnDates (fromMaybe [routeFromStopCode] (lookup routeFromStopCode equivalentsByStop)) todayIST ctx.selectedDates s
                    (,routeAvailableDates)
                      <$> JMU.measureLatency
                        (JMRouteServiceability.buildRouteWithLiveVehicle r routeSchedules ctx.integratedBPPConfig routeFromStopCode routeToStopCode frfsTierMap routeSourceLatLong ctx.maxLiveVehiclesPerRoute ctx.allowUpcomingTrips ctx.includeZeroAvailableSeats mbOverrideSource mbOverrideDest)
                        ("enrichResolvedLegs: buildRouteWithLiveVehicle route=" <> r.routeId <> " from=" <> routeFromStopCode <> " to=" <> routeToStopCode)
                )
                (zip busesForRoutes schedulesForRoutes)

          -- Separate user-requested routes (live vehicles already limited per route by distance)
          -- from alternate routes (their schedules share one cap across routes, by ETA)
          let (requestedRoutes, alternateRoutes) =
                partition (\r -> r.routeCode `elem` userRequestedCodes) routesWithLiveVehicles
          cappedAlternates <- capVehiclesAcrossRoutes boardingStopFor ctx.dropSchedulesPastSourceStop ctx.maxAlternateRouteVehicles alternateRoutes

          pure
            ( ApiTypes.LegRouteWithLiveVehicle
                { legOrder = rlOrder,
                  routeWithLiveVehicles = requestedRoutes <> cappedAlternates
                },
              routeDates
            )

    resolveLegsViaOtp ::
      Text ->
      Text ->
      RouteServiceabilityContext ->
      Environment.Flow (Maybe ApiTypes.EffectiveStops, [ResolvedLeg])
    resolveLegsViaOtp srcCode destCode ctx = do
      validatedRoute <- JMU.measureLatency (getValidSingleModeRoute ctx srcCode destCode) ("getValidSingleModeRoute src=" <> srcCode <> " dest=" <> destCode)
      case NE.nonEmpty validatedRoute.legs of
        Nothing -> pure (Nothing, [])
        Just legsNE -> do
          let firstLeg = NE.head legsNE
              lastLeg = NE.last legsNE
          (effSrc, effDest) <-
            fromMaybeM
              (InvalidRequest "OTP returned legs without stop codes")
              ( (,) <$> getStopGtfsCode firstLeg.fromStopDetails
                  <*> getStopGtfsCode lastLeg.toStopDetails
              )
          resolvedLegs <-
            mapM
              ( \(idx, leg) -> do
                  codes <- getLegRouteCodes leg ctx.integratedBPPConfig
                  let mLegSrc = getStopGtfsCode leg.fromStopDetails
                      mLegDest = getStopGtfsCode leg.toStopDetails
                  pure $
                    ResolvedLeg
                      { rlOrder = idx,
                        rlRouteCodes = codes,
                        rlFromStopCode = fromMaybe "" mLegSrc,
                        rlToStopCode = fromMaybe "" mLegDest,
                        rlStopsByRoute = []
                      }
              )
              (zip [0 ..] validatedRoute.legs)
          effectiveStops <- JMU.measureLatency (calculateEffectiveStops srcCode destCode effSrc effDest ctx.integratedBPPConfig) ("calculateEffectiveStops src=" <> srcCode <> " dest=" <> destCode <> " effSrc=" <> effSrc <> " effDest=" <> effDest)
          pure
            (Just effectiveStops, resolvedLegs)

    sameStation :: DStation.Station -> DStation.Station -> Bool
    sameStation a b =
      normalize (a.name) == normalize (b.name)
      where
        normalize = T.toCaseFold . T.strip

    sameStationMaybe :: Maybe DStation.Station -> Maybe DStation.Station -> Bool
    sameStationMaybe (Just a) (Just b) = sameStation a b
    sameStationMaybe Nothing Nothing = False
    sameStationMaybe _ _ = False

    stopChanged ::
      Text ->
      Text ->
      DIBC.IntegratedBPPConfig ->
      Environment.Flow Bool
    stopChanged requestedCode effectiveCode integratedBPPConfig'
      | requestedCode == effectiveCode = pure False
      | otherwise = do
        requestedStop <- OTPRest.getStationByGtfsIdAndStopCode requestedCode integratedBPPConfig'
        effectiveStop <- OTPRest.getStationByGtfsIdAndStopCode effectiveCode integratedBPPConfig'
        pure $ not (sameStationMaybe requestedStop effectiveStop)

    calculateEffectiveStops ::
      Text ->
      Text ->
      Text ->
      Text ->
      DIBC.IntegratedBPPConfig ->
      Environment.Flow ApiTypes.EffectiveStops
    calculateEffectiveStops srcCode destCode snappedSrcCode snappedDestCode integratedBPPConfig' = do
      -- sameStationMaybe is False whenever either lookup misses, so an unresolvable
      -- station would otherwise report the stop as changed even for identical codes.
      sourceChanged <- stopChanged srcCode snappedSrcCode integratedBPPConfig'
      destinationChanged <- stopChanged destCode snappedDestCode integratedBPPConfig'
      pure
        ApiTypes.EffectiveStops
          { requestedSourceStop = srcCode,
            requestedDestinationStop = destCode,
            effectiveSourceStop = snappedSrcCode,
            effectiveDestinationStop = snappedDestCode,
            sourceStopNameChanged = sourceChanged,
            destStopNameChanged = destinationChanged
          }

    resolveLegsForDirectRoute ::
      Text ->
      Text ->
      [Text] ->
      [ResolvedLeg]
    resolveLegsForDirectRoute src dest directRouteCodes =
      [ ResolvedLeg
          { rlOrder = 0,
            rlRouteCodes = directRouteCodes,
            rlFromStopCode = src,
            rlToStopCode = dest,
            rlStopsByRoute = []
          }
      ]
    capVehiclesAcrossRoutes ::
      (Text -> [Text]) ->
      Bool ->
      Int ->
      [API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle] ->
      Environment.Flow [API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle]
    capVehiclesAcrossRoutes boardingStopFor dropPastAtSource maxCount routes = do
      nowIST <- CQMMB.utcToIST <$> getCurrentTime
      let -- Live vehicles are already limited per route. Each schedule is tagged with its boarding-stop arrival
          -- and whether it is the active trip; a past one is dropped unless it is the active trip.
          tagged =
            concatMap
              ( \r ->
                  let boardingStop = boardingStopFor r.routeCode
                   in mapMaybe
                        (\v -> (\(arrival, live) -> (r.routeCode, v, arrival, live)) <$> scheduleAtBoardingStop boardingStop dropPastAtSource nowIST v)
                        r.schedules
              )
              routes
          -- Sort by arrival time (earliest first, Nothing goes to the end)
          sorted = sortBy (\(_, _, a, _) (_, _, b, _) -> compareETA a b) tagged
          compareETA (Just t1) (Just t2) = compare t1 t2
          compareETA (Just _) Nothing = LT
          compareETA Nothing (Just _) = GT
          compareETA Nothing Nothing = EQ
          (onLiveTrip, others) = partition (\(_, _, _, live) -> live) sorted
          kept = onLiveTrip <> take maxCount others
          keptByRoute = Map.fromListWith (flip (<>)) [(rc, [sv]) | (rc, sv, _, _) <- kept]
      -- Rebuild routes, keeping all live vehicles and only the kept schedules
      pure $
        filter (\r -> not (null r.liveVehicles && null r.schedules)) $
          map
            ( \r ->
                r {RouteWithLiveVehicle.schedules = Map.findWithDefault [] r.routeCode keptByRoute}
            )
            routes

    -- Takes the boarding stop's equivalent codes: feed ETAs are keyed by platform, so a station
    -- is only found through the platform codes under it. Returns the schedule's arrival there and whether
    -- it is the active trip, or Nothing when that arrival is past and it is not the active trip.
    scheduleAtBoardingStop :: [Text] -> Bool -> UTCTime -> API.Types.UI.MultimodalConfirm.ScheduledVehicleInfo -> Maybe (Maybe UTCTime, Bool)
    scheduleAtBoardingStop stopCodes dropPastAtSource nowIST v =
      let arrival = (.arrivalTime) <$> (v.eta >>= find (\e -> e.stopCode `elem` stopCodes))
          live = v.isActiveTrip == Just True
       in if dropPastAtSource && not live && maybe False (< nowIST) arrival then Nothing else Just (arrival, live)

postMultimodalRouteAvailability ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    API.Types.UI.MultimodalConfirm.RouteAvailabilityReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.RouteAvailabilityResp
  )
postMultimodalRouteAvailability (mbPersonId, merchantId) req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)

  -- Get current time for route search
  currentTime <- getCurrentTime

  -- Determine vehicle category based on the route search (defaulting to Bus for general routes)
  let vehicleCategory = Enums.BUS

  -- Find integrated BPP configs for the merchant operating city
  integratedBPPConfigs <- SIBC.findAllIntegratedBPPConfig person.merchantOperatingCityId vehicleCategory DIBC.MULTIMODAL

  -- Get rider config to check source of service tier
  mbSourceOfServiceTier <- fmap (.sourceOfServiceTier) <$> getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing

  frfsQuotesAndCategories <-
    case (req.journeyId, req.legOrder) of
      (Just journeyId, Just legOrder) -> do
        journeyLeg <- QJourneyLeg.getJourneyLeg journeyId legOrder
        quotes <- maybe (pure []) (QFRFSQuote.findAllBySearchId . Id) journeyLeg.legSearchId
        mapM
          ( \quote -> do
              quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId quote.id
              return (quote, quoteCategories)
          )
          quotes
      _ -> pure []
  let frfsQuotes = fst <$> frfsQuotesAndCategories

  let availableServiceTiers = if null frfsQuotes then Nothing else Just (mapMaybe (\(quote, quoteCategories) -> JMU.getServiceTierFromQuote quoteCategories quote) frfsQuotesAndCategories)
  case integratedBPPConfigs of
    [] -> return $ ApiTypes.RouteAvailabilityResp {availableRoutes = []}
    (integratedBPPConfig : _) -> do
      (_, availableRoutesByTier, _) <-
        JMU.findPossibleRoutes
          availableServiceTiers
          req.startStopCode
          req.endStopCode
          currentTime
          integratedBPPConfig
          merchantId
          person.merchantOperatingCityId
          vehicleCategory
          True -- sendWithoutFare
          True
          False
          False
      let filterAndCleanRoute route =
            let filteredTimings = filter (\t -> t > 0 && t < 7200) (RD.routeTimings route)
             in if null filteredTimings
                  then Nothing
                  else Just $ route {RD.routeTimings = filteredTimings}
      let filteredRoutesByTiming =
            map
              ( \routeByTier ->
                  routeByTier
                    { RD.availableRoutesInfo = mapMaybe filterAndCleanRoute (RD.availableRoutesInfo routeByTier)
                    }
              )
              availableRoutesByTier
      let filteredRoutes = filter (\route -> not req.onlyLive || route.source == LIVE) filteredRoutesByTiming
      case mbSourceOfServiceTier of
        Just DRC.QUOTES -> do
          availableRoutes <- concatMapM (convertToAvailableRouteWithQuotes integratedBPPConfig person frfsQuotes) filteredRoutes
          return $ ApiTypes.RouteAvailabilityResp {availableRoutes = availableRoutes}
        _ -> do
          availableRoutes <- concatMapM (convertToAvailableRoute integratedBPPConfig person) filteredRoutes
          return $ ApiTypes.RouteAvailabilityResp {availableRoutes = availableRoutes}
  where
    findQuoteIdByRouteCode :: [DFRFSQuote.FRFSQuote] -> [Text] -> Maybe (Id DFRFSQuote.FRFSQuote)
    findQuoteIdByRouteCode quotes routeCodes =
      listToMaybe $
        catMaybes $
          map
            ( \quote -> do
                routeStations <- decodeFromText =<< quote.routeStationsJson :: Maybe [FRFSTicketServiceAPI.FRFSRouteStationsAPI]
                let quoteRouteCodes = map (.code) routeStations
                if any (`elem` quoteRouteCodes) routeCodes
                  then Just quote.id
                  else Nothing
            )
            quotes

    convertToAvailableRoute :: DIBC.IntegratedBPPConfig -> Domain.Types.Person.Person -> RD.AvailableRoutesByTier -> Environment.Flow [ApiTypes.AvailableRoute]
    convertToAvailableRoute integratedBPPConfig person routesByTier =
      mapM
        ( \routeInfo -> do
            serviceTierName <-
              case routesByTier.serviceTierName of
                Just _ -> return routesByTier.serviceTierName
                Nothing -> do
                  frfsServiceTier <- CQFRFSVehicleServiceTier.findByServiceTierAndMerchantOperatingCityIdAndIntegratedBPPConfigId routesByTier.serviceTier person.merchantOperatingCityId integratedBPPConfig.id
                  return $ frfsServiceTier <&> (.shortName)
            return $
              ApiTypes.AvailableRoute
                { source = routeInfo.source,
                  quoteId = routesByTier.quoteId,
                  serviceTierName,
                  serviceTierType = routesByTier.serviceTier,
                  routeCode = routeInfo.routeCode,
                  routeShortName = routeInfo.shortName,
                  routeLongName = routeInfo.longName,
                  routeTimings = routeInfo.routeTimings
                }
        )
        routesByTier.availableRoutesInfo

    convertToAvailableRouteWithQuotes :: DIBC.IntegratedBPPConfig -> Domain.Types.Person.Person -> [DFRFSQuote.FRFSQuote] -> RD.AvailableRoutesByTier -> Environment.Flow [ApiTypes.AvailableRoute]
    convertToAvailableRouteWithQuotes integratedBPPConfig person quotes routesByTier =
      mapMaybeM
        ( \routeInfo -> do
            serviceTierName <-
              case routesByTier.serviceTierName of
                Just _ -> return routesByTier.serviceTierName
                Nothing -> do
                  frfsServiceTier <- CQFRFSVehicleServiceTier.findByServiceTierAndMerchantOperatingCityIdAndIntegratedBPPConfigId routesByTier.serviceTier person.merchantOperatingCityId integratedBPPConfig.id
                  return $ frfsServiceTier <&> (.shortName)
            -- Find quoteId for this specific route by matching routeCode
            let mbQuoteId = findQuoteIdByRouteCode quotes [routeInfo.routeCode]
            case mbQuoteId of
              Just quoteId ->
                return $
                  Just $
                    ApiTypes.AvailableRoute
                      { source = routeInfo.source,
                        quoteId = Just quoteId,
                        serviceTierName,
                        serviceTierType = routesByTier.serviceTier,
                        routeCode = routeInfo.routeCode,
                        routeShortName = routeInfo.shortName,
                        routeLongName = routeInfo.longName,
                        routeTimings = routeInfo.routeTimings
                      }
              Nothing -> return Nothing
        )
        routesByTier.availableRoutesInfo

postMultimodalSwitchRoute ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    API.Types.UI.MultimodalConfirm.SwitchRouteReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.JourneyInfoResp
  )
postMultimodalSwitchRoute (mbPersonId, merchantId) req = do
  JM.getJourney req.journeyId >>= checkJourneyOwner mbPersonId
  journeyLeg <- QJourneyLeg.getJourneyLeg req.journeyId req.legOrder
  QRouteDetails.updateRoute (Just req.routeCode) (Just req.routeCode) (Just req.routeLongName) (Just req.routeShortName) journeyLeg.id.getId
  postMultimodalOrderSwitchFRFSTier (mbPersonId, merchantId) req.journeyId req.legOrder (API.Types.UI.MultimodalConfirm.SwitchFRFSTierReq req.quoteId)

postMultimodalOrderSublegSetOnboardedVehicleDetails ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
    Kernel.Prelude.Int ->
    Kernel.Prelude.Int ->
    API.Types.UI.MultimodalConfirm.OnboardedVehicleDetailsReq ->
    Environment.Flow API.Types.UI.MultimodalConfirm.JourneyInfoResp
  )
postMultimodalOrderSublegSetOnboardedVehicleDetails (mbPersonId, merchantId) journeyId legOrder subLegOrder req = runAction journeyId $ do
  journey <- JM.getJourney journeyId
  checkJourneyOwner mbPersonId journey
  journeyLeg <- QJourneyLeg.getJourneyLeg journeyId legOrder
  legSearchId <- journeyLeg.legSearchId & fromMaybeM (InvalidRequest $ "Leg search ID not found for journey: " <> journeyLeg.id.getId)
  booking <- QFRFSTicketBooking.findBySearchId (Id legSearchId) >>= fromMaybeM (BookingNotFound $ "FRFS booking with search ID:" <> legSearchId)
  onboardBusOrMetro (mbPersonId, merchantId) journeyId subLegOrder req journey journeyLeg booking

-- | pt_booking_used, and pt_first_booking_used for the rider's first purchase.
trackPTBookingUsed :: Domain.Types.Journey.Journey -> DFRFSTicketBooking.FRFSTicketBooking -> Environment.Flow ()
trackPTBookingUsed journey booking = do
  person <- QP.findById journey.riderId >>= fromMaybeM (PersonNotFound journey.riderId.getId)
  statsEvent <-
    SPUS.mkPurchaseEvent
      person
      (Just booking.vehicleType)
      booking.serviceTierType
      DPUS.TICKET
      Nothing
      Nothing
      booking.merchantId
      booking.merchantOperatingCityId
  mbPurchaseCount <- fmap (.purchaseCount) <$> SPUS.findRow statsEvent
  whenJust mbPurchaseCount $ \purchaseCount ->
    ET.trackPTBookingUsedEvents
      journey.merchantId
      journey.merchantOperatingCityId
      journey.riderId
      (show booking.vehicleType)
      (show <$> booking.serviceTierType)
      booking.totalPrice.amount
      purchaseCount

onboardBusOrMetro ::
  (Maybe (Id Domain.Types.Person.Person), Id Domain.Types.Merchant.Merchant) ->
  Id Domain.Types.Journey.Journey ->
  Int ->
  API.Types.UI.MultimodalConfirm.OnboardedVehicleDetailsReq ->
  Domain.Types.Journey.Journey ->
  DJourneyLeg.JourneyLeg ->
  DFRFSTicketBooking.FRFSTicketBooking ->
  Environment.Flow API.Types.UI.MultimodalConfirm.JourneyInfoResp
onboardBusOrMetro (mbPersonId, merchantId) journeyId subLegOrder req journey journeyLeg booking = do
  vehicleNumber <- req.vehicleNumber & fromMaybeM (InvalidRequest "vehicleNumber is required")
  let boardingMethod = DJourneyLeg.UserActivated
  let mbForceCheckIn = req.forceCheckIn
  mbVehicleOverrideInfo <- Dispatcher.getFleetOverrideInfo vehicleNumber
  quote <- QFRFSQuote.findById booking.quoteId >>= fromMaybeM (QuoteNotFound $ "FRFS quote with ID:" <> booking.quoteId.getId)
  vehicleType <-
    case journeyLeg.mode of
      DTrip.Bus -> return Enums.BUS
      DTrip.Metro -> return Enums.METRO
      DTrip.Subway -> return Enums.SUBWAY
      _ -> throwError $ UnsupportedVehicleType (show journeyLeg.mode)
  integratedBPPConfigs <- SIBC.findAllIntegratedBPPConfig journey.merchantOperatingCityId vehicleType DIBC.MULTIMODAL
  (integratedBPPConfig, vehicleLiveRouteInfo) <- case mbVehicleOverrideInfo of
    Just (overrideScope, (sourceVehicleNumber, overrideWaybillNo)) -> do
      mbSourceRouteInfo <- JLU.getVehicleLiveRouteInfo integratedBPPConfigs sourceVehicleNumber Nothing
      let scannedVehicleRouteInfo = JLU.getVehicleLiveRouteInfo integratedBPPConfigs vehicleNumber Nothing >>= fromMaybeM (VehicleUnserviceableOnRoute "Vehicle not found on any route")
      case JLU.classifyFleetOverride overrideWaybillNo (snd <$> mbSourceRouteInfo) of
        JLU.FleetOverrideUsable -> mbSourceRouteInfo & fromMaybeM (VehicleUnserviceableOnRoute "Vehicle not found on any route")
        JLU.FleetOverrideFinished -> do
          Dispatcher.delFleetOverrideInfo overrideScope vehicleNumber
          scannedVehicleRouteInfo
        JLU.FleetOverrideNotYetUsable -> scannedVehicleRouteInfo
    Nothing -> JLU.getVehicleLiveRouteInfo integratedBPPConfigs vehicleNumber Nothing >>= fromMaybeM (VehicleUnserviceableOnRoute "Vehicle not found on any route")
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = journey.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound journey.merchantOperatingCityId.getId)
  whenJust booking.vehicleNumber $ \bookingVeh ->
    when (bookingVeh /= vehicleLiveRouteInfo.vehicleNumber) $ do
      let blockedOverrideTiers = fromMaybe [] riderConfig.nonAllowedOverrideFleetNoServiceTiers
      when (vehicleLiveRouteInfo.serviceType `elem` blockedOverrideTiers) $
        throwError $ VehicleServiceTierUnserviceable ("Fleet override from " <> bookingVeh <> " to " <> vehicleLiveRouteInfo.vehicleNumber <> " is not allowed for service tier " <> show vehicleLiveRouteInfo.serviceType)
  let routeStations :: Maybe [FRFSTicketService.FRFSRouteStationsAPI] = decodeFromText =<< quote.routeStationsJson
  let mbServiceTier = listToMaybe $ mapMaybe (.vehicleServiceTier) (fromMaybe [] routeStations)
  case mbServiceTier of
    Just serviceTier -> do
      let allowedVariants = maybe (Utils.defaultBusBoardingRelationshitCfg serviceTier._type) (.canBoardIn) $ find (\serviceRelationShip -> serviceRelationShip.vehicleType == Enums.BUS && serviceRelationShip.serviceTierType == serviceTier._type) =<< riderConfig.serviceTierRelationshipCfg
      unless (vehicleLiveRouteInfo.serviceType `elem` allowedVariants) $ do
        let displayTier tier = T.replace "_" " " (show tier)
        throwError $ VehicleServiceTierUnserviceable ("You are trying to activate in " <> displayTier vehicleLiveRouteInfo.serviceType <> " bus, but it is valid only in the following service tier types: " <> T.intercalate ", " (map displayTier allowedVariants) <> ".")
    Nothing -> do
      -- todo: MERTRICS add metric here
      logError $ "CRITICAL: Service tier not found for vehicle, skipping validation " <> vehicleLiveRouteInfo.vehicleNumber
  let journeyLegRouteCodes = nub (mapMaybe (.routeCode) journeyLeg.routeDetails <> (concat $ mapMaybe (.alternateRouteIds) journeyLeg.routeDetails))

  case vehicleLiveRouteInfo.routeCode of
    Just routeCode -> do
      unless (routeCode `elem` journeyLegRouteCodes) $ do
        logError $ "Vehicle " <> vehicleLiveRouteInfo.vehicleNumber <> ", the route code " <> routeCode <> ", not found on any route: " <> show journeyLegRouteCodes <> ", Please board the bus moving on allowed possible Routes for the booking."
        when (riderConfig.validateSetOnboardingVehicleRequest == Just True) $
          throwError $ VehicleUnserviceableOnRoute ("Vehicle " <> vehicleLiveRouteInfo.vehicleNumber <> ", the route code " <> routeCode <> ", not found on any route: " <> show journeyLegRouteCodes <> ", Please board the bus moving on allowed possible Routes for the booking.")
    Nothing -> logError $ "Vehicle " <> vehicleLiveRouteInfo.vehicleNumber <> " not found on any route " <> show journeyLegRouteCodes <> ", Please board the bus moving on allowed possible Routes for the booking."

  -- Proximity gate: for a genuine boarding (not an explicit force-confirm retry), check the rider's
  -- recent location history against the vehicle actually being boarded (prefer the pre-assigned
  -- booking.vehicleNumber over whatever the rider typed, since that's the bus this ticket is really
  -- for) before committing an irreversible ticket verify. A miss doesn't error -- it returns the
  -- current journey info with a flag so the client can ask "bus looks far away, check in anyway?"
  -- and retry with forceCheckIn if the rider confirms.
  let proximityCheckVehicleNumber = fromMaybe vehicleNumber booking.vehicleNumber
  riderLocationHistory <- getAllPoints journeyId
  -- Gated on both the server-side rollout switch AND the client explicitly declaring it understands
  -- boardingConfirmationRequired: enableBoardingProximityCheck alone can't tell which specific rider
  -- is still on an old app build, and an old client would otherwise show a false "checked in" success
  -- on a soft (non-error) proximity mismatch it doesn't know how to interpret. A client that never
  -- sends supportsBoardingConfirmation always gets the pre-redesign behavior, unconditionally.
  let clientSupportsCheck = fromMaybe False req.supportsBoardingConfirmation
  (isNearBus, mbClosestDistance, mbConfirmationReason) <-
    if mbForceCheckIn == Just True || not clientSupportsCheck || not (fromMaybe False riderConfig.enableBoardingProximityCheck)
      then pure (True, Nothing, Nothing) -- explicit override, unsupported client, or feature off: skip the check entirely
      else JLCF.checkRiderNearBusFRFS proximityCheckVehicleNumber booking.routeCode booking.tripId booking.startTime riderLocationHistory riderConfig integratedBPPConfig
  if not isNearBus
    then do
      updatedLegs <- JM.getAllLegsInfo journey.riderId journeyId
      journeyInfoResp <- generateJourneyInfoResponse journey updatedLegs
      pure
        journeyInfoResp
          { API.Types.UI.MultimodalConfirm.boardingConfirmationRequired = Just True,
            API.Types.UI.MultimodalConfirm.boardingDistanceFromBusMeters = mbClosestDistance,
            API.Types.UI.MultimodalConfirm.boardingConfirmationReason = mbConfirmationReason
          }
    else do
      let mbNewRouteCode = (vehicleLiveRouteInfo.routeCode,) <$> (listToMaybe journeyLeg.routeDetails) -- doing list to maybe as onluy need from and to stop codes, which will be same in all tickets
      qrDataList <- updateTicketQRData riderConfig integratedBPPConfig booking.id mbNewRouteCode vehicleLiveRouteInfo
      merchantOperatingCity <- CQMOC.findById journey.merchantOperatingCityId >>= fromMaybeM (InvalidRequest "MerchantOperatingCity not found")
      let frfsVehicleCategory =
            case journeyLeg.mode of
              DTrip.Bus -> Spec.BUS
              DTrip.Metro -> Spec.METRO
              DTrip.Subway -> Spec.SUBWAY
              _ -> Spec.BUS

      -- Defaults to True on a read failure, which skips the event
      boardedBefore <-
        withTryCatch "postMultimodalOrderSublegSetOnboardedVehicleDetails:allTicketsUsed" (allTicketsUsed booking.id) >>= \case
          Right used -> pure used
          Left err -> do
            logError $ "Failed to read ticket status for booking " <> booking.id.getId <> ", skipping pt_booking_used: " <> show err
            pure True
      void $
        withTryCatch
          "postMultimodalOrderSublegSetOnboardedVehicleDetails:postFrfsTicketVerify"
          ( do
              forM_ qrDataList $ \qrData -> do
                let verifyReq = FRFSTicketServiceAPI.FRFSTicketVerifyReq {FRFSTicketServiceAPI.qrData = qrData}
                void $ FRFSTicketService.postFrfsTicketVerify (mbPersonId, merchantId) (Just integratedBPPConfig.platformType) merchantOperatingCity.city frfsVehicleCategory verifyReq
          )

      -- Both used events need every ticket on the booking to reach USED, so a rider who books and
      -- never checks in fires neither. pt_first_booking_used additionally needs purchaseCount == 1:
      -- a rider who buys two bookings before boarding either one never fires it, because the count
      -- is already 2 by the first check-in.
      unless boardedBefore $
        fork "event_tracking: pt_booking_used" $
          allTicketsUsed booking.id >>= (`when` trackPTBookingUsed journey booking)

      JM.updateJourneyStatus journey Domain.Types.Journey.INPROGRESS
      onboardedTime <- getCurrentTime
      markLegStatus Nothing (Just JMState.Ongoing) journeyLeg (Just subLegOrder) onboardedTime
      QJourneyLeg.updateByPrimaryKey $
        journeyLeg
          { DJourneyLeg.finalBoardedBusNumber = Just vehicleNumber,
            DJourneyLeg.finalBoardedBusNumberSource = Just boardingMethod,
            DJourneyLeg.boardingConfirmedDespiteDistance = Just (mbForceCheckIn == Just True),
            DJourneyLeg.finalBoardedDepotNo = vehicleLiveRouteInfo.depot,
            DJourneyLeg.finalBoardedWaybillId = vehicleLiveRouteInfo.waybillId,
            DJourneyLeg.finalBoardedScheduleNo = vehicleLiveRouteInfo.scheduleNo,
            DJourneyLeg.finalBoardedBusServiceTierType = Just vehicleLiveRouteInfo.serviceType,
            DJourneyLeg.busVehicleVariant = vehicleLiveRouteInfo.busVehicleVariant
          }
      -- Sync journey leg data to frfs_ticket_booking for analytics
      fork "FRFS Analytics: sync vehicle data to ticket booking" $
        QFRFSTicketBooking.updateFRFSTicketBookingVehicleDataById
          (Just vehicleNumber)
          (Just boardingMethod)
          vehicleLiveRouteInfo.waybillId
          vehicleLiveRouteInfo.scheduleNo
          vehicleLiveRouteInfo.depot
          (Just vehicleLiveRouteInfo.serviceType)
          journeyLeg.busConductorId
          (maybe journeyLeg.busDriverId (\driverId -> if T.null driverId then journeyLeg.busDriverId else Just driverId) booking.driverId)
          booking.driverName
          booking.driverMobileNumber
          booking.id
      updatedLegs <- JM.getAllLegsInfo journey.riderId journeyId
      updatedJourney <- JM.getJourney journeyId
      generateJourneyInfoResponse updatedJourney updatedLegs
  where
    allTicketsUsed bookingId = do
      tickets <- QFRFSTicket.findAllByTicketBookingId bookingId
      pure $ not (null tickets) && all (\ticket -> ticket.status == DFRFSTicketStatus.USED) tickets

    formatUtcTime :: UTCTime -> Text
    formatUtcTime utcTime = T.pack $ formatTime defaultTimeLocale "%d-%m-%Y %H:%M:%S" utcTime

    parseUtcTime :: Text -> Maybe UTCTime
    parseUtcTime t = parseTimeM True defaultTimeLocale "%d-%m-%Y %H:%M:%S" (T.unpack t)

    updateTicketQRData riderConfig integratedBPPConfig ticketBookingId mbNewRouteCode vehicleLiveRouteInfo = do
      now <- getCurrentTime
      let newExpiryTimeIst = addUTCTime (fromIntegral $ fromMaybe 7200 riderConfig.updateTicketValidityInSecondsPostSetOnboarding) (addUTCTime (secondsToNominalDiffTime 19800) now)
      updatedTickets <-
        DirectExternalBPP.generateUpdatedQRTicket
          integratedBPPConfig
          ticketBookingId
          ( \ticket -> do
              let mbPrevExpiryTime = parseUtcTime ticket.expiry
              let newTicket =
                    case mbPrevExpiryTime of
                      Just prevExpiryTime -> do
                        let finalNewExpiryIst = min newExpiryTimeIst prevExpiryTime
                        ticket {ExternalBPP.ExternalAPI.Types.expiry = formatUtcTime finalNewExpiryIst, ExternalBPP.ExternalAPI.Types.expiryIST = finalNewExpiryIst}
                      Nothing -> do
                        ticket
              case mbNewRouteCode of
                Just (Just newRouteCode, routeDetail) -> do
                  case (routeDetail.fromStopCode, routeDetail.toStopCode) of
                    (Just fromStopCode, Just toStopCode) -> do
                      mbNewRoute <- tryGettingMaybe $ OTPRest.getRouteByRouteId integratedBPPConfig newRouteCode
                      case mbNewRoute of
                        Just newRoute -> do
                          QRouteDetails.updateRoute (Just newRouteCode) (Just newRouteCode) (Just newRoute.longName) (Just newRoute.shortName) journeyLeg.id.getId
                          fromRoute <- (tryGettingArray $ OTPRest.getRouteStopMappingByStopCodeAndRouteCode fromStopCode newRouteCode integratedBPPConfig) <&> listToMaybe
                          toRoute <- (tryGettingArray $ OTPRest.getRouteStopMappingByStopCodeAndRouteCode toStopCode newRouteCode integratedBPPConfig) <&> listToMaybe
                          pure $
                            newTicket
                              { ExternalBPP.ExternalAPI.Types.fromRouteProviderCode = maybe "NANDI" (.providerCode) fromRoute,
                                ExternalBPP.ExternalAPI.Types.toRouteProviderCode = maybe "NANDI" (.providerCode) toRoute
                              }
                        Nothing -> do
                          case vehicleLiveRouteInfo.routeNumber of
                            Just routeShortName -> do
                              QRouteDetails.updateRoute (Just newRouteCode) (Just newRouteCode) Nothing (Just routeShortName) journeyLeg.id.getId
                              fromRoute <- (tryGettingArray $ OTPRest.getRouteStopMappingByStopCodeAndRouteCode fromStopCode newRouteCode integratedBPPConfig) <&> listToMaybe
                              toRoute <- (tryGettingArray $ OTPRest.getRouteStopMappingByStopCodeAndRouteCode toStopCode newRouteCode integratedBPPConfig) <&> listToMaybe
                              pure $
                                newTicket
                                  { ExternalBPP.ExternalAPI.Types.fromRouteProviderCode = maybe "NANDI" (.providerCode) fromRoute,
                                    ExternalBPP.ExternalAPI.Types.toRouteProviderCode = maybe "NANDI" (.providerCode) toRoute
                                  }
                            Nothing -> return newTicket
                    _ -> pure newTicket
                _ -> do
                  pure newTicket
          )
      qrDataList <-
        mapConcurrently
          ( \ticketPayload -> do
              qrData <- DirectExternalBPP.generateQR integratedBPPConfig ticketPayload
              QFRFSTicket.udpateQrDataAndValidTill qrData (addUTCTime (-19800) ticketPayload.expiryIST) ticketBookingId ticketPayload.ticketNumber
              pure qrData
          )
          updatedTickets
      case updatedTickets of
        [] -> pure ()
        (ticket : _) -> do
          let newJourneyExpiry = addUTCTime (-19800) ticket.expiryIST
          QJourney.updateJourneyExpiryTime journey.id $ fromMaybe newJourneyExpiry (max journey.journeyExpiryTime . Just $ newJourneyExpiry)
      pure qrDataList

    tryGettingArray action = do
      resp <- withTryCatch "action:tryGettingArray" action
      case resp of
        Right rightResp -> return rightResp
        Left err -> do
          logError $ "SetOnboarding OTPRest failed: " <> show err
          return []

    tryGettingMaybe action = do
      resp <- withTryCatch "action:tryGettingMaybe" action
      case resp of
        Right rightResp -> return rightResp
        Left err -> do
          logError $ "SetOnboarding OTPRest failed: " <> show err
          return Nothing

postMultimodalUpdateBusLocation ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  ApiTypes.UpdateBusLocationReq ->
  Environment.Flow Kernel.Types.APISuccess.APISuccess
postMultimodalUpdateBusLocation (mbPersonId, _) mbBusOTP req = do
  busOTP <- mbBusOTP & fromMaybeM (InvalidRequest "busOTP query parameter is required")
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  deviceMappings <- QDeviceVehicleMapping.findByVehicleNo busOTP
  deviceMapping <-
    fromMaybeM
      (InvalidRequest "Device not found for provided busOTP")
      (listToMaybe deviceMappings)

  personCityInfo <- QP.findCityInfoById personId >>= fromMaybeM (PersonNotFound personId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = personCityInfo.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigNotFound personCityInfo.merchantOperatingCityId.getId)

  now <- getCurrentTime

  let serverTimeEpoch :: Int64
      serverTimeEpoch =
        floor (utcTimeToPOSIXSeconds now)

  let requestTimestampSeconds :: Int64
      requestTimestampSeconds =
        floor (req.timestamp :: Double)

  let kafkaPacket =
        ApiTypes.KafKaPacket
          { lat = req.lat,
            long = req.long,
            timestamp = requestTimestampSeconds,
            deviceId = deviceMapping.deviceId,
            vehicleNumber = busOTP,
            speed = 0.0,
            pushedToKafkaAt = serverTimeEpoch,
            dataState = "L",
            serverTime = serverTimeEpoch,
            provider = "amnex",
            raw = "",
            client_ip = "0.0.0.0",
            ign_status = "ON",
            routeNumber = "101",
            signalQuality = "Good"
          }

  let topicName = riderConfig.kafkaTopicName

  logInfo $ "Pushing bus location to Kafka for deviceId: " <> deviceMapping.deviceId <> " on topic: " <> topicName
  let key = deviceMapping.deviceId

  fork "Pushing bus location to Kafka" $ do
    produceMessage (topicName, Just (TE.encodeUtf8 key)) kafkaPacket
      `catch` \(e :: SomeException) ->
        logError $
          "Failed to push bus location to Kafka: " <> show e

  pure Kernel.Types.APISuccess.Success

postStoreTowerInfo ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  ApiTypes.TowerInfoReq ->
  Flow Kernel.Types.APISuccess.APISuccess
postStoreTowerInfo (mbPersonId, _) req = do
  let personIdStr = maybe "Unknown" (.getId) mbPersonId

  -- Validate coordinates
  validateCoordinates req.userLat req.userLng
  validateAccuracy req.latLngAccuracy

  -- Validate tower info is not empty
  when (null req.towerInfo) $
    throwError $ InvalidRequest "Tower info cannot be empty"

  -- Validate each tower info
  forM_ req.towerInfo $ \tower -> do
    validateCellId tower.cellId
    validateSignalStrength tower.signalStrength
    validateAreaCode tower.areaCode

  logInfo $
    "Received tower info from person: " <> personIdStr
      <> " | Location: ("
      <> show req.userLat
      <> ", "
      <> show req.userLng
      <> ") | Accuracy: "
      <> show req.latLngAccuracy
      <> " | Towers count: "
      <> show (length req.towerInfo)

  let topicName = "tower_info_data_v2"
  let key = personIdStr
  fork "Logging TowerInfo to Kafka" $ do
    produceMessage (topicName, Just (TE.encodeUtf8 key)) req
      `catch` \(e :: SomeException) ->
        logError $
          "Failed to push tower info to Kafka: " <> show e

  return Kernel.Types.APISuccess.Success
  where
    validateCoordinates lat lng = do
      when (lat < -90 || lat > 90) $
        throwError $ InvalidRequest "Invalid latitude: must be between -90 and 90"
      when (lng < -180 || lng > 180) $
        throwError $ InvalidRequest "Invalid longitude: must be between -180 and 180"

    validateAccuracy accuracy = do
      when (accuracy < 0) $
        throwError $ InvalidRequest "Accuracy cannot be negative"

    validateCellId cellId = do
      when (T.null cellId) $
        throwError $ InvalidRequest "Cell ID cannot be empty"

    validateSignalStrength strength = do
      when (strength < -150 || strength > 0) $
        logWarning $ "Unusual signal strength value: " <> show strength

    validateAreaCode areaCode = do
      when (areaCode < 0) $
        logWarning $ "Invalid area code: " <> show areaCode

getMultimodalTrackStopRoutes ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe ServiceTierType ->
  Environment.Flow [ApiTypes.PassingRoutes]
getMultimodalTrackStopRoutes (mbPersonId, _merchantId) stopCode mbAllowClusters mbRouteCodes _ = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  integratedBPPConfig <-
    fromMaybeM (InvalidRequest "Integrated BPP config not found") . listToMaybe
      =<< SIBC.findAllIntegratedBPPConfig person.merchantOperatingCityId Enums.BUS DIBC.MULTIMODAL
  mappings <- OTPRest.getRouteStopMappingByStopCodeWithClusters mbAllowClusters stopCode integratedBPPConfig
  -- GIMS already expands a station (and, with clusters, its nearby stops) into the platforms each
  -- route calls at, and feed ETAs are keyed by the platform a bus calls at, so a route's own
  -- mapping rows are its equivalent-code set for free (see OTPRest.getEquivalentStopCodes).
  -- For a plain stop this is just [stopCode].
  let filterRouteCodes = maybe [] (filter (not . T.null) . map T.strip . T.splitOn ",") mbRouteCodes
      passingRouteCodes = nub (map (.routeCode) mappings)
      stopCodesByRoute = Map.fromListWith (flip (<>)) [(mapping.routeCode, [mapping.stopCode]) | mapping <- mappings]
      routeCodes =
        if null filterRouteCodes
          then passingRouteCodes
          else filter (`elem` filterRouteCodes) passingRouteCodes

  frfsTierMap <- map (\t -> (t._type, t)) <$> CQFRFSVehicleServiceTier.findAllByMerchantOperatingCityIdAndIntegratedBPPConfigId person.merchantOperatingCityId integratedBPPConfig.id
  catMaybes <$> mapConcurrently (getRouteEtaAtStop integratedBPPConfig frfsTierMap stopCodesByRoute) routeCodes
  where
    etaAtStop routeStopCodes etaEntries = listToMaybe (sortOn (.arrivalTimeUnix) (filter (\etaEntry -> etaEntry.stopCode `elem` routeStopCodes) etaEntries))

    getRouteEtaAtStop integratedBPPConfig frfsTierMap stopCodesByRoute routeCode = do
      let routeStopCodes = nub (stopCode : Map.findWithDefault [] routeCode stopCodesByRoute)
      mbRoute <- OTPRest.getRouteByRouteId integratedBPPConfig routeCode
      case mbRoute of
        Nothing -> do
          logError $ "getMultimodalTrackStopRoutes route not found: " <> routeCode
          pure Nothing
        Just route -> do
          liveVehiclesFork <-
            awaitableFork "getMultimodalTrackStopRoutes->liveVehicles" $ do
              busesForRoutes <- CQMMB.getBusesForRoutes [routeCode] integratedBPPConfig
              catMaybes
                <$> mapConcurrently
                  ( \(vehicleNo, busEta) -> do
                      mbVehicleMetadata <- JMU.getVehicleMetadataFromInMem [integratedBPPConfig] vehicleNo
                      pure $ (\(_, metadata) -> (vehicleNo, metadata.serviceType, busEta)) <$> mbVehicleMetadata
                  )
                  [ (bus.vehicleNumber, busEta)
                    | routeWithBuses <- busesForRoutes,
                      bus <- routeWithBuses.buses,
                      Just busEta <- [etaAtStop routeStopCodes (fromMaybe [] bus.busData.eta_data)]
                  ]
          scheduleVehiclesFork <-
            awaitableFork "getMultimodalTrackStopRoutes->schedules" $ do
              schedules <- OTPRest.getRouteBusSchedule routeCode Nothing integratedBPPConfig
              pure
                [ (scheduleDetail.vehicle_no, scheduleDetail.service_tier, detailEta)
                  | scheduleDetail <- schedules,
                    Just detailEta <- [etaAtStop routeStopCodes scheduleDetail.eta]
                ]
          liveVehicles <-
            L.await Nothing liveVehiclesFork >>= \case
              Left err -> do
                logError $ "getMultimodalTrackStopRoutes live vehicle fetch failed for route " <> routeCode <> ": " <> show err
                pure []
              Right result -> pure result
          scheduleVehicles <-
            L.await Nothing scheduleVehiclesFork >>= \case
              Left err -> do
                logError $ "getMultimodalTrackStopRoutes schedule fetch failed for route " <> routeCode <> ": " <> show err
                pure []
              Right result -> pure result
          liveVehicleInfos <- mapM (mkPassingVehicle integratedBPPConfig frfsTierMap) liveVehicles
          scheduleVehicleInfos <- mapM (mkPassingVehicle integratedBPPConfig frfsTierMap) scheduleVehicles
          routeMappings <- OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig
          -- "Is this stop the route's last one" -- for a station, any of its platforms counts.
          let isLastStop = case sortOn (Down . (.sequenceNum)) routeMappings of
                (lastStopMapping : _) -> lastStopMapping.stopCode `elem` routeStopCodes
                [] -> False
          pure $
            Just
              ApiTypes.PassingRoutes
                { routeCode = routeCode,
                  routeShortName = route.shortName,
                  liveVehicles = liveVehicleInfos,
                  schedules = scheduleVehicleInfos,
                  isLastStop = isLastStop
                }

    mkPassingVehicle integratedBPPConfig frfsTierMap (vehicleNo, serviceTier, etaEntry) = do
      enrichedEta <- JMRouteServiceability.enrichBusStopETA integratedBPPConfig etaEntry
      pure $
        ApiTypes.PassingVehicleInfo
          { vehicleNumber = vehicleNo,
            serviceTierType = serviceTier,
            serviceTierName = (.shortName) <$> lookup serviceTier frfsTierMap,
            eta = enrichedEta
          }

postMultimodalFavouriteBusUpcoming ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  ApiTypes.FavouriteBusUpcomingReq ->
  Environment.Flow [ApiTypes.FavouriteBusUpcomingResp]
postMultimodalFavouriteBusUpcoming (mbPersonId, _merchantId) req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Person not found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  favourites <- take (DSavedReqLocation.maxFavouriteRoutesOf riderConfig) <$> QSavedReqLocation.findAllFavouriteBusByRiderId personId
  integratedBPPConfig <-
    fromMaybeM (InvalidRequest "Integrated BPP config not found") . listToMaybe
      =<< SIBC.findAllIntegratedBPPConfig person.merchantOperatingCityId Enums.BUS DIBC.MULTIMODAL
  now <- getCurrentTime
  let nowUnix = floor (utcTimeToPOSIXSeconds now) :: Integer
      userPos = LatLong req.userLat req.userLon
      firstEtaAt stopCode etaEntries = listToMaybe (sortOn (.arrivalTimeUnix) (filter (\etaEntry -> etaEntry.stopCode == stopCode && etaEntry.arrivalTimeUnix >= nowUnix) etaEntries))
      awaitEta label etaFork = L.await Nothing etaFork >>= either (\err -> logError ("FAV_BUS_UPCOMING_" <> label <> "_FAILED err=" <> show err) >> pure Nothing) pure
  flip mapConcurrently [(favRouteCode, favourite.fromStopCode) | favourite <- (favourites :: [DSRL.SavedReqLocation]), Just favRouteCode <- [favourite.routeCode]] $ \(favRouteCode, mbSavedStopCode) -> do
    mbStop <-
      withTryCatch "FavouriteBusUpcoming:stops" (pickFavouriteRouteStop mbSavedStopCode req.stopCode userPos now <$> OTPRest.getRouteStopMappingByRouteCode favRouteCode integratedBPPConfig)
        >>= either (\err -> logError ("FAV_BUS_UPCOMING_STOPS_FAILED route=" <> favRouteCode <> " err=" <> show err) >> pure Nothing) pure
    mbEta <- case mbStop of
      Nothing -> pure Nothing
      Just stop -> do
        liveFork <-
          awaitableFork "postMultimodalFavouriteBusUpcoming->live" $ do
            busesForRoutes <- CQMMB.getBusesForRoutes [favRouteCode] integratedBPPConfig
            pure $ firstEtaAt stop.stopCode [etaEntry | routeWithBuses <- busesForRoutes, bus <- routeWithBuses.buses, etaEntry <- fromMaybe [] bus.busData.eta_data]
        scheduleFork <-
          awaitableFork "postMultimodalFavouriteBusUpcoming->schedules" $
            firstEtaAt stop.stopCode . concatMap (.eta) <$> OTPRest.getRouteBusSchedule favRouteCode Nothing integratedBPPConfig
        mbLive <- awaitEta ("LIVE route=" <> favRouteCode) liveFork
        mbSchedule <- awaitEta ("SCHEDULE route=" <> favRouteCode) scheduleFork
        pure $ ((,True) <$> mbLive) <|> ((,False) <$> mbSchedule)
    pure
      ApiTypes.FavouriteBusUpcomingResp
        { routeCode = favRouteCode,
          stopCode = (.stopCode) <$> mbStop,
          stopName = (.stopName) <$> mbStop,
          eta = (\(etaEntry, _) -> fromInteger (etaEntry.arrivalTimeUnix - nowUnix)) <$> mbEta,
          isLive = snd <$> mbEta
        }

pickFavouriteRouteStop :: Maybe Text -> Maybe Text -> LatLong -> UTCTime -> [DRSM.RouteStopMapping] -> Maybe DRSM.RouteStopMapping
pickFavouriteRouteStop mbSavedStopCode mbRequestStopCode userPos now routeStops =
  find (\stop -> Just stop.stopCode == mbSavedStopCode && stop.unserviceable /= Just True) stops
    <|> find (\stop -> Just stop.stopCode == mbRequestStopCode) stops
    <|> nearestStop
  where
    stops = DTB.findBoundedDomain routeStops now ++ filter (\stop -> stop.timeBounds == DTB.Unbounded) routeStops
    pickable = zip [0 :: Int ..] (sortOn (.sequenceNum) (filter (\stop -> stop.unserviceable /= Just True) stops))
    lastIdx = length pickable - 1
    nearestStop = do
      (nearestIdx, nearest) <- listToMaybe (sortOn (distanceBetweenInMeters userPos . (.stopPoint) . snd) pickable)
      if nearestIdx == lastIdx && lastIdx > 0 then lookup (lastIdx - 1) pickable else Just nearest
