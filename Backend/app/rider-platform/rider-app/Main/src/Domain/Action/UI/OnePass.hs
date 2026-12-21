{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | One Pass's rider-facing surface: the purse view, saved journeys, and multi-leg booking.
--
-- Its own module rather than fields and handlers bolted onto 'Domain.Action.UI.Pass' and
-- 'Domain.Action.UI.FRFSTicketService', because its spec is its own file — see the note at the top
-- of @spec/API/OnePass.yaml@ for why.
module Domain.Action.UI.OnePass
  ( getOnePass,
    getOnePassPurses,
    getOnePassSavedJourneys,
    postOnePassSavedJourneys,
    postOnePassBook,
  )
where

import qualified API.Types.UI.FRFSTicketService as FRFSTicketServiceAPI
import qualified API.Types.UI.OnePass as OnePassAPI
import qualified BecknV2.FRFS.Enums as Spec
import BecknV2.FRFS.Utils (frfsVehicleCategoryToBecknVehicleCategory)
import Control.Applicative ((<|>))
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Domain.Action.UI.FRFSTicketService (getFrfsBookingStatus, postFrfsSearch)
import qualified Domain.Action.UI.Pass as DActionPass
import qualified Domain.Types.FRFSQuote as Fields
import qualified Domain.Types.FRFSQuoteCategory as Fields
import Domain.Types.FRFSQuoteCategoryType (FRFSQuoteCategoryType (ADULT))
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as Fields
import qualified Domain.Types.OnePassJourney as DOnePassJourney
import qualified Domain.Types.Pass as DPass
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPPP
import qualified Domain.Types.Station as Fields
import Domain.Types.TranslationKey (textAsReceived)
import Domain.Utils (mapConcurrently)
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Id as Id
import Kernel.Utils.Common
import qualified SharedLogic.External.Nandi.Types as Fields
import SharedLogic.FRFSConfirm (postFrfsQuoteV2ConfirmUtil)
import qualified SharedLogic.FRFSPassInstantBook as PassInstantBook
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.Finance.PassPoints as PassPoints
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.OnePass as OnePass
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.CachedQueries.Pass as CQPass
import qualified Storage.Queries.FRFSQuote as QFRFSQuote
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory
import qualified Storage.Queries.PurchasedPass as QPurchasedPass
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import Tools.Error

-- ---------------------------------------------------------------------------
-- The purse view
-- ---------------------------------------------------------------------------

-- | What a One Pass purse holds, its saved journeys, and the limits the client's journey editor
-- needs. 'Nothing' for any other kind of pass, so the client can call this on whatever pass the
-- rider is looking at.
getOnePass ::
  ( Maybe (Id.Id DP.Person),
    Id.Id DM.Merchant
  ) ->
  Id.Id DPurchasedPass.PurchasedPass ->
  Environment.Flow (Maybe OnePassAPI.OnePassAPIEntity)
getOnePass (mbCallerPersonId, merchantId) purchasedPassId = do
  purchasedPass <- authorisedPass mbCallerPersonId merchantId purchasedPassId
  mbConfig <- onePassConfigForPass purchasedPass
  case mbConfig of
    Nothing -> pure Nothing
    Just config -> do
      availablePoints <- fromMaybe 0 <$> PassPoints.purseAvailable purchasedPass.merchantId.getId purchasedPass.personId purchasedPass.merchantOperatingCityId purchasedPass.id
      allTerms <- QPurchasedPassPayment.findAllByPurchasedPassId purchasedPass.id
      savedJourneys <- buildSavedJourneyAPIEntities purchasedPass
      -- Summed from the pass's own terms, not scanned out of the ledger: every grant is exactly one
      -- term's amount, and a purse accumulates redemptions without bound. Display only.
      let grantedPoints = sum [term.amount | term <- allTerms, PassPoints.isTermGranted term.status]
      pure . Just $
        OnePassAPI.OnePassAPIEntity
          { availablePoints = availablePoints,
            grantedPoints = grantedPoints,
            savedJourneys = savedJourneys,
            maxSavedJourneys = DOnePassJourney.maxSavedJourneys,
            maxLegsPerJourney = DOnePassJourney.maxLegsPerJourney,
            maxFarePerTicket = config.maxFarePerTicket,
            maxTicketsPerBooking = config.maxTicketsPerBooking,
            applicableVehicleTypes = config.applicableVehicleTypes
          }

-- ---------------------------------------------------------------------------
-- Saved journeys
-- ---------------------------------------------------------------------------

getOnePassSavedJourneys ::
  ( Maybe (Id.Id DP.Person),
    Id.Id DM.Merchant
  ) ->
  Id.Id DPurchasedPass.PurchasedPass ->
  Environment.Flow [OnePassAPI.SavedJourneyAPIEntity]
getOnePassSavedJourneys (mbCallerPersonId, merchantId) purchasedPassId =
  authorisedPass mbCallerPersonId merchantId purchasedPassId >>= buildSavedJourneyAPIEntities

-- | Replace a rider's saved journeys.
--
-- Whole-list replacement, not per-journey CRUD: add, rename, reorder and delete are all one write,
-- so the client never has to reconcile a partial list against the server's, and two devices editing
-- cannot interleave into a list neither of them meant.
postOnePassSavedJourneys ::
  ( Maybe (Id.Id DP.Person),
    Id.Id DM.Merchant
  ) ->
  Id.Id DPurchasedPass.PurchasedPass ->
  OnePassAPI.SetSavedJourneysReq ->
  Environment.Flow APISuccess.APISuccess
postOnePassSavedJourneys (mbCallerPersonId, merchantId) purchasedPassId req = do
  purchasedPass <- authorisedPass mbCallerPersonId merchantId purchasedPassId
  -- Only a purse has journeys to book; on any other pass this list would never be read.
  onePassConfigForPass purchasedPass
    >>= flip unless (throwError (InvalidRequest "This pass does not support saved journeys")) . isJust
  journeys <- either (throwError . InvalidRequest) pure (DOnePassJourney.validateSavedJourneys (map toSavedJourney req.journeys))
  QPurchasedPass.updateSavedJourneysById (Just journeys) purchasedPassId
  pure APISuccess.Success
  where
    -- The request is camelCase like the rest of this API; the stored jsonb keeps its own encoding,
    -- so rows written before this mapping existed stay readable.
    toSavedJourney :: OnePassAPI.SavedJourneyReq -> DOnePassJourney.SavedJourney
    toSavedJourney journey =
      DOnePassJourney.SavedJourney
        { id = journey.id,
          label = journey.label,
          legs = map toSavedJourneyLeg journey.legs
        }

    toSavedJourneyLeg :: OnePassAPI.SavedJourneyLegReq -> DOnePassJourney.SavedJourneyLeg
    toSavedJourneyLeg leg =
      DOnePassJourney.SavedJourneyLeg
        { sequenceNumber = leg.sequenceNumber,
          fromStopCode = leg.fromStopCode,
          toStopCode = leg.toStopCode,
          vehicleType = leg.vehicleType
        }

-- | Every One Pass purse the rider holds, in one call.
--
-- One entry per pass, not per term: the purse belongs to the pass, so a renewal adds a term without
-- adding a card. The term reported is the one to call @\/onePass\/book@ with -- Active in preference
-- to PreBooked -- so the client never has to work out which of several terms is current.
--
-- Deliberately narrower than 'getOnePass': the journey editor's limits and the saved journeys are
-- read once, when the rider opens a pass.
getOnePassPurses ::
  ( Maybe (Id.Id DP.Person),
    Id.Id DM.Merchant
  ) ->
  Maybe Text ->
  Maybe Text ->
  Environment.Flow [OnePassAPI.OnePassPurseAPIEntity]
getOnePassPurses (mbCallerPersonId, merchantId) mbDeviceIdParam mbImeiParam = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  let mbDeviceId = mbImeiParam <|> mbDeviceIdParam
  terms <- QPurchasedPassPayment.findAllByPersonIdAndStatuses Nothing Nothing personId PassPoints.spendableStatuses
  let ownTerms = [term | term <- terms, term.merchantId == merchantId]
      -- Active before PreBooked, then earliest start: the term the rider can spend today.
      currentTermOf purchasedPassId =
        listToMaybe $
          sortOn (\term -> (if term.status == DPurchasedPass.Active then 0 else 1 :: Int, term.startDate)) $
            [term | term <- ownTerms, term.purchasedPassId == purchasedPassId]
      currentTerms = mapMaybe currentTermOf (nub (map (.purchasedPassId) ownTerms))
  catMaybes <$> mapConcurrently (purseFor mbDeviceId) currentTerms
  where
    -- Nothing for any pass that is not a purse, which is what makes a pass absent from this list a
    -- reliable "not a One Pass" for the client.
    purseFor :: Maybe Text -> DPPP.PurchasedPassPayment -> Environment.Flow (Maybe OnePassAPI.OnePassPurseAPIEntity)
    purseFor mbDeviceId term =
      FRFSPassOverride.pointsConfigForPayment term >>= \case
        Nothing -> pure Nothing
        Just _ -> do
          purchasedPass <- QPurchasedPass.findById term.purchasedPassId >>= fromMaybeM (PurchasedPassNotFound term.purchasedPassId.getId)
          (deviceMismatch, deviceSwitchAllowed) <- DActionPass.deviceStatusFor mbDeviceId purchasedPass
          availablePoints <- fromMaybe 0 <$> PassPoints.purseAvailable term.merchantId.getId term.personId term.merchantOperatingCityId term.purchasedPassId
          allTerms <- QPurchasedPassPayment.findAllByPurchasedPassId term.purchasedPassId
          pure . Just $
            OnePassAPI.OnePassPurseAPIEntity
              { purchasedPassId = term.purchasedPassId,
                purchasedPassPaymentId = term.id,
                availablePoints = availablePoints,
                grantedPoints = sum [t.amount | t <- allTerms, PassPoints.isTermGranted t.status],
                startDate = term.startDate,
                expiryDate = term.endDate,
                status = term.status,
                deviceMismatch,
                deviceSwitchAllowed
              }

-- | A pass's saved journeys, with every distinct stop named once.
--
-- Stop names come from GIMS and are decoration: a lookup that fails leaves the name empty rather
-- than failing the list, which would hide the rider's own journeys behind a transit-data outage.
buildSavedJourneyAPIEntities ::
  DPurchasedPass.PurchasedPass ->
  Environment.Flow [OnePassAPI.SavedJourneyAPIEntity]
buildSavedJourneyAPIEntities purchasedPass = do
  let journeys = fromMaybe [] purchasedPass.savedJourneys
  if null journeys
    then pure []
    else do
      stopNames <- resolveStopNames purchasedPass (concatMap legStopCodes journeys)
      pure (map (mkJourney stopNames) journeys)
  where
    legStopCodes journey = concatMap (\leg -> [leg.fromStopCode, leg.toStopCode]) journey.legs

    mkJourney stopNames journey =
      OnePassAPI.SavedJourneyAPIEntity
        { id = journey.id,
          label = journey.label,
          legs = map (mkLeg stopNames) (DOnePassJourney.sortedLegs journey)
        }

    mkLeg stopNames leg =
      OnePassAPI.SavedJourneyLegAPIEntity
        { sequenceNumber = leg.sequenceNumber,
          fromStopCode = leg.fromStopCode,
          fromStopName = join (Map.lookup leg.fromStopCode stopNames),
          toStopCode = leg.toStopCode,
          toStopName = join (Map.lookup leg.toStopCode stopNames),
          vehicleType = leg.vehicleType
        }

resolveStopNames ::
  DPurchasedPass.PurchasedPass ->
  [Text] ->
  Environment.Flow (Map.Map Text (Maybe Text))
resolveStopNames purchasedPass stopCodes = do
  mbIntegratedBPPConfig <-
    SIBC.findMaybeIntegratedBPPConfig
      Nothing
      purchasedPass.merchantOperatingCityId
      (frfsVehicleCategoryToBecknVehicleCategory purchasedPass.vehicleType)
      DIBC.MULTIMODAL
  let stopName stopCode = case mbIntegratedBPPConfig of
        Nothing -> pure Nothing
        Just integratedBPPConfig ->
          either (const Nothing) (fmap (.name))
            <$> withTryCatch "resolveStopNames" (OTPRest.getStationByGtfsIdAndStopCode stopCode integratedBPPConfig)
  Map.fromList <$> mapConcurrently (\stopCode -> (stopCode,) <$> stopName stopCode) (nub stopCodes)

-- ---------------------------------------------------------------------------
-- Multi-leg booking
-- ---------------------------------------------------------------------------

-- | Book several legs of a journey in one call.
--
-- All of it or none of it. Every leg is searched and priced first, the whole cost is weighed against
-- the purse, and only then is anything reserved — so a selection the purse cannot cover is refused
-- while nothing has been booked. Booking the legs that happen to fit would leave a rider holding
-- tickets for legs 1 and 3 of a three-leg journey, which is worse than being told to pick fewer.
--
-- Reserving every leg up front also closes the window a per-leg flow leaves open: a concurrent
-- booking on another device cannot spend the points between leg 1 and leg 3, because they are
-- already held.
--
-- A bus leg is only bookable once its tier is known, and the tier comes from the vehicle the rider
-- boards. A bus leg with neither a vehicle number nor an explicit tier therefore cannot be priced
-- and cannot honestly be ticketed, so the call is refused naming those legs rather than guessing a
-- tier and issuing a ticket for a bus the rider may not take.
postOnePassBook ::
  ( Maybe (Id.Id DP.Person),
    Id.Id DM.Merchant
  ) ->
  OnePassAPI.OnePassMultiLegBookReq ->
  Environment.Flow OnePassAPI.OnePassMultiLegBookResp
postOnePassBook (mbPersonId, merchantId) req = do
  personId <- fromMaybeM (InvalidRequest "Invalid person id") mbPersonId
  term <- QPurchasedPassPayment.findByPrimaryKey req.purchasedPassPaymentId >>= fromMaybeM (InvalidRequest $ "Purchased pass not found: " <> req.purchasedPassPaymentId.getId)
  unless (term.personId == personId && term.merchantId == merchantId) $ throwError AccessDenied
  unless (PassPoints.isTermSpendable term.status) $ throwError (InvalidRequest "This pass is not active")
  purchasedPass <- QPurchasedPass.findById term.purchasedPassId >>= fromMaybeM (PurchasedPassNotFound term.purchasedPassId.getId)
  let mbReqDeviceId = req.imeiNumber <|> req.deviceId
  (deviceMismatch, deviceSwitchAllowed) <- DActionPass.deviceStatusFor mbReqDeviceId purchasedPass
  if deviceMismatch
    then
      pure $
        refusal
          OnePassAPI.DeviceMismatch
          Nothing
          Nothing
          []
          ( if deviceSwitchAllowed
              then "This pass is registered to a different device. Switch it to this device before booking."
              else "This pass is registered to a different device, and the device switch limit has been reached."
          )
    else do
      passId <- term.passId & fromMaybeM (InvalidRequest "This purchase is not linked to a pass")
      passRow <- CQPass.findById passId >>= fromMaybeM (InvalidRequest $ "Pass not found: " <> passId.getId)
      pointsConfig <-
        (FRFSPassOverride.entryPoints =<<) <$> FRFSPassOverride.entryForPayment term passRow
          >>= fromMaybeM (InvalidRequest "This pass cannot book a journey")
      when (null req.legs) $ throwError (InvalidRequest "Pick at least one leg")
      when (length req.legs > 1 && pointsConfig.allowMultimodal /= Just True) $
        throwError (InvalidRequest "This pass covers one leg at a time")
      merchantOperatingCity <- CQMOC.findById term.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityDoesNotExist term.merchantOperatingCityId.getId)

      let legs = sortOn (.sequenceNumber) req.legs
          unpriceable = [leg.sequenceNumber | leg <- legs, leg.vehicleType == Spec.BUS, isNothing leg.vehicleNumber, isNothing leg.serviceTier]
          unsupportedMode = [leg.sequenceNumber | leg <- legs, leg.vehicleType `notElem` pointsConfig.applicableVehicleTypes]
          overTicketCap = [leg.sequenceNumber | leg <- legs, not (FRFSPassOverride.withinQuantityCap (legQuantity leg) pointsConfig.maxTicketsPerBooking)]
          -- Answerable from the request and the pass config alone, so a selection this pass can never
          -- cover is refused before a single transit lookup or reservation.
          preflight =
            [ (OnePassAPI.VehicleNumberRequired, unpriceable, "Pick the bus for every bus leg before booking."),
              (OnePassAPI.PassNotUsable, unsupportedMode, "This pass does not cover one of the selected modes."),
              (OnePassAPI.TicketCapExceeded, overTicketCap, "This pass covers at most " <> show (fromMaybe 1 pointsConfig.maxTicketsPerBooking) <> " ticket(s) per leg.")
            ]
      case find (\(_, legSequenceNumbers, _) -> not (null legSequenceNumbers)) preflight of
        Just (reason, legSequenceNumbers, message) -> pure $ refusal reason Nothing Nothing legSequenceNumbers message
        Nothing ->
          -- One lock for the whole selection, so two devices cannot interleave two selections on one
          -- purse and both pass their own affordability check.
          Hedis.whenWithLockRedisAndReturnValue (PassInstantBook.lockKey req.purchasedPassPaymentId) 900 (bookSelection personId merchantOperatingCity passRow pointsConfig term legs) >>= \case
            Left _ -> pure $ refusal OnePassAPI.PassNotUsable Nothing Nothing [] "Another booking on this pass is still in progress."
            Right resp -> pure resp
  where
    refusal reason mbAvailable mbRequired legSequenceNumbers message =
      OnePassAPI.OnePassMultiLegBookResp
        { bookings = [],
          refusal =
            Just
              OnePassAPI.OnePassSelectionRefusal
                { reason = reason,
                  availablePoints = mbAvailable,
                  requiredPoints = mbRequired,
                  legSequenceNumbers = legSequenceNumbers,
                  message = textAsReceived message
                }
        }

    bookSelection personId merchantOperatingCity passRow pointsConfig term legs = do
      attempted <- forM legs $ \leg -> (leg,) <$> priceLeg personId merchantOperatingCity passRow pointsConfig leg
      let unpriced = [(leg.sequenceNumber, reason, message) | (leg, Left (reason, message)) <- attempted]
      case unpriced of
        ((_, reason, message) : _) ->
          -- Nothing is reserved until every leg prices, so refusing here costs the rider nothing.
          pure $ refusal reason Nothing Nothing [sequenceNumber | (sequenceNumber, _, _) <- unpriced] message
        [] -> do
          let priced = [pricedLeg | (_, Right pricedLeg) <- attempted]
              costs = [(searchId, cost) | (_, searchId, cost, _, _) <- priced]
              required = sum (map snd costs)
          PassPoints.holdForSearches term costs >>= \case
            Left (PassPoints.HoldShortOfPoints availablePoints _) ->
              pure $ refusal OnePassAPI.InsufficientPoints (Just availablePoints) (Just required) (map (.sequenceNumber) legs) "This pass does not have enough left for all the selected legs."
            Left err -> do
              logError $ "postOnePassBook: could not reserve points termId=" <> term.id.getId <> " err=" <> show err
              pure $ refusal OnePassAPI.PassNotUsable Nothing (Just required) [] "This pass could not be used right now."
            Right _ -> do
              bookings <- forM priced $ \(leg, searchId, _, quote, selections) -> confirmLeg personId term leg searchId quote selections
              case catMaybes bookings of
                -- Every leg released its own reservation on the way out, so the purse is whole; say
                -- so rather than returning an empty success the client cannot tell from one.
                [] -> pure $ refusal OnePassAPI.BookingFailed Nothing (Just required) (map (.sequenceNumber) legs) "The operator could not issue a ticket for this journey. Your points have not been spent."
                confirmed -> pure OnePassAPI.OnePassMultiLegBookResp {bookings = confirmed, refusal = Nothing}

    -- Searches a leg and picks the quote this purse fully covers, returning what it costs the purse.
    -- A Left is a refusal the caller reports as refusal.reason; either way nothing is reserved here.
    priceLeg personId merchantOperatingCity passRow pointsConfig leg = do
      let platformType = fromMaybe DIBC.MULTIMODAL req.platformType
      integratedBPPConfig <- SIBC.findIntegratedBPPConfig Nothing merchantOperatingCity.id (frfsVehicleCategoryToBecknVehicleCategory leg.vehicleType) platformType
      if FRFSPassOverride.isOndcConfig integratedBPPConfig
        then pure (Left (OnePassAPI.PassNotUsable, "This pass cannot be used with this operator."))
        else do
          mbServiceTier <- resolveLegServiceTier integratedBPPConfig passRow leg
          mbRouteCodes <-
            if leg.vehicleType == Spec.BUS
              then Just <$> FRFSUtils.stopPairRouteCodes integratedBPPConfig leg.vehicleType mbServiceTier integratedBPPConfig.merchantOperatingCityId leg.sourceStopCode leg.destinationStopCode
              else pure Nothing
          -- An unresolved bus tier is not bookable: resolveLegServiceTier can only enforce the
          -- pass's tier allow-list when it knows the tier, and pickPurseCoveredQuote's tier filter
          -- admits every quote when it is Nothing -- so a leg could be ticketed on a tier this pass
          -- does not allow.
          let mbLegRefusal
                | leg.vehicleType == Spec.BUS,
                  isNothing mbServiceTier =
                  Just (OnePassAPI.VehicleNumberRequired, "We could not tell which bus this is. Pick the bus again before booking.")
                | mbRouteCodes == Just [] =
                  Just (OnePassAPI.LegNotServiceable, "Nothing runs between the stops picked for this leg.")
                | otherwise = Nothing
          case mbLegRefusal of
            Just legRefusal -> pure (Left legRefusal)
            Nothing -> do
              let quantity = legQuantity leg
                  mbRouteCode = mbRouteCodes >>= listToMaybe
                  searchReq =
                    FRFSTicketServiceAPI.FRFSSearchAPIReq
                      { fromStationCode = leg.sourceStopCode,
                        toStationCode = leg.destinationStopCode,
                        routeCode = mbRouteCode,
                        serviceTier = mbServiceTier,
                        quantity = quantity,
                        platformType = Just integratedBPPConfig.platformType,
                        searchAsParentStops = Nothing,
                        recentLocationId = Nothing,
                        busLocationData = Nothing,
                        vehicleNumber = leg.vehicleNumber,
                        tripTime = Nothing,
                        imeiNumber = Nothing
                      }
              searchRes <- postFrfsSearch (Just personId, merchantId) (Just merchantOperatingCity.city) (Just True) (Just True) (Just integratedBPPConfig.id) (pure <$> mbServiceTier) leg.vehicleType searchReq
              case pickPurseCoveredQuote pointsConfig mbServiceTier mbRouteCode searchRes.quotes of
                Left err -> pure (Left err)
                Right quoteRes -> do
                  quote <- QFRFSQuote.findById quoteRes.quoteId >>= fromMaybeM (InvalidRequest $ "Invalid quote id: " <> quoteRes.quoteId.getId)
                  quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId quote.id
                  let selections =
                        [ FRFSTicketServiceAPI.FRFSCategorySelectionReq
                            { quoteCategoryId = quoteCategory.id,
                              quantity = if isAdult then quantity else 0,
                              seatIds = if isAdult then leg.seatIds else Nothing
                            }
                          | quoteCategory <- quoteCategories,
                            let isAdult = quoteCategory.category == ADULT
                        ]
                      -- A purse covers the whole fare, so what it pays is the quote's own total.
                      cost = quoteRes.price * fromIntegral quantity
                  pure (Right (leg, searchRes.searchId, cost, quote, selections))

    legQuantity :: OnePassAPI.OnePassLegReq -> Int
    legQuantity leg = max 1 (fromMaybe 1 leg.quantity)

    -- The bus tier comes from the vehicle the rider is boarding; metro and subway have one each.
    resolveLegServiceTier ::
      DIBC.IntegratedBPPConfig ->
      DPass.Pass ->
      OnePassAPI.OnePassLegReq ->
      Environment.Flow (Maybe Spec.ServiceTierType)
    resolveLegServiceTier integratedBPPConfig passRow leg = do
      mbFromVehicle <- case leg.vehicleNumber of
        Nothing -> pure Nothing
        Just vehicleNumber -> fmap (.service_type) <$> OTPRest.getVehicleServiceType integratedBPPConfig vehicleNumber Nothing
      let mbServiceTier = leg.serviceTier <|> mbFromVehicle
      whenJust mbServiceTier $ \serviceTier ->
        unless (null passRow.applicableVehicleServiceTiers || serviceTier `elem` passRow.applicableVehicleServiceTiers) $
          throwError (PassUnserviceableOnServiceTier (show serviceTier))
      pure mbServiceTier

    -- Pure, and the only place the confirm path decides what a purse covers, so it cannot drift
    -- from what the search path offered.
    pickPurseCoveredQuote pointsConfig mbServiceTier mbRouteCode quotes =
      let passOptions quote = filter (\option -> option.purchasedPassPaymentId == req.purchasedPassPaymentId) quote.applicablePasses
          fullyCovers quote = any (\option -> option.overriddenTotalPrice.amount <= 0) (passOptions quote)
          tierMatches quote = maybe True (\tier -> quote.serviceTierType == Just tier) mbServiceTier
          routeMatches quote = maybe True (\routeCode -> quote.routeCode == Just routeCode) mbRouteCode
          candidates = filter (\quote -> tierMatches quote && routeMatches quote) quotes
       in case filter fullyCovers candidates of
            (quote : _)
              -- Defence in depth: the cap already keeps such a quote out of applicablePasses, so one
              -- arriving here over the cap means the two disagree. Refuse rather than spend.
              | maybe False (quote.price >) pointsConfig.maxFarePerTicket ->
                Left (OnePassAPI.FareCapExceeded, "This leg costs more than this pass covers for one ticket.")
              | otherwise -> Right quote
            []
              | null candidates -> Left (OnePassAPI.LegNotServiceable, "No fare was found between the stops picked for this leg.")
              | otherwise -> Left (OnePassAPI.PassNotUsable, "This pass cannot cover this leg.")
    -- A leg that fails to confirm releases its own reservation and nothing else: the legs that did
    -- confirm are real tickets the rider holds.
    confirmLeg personId term leg searchId quote selections = do
      integratedBPPConfig <- SIBC.findIntegratedBPPConfigFromEntity quote
      withTryCatch "postOnePassBook:confirm" (postFrfsQuoteV2ConfirmUtil (Just personId, merchantId) quote selections leg.crisSdkResponse (Just True) Nothing Nothing integratedBPPConfig leg.tripId Nothing leg.vehicleNumber Nothing (Just req.purchasedPassPaymentId) True) >>= \case
        Left err -> do
          logError $ "postOnePassBook: leg " <> show leg.sequenceNumber <> " failed to confirm, releasing its reservation searchId=" <> searchId.getId <> " err=" <> show err
          void . withTryCatch "postOnePassBook:voidHold" $ PassPoints.voidHold term searchId "FRFS leg could not be confirmed"
          pure Nothing
        Right confirmRes ->
          -- The ticket exists, so this hold is legitimately spent and must NOT be voided. Swallow a
          -- status-read failure too: letting it escape would abort the remaining legs and strand
          -- their reservations on a search with no booking, which the sweep cannot see.
          withTryCatch "postOnePassBook:bookingStatus" (getFrfsBookingStatus (Just personId, merchantId) confirmRes.bookingId) >>= \case
            Right bookingStatus
              -- A provider refusal does not always throw: the shared confirm marks the booking
              -- terminal and returns its status normally. Reporting that as a booking would claim a
              -- ticket the rider does not have and leave the reservation for the sweep to find.
              | bookingStatus.status `elem` OnePass.terminalWithoutTicketStatuses -> do
                logError $ "postOnePassBook: leg " <> show leg.sequenceNumber <> " came back " <> show bookingStatus.status <> " with no ticket, releasing its reservation searchId=" <> searchId.getId
                void . withTryCatch "postOnePassBook:voidHold" $ PassPoints.voidHold term searchId "FRFS leg ended without a ticket"
                pure Nothing
              | otherwise -> pure (Just bookingStatus)
            Left err -> do
              logError $ "postOnePassBook: leg " <> show leg.sequenceNumber <> " confirmed bookingId=" <> confirmRes.bookingId.getId <> " but its status could not be read; the ticket stands err=" <> show err
              pure Nothing

-- ---------------------------------------------------------------------------
-- Shared
-- ---------------------------------------------------------------------------

-- | The caller's own pass, or 'AccessDenied'. Same check every other pass handler makes.
authorisedPass ::
  Maybe (Id.Id DP.Person) ->
  Id.Id DM.Merchant ->
  Id.Id DPurchasedPass.PurchasedPass ->
  Environment.Flow DPurchasedPass.PurchasedPass
authorisedPass mbCallerPersonId merchantId purchasedPassId = do
  personId <- mbCallerPersonId & fromMaybeM (PersonNotFound "personId")
  purchasedPass <- QPurchasedPass.findById purchasedPassId >>= fromMaybeM (PurchasedPassNotFound purchasedPassId.getId)
  unless (purchasedPass.personId == personId) $ throwError AccessDenied
  unless (purchasedPass.merchantId == merchantId) $ throwError AccessDenied
  pure purchasedPass

-- | The One Pass config of a pass, if it is one.
onePassConfigForPass ::
  DPurchasedPass.PurchasedPass ->
  Environment.Flow (Maybe FRFSPassOverride.PointsBenefitConfig)
onePassConfigForPass purchasedPass = do
  payments <- QPurchasedPassPayment.findAllByPurchasedPassId purchasedPass.id
  -- Ordered like the purse list, so the limits shown are the ones a booking will actually apply: a
  -- renewal keeps its own config snapshot, and an unordered pick can hand back an older term's.
  -- Every status stays eligible, because this answers "is this a One Pass" for an expired pass too.
  let ordered =
        sortOn
          (\payment -> (if payment.status == DPurchasedPass.Active then 0 else if PassPoints.isTermSpendable payment.status then 1 else 2 :: Int, payment.startDate))
          payments
  maybe (pure Nothing) FRFSPassOverride.pointsConfigForPayment (listToMaybe ordered)
