{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Saves one conductor-issued cash sale as a single FRFSOnboardTicket row.
-- The phone already priced and printed the ticket, so there is no booking, quote or rider.
module SharedLogic.FRFSOnboardTicket
  ( OnboardIssueResult (..),
    VoidOutcome (..),
    issueOnboardTicket,
    voidOnboardTicket,
    buildDutyPack,
    createUpiSale,
    upiSaleStatus,
    onboardUpiOrderStatusHandler,
  )
where

import qualified API.Types.UI.FRFSInternal as API
import qualified BecknV2.FRFS.Enums as Spec
import qualified BecknV2.OnDemand.Enums as Enums
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Domain.Action.UI.Registration as DReg
import qualified Domain.Types.FRFSOnboardTicket as DOnboard
import qualified Domain.Types.FRFSQuoteCategoryType as DQuoteCategoryType
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Environment (Flow)
import qualified Environment as Fields
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Payment.Interface.Types as Payment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.JourneyModule.Utils as JourneyUtils
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import qualified SharedLogic.External.Nandi.Types as Fields
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.Payment as SPayment
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.Queries.FRFSOnboardTicket as QOnboard
import qualified Storage.Queries.Person as QPerson
import qualified Tools.ActorInfo as ActorInfo
import qualified Tools.Payment as TPayment

data OnboardIssueResult
  = Saved (Id DOnboard.FRFSOnboardTicket)
  | AlreadySaved (Id DOnboard.FRFSOnboardTicket)
  | Rejected Text
  deriving (Show)

-- The lock keeps two uploads of the same txnId from both passing the dedup check.
issueOnboardTicket :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> API.OnboardSaleReq -> Flow OnboardIssueResult
issueOnboardTicket merchantId mocId sale
  | sale.quantity < 1 = pure (Rejected "Quantity must be at least 1")
  | sale.deviceFare < 0 = pure (Rejected "Fare cannot be negative")
  | otherwise =
    Hedis.withWaitAndLockRedis ("FRFS:OnboardTicket:" <> sale.clientTxnId) 60 50000 $
      QOnboard.findByClientTxnId sale.clientTxnId >>= \case
        Just existing -> pure (AlreadySaved existing.id)
        Nothing -> Saved <$> save merchantId mocId sale

save :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> API.OnboardSaleReq -> Flow (Id DOnboard.FRFSOnboardTicket)
save merchantId mocId sale = do
  mbServerTotal <- serverTotal merchantId mocId sale
  -- The passenger already paid the device fare, so a difference is flagged, never rejected.
  writeLedgerRow merchantId mocId sale mbServerTotal DOnboard.ISSUED DOnboard.CASH Nothing Nothing

serverTotal :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> API.OnboardSaleReq -> Flow (Maybe HighPrecMoney)
serverTotal merchantId mocId sale = do
  integratedBPPConfig <- SIBC.findBusIntegratedBPPConfig mocId Enums.BUS DIBC.MULTIMODAL
  fares <- FRFSUtils.getFareThroughGTFS (Id "onboard") Spec.BUS sale.serviceTier integratedBPPConfig merchantId mocId sale.routeCode sale.fromStopCode sale.toStopCode
  pure $ adultUnitFare fares <&> (* fromIntegral sale.quantity)

-- | The one place a ledger row is built, for cash and UPI alike.
writeLedgerRow ::
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  API.OnboardSaleReq ->
  Maybe HighPrecMoney ->
  DOnboard.OnboardTicketStatus ->
  DOnboard.OnboardPaymentMode ->
  Maybe Text ->
  Maybe (Id DP.Person) ->
  Flow (Id DOnboard.FRFSOnboardTicket)
writeLedgerRow merchantId mocId sale mbServerTotal status paymentMode paymentReference payerPersonId = do
  now <- getCurrentTime
  let fareMismatch = maybe True (/= sale.deviceFare) mbServerTotal
  tripVerified <- isJust <$> (Hedis.get (tripAuthKey sale.conductorId sale.tripId) :: Flow (Maybe Bool))
  ticketId <- generateGUID
  QOnboard.create
    DOnboard.FRFSOnboardTicket
      { id = ticketId,
        bookingId = Nothing,
        clientTxnId = sale.clientTxnId,
        receiptNo = sale.receiptNo,
        deviceId = sale.deviceId,
        conductorId = sale.conductorId,
        driverId = sale.driverId,
        driverName = sale.driverName,
        tripId = sale.tripId,
        waybillNo = Just (fst (JourneyUtils.getWaybillNoAndTripNoFromTripId sale.tripId)),
        depotNo = sale.depotNo,
        routeCode = sale.routeCode,
        vehicleNumber = sale.vehicleNumber,
        serviceTier = sale.serviceTier,
        fromStopCode = sale.fromStopCode,
        fromStopName = sale.fromStopName,
        toStopCode = sale.toStopCode,
        toStopName = sale.toStopName,
        quantity = sale.quantity,
        deviceFare = sale.deviceFare,
        serverFare = mbServerTotal,
        fareMismatch = fareMismatch,
        packVersion = sale.packVersion,
        fromSource = sale.fromSource,
        issuedAt = sale.issuedAt,
        syncedAt = now,
        status = status,
        paymentMode = paymentMode,
        paymentReference = paymentReference,
        payerPersonId = payerPersonId,
        tripVerified = tripVerified,
        voidedAt = Nothing,
        voidFlagged = Nothing,
        voidReason = Nothing,
        merchantId = merchantId,
        merchantOperatingCityId = mocId,
        createdAt = now,
        updatedAt = now
      }
  when fareMismatch $
    logWarning $ "Onboard fare mismatch txn=" <> sale.clientTxnId <> " device=" <> show sale.deviceFare <> " server=" <> show mbServerTotal
  pure ticketId

data VoidOutcome = Voided | AlreadyVoided | VoidNotFound | VoidDenied
  deriving (Show)

voidWindowSeconds, voidGraceSeconds :: Int
voidWindowSeconds = 120
-- Covers the phone's clock drifting from the server's.
voidGraceSeconds = 60

-- | A void always applies once the sale exists: the cash is already handed back. One made after the
-- window is flagged for review instead of refused. Shares the sale's lock so an upload and a void can't race.
voidOnboardTicket :: API.OnboardVoidReq -> Flow VoidOutcome
voidOnboardTicket req =
  Hedis.withWaitAndLockRedis ("FRFS:OnboardTicket:" <> req.clientTxnId) 60 50000 $
    QOnboard.findByClientTxnId req.clientTxnId >>= \case
      Nothing -> pure VoidNotFound
      Just ticket
        | ticket.conductorId /= req.conductorId -> pure VoidDenied
        | ticket.status == DOnboard.VOIDED -> pure AlreadyVoided
        | ticket.paymentMode == DOnboard.UPI -> pure VoidDenied
        | otherwise -> do
          let late = diffUTCTime req.voidedAt ticket.issuedAt > fromIntegral (voidWindowSeconds + voidGraceSeconds)
              reason = if late then Just ("Outside void window" <> maybe "" (": " <>) req.reason) else req.reason
          QOnboard.markVoided DOnboard.VOIDED (Just req.voidedAt) (Just late) reason req.clientTxnId
          pure Voided

adultUnitFare :: [FRFSUtils.FRFSFare] -> Maybe HighPrecMoney
adultUnitFare fares = listToMaybe fares >>= \fare -> find (\c -> c.category == DQuoteCategoryType.ADULT) fare.categories <&> (.price.amount)

-- | Set when the pack is downloaded, which only happens while GIMS says the conductor is on the trip.
-- A sale uploaded later finds it and is marked verified; one without it is saved and flagged.
tripAuthKey :: Text -> Text -> Text
tripAuthKey conductorId tripId = "FRFS:OnboardTrip:" <> conductorId <> ":" <> tripId

tripAuthTtlSeconds :: Int
tripAuthTtlSeconds = 7 * 24 * 60 * 60

-- | Everything the phone needs to price offline. The server prices one stop pair per distinct stage with
-- the same function the app search uses, so the phone only looks a price up.
buildDutyPack :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> API.OnboardDutyPackReq -> Flow API.OnboardDutyPackResp
buildDutyPack merchantId mocId req = do
  now <- getCurrentTime
  integratedBPPConfig <- SIBC.findBusIntegratedBPPConfig mocId Enums.BUS DIBC.MULTIMODAL
  mbVehicle <- OTPRest.getVehicleServiceType integratedBPPConfig req.vehicleNumber Nothing
  tier <- fromMaybeM (InvalidRequest $ "Service tier not found for vehicle " <> req.vehicleNumber) (mbVehicle <&> (.service_type))
  trip <- OTPRest.getExampleTrip integratedBPPConfig req.routeId >>= fromMaybeM (InvalidRequest $ "Route not found: " <> req.routeId)
  let stops = sortOn (.stopPosition) trip.stops
      indexed = zip [0 :: Int ..] stops
      pairs =
        [ (i, j, a, b, max 0 (FRFSUtils.fareStageBetween startStage endStage (OTPRest.extractIsStageStopFromTripStop b)))
          | (i, a) <- indexed,
            (j, b) <- indexed,
            i < j,
            Just startStage <- [OTPRest.extractStageFromTripStop a],
            Just endStage <- [OTPRest.extractStageFromTripStop b]
        ]
      representatives = Map.fromListWith (\_ kept -> kept) [(stage, (a, b)) | (_, _, a, b, stage) <- pairs]
  prices <- forM (Map.toList representatives) $ \(stage, (a, b)) -> do
    fares <- FRFSUtils.getFareThroughGTFS (Id "onboard") Spec.BUS (Just tier) integratedBPPConfig merchantId mocId req.routeId a.stopCode b.stopCode
    pure (stage, adultUnitFare fares)
  let priceByStage = Map.fromList [(stage, price) | (stage, Just price) <- prices]
  Hedis.setExp (tripAuthKey req.conductorId req.tripId) True tripAuthTtlSeconds
  pure
    API.OnboardDutyPackResp
      { packVersion = show now,
        serverTime = now,
        voidWindowSeconds = voidWindowSeconds,
        tripId = req.tripId,
        routeId = req.routeId,
        serviceTier = tier,
        stops = [API.OnboardPackStop {stopCode = s.stopCode, stopName = s.stopName, stage = OTPRest.extractStageFromTripStop s} | s <- stops],
        fares = [API.OnboardPackFare {fromIndex = i, toIndex = j, fare = price} | (i, j, _, _, stage) <- pairs, Just price <- [Map.lookup stage priceByStage]]
      }

-- UPI: online only. The server's fare is charged, the ledger row waits as PAYMENT_PENDING, and the
-- gateway's webhook (or a status poll) moves it to ISSUED or PAYMENT_FAILED. UPI sales cannot be voided.

createUpiSale :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> API.OnboardSaleReq -> Flow API.UpiSaleResp
createUpiSale merchantId mocId sale = do
  when (sale.quantity < 1) $ throwError (InvalidRequest "Quantity must be at least 1")
  Hedis.withWaitAndLockRedis ("FRFS:OnboardTicket:" <> sale.clientTxnId) 60 50000 $
    QOnboard.findByClientTxnId sale.clientTxnId >>= \case
      -- A retried create returns the open order instead of opening a second one.
      Just existing -> upiSaleResp existing
      Nothing -> do
        amount <- serverTotal merchantId mocId sale >>= fromMaybeM (InvalidRequest "No fare found for this journey")
        payer <- onboardPayer merchantId
        orderId :: Id DOrder.PaymentOrder <- generateGUID
        orderShortId :: ShortId DOrder.PaymentOrder <- generateShortId
        ticketId <- writeLedgerRow merchantId mocId sale (Just amount) DOnboard.PAYMENT_PENDING DOnboard.UPI (Just orderId.getId) (Just payer.id)
        customerPhone <- payer.mobileNumber & fromMaybeM (PersonFieldNotPresent "mobileNumber") >>= decrypt
        nwAddress <- asks (.nwAddress)
        let createOrderReq =
              Payment.CreateOrderReq
                { orderId = orderId.getId,
                  orderShortId = orderShortId.getShortId,
                  amount = amount,
                  customerId = payer.id.getId,
                  customerEmail = "noreply@nammayatri.in",
                  customerPhone,
                  customerFirstName = payer.firstName,
                  customerLastName = payer.lastName,
                  createMandate = Nothing,
                  mandateMaxAmount = Nothing,
                  mandateFrequency = Nothing,
                  mandateStartDate = Nothing,
                  mandateEndDate = Nothing,
                  optionsGetUpiDeepLinks = Just True,
                  metadataExpiryInMins = Nothing,
                  metadataGatewayReferenceId = Nothing,
                  webhookUrl = Just nwAddress,
                  splitSettlementDetails = Nothing,
                  basket = [],
                  paymentRules = Nothing,
                  autoRefundPostSuccess = Nothing,
                  paymentFilter = Nothing,
                  udf1 = Nothing,
                  udf2 = Nothing,
                  udf3 = Nothing
                }
            createOrderCall = TPayment.createOrder merchantId mocId Nothing DOrder.FRFSOnboardTicket (Just payer.id.getId) Nothing (Just False)
        validity <- TPayment.getPaymentOrderValidity merchantId mocId Nothing DOrder.FRFSOnboardTicket
        isTestTransaction <- asks (.isMetroTestTransaction)
        mbResp <-
          ActorInfo.withRequestIdActorInfo $
            DPayment.createOrderService (cast merchantId) (Just $ cast mocId) (cast payer.id) validity Nothing DOrder.FRFSOnboardTicket isTestTransaction createOrderReq createOrderCall Nothing False (Just ticketId.getId) False
        let links = mbResp >>= (.payment_links)
        pure
          API.UpiSaleResp
            { clientTxnId = sale.clientTxnId,
              ticketId = ticketId.getId,
              status = show DOnboard.PAYMENT_PENDING,
              amount = amount,
              paymentOrderId = Just orderId.getId,
              upiDeepLink = links >>= (.deep_link),
              paymentWebLink = links >>= (.web) <&> showBaseUrl
            }

-- | Polled by the phone while the passenger pays. Asks the gateway too, so a late webhook doesn't keep
-- the conductor waiting.
upiSaleStatus :: Id DM.Merchant -> API.UpiSaleStatusReq -> Flow API.UpiSaleResp
upiSaleStatus merchantId req = do
  ticket <- QOnboard.findByClientTxnId req.clientTxnId >>= fromMaybeM (InvalidRequest "Sale not found")
  unless (ticket.conductorId == req.conductorId) $ throwError (InvalidRequest "Sale belongs to another conductor")
  when (ticket.status `elem` [DOnboard.PAYMENT_PENDING, DOnboard.PAYMENT_FAILED]) $
    whenJust ((,) <$> ticket.paymentReference <*> ticket.payerPersonId) $ \(orderId, payerId) ->
      QPaymentOrder.findById (Id orderId) >>= mapM_ \order ->
        void . withTryCatch "onboard:upiSaleStatus:sync" . ActorInfo.withRequestIdActorInfo $
          SPayment.syncOrderStatus (onboardUpiOrderStatusHandler order.id) merchantId payerId order
  QOnboard.findByClientTxnId req.clientTxnId >>= fromMaybeM (InvalidRequest "Sale not found") >>= upiSaleResp

upiSaleResp :: DOnboard.FRFSOnboardTicket -> Flow API.UpiSaleResp
upiSaleResp ticket = do
  mbOrder <- maybe (pure Nothing) (QPaymentOrder.findById . Id) ticket.paymentReference
  let links = mbOrder <&> (.paymentLinks)
      pending = ticket.status == DOnboard.PAYMENT_PENDING
  pure
    API.UpiSaleResp
      { clientTxnId = ticket.clientTxnId,
        ticketId = ticket.id.getId,
        status = show ticket.status,
        amount = fromMaybe ticket.deviceFare ticket.serverFare,
        paymentOrderId = ticket.paymentReference,
        upiDeepLink = if pending then links >>= (.deep_link) else Nothing,
        paymentWebLink = if pending then links >>= (.web) <&> showBaseUrl else Nothing
      }

-- | Called from the payment webhook and the status poll. A success always wins: a passenger who paid
-- after a failure or expiry still gets the ticket.
onboardUpiOrderStatusHandler :: Id DOrder.PaymentOrder -> DPayment.PaymentStatusResp -> Flow (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)
onboardUpiOrderStatusHandler orderId paymentStatusResp = do
  status <- DPayment.getTransactionStatus paymentStatusResp
  QOnboard.findByPaymentReference (Just orderId.getId) >>= \case
    Nothing -> pure (DPayment.FulfillmentPending, Nothing, Nothing)
    Just ticket
      | status == Payment.CHARGED -> do
        unless (ticket.status == DOnboard.ISSUED) $ QOnboard.updatePaymentStatus DOnboard.ISSUED ticket.id
        pure (DPayment.FulfillmentSucceeded, Just ticket.id.getId, Nothing)
      | status `elem` [Payment.AUTHENTICATION_FAILED, Payment.AUTHORIZATION_FAILED, Payment.JUSPAY_DECLINED, Payment.CANCELLED, Payment.CLIENT_AUTH_TOKEN_EXPIRED] -> do
        when (ticket.status == DOnboard.PAYMENT_PENDING) $ QOnboard.updatePaymentStatus DOnboard.PAYMENT_FAILED ticket.id
        pure (DPayment.FulfillmentFailed, Just ticket.id.getId, Nothing)
      | otherwise -> pure (DPayment.FulfillmentPending, Just ticket.id.getId, Nothing)

-- | Payment orders and the webhook need a rider row. Conductor sales have no rider, so one placeholder per
-- merchant pays them; its number starts with 1, which no Indian telecom issues, so it can't reach anyone.
onboardPayer :: Id DM.Merchant -> Flow DP.Person
onboardPayer merchantId = do
  personId <- DReg.createPersonWithPhoneNumber merchantId "1000000000" (Just "+91")
  QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
