{-# OPTIONS_GHC -freduction-depth=0 #-}

-- Common types and functions to break import cycles between UI.Ride, UI.Ride.EndRide, and Dashboard.Ride
module Domain.Action.UI.Ride.Common
  ( DriverRideRes (..),
    FareUISection (..),
    FareUIComponent (..),
    RideEarnings (..),
    EarningsLabels (..),
    fetchEarningsLabels,
    buildRideEarnings,
    buildBookingEarnings,
    paymentChargeBearers,
    rideDriverTaxRates,
    RideAmounts (..),
    computeRideAmounts,
    rideRefundDeduction,
    mkDriverRideRes,
    translatedTierName,
    runPassengersFor,
    fetchSharedRunPassengers,
    CallingNumberType (..),
    CallingNumberAPIEntity (..),
    ResolvedCalling (..),
    mkExoPhone,
    Stop (..),
    DeliveryPersonDetailsAPIEntity (..),
    mkLocationFromLocationMapping,
    calculateLocations,
    rentalNextAndLastStop,
    getRentalStops,
    getCurrentRentalStops,
    withRideStopsLock,
    waitForRideStopsLock,
    getRentalStopsVersion,
    setRentalStopsVersion,
    makeStop,
    getWaitingChargeInfo,
    buildDriverRideResItem,
    effectiveCallingOption,
    mayDialDirectly,
    allowsDirectCalling,
    getRiderNumbers,
    resolveCallingNumber,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Core as Fields
import BecknV2.OnDemand.FareBreakup.SubItems (FareUIComponent (..), FareUIComponentType (..), FareUISection (..), FareUISubItem (..), computeFareBreakupLines)
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import Control.Applicative ((<|>))
import Control.Monad (forM, mfilter, unless, when)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as A
import qualified Data.ByteString.Lazy as LBS
import Data.Either (fromRight)
import Data.Functor ((<&>))
import qualified Data.HashMap.Strict as HM
import Data.List (find, nub, partition)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.OpenApi (ToSchema)
import qualified Data.Scientific as Sci
import Data.Text (Text, pack)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, diffUTCTime)
import qualified Domain.Action.UI.Location as DLocUI
import qualified Domain.Action.UI.RideDetails as RD
import qualified Domain.Action.UI.RideEvidence as RideEvidence
import qualified Domain.Types as DTC
import qualified Domain.Types as DVST
import qualified Domain.Types.BapMetadata as DSM
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.CancellationDuesDetails as DCDD
import qualified Domain.Types.CancellationReason as DTCR
import qualified Domain.Types.DeliveryPersonDetails as Fields
import qualified Domain.Types.DriverGoHomeRequest as DDGR
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.Exophone as DExophone
import Domain.Types.Extra.TransporterConfig (FareBreakupNode)
import qualified Domain.Types.FareParameters as DFareParams
import Domain.Types.FarePolicy (FareChargeComponent (CustomerCancellationChargeComponent, PaymentChargePaidByCustomerComponent))
import qualified Domain.Types.FarePolicy as FarePolicyD
import qualified Domain.Types.FarePolicy.Common as DFPC
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.LocationMapping as Fields
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import Domain.Types.OnUpdate (RentalStop (..))
import qualified Domain.Types.ParcelType as DParcel
import Domain.Types.PaymentChargeBearer (PaymentChargeBearer (..))
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Rating as DRating
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideDetails as RD
import qualified Domain.Types.StopInformation as DSI
import Domain.Types.TranslationKey (TranslatedText, storedText, textAsReceived, translatedTextWithFallback)
import Domain.Types.TranslationKeys (EarningsLabel (..), TranslationKey (..))
import qualified Domain.Types.TransporterConfig as DTConf
import qualified Domain.Types.VehicleVariant as DVeh
import Environment (Flow)
import qualified Environment as Env
import GHC.Generics (Generic)
import Kernel.Beam.Functions (runInReplica)
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Maps as Maps
import qualified Kernel.External.Types as KET
import Kernel.Prelude (HasField, MonadMask, asks, finally, readMaybe, roundToIntegral, safeInit, threadDelay)
import qualified Kernel.Storage.Esqueleto as Esq
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Storage.InMem as IM
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import qualified Kernel.Types.Beckn.Domain as Domain
import Kernel.Types.CacheFlow (CacheFlow)
import Kernel.Types.Common (BaseUrl, Centesimal, Distance, EncFlow, EsqDBFlow, HighPrecMeters, Meters, Minutes, MonadFlow, Months, Seconds, convertHighPrecMetersToDistance, convertMetersToDistance)
import Kernel.Types.Confidence (Confidence)
import qualified Kernel.Types.Distance as Fields
import Kernel.Types.Id
import Kernel.Types.Price
import qualified Kernel.Types.Time as Fields
import Kernel.Utils.Common (HasFlowEnv, HasRequestId, Log, fromMaybeM, logError, logWarning, throwError, withTryCatch, type (:::))
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Domain.Types.Account as FAccount
import qualified Lib.Finance.Domain.Types.LedgerEntry as Fields
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Queries.GateInfo as QGI
import qualified Lib.Queries.SpecialLocation as QSL
import qualified Lib.Types.GateInfoExtra as DGI
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Storage.Beam.BeamFlow as LYBF
import qualified Lib.Yudhishthira.Tools.Utils as LYTU
import qualified Lib.Yudhishthira.Types as LYT
import qualified Numeric
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified SharedLogic.CancellationDues as SCD
import qualified SharedLogic.FareBreakup as SFB
import SharedLogic.FareCalculator (fareSum)
import qualified SharedLogic.FarePolicy as SFP
import SharedLogic.Finance.RideInvoice (isFinalRideOfBooking, rideFinanceInvoiceId)
import qualified SharedLogic.Finance.Wallet as FinanceWallet
import SharedLogic.ManualTollCharge (isManualTollChargeEnabled)
import qualified SharedLogic.Ride as SRide
import qualified SharedLogic.RideFootnotes as RFN
import SharedLogic.Settlement (driverTaxRates, netTaxExclusive, netTaxInclusive, netTotalTaxInclusive)
import SharedLogic.Type (BillingCategory)
import Storage.Beam.SpecialZone ()
import qualified Storage.CachedQueries.BapMetadata as CQSM
import qualified Storage.CachedQueries.Exophone as CQExophone
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.Exophone (ExophoneDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.CancellationDuesDetails as QCDD
import qualified Storage.Queries.FareParameters as SQFP
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Location as QLoc
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Rating as QR
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRD
import qualified Storage.Queries.RiderDetails as QRiderDetails
import qualified Storage.Queries.StopInformation as QSI
import Tools.DynamicLogic (getAppDynamicLogic)
import Tools.Error (GenericError (InvalidRequest), LocationMappingError (..), VehicleError (VehicleNotFound))
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify
import qualified Tools.Utils as Tools
import Prelude hiding (id)

-- DeliveryPersonDetailsAPIEntity type (match Ride.hs)
data DeliveryPersonDetailsAPIEntity = DeliveryPersonDetailsAPIEntity
  { name :: Text,
    primaryExophone :: Text
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- Stop type
-- Remove Eq from deriving clause due to missing Eq instance for DLoc.LocationAPIEntity
data Stop = Stop
  { location :: DLoc.LocationAPIEntity,
    stopInfo :: Maybe DSI.StopInformation
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data BookingType = CURRENT | ADVANCED
  deriving stock (Eq, Show, Generic, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CallingNumberType = DIRECT | ANONYMOUS
  deriving (Show, Eq, Generic, FromJSON, ToJSON, ToSchema)

data CallingNumberAPIEntity = CallingNumberAPIEntity
  { number :: Text,
    countryCode :: Maybe Text,
    numberType :: CallingNumberType
  }
  deriving (Show, Eq, Generic, FromJSON, ToJSON, ToSchema)

data ResolvedCalling = ResolvedCalling
  { riderMobileNumber :: Maybe Text,
    callingNumber :: CallingNumberAPIEntity
  }

-- DriverRideRes type (partial, add all fields as in Ride.hs)
data DriverRideRes = DriverRideRes
  { id :: Id DRide.Ride,
    shortRideId :: ShortId DRide.Ride,
    status :: DRide.RideStatus,
    fromLocation :: DLoc.LocationAPIEntity,
    toLocation :: Maybe DLoc.LocationAPIEntity,
    stops :: [Stop],
    driverName :: Text,
    driverNumber :: Maybe Text,
    vehicleVariant :: DVeh.VehicleVariant,
    pickupDropOutsideOfThreshold :: Maybe Bool,
    billingCategory :: BillingCategory,
    vehicleModel :: Text,
    vehicleColor :: Text,
    vehicleNumber :: Text,
    computedFare :: Maybe Money,
    estimatedBaseFare :: Money,
    computedFareWithCurrency :: Maybe PriceAPIEntity,
    estimatedBaseFareWithCurrency :: PriceAPIEntity,
    estimatedBaseFareWithCurrencyV2 :: PriceAPIEntity,
    estimatedDistance :: Maybe Meters,
    estimatedDistanceWithUnit :: Maybe Distance,
    driverSelectedFare :: Money,
    driverSelectedFareWithCurrency :: PriceAPIEntity,
    actualRideDistance :: HighPrecMeters,
    actualRideDistanceWithUnit :: Distance,
    rideRating :: Maybe Int,
    riderName :: Maybe Text,
    driverArrivalTime :: Maybe UTCTime,
    tripStartTime :: Maybe UTCTime,
    tripEndTime :: Maybe UTCTime,
    specialLocationTag :: Maybe Text,
    actualDuration :: Maybe Seconds,
    estimatedDuration :: Maybe Seconds,
    chargeableDistance :: Maybe Meters,
    chargeableDistanceWithUnit :: Maybe Distance,
    exoPhone :: Text,
    bapName :: Maybe Text,
    bapLogo :: Maybe BaseUrl,
    createdAt :: UTCTime,
    updatedAt :: UTCTime,
    customerExtraFee :: Maybe Money,
    customerExtraFeeWithCurrency :: Maybe PriceAPIEntity,
    disabilityTag :: Maybe Text,
    coinsRewardedOnGoldTierRide :: Maybe Int,
    requestedVehicleVariant :: DVeh.VehicleVariant,
    isOdometerReadingsRequired :: Bool,
    vehicleServiceTier :: DVST.ServiceTierType,
    vehicleServiceTierName :: TranslatedText,
    isVehicleAirConditioned :: Maybe Bool,
    vehicleCapacity :: Maybe Int,
    driverGoHomeRequestId :: Maybe (Id DDGR.DriverGoHomeRequest),
    payerVpa :: Maybe Text,
    autoPayStatus :: Maybe DI.DriverAutoPayStatus,
    customerCancellationDues :: HighPrecMoney,
    estimatedTollCharges :: Maybe HighPrecMoney,
    parkingCharge :: Maybe HighPrecMoney,
    tollCharges :: Maybe HighPrecMoney,
    tollConfidence :: Maybe Confidence,
    mustCallEndRideRequirements :: Bool,
    rideEvidenceEnabled :: Maybe Bool,
    rideEvidenceMaxFiles :: Maybe Int,
    customerCancellationDuesWithCurrency :: PriceAPIEntity,
    estimatedTollChargesWithCurrency :: Maybe PriceAPIEntity,
    parkingChargeWithCurrency :: Maybe PriceAPIEntity,
    tollChargesWithCurrency :: Maybe PriceAPIEntity,
    isFreeRide :: Maybe Bool,
    stopLocationId :: Maybe (Id DLoc.Location),
    tripCategory :: DTC.TripCategory,
    nextStopLocation :: Maybe DLoc.Location,
    lastStopLocation :: Maybe DLoc.Location,
    startOdometerReading :: Maybe DRide.OdometerReading,
    endOdometerReading :: Maybe DRide.OdometerReading,
    returnTime :: Maybe UTCTime,
    vehicleAge :: Maybe Months,
    roundTrip :: Bool,
    destinationReachedAt :: Maybe UTCTime,
    returnStartedAt :: Maybe UTCTime,
    tripScheduledAt :: UTCTime,
    isValueAddNP :: Bool,
    bookingType :: BookingType,
    isScheduled :: Bool,
    enableFrequentLocationUpdates :: Maybe Bool,
    fleetOwnerId :: Maybe Text,
    enableOtpLessRide :: Bool,
    cancellationSource :: Maybe DBCR.CancellationSource,
    cancellationReasonCode :: Maybe Text,
    cancellationAdditionalInfo :: Maybe Text,
    cancellationFaultVerdict :: Maybe Text,
    cancellationCompensation :: Maybe PriceAPIEntity,
    tipAmount :: Maybe PriceAPIEntity,
    penalityCharge :: Maybe PriceAPIEntity,
    senderDetails :: Maybe DeliveryPersonDetailsAPIEntity,
    receiverDetails :: Maybe DeliveryPersonDetailsAPIEntity,
    extraFareMitigationFlag :: Maybe Bool,
    parcelType :: Maybe DParcel.ParcelType,
    parcelQuantity :: Maybe Int,
    isInsured :: Maybe Bool,
    insuredAmount :: Maybe Text,
    isPetRide :: Bool,
    riderMobileNumber :: Maybe Text,
    callingNumber :: CallingNumberAPIEntity,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    paymentMode :: Maybe DMPM.PaymentMode,
    commissionCharges :: Maybe HighPrecMoney,
    paymentCharge :: Maybe HighPrecMoney,
    customerPaymentCharge :: Maybe HighPrecMoney,
    taxRates :: Maybe Tax.DriverTaxRates,
    discountAmount :: Maybe HighPrecMoney,
    pickupZoneGateId :: Maybe Text,
    pickupZoneGateName :: Maybe Text,
    pickupZoneGateType :: Maybe Text,
    pickupZoneEntryFeeAmount :: Maybe Double,
    specialLocationName :: Maybe Text,
    specialLocationCategory :: Maybe Text,
    isValidRide :: Maybe Bool,
    amountToCollectInCash :: Maybe HighPrecMoney,
    amountToBeSettledOnline :: Maybe HighPrecMoney,
    amountToCollectInCashWithCurrency :: Maybe PriceAPIEntity,
    amountToBeSettledOnlineWithCurrency :: Maybe PriceAPIEntity,
    offerRedemptionMessage :: Maybe TranslatedText,
    offerCustomerAmount :: Maybe HighPrecMoney,
    offerRedemptionMethod :: Maybe DOffer.DriverRedemptionMethod,
    offerFareSplitTexts :: Maybe OfferFareSplitTexts,
    rideEarnings :: Maybe RideEarnings,
    customerLanguage :: Maybe Maps.Language,
    driverCancellationNotAllowed :: Maybe Bool,
    isAutoAccepted :: Maybe Bool,
    freeWaitingTimeInMin :: Maybe Minutes,
    waitingChargePerMin :: Maybe PriceAPIEntity,
    constantWaitingCharge :: Maybe PriceAPIEntity,
    customerRating :: Maybe Centesimal,
    showRoutePerRequest :: Maybe Bool,
    enableManualArrival :: Maybe Bool,
    routeCode :: Maybe Text,
    sharedRunPassengers :: Maybe [CallBAPInternal.SharedRunPassenger],
    invoiceId ::
      Maybe Text -- finance invoice id (booking.financeInvoiceId); the client fetches the PDF on demand via /finance/invoice/pdf (kept out of the hot list path — no per-row presign)
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data OfferFareSplitTexts = OfferFareSplitTexts
  { title :: TranslatedText,
    subtitle :: TranslatedText,
    customerLabel :: TranslatedText,
    boothLabel :: TranslatedText
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

offerFareSplitTextsOf :: Notify.OfferFareSplit -> OfferFareSplitTexts
offerFareSplitTextsOf split = OfferFareSplitTexts {title = split.title, subtitle = split.subtitle, customerLabel = split.customerLabel, boothLabel = split.boothLabel}

data UiTranslationRaw
  = UiTrPlain Text
  | UiTrByKey Text (HM.HashMap Text A.Value)
  deriving stock (Show, Generic)

instance FromJSON UiTranslationRaw where
  parseJSON v = case v of
    A.String s -> pure $ UiTrPlain s
    A.Object _ -> A.withObject "UiTranslationByKey" (\o -> UiTrByKey <$> o A..: "key" <*> o A..:? "vars" A..!= HM.empty) v
    _ -> fail "uiTranslation must be string or {key, vars}"

data FareUIComponentRaw = FareUIComponentRaw
  { title :: Text,
    price :: PriceItemAPIEntity,
    uiTranslation :: Maybe UiTranslationRaw,
    section :: FareUISection,
    _type :: Maybe FareUIComponentType
  }
  deriving stock (Show, Generic)
  deriving anyclass (FromJSON)

data RideEarnings = RideEarnings
  { fareBreakup :: [FareUIComponent],
    footnotes :: [FareUIComponent]
  }
  deriving stock (Show, Generic)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

-- | The amounts 'buildEarnings' reads from a ride, or from a booking before it has a ride fare.
data EarningsInputs = EarningsInputs
  { inputFare :: HighPrecMoney,
    inputDiscount :: HighPrecMoney,
    inputCommission :: HighPrecMoney,
    inputTips :: HighPrecMoney,
    inputPaymentCharge :: HighPrecMoney,
    inputCurrency :: Currency,
    inputCityId :: Id DMOC.MerchantOperatingCity
  }

buildRideEarnings ::
  (LYBF.BeamFlow m r) =>
  KET.Language ->
  EarningsLabels ->
  DRB.Booking ->
  DRide.Ride ->
  DFareParams.FareParameters ->
  Maybe DFareParams.FareParameters ->
  Maybe DCDD.CancellationDuesDetails ->
  Bool ->
  Bool ->
  Maybe [FareBreakupNode] ->
  Maybe Tax.DriverTaxRates ->
  Maybe Minutes ->
  m RideEarnings
buildRideEarnings lang labels booking ride estimatedFareParam finalFareParam mbCancellationDues customerBearsCharge driverBearsCharge mbFarePaidSubItemsConfig mbTaxRates mbFreeWaitingTime = do
  let inputs =
        EarningsInputs
          { inputFare = fromMaybe booking.estimatedFare ride.fare,
            inputDiscount = if ride.status == DRide.CANCELLED then 0 else fromMaybe 0 ride.discountAmount,
            inputCommission = fromMaybe 0 ride.commission + fromMaybe 0 ride.cancellationDuesCommission,
            inputTips = fromMaybe 0 ride.tipAmount,
            inputPaymentCharge = fromMaybe 0 ride.paymentCharge,
            inputCurrency = ride.currency,
            inputCityId = ride.merchantOperatingCityId
          }
  fareBreakupItems <- buildEarnings lang labels inputs estimatedFareParam finalFareParam mbCancellationDues customerBearsCharge driverBearsCharge mbFarePaidSubItemsConfig mbTaxRates
  footnoteItems <- buildFootnotes lang booking ride estimatedFareParam finalFareParam mbFreeWaitingTime
  pure RideEarnings {fareBreakup = fareBreakupItems, footnotes = footnoteItems}

-- | What the settled refunds of a ride took from its owner's wallet, after the commission they gave back.
-- A completed ride counts every refund entry of its booking; a cancelled ride that earned a cancellation fee counts the fee's.
rideRefundDeduction :: (LYBF.BeamFlow m r) => DRide.Ride -> DRB.Booking -> m HighPrecMoney
rideRefundDeduction ride booking
  | not (maybe False DMPM.isOnlinePaymentInstrument booking.paymentInstrument) = pure 0
  | otherwise = case ride.status of
    DRide.COMPLETED -> ownerRefundDeduction FinanceWallet.walletRefundRefs ride booking
    DRide.CANCELLED | isJust ride.cancellationChargesOnCancel -> ownerRefundDeduction FinanceWallet.walletCancellationRefundRefs ride booking
    _ -> pure 0

ownerRefundDeduction :: (LYBF.BeamFlow m r) => [Text] -> DRide.Ride -> DRB.Booking -> m HighPrecMoney
ownerRefundDeduction refundRefs ride booking = do
  refundEntries <- filter (not . FinanceWallet.isUnsettledRefund) <$> QLedgerExtra.findByReferenceIn refundRefs booking.id.getId
  if null refundEntries
    then pure 0
    else do
      mbFinanceFleetOwnerId <- QFDA.resolveFinanceFleetOwner ride.driverId ride.fleetOwnerId
      let (ownerType, ownerId) = maybe (FAccount.DRIVER, ride.driverId.getId) (\financeFleetOwnerId -> (FAccount.FLEET_OWNER, financeFleetOwnerId.getId)) mbFinanceFleetOwnerId
      mbOwnerAccount <- FinanceWallet.getWalletAccountByOwner ownerType ownerId
      pure $ case mbOwnerAccount of
        Just ownerAccount -> max 0 $ sum [entry.amount | entry <- refundEntries, entry.fromAccountId == ownerAccount.id] - sum [entry.amount | entry <- refundEntries, entry.toAccountId == ownerAccount.id]
        Nothing -> 0

-- | The fare breakup of a booking alone, from its estimated fare params, as if its ride had no final fare yet.
buildBookingEarnings ::
  (LYBF.BeamFlow m r) =>
  KET.Language ->
  EarningsLabels ->
  DRB.Booking ->
  Maybe [FareBreakupNode] ->
  Maybe Tax.DriverTaxRates ->
  m RideEarnings
buildBookingEarnings lang labels booking mbFarePaidSubItemsConfig mbTaxRates = do
  let (customerBearsCharge, driverBearsCharge) = paymentChargeBearers booking.paymentChargeBearer
      inputs =
        EarningsInputs
          { inputFare = booking.estimatedFare,
            inputDiscount = fromMaybe 0 booking.discountAmount,
            inputCommission = fromMaybe 0 booking.commission + fromMaybe 0 booking.cancellationDuesCommission,
            inputTips = 0,
            inputPaymentCharge = fromMaybe 0 booking.paymentCharge,
            inputCurrency = booking.currency,
            inputCityId = booking.merchantOperatingCityId
          }
  fareBreakupItems <- buildEarnings lang labels inputs booking.fareParams Nothing Nothing customerBearsCharge driverBearsCharge mbFarePaidSubItemsConfig mbTaxRates
  pure RideEarnings {fareBreakup = fareBreakupItems, footnotes = []}

-- | The fare breakup items shared by 'buildRideEarnings' and 'buildBookingEarnings'.
buildEarnings ::
  (LYBF.BeamFlow m r) =>
  KET.Language ->
  EarningsLabels ->
  EarningsInputs ->
  DFareParams.FareParameters ->
  Maybe DFareParams.FareParameters ->
  Maybe DCDD.CancellationDuesDetails ->
  Bool ->
  Bool ->
  Maybe [FareBreakupNode] ->
  Maybe Tax.DriverTaxRates ->
  m [FareUIComponent]
buildEarnings lang labels inputs estimatedFareParam finalFareParam mbCancellationDues customerBearsCharge driverBearsCharge mbFarePaidSubItemsConfig mbTaxRates = do
  let paymentChargeGross = maybe inputs.inputPaymentCharge (\dues -> fromMaybe 0 dues.paymentCharge + Tax.taxTotal dues.paymentChargeTaxBreakup) mbCancellationDues
      customerPaymentCharge = if customerBearsCharge then paymentChargeGross else 0
      fare = maybe inputs.inputFare (\dues -> dues.cancellationAmount + customerPaymentCharge) mbCancellationDues
      discount = inputs.inputDiscount
      commission = maybe inputs.inputCommission (fromMaybe 0 . (.cancellationCommission)) mbCancellationDues
      tips = inputs.inputTips
      cur = inputs.inputCurrency
      amountPaidByCustomer = case mbFarePaidSubItemsConfig of
        Just _ -> fare - discount
        -- NOTE: This Nothing case can be removed once all cities have the fare breakup config, post UI release.
        Nothing -> fare - (if customerBearsCharge then paymentChargeGross else 0) - discount
      EarningsLabels {lblAmountPaid, lblDiscount, lblTips, lblCommission, lblFare, lblAirportConvenienceFee, lblServiceCharge, lblPaymentCharge, lblPaymentChargePaid, lblTollCharges} = labels
      cancellationDues =
        fromMaybe 0 $
          case finalFareParam of
            Just fareParams -> fareParams.customerCancellationDues
            Nothing -> estimatedFareParam.customerCancellationDues
      airportConvenienceFee =
        fromMaybe (fromMaybe 0 estimatedFareParam.airportConvenienceFee) (finalFareParam >>= (.airportConvenienceFee))
      serviceCharge =
        fromMaybe (fromMaybe 0 estimatedFareParam.serviceCharge) (finalFareParam >>= (.serviceCharge))
      -- A completed ride always has final fare params, and their toll is what the fare contains, so a missing final toll is zero and not the estimate.
      tollAmount =
        fromMaybe 0 (fromMaybe estimatedFareParam finalFareParam).tollCharges
      chargedFareParams = fromMaybe estimatedFareParam finalFareParam
      taxDeduction
        | fromMaybe False chargedFareParams.isVatTaxType = 0
        | Just dues <- mbCancellationDues = fromMaybe 0 dues.cancellationFeeTax
        | otherwise = sum (map (fromMaybe 0) ([chargedFareParams.govtCharges, chargedFareParams.tollFareTax] <> if SL.edcCollectsParking chargedFareParams.fareSettlementType then [] else [chargedFareParams.parkingChargeTax, chargedFareParams.airportEntryFeeTax]))
  let mkComp key componentType mbLabel value rowSubItems =
        if value > 0
          then
            Just
              FareUIComponent
                { title = key,
                  price = PriceItemAPIEntity (HighPrecMoneyItem value) cur,
                  uiTranslation = fillTaxRates <$> mbLabel,
                  section = FareBreakup,
                  _type = componentType,
                  subItems = rowSubItems
                }
          else Nothing
      rateText (cfg :: Tax.TaxConfig) = let (whole, tenth) = (round (cfg.tax * 10) :: Int) `divMod` 10 in pack (show whole) <> (if tenth == 0 then "" else "." <> pack (show tenth))
      rateOf mbCfg = rateText <$> mfilter (\cfg -> cfg.tax > 0) mbCfg
      paymentChargeTax = mbTaxRates >>= \r -> r.riderPayable.paymentCharge <|> r.driverDeductible.paymentCharge
      commissionTax = mbTaxRates >>= \r -> r.driverDeductible.commission
      placeholderRates =
        [ ("rideFareTaxRate", mbTaxRates >>= \r -> r.riderPayable.rideFare),
          ("tollTaxRate", mbTaxRates >>= \r -> r.riderPayable.toll),
          ("parkingTaxRate", mbTaxRates >>= \r -> r.riderPayable.parking),
          ("cancellationTaxRate", mbTaxRates >>= \r -> r.riderPayable.cancellationFee),
          ("paymentChargeTaxRate", paymentChargeTax),
          ("commissionTaxRate", commissionTax)
        ]
      fillTaxRates label = foldr (\(name, mbCfg) acc -> T.replace ("{#" <> name <> "#}") (maybe "0" rateText mbCfg) acc) label placeholderRates
      taxInclusiveLabel key fallback mbCfg =
        if isJust (rateOf mbCfg)
          then (<|> fallback) <$> resolveLabel inputs.inputCityId lang key
          else pure fallback
      mkConfiguredSubItem line = do
        label <- fmap fillTaxRates <$> resolveConfiguredLabel inputs.inputCityId lang line.key
        kids <- mapM mkConfiguredSubItem line.subItems
        let lineType = if line.amount < 0 then Deduction else Earning
        pure FareUISubItem {title = line.key, price = PriceItemAPIEntity (HighPrecMoneyItem (abs line.amount)) cur, uiTranslation = label, _type = lineType, subItems = kids}
      chargeBorneByDriver = customerBearsCharge || driverBearsCharge
  taxLabel <- resolveLabel inputs.inputCityId lang Tax
  commissionLabel <- taxInclusiveLabel CommissionInclTax lblCommission commissionTax
  paymentChargeLabel <- taxInclusiveLabel PaymentChargeInclTax lblPaymentCharge paymentChargeTax
  farePaidComponentSubItems <-
    mapM mkConfiguredSubItem $
      case mbCancellationDues of
        Just dues -> computeFareBreakupLines (fromMaybe [] mbFarePaidSubItemsConfig) (Map.fromList [(CustomerCancellationChargeComponent, dues.cancellationAmount), (PaymentChargePaidByCustomerComponent, customerPaymentCharge)])
        Nothing -> SFB.computeFareBreakup (fromMaybe [] mbFarePaidSubItemsConfig) (fromMaybe estimatedFareParam finalFareParam)
  buyerDiscountLabel <- resolveLabel inputs.inputCityId lang BuyerDiscount
  let farePaidSubItems =
        farePaidComponentSubItems
          <> [ FareUISubItem {title = "BUYER_DISCOUNT", price = PriceItemAPIEntity (HighPrecMoneyItem discount) cur, uiTranslation = buyerDiscountLabel <|> lblDiscount, _type = Deduction, subItems = []}
               | isJust mbFarePaidSubItemsConfig,
                 isNothing mbCancellationDues,
                 discount > 0
             ]
  let fareBreakupItems =
        catMaybes $
          [ mkComp "FARE_PAID_BY_CUSTOMER" Earning lblAmountPaid amountPaidByCustomer farePaidSubItems,
            mkComp "DISCOUNT" Earning lblDiscount discount [],
            mkComp "TIPS" Earning lblTips tips [],
            mkComp "COMMISSION" Deduction commissionLabel commission [],
            mkComp "TAX" Deduction taxLabel taxDeduction [],
            mkComp "PAYMENT_CHARGE" Deduction paymentChargeLabel (if chargeBorneByDriver then paymentChargeGross else 0) []
          ]
            -- NOTE: Backward compatibility for cities without customerPayableFareBreakupSubItemsConfig: these
            -- charges stay top-level Additions, as before. Remove them, and the Nothing case of
            -- amountPaidByCustomer, once the frontend is live and the config is added for all cities.
            <> if isJust mbFarePaidSubItemsConfig
              then []
              else
                [ mkComp "PAYMENT_CHARGE_PAID_BY_CUSTOMER" Earning lblPaymentChargePaid customerPaymentCharge [],
                  mkComp "CUSTOMER_CANCELLATION_CHARGE" Earning lblFare cancellationDues [],
                  mkComp "AIRPORT_CONVENIENCE_FEE" Earning lblAirportConvenienceFee airportConvenienceFee [],
                  mkComp "SERVICE_CHARGE" Earning lblServiceCharge serviceCharge [],
                  mkComp "TOLL_CHARGES" Earning (Just (fromMaybe "Toll charges (included in fare)" lblTollCharges)) tollAmount []
                ]
  pure fareBreakupItems

buildFootnotes ::
  (LYBF.BeamFlow m r) =>
  KET.Language ->
  DRB.Booking ->
  DRide.Ride ->
  DFareParams.FareParameters ->
  Maybe DFareParams.FareParameters ->
  Maybe Minutes ->
  m [FareUIComponent]
buildFootnotes lang booking ride estimatedFareParams finalFareParams mbFreeWaitingTime = do
  (logics, _mbVersion) <- getAppDynamicLogic (cast ride.merchantOperatingCityId) LYT.RIDE_FOOTNOTES_DISPLAY ride.createdAt Nothing Nothing
  if null logics || ride.status == DRide.CANCELLED
    then pure []
    else do
      let waitingTimeSeconds = case (ride.tripStartTime, ride.driverArrivalTime) of
            (Just startT, Just arrivalT) -> Just (round (diffUTCTime startT arrivalT))
            _ -> Nothing
          logicInput =
            RFN.RideFootnotesLogicInput
              { ride = ride,
                booking = booking,
                rideFareParams = finalFareParams,
                bookingFareParams = estimatedFareParams,
                waitingTimeSeconds = waitingTimeSeconds,
                waitingTimeWithUnits =
                  ( \secs ->
                      let tenthsOfHour = round (fromIntegral secs / 360 :: Double) :: Int
                       in if secs < 60
                            then pack (show secs) <> " sec"
                            else
                              if secs < 3600
                                then pack (show (round (fromIntegral secs / 60 :: Double) :: Int)) <> " min"
                                else pack (show (tenthsOfHour `div` 10)) <> (if tenthsOfHour `mod` 10 == 0 then "" else "." <> pack (show (tenthsOfHour `mod` 10))) <> " hr"
                  )
                    <$> waitingTimeSeconds,
                freeWaitingTimeMinutes = (.getMinutes) <$> mbFreeWaitingTime,
                extraDistanceWithUnits =
                  ( \extra ->
                      let tenthsOfKm = round (fromIntegral extra / 100 :: Double) :: Int
                       in if extra < 1000
                            then pack (show extra) <> " m"
                            else pack (show (tenthsOfKm `div` 10)) <> (if tenthsOfKm `mod` 10 == 0 then "" else "." <> pack (show (tenthsOfKm `mod` 10))) <> " km"
                  )
                    <$> mfilter (> 0) ((\chargeable estimated -> chargeable.getMeters - estimated.getMeters) <$> ride.chargeableDistance <*> booking.estimatedDistance),
                language = pack (show lang)
              }
      resp <- LYTU.runLogics logics logicInput
      let rawValues = case A.fromJSON resp.result :: A.Result [A.Value] of
            A.Success vs -> vs
            A.Error _ -> [resp.result]
          rawItems = mapMaybe (A.parseMaybe A.parseJSON) rawValues
      if null rawItems
        then pure []
        else do
          let allKeys = nub $
                flip concatMap rawItems $ \raw -> case raw.uiTranslation of
                  Just (UiTrByKey k _) -> [k]
                  Nothing -> [raw.title]
                  _ -> []
          texts <- forM allKeys $ \k -> fmap (k,) . storedText <$> CQTranslations.findTextByKey (Just ride.merchantOperatingCityId) lang (Untyped_Key k)
          let txMap = HM.fromList (catMaybes texts)
          pure $ mapMaybe (resolveRawComponent txMap) rawItems

resolveRawComponent :: HM.HashMap Text Text -> FareUIComponentRaw -> Maybe FareUIComponent
resolveRawComponent txMap raw =
  let ui = resolveUiTranslationFromMap txMap raw.title raw.uiTranslation
   in if maybe False (T.isInfixOf "{{") ui || roundItemAmount raw.price.amount == 0
        then Nothing
        else
          Just
            FareUIComponent
              { title = raw.title,
                price = raw.price,
                uiTranslation = ui,
                section = raw.section,
                _type = fromMaybe Info raw._type,
                subItems = []
              }

resolveUiTranslationFromMap :: HM.HashMap Text Text -> Text -> Maybe UiTranslationRaw -> Maybe Text
resolveUiTranslationFromMap txMap titleKey = \case
  Just (UiTrPlain s) -> Just s
  Just (UiTrByKey k vs) ->
    let template = fromMaybe k (HM.lookup k txMap)
     in Just (substituteVars template vs)
  Nothing -> HM.lookup titleKey txMap

substituteVars :: Text -> HM.HashMap Text A.Value -> Text
substituteVars = HM.foldrWithKey (\k v acc -> T.replace ("{{" <> k <> "}}") (valueToText v) acc)

valueToText :: A.Value -> Text
valueToText = \case
  A.String s -> s
  A.Number n -> case Sci.floatingOrInteger n of
    Right (i :: Integer) -> T.pack (show i)
    Left (d :: Double) -> T.pack (Numeric.showFFloat (Just 2) d "")
  A.Bool b -> if b then "true" else "false"
  A.Null -> ""
  other -> TE.decodeUtf8 . LBS.toStrict $ A.encode other

resolveLabel ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  KET.Language ->
  EarningsLabel ->
  m (Maybe Text)
resolveLabel merchantOpCityId lang key = storedText <$> CQTranslations.findTextByKey (Just merchantOpCityId) lang (Earnings_Label key)

-- | A configured fare-breakup sub-item key is a name the transporter config holds, so its
-- label is read as an untyped key ('Untyped_Key').
resolveConfiguredLabel ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  KET.Language ->
  Text ->
  m (Maybe Text)
resolveConfiguredLabel merchantOpCityId lang key = storedText <$> CQTranslations.findTextByKey (Just merchantOpCityId) lang (Untyped_Key key)

data EarningsLabels = EarningsLabels
  { lblAmountPaid :: Maybe Text,
    lblDiscount :: Maybe Text,
    lblTips :: Maybe Text,
    lblCommission :: Maybe Text,
    lblNetEarnings :: Maybe Text,
    lblFare :: Maybe Text,
    lblAirportConvenienceFee :: Maybe Text,
    lblServiceCharge :: Maybe Text,
    lblPaymentCharge :: Maybe Text,
    lblPaymentChargeVat :: Maybe Text,
    lblPaymentChargePaid :: Maybe Text,
    lblTollCharges :: Maybe Text
  }

fetchEarningsLabels ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  KET.Language ->
  m EarningsLabels
fetchEarningsLabels merchantOpCityId lang =
  EarningsLabels
    -- TODO MAKE THIS AMOUNT PAID BY CUST TO KEEP IT BACKWARD COMPATIBLE.. WE WILL CHANGBE IN DB.
    <$> label FarePaidByCustomer
    <*> label Discount
    <*> label Tips
    <*> label Commission
    <*> label NetDriverEarnings
    <*> label Fare
    <*> label AirportConvenienceFee
    <*> label ServiceCharge
    <*> label PaymentCharge
    <*> label PaymentChargeVat
    <*> label PaymentChargePaidByCustomer
    <*> label TollCharges
  where
    label = resolveLabel merchantOpCityId lang

mkExoPhone :: Maybe DExophone.Exophone -> DRB.Booking -> Text
mkExoPhone mbExophone booking =
  maybe
    booking.primaryExophone
    (\exophone -> if not exophone.isPrimaryDown then exophone.primaryPhone else exophone.backupPhone)
    mbExophone

fixedPriceOfferMessage :: (CacheFlow m r, EsqDBFlow m r) => KET.Language -> DRB.Booking -> DRide.Ride -> m (Maybe TranslatedText)
fixedPriceOfferMessage language booking ride
  | isJust booking.fixedPriceIncludedCharges && ride.status == DRide.COMPLETED && maybe False (> 0) ride.discountAmount = do
    let mbOfferMessage = (ride.offerDriverMessages >>= decodeMessages) >>= \messages -> Map.lookup (pack (show language)) messages <|> Map.lookup (pack (show KET.ENGLISH)) messages
    Just <$> maybe (translatedTextWithFallback (defaultMessage redemptionMethod) <$> CQTranslations.findTextByKey (Just ride.merchantOperatingCityId) language (OfferRedemption_Message redemptionMethod)) (pure . textAsReceived) mbOfferMessage
  | otherwise = pure Nothing
  where
    redemptionMethod = fromMaybe DOffer.MANUAL_REDEMPTION booking.fixedPriceRedemptionMethod
    defaultMessage = \case
      DOffer.CREDIT_TO_WALLET -> "Offer amount will be added to your wallet"
      DOffer.MANUAL_REDEMPTION -> "Offer amount will be paid to you separately"
    decodeMessages :: A.Value -> Maybe (Map.Map Text Text)
    decodeMessages = A.parseMaybe A.parseJSON

-- | The booking's tier name in the reader's language; with no language, or in a special zone (whose own tier name ops typed), the stored name.
translatedTierName :: (CacheFlow m r, EsqDBFlow m r) => Maybe KET.Language -> DRB.Booking -> m TranslatedText
translatedTierName mbLanguage booking = case mbLanguage of
  Just language | fromMaybe SL.Default booking.area == SL.Default -> translatedTextWithFallback booking.vehicleServiceTierName <$> CQTranslations.findTextByKey (Just booking.merchantOperatingCityId) language (ServiceTier_Name booking.vehicleServiceTier)
  _ -> pure (textAsReceived booking.vehicleServiceTierName)

-- | Whether the customer, and whether the driver, bears the payment charge of a ride or booking.
paymentChargeBearers :: Maybe Text -> (Bool, Bool)
paymentChargeBearers mbBearer =
  let bearer = (mbBearer >>= (readMaybe . T.unpack)) :: Maybe PaymentChargeBearer
   in (bearer == Just PAYMENT_CUSTOMER, bearer == Just PAYMENT_DRIVER)

-- | The tax rates shown to the driver: the booking's own, else the ones its fare policy and city set.
rideDriverTaxRates :: DRB.Booking -> Maybe FarePolicyD.FullFarePolicy -> Maybe DTConf.TransporterConfig -> Maybe Tax.DriverTaxRates
rideDriverTaxRates booking mbFullFarePolicy mbTransporterConfig =
  booking.taxRates <|> ((\tc -> driverTaxRates tc (mbFullFarePolicy >>= (.rideTaxConfig)) (mbFullFarePolicy >>= (.tollTaxConfig)) (mbFullFarePolicy >>= (.parkingTaxConfig)) (mbFullFarePolicy >>= (.commissionTaxConfig)) booking.paymentChargeDetails) <$> mbTransporterConfig)

-- | A ride's driver-side amounts as the driver app shows them, before rounding: the net fare at booking and after
-- the ride, the driver's compensation for a cancelled ride, and how much is collected in cash or settled online.
data RideAmounts = RideAmounts
  { estimatedBaseFareGross :: HighPrecMoney,
    estimatedBaseFareNet :: HighPrecMoney,
    computedFareGross :: Maybe HighPrecMoney,
    computedFareNet :: Maybe HighPrecMoney,
    cancellationCompensationGross :: Maybe HighPrecMoney,
    cancellationCompensationNet :: Maybe HighPrecMoney,
    mbAmountToCollectInCash :: Maybe HighPrecMoney,
    mbAmountToBeSettledOnline :: Maybe HighPrecMoney
  }

computeRideAmounts :: Maybe DFareParams.FareParameters -> Maybe DCDD.CancellationDuesDetails -> DRB.Booking -> DRide.Ride -> RideAmounts
computeRideAmounts finalFareParams mbCancellationDuesDetails booking ride =
  RideAmounts {estimatedBaseFareGross, estimatedBaseFareNet, computedFareGross, computedFareNet, cancellationCompensationGross, cancellationCompensationNet, mbAmountToCollectInCash, mbAmountToBeSettledOnline}
  where
    estimatedFareParams = booking.fareParams
    taxRegime = if fromMaybe False estimatedFareParams.isVatTaxType then Tax.VAT else Tax.GST
    (customerBearsCharge, _) = paymentChargeBearers ride.paymentChargeBearer
    ridePaymentCharge = fromMaybe 0 ride.paymentCharge
    quoteTimeCharge = fromMaybe 0 estimatedFareParams.paymentProcessingFee + fromMaybe 0 estimatedFareParams.paymentProcessingFeeTax
    componentTaxOf fp = sum (map (fromMaybe 0) ([fp.govtCharges, fp.tollFareTax, fp.cancellationDuesTax] <> if edcCollectsParking then [] else [fp.parkingChargeTax, fp.airportEntryFeeTax]))
    rideTipsAmount = fromMaybe 0 ride.tipAmount
    edcCollectsParking = SL.edcCollectsParking booking.fareSettlementType
    estimatedBaseFareGross = fareSum estimatedFareParams Nothing
    estimatedBaseFareNet = netTotalTaxInclusive taxRegime (Just (fromMaybe 0 booking.commission + fromMaybe 0 booking.cancellationDuesCommission)) booking.paymentCharge (booking.paymentChargeBearer >>= (readMaybe . T.unpack)) (componentTaxOf estimatedFareParams) (estimatedBaseFareGross - (if customerBearsCharge then quoteTimeCharge else 0))
    chargedFareParams = fromMaybe estimatedFareParams finalFareParams
    computedFareGross = (+ rideTipsAmount) <$> ride.fare
    computedFareNet = (\fareAmt -> netTotalTaxInclusive taxRegime (Just (fromMaybe 0 ride.commission + fromMaybe 0 ride.cancellationDuesCommission)) ride.paymentCharge (ride.paymentChargeBearer >>= (readMaybe . T.unpack)) (componentTaxOf chargedFareParams) (fareAmt - (if customerBearsCharge then ridePaymentCharge else 0)) + rideTipsAmount) <$> ride.fare
    cancellationCompensationGross = ride.cancellationChargesOnCancel
    cancellationCompensationNet = netTaxInclusive (mfilter (const (isJust (mbCancellationDuesDetails >>= (.paymentCharge)))) booking.paymentChargeDetails) taxRegime (mbCancellationDuesDetails >>= (.cancellationFeeTax)) (mbCancellationDuesDetails >>= (.cancellationCommission)) <$> cancellationCompensationGross
    isCancelled = ride.status == DRide.CANCELLED
    cancelledRideAmount = max 0 (fromMaybe 0 cancellationCompensationNet)
    -- See `amount*` semantics matrix (Cash / Online / booth EDC):
    --   amountToCollectInCash   : Cash            -> FinalFare - Offer (commission included)
    --                             Online          -> Nothing
    --                             Booth EDC       -> FinalFare - Commission (residual the driver
    --                                                still collects in cash; FullPayment settles
    --                                                fully online)
    --                             Booth ParkingOnly -> FinalFare - Offer (commission NOT collected
    --                                                at the booth for this type, so it's still owed
    --                                                in cash, same as the plain Cash case; it's
    --                                                recovered separately via wallet debit, not
    --                                                clawed back here — see
    --                                                `commissionAlreadyCollectedAtBooth` in
    --                                                EndRide/Internal.hs)
    --   amountToBeSettledOnline : Cash        -> Offer
    --                             Online      -> FinalFare - Commission (offer already applied)
    --                             Booth EDC   -> Nothing, except FullPayment (FinalFare - Commission)
    -- Gated on fareSettlementType (matches the existing CommissionOnly precedent elsewhere), not
    -- paymentInstrument, since that's what actually distinguishes a booth/EDC booking here.
    offer = fromMaybe 0 ride.discountAmount
    commission = fromMaybe 0 ride.commission
    -- No payment method on the booking means cash, as in StartRide and CancellationConsequence.
    instrumentOrCash = fromMaybe DMPM.Cash booking.paymentInstrument
    mbAmountToCollectInCash =
      if isCancelled
        then Just 0
        else case (booking.fareSettlementType, ride.fare) of
          (Just SL.FullPayment, _) -> Nothing
          (Just SL.ParkingOnly, Just fareAmt) -> Just $ max 0 (fareAmt - offer + rideTipsAmount)
          (Just SL.ParkingOnly, Nothing) -> Nothing
          (Just _, Just fareAmt) -> Just $ max 0 (fareAmt - commission + rideTipsAmount)
          (Just _, Nothing) -> Nothing
          (Nothing, _) ->
            case (instrumentOrCash, ride.fare) of
              (DMPM.Cash, Just fareAmt) -> Just $ max 0 (fareAmt - offer + rideTipsAmount)
              _ -> Nothing
    mbAmountToBeSettledOnline =
      if isCancelled
        then Just cancelledRideAmount
        else case booking.fareSettlementType of
          Just SL.FullPayment -> computedFareNet
          Just _ -> Nothing
          Nothing ->
            case instrumentOrCash of
              DMPM.Cash -> if offer > 0 then Just offer else Nothing
              _ -> computedFareNet

mkDriverRideRes ::
  ( EncFlow m r,
    LYBF.BeamFlow m r,
    Esq.EsqDBReplicaFlow m r,
    CacheFlow m r,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "appBackendBapInternal" r CallBAPInternal.AppBackendBapInternal,
    HasRequestId r
  ) =>
  KET.Language ->
  Maybe EarningsLabels ->
  RD.RideDetails ->
  Maybe Text ->
  Maybe DRating.Rating ->
  Maybe DExophone.Exophone ->
  (DRide.Ride, DRB.Booking) ->
  Maybe DSM.BapMetadata ->
  Maybe (Id DDGR.DriverGoHomeRequest) ->
  Maybe DI.DriverInformation ->
  Bool ->
  [DSI.StopInformation] ->
  ResolvedCalling ->
  Maybe Bool ->
  Maybe Bool ->
  Maybe [CallBAPInternal.SharedRunPassenger] ->
  -- | The driver's saved client features.
  Maybe [Text] ->
  m DriverRideRes
mkDriverRideRes language mbEarningsLabels rideDetails driverNumber rideRating mbExophone (ride, booking) bapMetadata goHomeReqId driverInfo isValueAddNP stopsInfo resolvedCalling showRoutePerRequest enableManualArrival mbSharedRunPassengers clientFeatures =
  roundPriceByCurrency ride.currency <$> do
    let estimatedFareParams = booking.fareParams
        (customerBearsCharge, driverBearsCharge) = paymentChargeBearers ride.paymentChargeBearer
        chargeInAppFee = customerBearsCharge || driverBearsCharge
        ridePaymentCharge = fromMaybe 0 ride.paymentCharge
        edcCollectsParking = SL.edcCollectsParking booking.fareSettlementType
        displayParkingCharge = if edcCollectsParking then Nothing else estimatedFareParams.parkingCharge
    finalFareParams <- maybe (pure Nothing) SQFP.findById ride.fareParametersId
    mbFullFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
    mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing
    let mbDriverTaxRates = rideDriverTaxRates booking mbFullFarePolicy mbTransporterConfig
    let mbWaitingChargeInfo = mbFullFarePolicy >>= getWaitingChargeInfo booking.estimatedDistance rideDetails.vehicleAge
        taxRegime = if fromMaybe False estimatedFareParams.isVatTaxType then Tax.VAT else Tax.GST
        showGrossFares = fromMaybe False (mbTransporterConfig >>= (.showGrossFares))
        netOf component mbTaxConfig amount = if showGrossFares then amount else netTaxExclusive (mbFullFarePolicy >>= (.commissionChargeConfig)) booking.paymentChargeDetails taxRegime (Just component) mbTaxConfig amount
        tollNet = netOf FarePolicyD.TollChargesComponent (mbFullFarePolicy >>= (.tollTaxConfig))
        parkingNet = netOf FarePolicyD.ParkingChargeComponent (mbFullFarePolicy >>= (.parkingTaxConfig))
        waitingNet = netOf FarePolicyD.WaitingCharge (mbFullFarePolicy >>= (.rideTaxConfig))
        driverSelectedFareNet = netOf FarePolicyD.DriverSelectedFareComponent Nothing $ fromMaybe 0.0 estimatedFareParams.driverSelectedFare
        customerExtraFeeNet = netOf FarePolicyD.CustomerExtraFeeComponent Nothing <$> estimatedFareParams.customerExtraFee
        netInclusive mbChargeDetails mbTax mbCommission amount = if showGrossFares then amount else netTaxInclusive mbChargeDetails taxRegime mbTax mbCommission amount
        cancellationDuesNet = netInclusive booking.paymentChargeDetails estimatedFareParams.cancellationDuesTax booking.cancellationDuesCommission $ fromMaybe 0 estimatedFareParams.customerCancellationDues
    mbCancellationDuesDetails <- if isJust ride.cancellationChargesOnCancel then QCDD.findByRideId ride.id else pure Nothing
    -- only a ride paid online can have a refund taken from the driver: a completed ride, or a cancelled one that earned a fee
    refundDeduction <-
      if isJust mbEarningsLabels then rideRefundDeduction ride booking else pure 0
    let RideAmounts {estimatedBaseFareGross, estimatedBaseFareNet, computedFareGross, computedFareNet = computedFareNetAtRideEnd, cancellationCompensationGross, cancellationCompensationNet = cancellationCompensationNetAtCancel, mbAmountToCollectInCash, mbAmountToBeSettledOnline} = computeRideAmounts finalFareParams mbCancellationDuesDetails booking ride
        computedFareNet = max 0 . subtract refundDeduction <$> computedFareNetAtRideEnd
        cancellationCompensationNet = max 0 . subtract refundDeduction <$> cancellationCompensationNetAtCancel
        estimatedBaseFareV2 = if showGrossFares then estimatedBaseFareGross else estimatedBaseFareNet
        computedFareShown = if showGrossFares then computedFareGross else computedFareNet
        cancellationCompensationShown = if showGrossFares then cancellationCompensationGross else cancellationCompensationNet
        estimatedBaseFare = estimatedBaseFareV2 - driverSelectedFareNet
        penalityChargeNet = netInclusive Nothing ride.cancellationFeeTaxIfCancelled Nothing <$> ride.cancellationFeeIfCancelled
        isCancelled = ride.status == DRide.CANCELLED
        cancelledRideAmount = max 0 (fromMaybe 0 cancellationCompensationShown)
    let initial = "" :: Text
    (nextStopLocation, lastStopLocation) <- case booking.tripCategory of
      DTC.Rental _ -> rentalNextAndLastStop ride booking
      DTC.IntercityRental _ _ -> rentalNextAndLastStop ride booking
      _ -> return (Nothing, Nothing)
    -- The booking's list picks up destinations reached and replaced mid-ride, which have no stop record.
    let rideStopLocations =
          QLM.getLatestStopsByEntityId ride.id.getId
            >>= mapM (\stopMapping -> QLoc.findById stopMapping.locationId >>= fromMaybeM (StopsLocationNotFound stopMapping.locationId.getId))
    rideStops <- case booking.tripCategory of
      DTC.Rental _ -> rideStopLocations
      DTC.IntercityRental _ _ -> rideStopLocations
      _ -> pure booking.stops
    cancellationReason <- if ride.status == DRide.CANCELLED then runInReplica (QBCR.findByRideId (Just ride.id)) else pure Nothing
    mbRiderDetails <- maybe (pure Nothing) (runInReplica . QRiderDetails.findById) booking.riderId
    mbInvoiceId <- case rideFinanceInvoiceId ride booking of
      Just invoiceId | ride.status == DRide.CANCELLED -> do
        bookingRides <- runInReplica (QRide.findRidesByBookingId [ride.bookingId])
        pure $ if isFinalRideOfBooking ride.createdAt bookingRides then Just invoiceId else Nothing
      mbEligibleInvoiceId -> pure mbEligibleInvoiceId

    -- Lookup pickup zone gate info for entry fee
    (mbGateInfo, mbSpecialLoc) <- case booking.pickupGateId of
      Just gateId -> do
        mbGate <- QGI.findById (Id gateId)
        mbSL <- case mbGate of
          Just gate -> QSL.findById gate.specialLocationId
          Nothing -> pure Nothing
        pure (mbGate, mbSL)
      Nothing -> pure (Nothing, Nothing)

    -- a cancelled ride that earned nothing has no card; one whose fee was refunded in full keeps it, with the refund row
    mbRideEarningsVal <- case mfilter (const (not (isCancelled && cancelledRideAmount == 0 && refundDeduction == 0))) mbEarningsLabels of
      Just earningsLabels -> do
        builtEarnings <- buildRideEarnings language earningsLabels booking ride estimatedFareParams finalFareParams (mfilter (not . SCD.carriedInRiderBalance) mbCancellationDuesDetails) customerBearsCharge driverBearsCharge (mbTransporterConfig >>= (.customerPayableFareBreakupSubItemsConfig)) mbDriverTaxRates ((.freeWaitingTime) <$> mbWaitingChargeInfo)
        refundLabel <- resolveLabel ride.merchantOperatingCityId language Refund
        let refundRow = FareUIComponent {title = "REFUND", price = PriceItemAPIEntity (HighPrecMoneyItem refundDeduction) ride.currency, uiTranslation = refundLabel, section = FareBreakup, _type = Deduction, subItems = []}
            earnings = if refundDeduction > 0 then RideEarnings {fareBreakup = builtEarnings.fareBreakup <> [refundRow], footnotes = builtEarnings.footnotes} else builtEarnings
        pure . Just $ if showGrossFares then RideEarnings {fareBreakup = filter ((/= Deduction) . (._type)) earnings.fareBreakup, footnotes = earnings.footnotes} else earnings
      Nothing -> pure Nothing
    tierName <- translatedTierName (Just language) booking
    offerRedemptionMessage <- fixedPriceOfferMessage language booking ride
    mbOfferFareSplit <-
      if ride.status `elem` [DRide.NEW, DRide.INPROGRESS] && SRide.offerFareSplitSupported clientFeatures booking
        then
          withTryCatch "offerFareSplit" (SRide.mkOfferFareSplit language booking ride.discountAmount) >>= \case
            Right split -> pure split
            Left err -> logWarning ("Offer fare split left out of the ride: " <> T.pack (show err)) >> pure Nothing
        else pure Nothing

    return $
      DriverRideRes
        { id = ride.id,
          shortRideId = ride.shortId,
          status = ride.status,
          fromLocation = DLocUI.makeLocationAPIEntity booking.fromLocation,
          toLocation = DLocUI.makeLocationAPIEntity <$> booking.toLocation,
          stops = map (makeStop stopsInfo) rideStops,
          driverName = rideDetails.driverName,
          driverNumber,
          vehicleNumber = rideDetails.vehicleNumber,
          vehicleColor = fromMaybe initial rideDetails.vehicleColor,
          vehicleVariant = fromMaybe DVeh.SEDAN rideDetails.vehicleVariant,
          vehicleModel = fromMaybe initial rideDetails.vehicleModel,
          computedFare = roundToIntegral <$> computedFareShown,
          computedFareWithCurrency = (\fare -> PriceAPIEntity (roundAmountByCurrency ride.currency fare) ride.currency) <$> computedFareShown,
          estimatedDuration = booking.estimatedDuration,
          actualDuration = roundToIntegral <$> (diffUTCTime <$> ride.tripEndTime <*> ride.tripStartTime),
          estimatedBaseFare = roundToIntegral estimatedBaseFare,
          estimatedBaseFareWithCurrency = PriceAPIEntity (roundAmountByCurrency ride.currency estimatedBaseFare) ride.currency,
          estimatedBaseFareWithCurrencyV2 = PriceAPIEntity (roundAmountByCurrency ride.currency estimatedBaseFareV2) ride.currency,
          estimatedDistance = booking.estimatedDistance,
          estimatedDistanceWithUnit = convertMetersToDistance booking.distanceUnit <$> booking.estimatedDistance,
          driverSelectedFare = roundToIntegral driverSelectedFareNet,
          driverSelectedFareWithCurrency = PriceAPIEntity (roundAmountByCurrency ride.currency driverSelectedFareNet) ride.currency,
          actualRideDistance = ride.traveledDistance,
          actualRideDistanceWithUnit = convertHighPrecMetersToDistance ride.distanceUnit ride.traveledDistance,
          createdAt = ride.createdAt,
          updatedAt = ride.updatedAt,
          riderName = booking.riderName,
          driverArrivalTime = ride.driverArrivalTime,
          pickupDropOutsideOfThreshold = ride.pickupDropOutsideOfThreshold,
          tripStartTime = ride.tripStartTime,
          tripEndTime = ride.tripEndTime,
          specialLocationTag = booking.specialLocationTag,
          rideRating = rideRating <&> (.ratingValue),
          chargeableDistance = ride.chargeableDistance,
          chargeableDistanceWithUnit = convertMetersToDistance ride.distanceUnit <$> ride.chargeableDistance,
          exoPhone = mkExoPhone mbExophone booking,
          customerExtraFee = roundToIntegral <$> customerExtraFeeNet,
          customerExtraFeeWithCurrency = (\amt -> PriceAPIEntity (roundAmountByCurrency ride.currency amt) ride.currency) <$> customerExtraFeeNet,
          bapName = bapMetadata <&> (.name),
          bapLogo = bapMetadata >>= (.logoUrl),
          disabilityTag = booking.disabilityTag,
          coinsRewardedOnGoldTierRide = booking.coinsRewardedOnGoldTierRide,
          requestedVehicleVariant = DVeh.castServiceTierToVariant booking.vehicleServiceTier,
          isOdometerReadingsRequired = DTC.isOdometerReadingsRequired booking.tripCategory,
          vehicleServiceTier = booking.vehicleServiceTier,
          vehicleServiceTierName = tierName,
          vehicleCapacity = booking.vehicleServiceTierSeatingCapacity,
          isVehicleAirConditioned = booking.isAirConditioned,
          driverGoHomeRequestId = goHomeReqId,
          payerVpa = driverInfo >>= (.payerVpa),
          autoPayStatus = driverInfo >>= (.autoPayStatus),
          isFreeRide = ride.isFreeRide,
          customerCancellationDues = cancellationDuesNet,
          driverCancellationNotAllowed = estimatedFareParams.driverCancellationNotAllowed,
          estimatedTollCharges = tollNet <$> estimatedFareParams.tollCharges,
          parkingCharge = parkingNet <$> displayParkingCharge,
          tollCharges = tollNet <$> ride.tollCharges,
          tollConfidence = ride.tollConfidence,
          -- A toll-applicable trip can only need the panel off an estimate: without one the detector
          -- refuses to validate pending tolls, so the requirements check could only answer "no panel".
          mustCallEndRideRequirements = maybe False (\config -> isManualTollChargeEnabled config booking.tripCategory && not (DTC.isTollExemptVehicleTier booking.vehicleServiceTier) && (not (DTC.isTollApplicableForTrip booking.vehicleServiceTier booking.tripCategory) || maybe False (> 0) ride.estimatedTollCharges || maybe False (not . null) ride.estimatedTollIds)) mbTransporterConfig,
          rideEvidenceEnabled = (\config -> RideEvidence.isRideEvidenceEnabled config && ride.status /= DRide.UPCOMING) <$> mbTransporterConfig,
          rideEvidenceMaxFiles = RideEvidence.maxFilesPerRide <$> mbTransporterConfig,
          customerCancellationDuesWithCurrency = PriceAPIEntity (roundAmountByCurrency ride.currency cancellationDuesNet) ride.currency,
          estimatedTollChargesWithCurrency = (\amt -> PriceAPIEntity (roundAmountByCurrency ride.currency (tollNet amt)) ride.currency) <$> estimatedFareParams.tollCharges,
          parkingChargeWithCurrency = (\amt -> PriceAPIEntity (roundAmountByCurrency ride.currency (parkingNet amt)) ride.currency) <$> displayParkingCharge,
          tollChargesWithCurrency = (\amt -> PriceAPIEntity (roundAmountByCurrency ride.currency (tollNet amt)) ride.currency) <$> ride.tollCharges,
          startOdometerReading = ride.startOdometerReading,
          endOdometerReading = ride.endOdometerReading,
          stopLocationId = booking.stopLocationId,
          tripCategory = booking.tripCategory,
          returnTime = booking.returnTime,
          vehicleAge = rideDetails.vehicleAge,
          roundTrip = fromMaybe False booking.roundTrip,
          destinationReachedAt = ride.destinationReachedAt,
          returnStartedAt = ride.returnStartedAt,
          nextStopLocation = nextStopLocation,
          lastStopLocation = lastStopLocation,
          tripScheduledAt = booking.startTime,
          bookingType = if ride.status == DRide.NEW && ride.isAdvanceBooking && maybe False (.hasAdvanceBooking) driverInfo then ADVANCED else CURRENT,
          isScheduled = booking.isScheduled,
          isValueAddNP,
          enableFrequentLocationUpdates = ride.enableFrequentLocationUpdates,
          fleetOwnerId = rideDetails.fleetOwnerId,
          enableOtpLessRide = fromMaybe False ride.enableOtpLessRide,
          -- per-ride columns preferred (correct under reallocation), BCR as fallback for old rides
          cancellationSource = maybe (fmap (\cr -> cr.source) cancellationReason) Just (ride.cancelledBy >>= (readMaybe . T.unpack)),
          cancellationReasonCode = maybe (cancellationReason >>= (.reasonCode)) Just ride.cancellationReasonCode <&> (\(DTCR.CancellationReasonCode code) -> code),
          cancellationAdditionalInfo = maybe (cancellationReason >>= (.additionalInfo)) Just ride.cancellationAdditionalInfo,
          cancellationFaultVerdict = ride.cancellationFaultVerdict,
          cancellationCompensation = (\amt -> PriceAPIEntity (roundAmountByCurrency ride.currency amt) ride.currency) <$> cancellationCompensationShown,
          tipAmount = flip PriceAPIEntity ride.currency <$> ride.tipAmount,
          penalityCharge = (\amt -> PriceAPIEntity (roundAmountByCurrency ride.currency amt) ride.currency) <$> penalityChargeNet,
          senderDetails = booking.senderDetails <&> (\sd -> DeliveryPersonDetailsAPIEntity (sd.name) sd.primaryExophone),
          receiverDetails = booking.receiverDetails <&> (\rd -> DeliveryPersonDetailsAPIEntity (rd.name) rd.primaryExophone),
          extraFareMitigationFlag = driverInfo >>= (.extraFareMitigationFlag),
          parcelType = booking.parcelType,
          parcelQuantity = booking.parcelQuantity,
          isInsured = Just $ ride.isInsured,
          insuredAmount = ride.insuredAmount,
          isPetRide = booking.isPetRide,
          riderMobileNumber = resolvedCalling.riderMobileNumber,
          callingNumber = resolvedCalling.callingNumber,
          billingCategory = booking.billingCategory,
          paymentInstrument = booking.paymentInstrument,
          paymentMode = booking.paymentMode,
          commissionCharges = ride.commission,
          paymentCharge = if chargeInAppFee && ridePaymentCharge > 0 then Just ridePaymentCharge else Nothing,
          customerPaymentCharge = if customerBearsCharge && ridePaymentCharge > 0 then Just ridePaymentCharge else Nothing,
          taxRates = mbDriverTaxRates,
          discountAmount = ride.discountAmount,
          pickupZoneGateId = booking.pickupGateId,
          pickupZoneGateName = mbGateInfo <&> (.name),
          pickupZoneGateType = mbGateInfo <&> (pack . show . (.gateType)),
          -- What this booking's service tier is actually charged: a gate can exempt
          -- individual tiers from its entry fee.
          pickupZoneEntryFeeAmount =
            mbGateInfo >>= \gate ->
              let fee = DGI.gateEntryFeeFor gate (Just . pack . show $ booking.vehicleServiceTier)
               in if fee > 0 then Just fee else Nothing,
          specialLocationName = mbSpecialLoc <&> (.locationName),
          specialLocationCategory = mbSpecialLoc <&> (.category),
          isValidRide = Just $ Tools.isValidRide ride,
          amountToCollectInCash = roundAmountByCurrency ride.currency <$> mbAmountToCollectInCash,
          amountToBeSettledOnline = roundAmountByCurrency ride.currency <$> mbAmountToBeSettledOnline,
          amountToCollectInCashWithCurrency = (\amt -> PriceAPIEntity (roundAmountByCurrency ride.currency amt) ride.currency) <$> mbAmountToCollectInCash,
          amountToBeSettledOnlineWithCurrency = (\amt -> PriceAPIEntity (roundAmountByCurrency ride.currency amt) ride.currency) <$> mbAmountToBeSettledOnline,
          offerRedemptionMessage,
          offerCustomerAmount = (.customerAmount) <$> mbOfferFareSplit,
          offerRedemptionMethod = (.redemptionMethod) <$> mbOfferFareSplit,
          offerFareSplitTexts = offerFareSplitTextsOf <$> mbOfferFareSplit,
          rideEarnings = mbRideEarningsVal,
          customerLanguage = booking.customerLanguage,
          isAutoAccepted = booking.isAutoAccepted,
          freeWaitingTimeInMin = (.freeWaitingTime) <$> mbWaitingChargeInfo,
          waitingChargePerMin =
            mbWaitingChargeInfo >>= \wci -> case wci.waitingCharge of
              DFPC.PerMinuteWaitingCharge rate -> Just $ PriceAPIEntity (roundAmountByCurrency ride.currency (waitingNet rate)) ride.currency
              DFPC.ConstantWaitingCharge _ -> Nothing,
          constantWaitingCharge =
            mbWaitingChargeInfo >>= \wci -> case wci.waitingCharge of
              DFPC.ConstantWaitingCharge amount -> Just $ PriceAPIEntity (roundAmountByCurrency ride.currency (waitingNet amount)) ride.currency
              DFPC.PerMinuteWaitingCharge _ -> Nothing,
          customerRating = mbRiderDetails >>= (.customerRating),
          showRoutePerRequest,
          enableManualArrival,
          routeCode = ride.routeCode,
          sharedRunPassengers = mbSharedRunPassengers,
          invoiceId = mbInvoiceId
        }

getWaitingChargeInfo :: Maybe Meters -> Maybe Months -> FarePolicyD.FullFarePolicy -> Maybe DFPC.WaitingChargeInfo
getWaitingChargeInfo mbEstimatedDistance mbVehicleAge fp = case fp.farePolicyDetails of
  FarePolicyD.ProgressiveDetails d -> d.waitingChargeInfo
  FarePolicyD.RentalDetails d -> d.waitingChargeInfo
  FarePolicyD.InterCityDetails d -> d.waitingChargeInfo
  FarePolicyD.SharedRouteDetails d -> d.waitingChargeInfo
  FarePolicyD.SlabsDetails d -> (.waitingChargeInfo) $ pickSlabBy (.startDistance) (fromMaybe 0 mbEstimatedDistance) d.slabs
  FarePolicyD.AmbulanceDetails d -> (.waitingChargeInfo) $ pickSlabBy (.vehicleAge) (fromMaybe 0 mbVehicleAge) d.slabs

pickSlabBy :: Ord a => (s -> a) -> a -> NE.NonEmpty s -> s
pickSlabBy threshold value slabs = do
  let sorted = NE.sortWith threshold slabs
  case reverse $ NE.filter ((<= value) . threshold) sorted of
    slab : _ -> slab
    [] -> NE.head sorted

-- | The run's passengers for the driver's ride response: those of a shared-route run assigned, under way or completed,
-- when the caller wants them (the active rides and one ride by id, not the history list). A completed run's passengers
-- let the app compare the driver's last run of a route with today's at ride start; they come without numbers, as
-- nobody is called after the ride. A passenger's number goes to the app, which dials it directly, under the city's
-- calling option and the rider's own choice to share it (the rider app's setting, as for an ordinary ride's rider,
-- 'mayDialDirectly'); otherwise the number stays on this side for the masked call (Domain.Action.UI.Call, the ordinary
-- customer call with the seat's booking id).
runPassengersFor :: Bool -> DTConf.CallingOption -> DRide.Ride -> DRB.Booking -> Flow (Maybe [CallBAPInternal.SharedRunPassenger])
runPassengersFor wanted callingOption ride booking
  | wanted && DTC.isSharedRouteTrip booking.tripCategory && ride.status `elem` [DRide.UPCOMING, DRide.NEW, DRide.INPROGRESS] = Just . map numberIfShared <$> fetchSharedRunPassengers ride.id
  | wanted && DTC.isSharedRouteTrip booking.tripCategory && ride.status == DRide.COMPLETED = Just . map withoutNumber <$> fetchSharedRunPassengers ride.id
  | otherwise = pure Nothing
  where
    withoutNumber CallBAPInternal.SharedRunPassenger {..} = CallBAPInternal.SharedRunPassenger {mobileNumber = Nothing, mobileCountryCode = Nothing, ..}
    -- a run has no booking-time consent snapshot of its own: each seat's consent stands in for both
    dialsDirectly consent = mayDialDirectly callingOption consent consent
    -- rebuilt rather than updated: the field names are shared with OneShotDriverDetails
    numberIfShared CallBAPInternal.SharedRunPassenger {..}
      | dialsDirectly consentToShareMobileNumber = CallBAPInternal.SharedRunPassenger {..}
      | otherwise = CallBAPInternal.SharedRunPassenger {mobileNumber = Nothing, mobileCountryCode = Nothing, ..}

fetchSharedRunPassengers :: Id DRide.Ride -> Flow [CallBAPInternal.SharedRunPassenger]
fetchSharedRunPassengers runRideId = do
  bap <- asks (.appBackendBapInternal)
  withTryCatch "sharedRunPassengers" (IM.withInMemCache ["SharedRunPassengers", runRideId.getId] 3 $ CallBAPInternal.getSharedRunPassengers bap.apiKey bap.url runRideId.getId) >>= \case
    Right passengers -> pure passengers
    Left err -> do
      logError $ "Shared-run passengers failed for ride " <> runRideId.getId <> ": " <> T.pack (show err)
      pure []

-- calculateLocations moved from UI.Ride
makeStop :: [DSI.StopInformation] -> DLoc.Location -> Stop
makeStop stopsInfo stop =
  let stopInfo = find (\s -> s.stopLocId == stop.id) stopsInfo
   in Stop (DLocUI.makeLocationAPIEntity stop) stopInfo

rentalNextAndLastStop ::
  ( MonadFlow m,
    CacheFlow m r,
    EsqDBFlow m r
  ) =>
  DRide.Ride ->
  DRB.Booking ->
  m (Maybe DLoc.Location, Maybe DLoc.Location)
rentalNextAndLastStop ride booking = do
  mbStopsVersion <- getRentalStopsVersion booking.id
  if isJust mbStopsVersion
    then do
      (reachedStops, pendingStops) <- partition (isJust . (.reachedAt)) <$> getRentalStops ride.id
      pure ((.location) <$> listToMaybe pendingStops, (.location) <$> listToMaybe (reverse reachedStops))
    else calculateLocations booking.id booking.stopLocationId

getRentalStops :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DRide.Ride -> m [RentalStop]
getRentalStops rideId = do
  mappings <- QLM.getLatestStopsByEntityId' rideId.getId
  stopsInfo <- QSI.findAllByRideIdFromKVAndDB rideId
  forM mappings $ \mapping -> do
    location <- QLoc.findById mapping.locationId >>= fromMaybeM (StopsLocationNotFound mapping.locationId.getId)
    let reachedAt = (.waitingTimeStart) <$> find (\stopInfo -> stopInfo.stopOrder == mapping.order) stopsInfo
    pure RentalStop {order = mapping.order, location, reachedAt}

getCurrentRentalStops :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DRB.Booking -> DRide.Ride -> m [RentalStop]
getCurrentRentalStops booking ride = do
  rideStops <- getRentalStops ride.id
  mbStopsVersion <- getRentalStopsVersion booking.id
  if isJust mbStopsVersion
    then pure rideStops
    else do
      let reachedStops = filter (isJust . (.reachedAt)) rideStops
          bookedPendingStops = if ride.hasStops == Just True then filter (isNothing . (.reachedAt)) (safeInit rideStops) else []
          isListed stopLocationId = any (\stop -> stop.location.id == stopLocationId) (reachedStops <> bookedPendingStops)
      singlePendingStop <- case booking.stopLocationId of
        Nothing -> pure Nothing
        Just stopLocationId
          | isListed stopLocationId -> pure Nothing
          | Just stop <- find (\stop -> stop.location.id == stopLocationId) rideStops -> pure (Just stop)
          | otherwise -> do
            bookingStops <- QLM.getLatestStopsByEntityId' booking.id.getId
            forM (find (\mapping -> mapping.locationId == stopLocationId) bookingStops) $ \mapping -> do
              location <- QLoc.findById stopLocationId >>= fromMaybeM (StopsLocationNotFound stopLocationId.getId)
              pure RentalStop {order = mapping.order, location, reachedAt = Nothing}
      pure $ reachedStops <> bookedPendingStops <> maybeToList singlePendingStop

withRideStopsLock :: (MonadFlow m, Redis.HedisFlow m r, MonadMask m) => Int -> Id DRide.Ride -> m a -> m a
withRideStopsLock attempts rideId action = do
  isLocked <- tryRideStopsLock attempts rideId
  unless isLocked $ throwError (InvalidRequest "Stop update already in progress for this ride")
  finally action (unlockRideStops rideId)

waitForRideStopsLock :: (MonadFlow m, Redis.HedisFlow m r, MonadMask m) => Id DRide.Ride -> m a -> m a
waitForRideStopsLock rideId action = do
  isLocked <- fromRight False <$> withTryCatch "ride stops lock" (tryRideStopsLock 10 rideId)
  if isLocked then finally action (unlockRideStops rideId) else action

tryRideStopsLock :: (MonadFlow m, Redis.HedisFlow m r) => Int -> Id DRide.Ride -> m Bool
tryRideStopsLock attemptsLeft rideId = do
  isLocked <- Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.tryLockRedis (rideStopsLockKey rideId) 30
  if isLocked || attemptsLeft <= 1
    then pure isLocked
    else threadDelay 200000 >> tryRideStopsLock (attemptsLeft - 1) rideId

unlockRideStops :: (MonadFlow m, Redis.HedisFlow m r) => Id DRide.Ride -> m ()
unlockRideStops rideId = Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.unlockRedis (rideStopsLockKey rideId)

rideStopsLockKey :: Id DRide.Ride -> Text
rideStopsLockKey rideId = "RideStopUpdate:RideId:" <> rideId.getId

getRentalStopsVersion :: (MonadFlow m, Redis.HedisFlow m r) => Id DRB.Booking -> m (Maybe Int)
getRentalStopsVersion bookingId = Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.get (rentalStopsVersionKey bookingId)

setRentalStopsVersion :: (MonadFlow m, Redis.HedisFlow m r) => Id DRB.Booking -> Int -> m ()
setRentalStopsVersion bookingId version = Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.setExp (rentalStopsVersionKey bookingId) version (2 * 24 * 60 * 60)

rentalStopsVersionKey :: Id DRB.Booking -> Text
rentalStopsVersionKey bookingId = "RentalStops:Version:BookingId-" <> bookingId.getId

calculateLocations ::
  ( CacheFlow m r,
    EsqDBFlow m r
  ) =>
  Id DRB.Booking ->
  Maybe (Id DLoc.Location) ->
  m (Maybe DLoc.Location, Maybe DLoc.Location)
calculateLocations bookingId stopLocationId = do
  maxOrder <- QLM.maxOrderByEntity (bookingId.getId)
  case stopLocationId of
    Nothing -> do
      lastLoc <- if maxOrder == 0 then pure Nothing else mkLocationFromLocationMapping bookingId maxOrder
      return (Nothing, lastLoc)
    Just nextStopId -> do
      nextLoc <- QLoc.findById nextStopId
      lastLoc <- mkLocationFromLocationMapping bookingId (maxOrder - 1)
      return (nextLoc, lastLoc)

mkLocationFromLocationMapping ::
  ( CacheFlow m r,
    EsqDBFlow m r
  ) =>
  Id DRB.Booking ->
  Int ->
  m (Maybe DLoc.Location)
mkLocationFromLocationMapping bookingId order = do
  locMap <- listToMaybe <$> QLM.findByEntityIdOrderAndVersion (bookingId.getId) order QLM.latestTag
  case locMap of
    Nothing -> pure Nothing
    Just locMap_ -> QLoc.findById locMap_.locationId

effectiveCallingOption :: (Monad m, Log m) => DTConf.TransporterConfig -> m DTConf.CallingOption
effectiveCallingOption transporterConfig = case transporterConfig.callingMode of
  Nothing -> pure legacyOption
  Just mode -> case readMaybe (T.unpack mode) of
    Just option -> pure option
    Nothing -> do
      logWarning $ "Unknown calling_mode " <> mode <> ", using AnonymousCall, merchantOperatingCityId: " <> transporterConfig.merchantOperatingCityId.getId
      pure DTConf.AnonymousCall
  where
    legacyOption
      | transporterConfig.forceDirectCalling == Just True = DTConf.ForceDirectCall
      | otherwise = fromMaybe DTConf.AnonymousCall transporterConfig.driverCallingOption

mayDialDirectly :: DTConf.CallingOption -> Maybe Bool -> Maybe Bool -> Bool
mayDialDirectly option snapshot live = case option of
  DTConf.ForceDirectCall -> True
  DTConf.DirectCall -> snapshot == Just True && live == Just True
  DTConf.DualCall -> snapshot == Just True && live == Just True
  DTConf.AnonymousCall -> False

allowsDirectCalling :: DTConf.CallingOption -> Bool
allowsDirectCalling option = case option of
  DTConf.AnonymousCall -> False
  DTConf.DirectCall -> True
  DTConf.DualCall -> True
  DTConf.ForceDirectCall -> True

getRiderNumbers ::
  (Esq.EsqDBReplicaFlow m r, EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  DRB.Booking ->
  DTConf.CallingOption ->
  m (Maybe (Text, Text, Bool))
getRiderNumbers booking option
  | not (allowsDirectCalling option) = pure Nothing
  | otherwise =
    case booking.riderId of
      Nothing -> pure Nothing
      Just riderId -> do
        mbRider <- QRiderDetails.findById riderId
        case mbRider of
          Nothing -> pure Nothing
          Just rider -> do
            bareNumber <- decrypt rider.mobileNumber
            when (option == DTConf.ForceDirectCall && rider.consentToShareMobileNumber == Just False) $
              logWarning $ "ForceDirectCall overriding rider opt-out, merchantOperatingCityId: " <> booking.merchantOperatingCityId.getId
            pure $ Just (bareNumber, rider.mobileCountryCode, mayDialDirectly option booking.numberShareConsent rider.consentToShareMobileNumber)

resolveCallingNumber ::
  (Esq.EsqDBReplicaFlow m r, EncFlow m r, EsqDBFlow m r, CacheFlow m r) =>
  DRB.Booking ->
  DRide.Ride ->
  DTConf.CallingOption ->
  Text ->
  m ResolvedCalling
resolveCallingNumber booking ride option exoPhone = do
  let activeRide = ride.status `notElem` [DRide.COMPLETED, DRide.CANCELLED]
  mbNumbers <-
    if activeRide
      then getRiderNumbers booking option
      else pure Nothing
  let anonymous = CallingNumberAPIEntity {number = exoPhone, countryCode = Nothing, numberType = ANONYMOUS}
  pure $ case mbNumbers of
    Nothing ->
      ResolvedCalling {riderMobileNumber = Nothing, callingNumber = anonymous}
    Just (bareNumber, riderCountryCode, dialDirectly) ->
      ResolvedCalling
        { riderMobileNumber = Just bareNumber,
          callingNumber =
            if dialDirectly
              then CallingNumberAPIEntity {number = bareNumber, countryCode = Just riderCountryCode, numberType = DIRECT}
              else anonymous
        }

buildDriverRideResItem ::
  Bool ->
  -- | The driver's saved client features.
  Maybe [Text] ->
  Id DP.Person ->
  DI.DriverInformation ->
  KET.Language ->
  Maybe EarningsLabels ->
  Maybe DTConf.TransporterConfig ->
  (DRide.Ride, DRB.Booking) ->
  Flow DriverRideRes
buildDriverRideResItem fetchPassengers clientFeatures driverId driverInfo driverLanguage mbEarningsLabels transporterConfig (ride, booking) = do
  rideDetail <- runInReplica $ QRD.findById ride.id >>= fromMaybeM (VehicleNotFound driverId.getId)
  rideRating <- runInReplica $ QR.findRatingForRide ride.id
  driverNumber <- RD.getDriverNumber rideDetail
  mbExophone <- listToMaybe <$> getConfig (ExophoneDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, phoneNumber = Just booking.primaryExophone, callService = Nothing, exophoneType = Nothing}) (Just (maybeToList <$> CQExophone.findByPrimaryPhone booking.merchantOperatingCityId booking.primaryExophone))
  bapMetadata <- CQSM.findBySubscriberIdAndDomain (Id booking.bapId) Domain.MOBILITY
  callingOption <- maybe (pure DTConf.AnonymousCall) effectiveCallingOption transporterConfig
  resolvedCalling <- resolveCallingNumber booking ride callingOption (mkExoPhone mbExophone booking)
  isValueAddNP <- CQVAN.isValueAddNP booking.bapId
  stopsInfo <- if fromMaybe False ride.hasStops then QSI.findAllByRideId ride.id else return []
  let goHomeReqId = ride.driverGoHomeRequestId
  bookingCityConfig <-
    if ((.merchantOperatingCityId) <$> transporterConfig) == Just booking.merchantOperatingCityId
      then pure transporterConfig
      else getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
  passengers <- runPassengersFor fetchPassengers callingOption ride booking
  mkDriverRideRes driverLanguage mbEarningsLabels rideDetail driverNumber rideRating mbExophone (ride, booking) bapMetadata goHomeReqId (Just driverInfo) isValueAddNP stopsInfo resolvedCalling (transporterConfig >>= DTConf.showRoutePerRequest) (bookingCityConfig >>= DTConf.enableManualArrival) passengers clientFeatures
