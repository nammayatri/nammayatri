{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Ride
  ( getRideList,
    getRideAgentList,
    getRideListV2,
    rideInfo,
    rideSync,
    multipleRideSync,
    rideRoute,
    currentActiveRide,
    bookingWithVehicleNumberAndPhone,
    mkLocationFromLocationMapping,
    ticketRideList,
    fareBreakUp,
    rideFinanceInfo,
    getNearby,
  )
where

import qualified API.Types.Dashboard.RideBooking.Ride as Common
import qualified "this" API.Types.ProviderPlatform.Management.Ride as Common
import qualified "this" API.Types.ProviderPlatform.Management.Ride as MGMT
import qualified "this" API.Types.ProviderPlatform.Management.Ride as RideListItem (RideListItem (..))
import qualified Beckn.ACL.Common as BecknACL
import BecknV2.OnDemand.FareBreakup.SubItems (FareUIComponentType (Deduction), FareUISubItem (..))
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import Control.Applicative ((<|>))
import Data.Coerce (coerce)
import Data.Either.Extra (mapLeft)
import qualified Data.HashMap.Strict as HM
import Data.List (nub, sortOn)
import qualified Data.Text as T
import qualified Data.Time as Time
import qualified Domain.Action.Dashboard.Common as DCommon
import qualified Domain.Action.Dashboard.Fleet.Access as FleetAccess
import qualified Domain.Action.UI.DemandHotspots as DH
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as DomainRC
import Domain.Action.UI.Ride.Common (rentalNextAndLastStop)
import qualified Domain.Action.UI.Ride.Common as DRideCommon
import qualified Domain.Action.UI.Ride.EndRide as EHandler
import Domain.Action.UI.Ride.StartRide as SRide
import qualified Domain.Types as DTC
import qualified Domain.Types.BapMetadata as Fields
import Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as DBCReason
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.CancellationDuesDetails as DCDD
import qualified Domain.Types.CancellationReason as DCReason
import qualified Domain.Types.ConditionalCharges as Fields
import qualified Domain.Types.DriverLocation as Fields
import qualified Domain.Types.DriverQuote as Fields
import qualified Domain.Types.DriverRCAssociation as Fields
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import Domain.Types.Extra.TransporterConfig (FareBreakupNode)
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.FarePolicy.Common as DFPC
import qualified Domain.Types.Feedback as Fields
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.LocationMapping as Fields
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as Fields
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideDetails as Fields
import qualified Domain.Types.StopInformation as DSI
import Domain.Types.TranslationKey (storedText, textAsReceived, translatedTextWithFallback)
import Domain.Types.TranslationKeys (EarningsLabel (Adjustments), TranslationKey (..))
import qualified Domain.Types.TransporterConfig as DTConf
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import Environment
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.External.Encryption (DbHash, decrypt, getDbHash)
import Kernel.External.Maps.HasCoordinates
import qualified Kernel.External.Maps.Types as KEMT
import qualified Kernel.External.Ticket.Interface.Types as Ticket
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude
import Kernel.Storage.ClickhouseV2 as CH
import Kernel.Storage.Esqueleto (EsqDBReplicaFlow, Transactionable)
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.Account
import Lib.Finance.Domain.Types.DirectTaxTransaction ()
import qualified Lib.Finance.Domain.Types.DirectTaxTransaction as FinanceDirectTax
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as FinanceIndirectTax
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import qualified Lib.Finance.Domain.Types.LedgerEntry as Fields
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.DirectTaxTransaction as QDirectTax
import qualified Lib.Finance.Storage.Queries.DirectTaxTransactionExtra as QDirectTaxExtra
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransaction as QIndirectTax
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransactionExtra as QIndirectTaxExtra
import qualified Lib.Finance.Storage.Queries.Invoice as QFinanceInvoice
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra
import Lib.Finance.Utils.GstBreakdown (summariseInvoiceTaxTxns)
import Lib.GateInfo.Geometry (pointInPolygon)
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import qualified Lib.Types.SpecialLocation as SL
import qualified Safety.Domain.Types.Sos as Fields
import qualified Safety.Storage.Queries.Sos as QSafetySos
import qualified SharedLogic.CancellationDues as SCD
import SharedLogic.DriverFleetOperatorAssociation (checkFleetDriverAndDriverOperatorAssociation)
import SharedLogic.DriverOnboarding
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified SharedLogic.FarePolicy as SFP
import qualified SharedLogic.Finance.Prepaid as FinancePrepaid
import qualified SharedLogic.Finance.Wallet as FinanceWallet
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.SyncRide as SyncRide
import Storage.Beam.Sos ()
import Storage.Beam.SpecialZone ()
import qualified Storage.CachedQueries.BapMetadata as CQBapMetadata
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.Clickhouse.BppTransactionJoin as BppT
import qualified Storage.Clickhouse.DriverEdaKafka as CHDriverEda
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.BookingCancellationReason as QBCReason
import qualified Storage.Queries.BookingUpdateRequest as QBUR
import qualified Storage.Queries.CancellationDuesDetails as QCDD
import qualified Storage.Queries.DriverQuote as DQ
import qualified Storage.Queries.DriverRCAssociation as DAQuery
import qualified Storage.Queries.FareParameters as SQFP
import qualified Storage.Queries.Feedback as QFeedback
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonExtra as QPerson
import qualified Storage.Queries.QueriesExtra.RideLite as QRideLite
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRideDetails
import qualified Storage.Queries.RiderDetails as QRiderDetails
import qualified Storage.Queries.StopInformation as QSI
import qualified Storage.Queries.Vehicle as VQuery
import qualified Storage.Queries.VehicleRegistrationCertificate as RCQuery
import qualified System.Environment as Se
import qualified "lib-dashboard" Tools.Auth.FleetScope as LibFleetScope
import Tools.Error
import qualified Tools.Fields as Fields

---------------------------------------------------------------------
getRideList ::
  Bool ->
  Maybe Text ->
  Bool ->
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Common.BookingStatus ->
  Maybe Currency ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe Common.PaymentMode ->
  Maybe (Id Common.Ride) ->
  Maybe (ShortId Common.Ride) ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Common.PaymentCollector ->
  Maybe Bool ->
  [Common.RideDetailGroup] ->
  Maybe Text ->
  Text ->
  Flow Common.RideListRes
getRideList allCities mbCities ownDriverOnly merchantShortId opCity mbBookingStatus mbCurrency mbCustomerPhone mbDriverPhone mbfrom mbLimit mbOffset mbPaymentMode mbReqRideId mbReqShortRideId mbto mbFleetOwnerId mbFromAmount mbToAmount mbDriverId mbCustomerCountryCode mbDriverCountryCode mbPaymentCollectedBy mbHasSos detailGroups mbVehicleNo requestorId = do
  getRideListUtil allCities mbCities ownDriverOnly Nothing merchantShortId opCity mbBookingStatus mbCurrency mbCustomerPhone mbDriverPhone mbCustomerCountryCode mbDriverCountryCode mbfrom mbLimit mbOffset mbPaymentMode mbPaymentCollectedBy mbHasSos detailGroups mbReqRideId mbReqShortRideId mbto mbVehicleNo mbFleetOwnerId mbDriverId mbFromAmount mbToAmount (Just requestorId)

getRideAgentList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Common.BookingStatus ->
  Maybe Currency ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe (ShortId Common.Ride) ->
  Maybe UTCTime ->
  Maybe Text ->
  Flow Common.RideListRes
getRideAgentList merchantShortId opCity mbBookingStatus mbCurrency mbCustomerPhone mbDriverPhone mbfrom mbLimit mbOffset mbReqShortRideId mbto mbVehicleNo =
  getRideListUtil False Nothing False (Just True) merchantShortId opCity mbBookingStatus mbCurrency mbCustomerPhone mbDriverPhone Nothing Nothing mbfrom mbLimit mbOffset Nothing Nothing Nothing [] Nothing mbReqShortRideId mbto mbVehicleNo Nothing Nothing Nothing Nothing Nothing

-- | The cities a ride list covers: the ones the request names, else every city of the merchant when the list is
-- scoped by fleet (a fleet owner once fleet scope is enforced), else the city in the URL.
resolveRideCities :: DM.Merchant -> DMOC.MerchantOperatingCity -> Bool -> Maybe Text -> Flow [DMOC.MerchantOperatingCity]
resolveRideCities merchant urlCity allCities mbNames =
  case LibFleetScope.requestedCities mbNames of
    [] -> if allCities then CQMOC.findAllByMerchantId merchant.id else pure [urlCity]
    cities -> forM cities $ \city ->
      CQMOC.findByMerchantIdAndCity merchant.id city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> merchant.id.getId <> " ,city: " <> show city)

-- | The cities the cached ride lookups must be held to: none while the list is for the URL's city alone, which
-- leaves those lookups as they always were.
narrowedCityIds :: DMOC.MerchantOperatingCity -> [DMOC.MerchantOperatingCity] -> Maybe [Id DMOC.MerchantOperatingCity]
narrowedCityIds urlCity opCities =
  let cityIds = map (.id) opCities
   in if all (== urlCity.id) cityIds then Nothing else Just cityIds

-- | Common parameters resolved during ride-list setup (shared by V1 and V2).
data RideListCommonParams = RideListCommonParams
  { merchant :: DM.Merchant,
    merchantOpCity :: DMOC.MerchantOperatingCity,
    limit :: Int,
    offset :: Int,
    mbShortRideId :: Maybe (ShortId DRide.Ride),
    mbResolvedRideId :: Maybe (Id DRide.Ride),
    mbCustomerPhoneDBHash :: Maybe DbHash,
    mbCustomerMobileCountryCode :: Maybe Text,
    mbDriverPhoneDBHash :: Maybe DbHash,
    mbDriverMobileCountryCode :: Maybe Text,
    mbDriverId :: Maybe Text,
    mbFromAmount :: Maybe HighPrecMoney,
    mbToAmount :: Maybe HighPrecMoney,
    mbVehicleNo :: Maybe Text,
    mbFleetOwnerId :: Maybe Text,
    mbBookingStatus :: Maybe Common.BookingStatus,
    mbPaymentMode :: Maybe Common.PaymentMode,
    now :: UTCTime,
    from :: UTCTime,
    to :: UTCTime,
    useClickhouse :: Bool
  }

-- | Shared setup for ride-list endpoints: merchant lookup, currency check,
--   pagination, phone hashing, date validation, filter-presence check, and clickhouse env check.
withRideListCommonParams ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Currency ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe (Id Common.Ride) ->
  Maybe (ShortId Common.Ride) ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe Text ->
  Maybe Text ->
  Maybe Common.BookingStatus ->
  Maybe Common.PaymentMode ->
  Bool ->
  (RideListCommonParams -> Flow a) ->
  Flow a
withRideListCommonParams merchantShortId opCity mbCurrency mbCustomerPhone mbDriverPhone mbCustomerCountryCode mbDriverCountryCode mbfrom mbLimit mbOffset mbReqRideId mbReqShortRideId mbto mbDriverId mbFromAmount mbToAmount mbVehicleNo mbFleetOwnerId mbBookingStatus mbPaymentMode additionalFilterPresent cont = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  whenJust mbCurrency $ \currency -> do
    unless (currency == merchantOpCity.currency) $
      throwError (InvalidRequest "Invalid currency")
  let limit = min maxLimit . fromMaybe defaultLimit $ mbLimit
      offset = fromMaybe 0 mbOffset
  let mbShortRideId = coerce @(ShortId Common.Ride) @(ShortId DRide.Ride) <$> mbReqShortRideId
  let mbResolvedRideId = cast @Common.Ride @DRide.Ride <$> mbReqRideId
  mbCustomerPhoneDBHash <- getDbHash `traverse` mbCustomerPhone
  mbDriverPhoneDBHash <- getDbHash `traverse` mbDriverPhone
  now <- getCurrentTime
  let hasAmountRange = isJust mbFromAmount && isJust mbToAmount
      hasAnyFilter =
        isJust mbShortRideId
          || isJust mbResolvedRideId
          || isJust mbCustomerPhoneDBHash
          || isJust mbDriverPhoneDBHash
          || isJust mbDriverId
          || hasAmountRange
          || isJust mbVehicleNo
          || isJust mbFleetOwnerId
          || isJust mbBookingStatus
          || isJust mbPaymentMode
          || additionalFilterPresent
  unless hasAnyFilter $
    throwError $ InvalidRequest "At least one filter is required"
  when (isNothing mbShortRideId && isNothing mbResolvedRideId && isNothing mbfrom && isNothing mbto) $ throwError $ InvalidRequest "from and to date are required"
  case (mbfrom, mbto) of
    (Just from', Just to') -> when (from' > to') $ throwError $ InvalidRequest "from date should be less than to date"
    _ -> pure ()
  let from = fromMaybe now mbfrom
  let to = fromMaybe now mbto
  let mbCustomerMobileCountryCode = mbCustomerCountryCode
  let mbDriverMobileCountryCode = mbDriverCountryCode
  enableClickhouse <- L.runIO $ Se.lookupEnv "ENABLE_CLICKHOUSE"
  let useClickhouse = addUTCTime (- (6 * 60 * 60) :: NominalDiffTime) now >= fromMaybe now mbto && enableClickhouse == Just "True"
  cont RideListCommonParams {..}
  where
    maxLimit = 20
    defaultLimit = 10

getRideListUtil ::
  Bool ->
  Maybe Text ->
  Bool ->
  Maybe Bool ->
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Common.BookingStatus ->
  Maybe Currency ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe Common.PaymentMode ->
  Maybe Common.PaymentCollector ->
  Maybe Bool ->
  [Common.RideDetailGroup] ->
  Maybe (Id Common.Ride) ->
  Maybe (ShortId Common.Ride) ->
  Maybe UTCTime ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe Text ->
  Flow Common.RideListRes
getRideListUtil allCities mbCities ownDriverOnly isDashboardRequest merchantShortId opCity _mbBookingStatus mbCurrency mbCustomerPhone mbDriverPhone mbCustomerCountryCode mbDriverCountryCode mbfrom mbLimit mbOffset _mbPaymentMode mbPaymentCollectedBy mbHasSos detailGroups mbReqRideId mbReqShortRideId mbto _mbVehicleNo _mbFleetOwnerId _mbDriverId _mbFromAmount _mbToAmount mbRequestorId = do
  withRideListCommonParams merchantShortId opCity mbCurrency mbCustomerPhone mbDriverPhone mbCustomerCountryCode mbDriverCountryCode mbfrom mbLimit mbOffset mbReqRideId mbReqShortRideId mbto _mbDriverId _mbFromAmount _mbToAmount _mbVehicleNo _mbFleetOwnerId _mbBookingStatus _mbPaymentMode (isJust mbPaymentCollectedBy || isJust mbHasSos) $ \RideListCommonParams {..} -> do
    (shouldShowCustomerInfo, effectiveFleetOwnerId) <- resolveFleetAndCustomerVisibility ownDriverOnly mbRequestorId mbFleetOwnerId mbDriverId
    opCities <- resolveRideCities merchant merchantOpCity allCities mbCities
    -- Payment methods are per city; a list over several cities takes those of each (the URL's city alone otherwise).
    mbPaymentMethodIds <- forM mbPaymentCollectedBy $ \collector ->
      map (getId . (.id)) . filter (\paymentMethod -> paymentMethod.collectedBy == castPaymentCollector collector) . concat
        <$> forM opCities (\opCity' -> CQMPM.findAllByMerchantOpCityId opCity'.id)
    foundItems <-
      if useClickhouse
        then BppT.findAllRideItems isDashboardRequest merchant opCities limit offset mbBookingStatus mbPaymentMode mbShortRideId mbResolvedRideId mbCustomerPhoneDBHash mbDriverPhoneDBHash mbCustomerMobileCountryCode mbDriverMobileCountryCode mbDriverId now from to mbVehicleNo effectiveFleetOwnerId mbFromAmount mbToAmount mbPaymentMethodIds mbHasSos
        else QRide.findAllRideItems isDashboardRequest merchant opCities limit offset mbBookingStatus mbPaymentMode mbShortRideId mbResolvedRideId mbCustomerPhoneDBHash mbDriverPhoneDBHash mbCustomerMobileCountryCode mbDriverMobileCountryCode mbDriverId now mbfrom mbto mbVehicleNo effectiveFleetOwnerId mbFromAmount mbToAmount mbPaymentMethodIds mbHasSos
    -- The cached lookups have no city condition. A lookup by short id finds that one ride wherever it is.
    let rideItems = case (mbShortRideId, narrowedCityIds merchantOpCity opCities) of
          (Nothing, Just cityIds) -> filter (\item -> item.merchantOperatingCityId `elem` cityIds) foundItems
          _ -> foundItems
    logDebug (T.pack "rideItems: " <> T.pack (show $ length rideItems))
    -- A fleet's rides can sit in several cities, so each row says which; every distinct city is looked up once.
    cityNames <- forM (nub (map (.merchantOperatingCityId) rideItems)) $ \cityId ->
      (cityId,) . maybe (getId cityId) (show . (.city)) <$> CQMOC.findById cityId
    rideListItems <- enrichRideListItems detailGroups . zip rideItems =<< forM rideItems (\item -> buildRideListItem (lookup item.merchantOperatingCityId cityNames) item)
    let rideListItems' :: [Common.RideListItem]
        rideListItems' =
          if shouldShowCustomerInfo
            then rideListItems
            else map (\item -> (item {RideListItem.customerName = Nothing, RideListItem.customerPhoneNo = ""} :: Common.RideListItem)) rideListItems
    let count = length rideListItems'
    -- should we consider filters in totalCount, e.g. count all canceled rides?
    -- totalCount <- runInReplica $ QRide.countRides merchant.id
    let summary = Common.Summary {totalCount = 10000, count}
    pure Common.RideListRes {totalItems = count, summary, rides = rideListItems'}

-- Resolve (show customer info?, effective fleet filter) from requestor role + optional fleet filter. Fleet owner/operator: only their fleet, no customer info; other roles: any fleet, show customer info.
-- @ownDriverOnly@: the caller has already checked that the list is filtered to a driver linked to the requesting operator, so it needs no fleet.
resolveFleetAndCustomerVisibility :: Bool -> Maybe Text -> Maybe Text -> Maybe Text -> Flow (Bool, Maybe Text)
resolveFleetAndCustomerVisibility _ mbRequestorId (Just fleetOwnerId) _ = do
  isFleetOrOp <- isRequestorFleetOwnerOrOperator mbRequestorId
  if isFleetOrOp
    then do
      void $ FleetAccess.checkRequestorAccessToFleet True mbRequestorId fleetOwnerId
      pure (False, Just fleetOwnerId)
    else pure (True, Just fleetOwnerId)
resolveFleetAndCustomerVisibility True _ Nothing _ = pure (False, Nothing)
resolveFleetAndCustomerVisibility False mbRequestorId Nothing mbDriverId = resolveRoleAndEffectiveFleet mbRequestorId mbDriverId

isRequestorFleetOwnerOrOperator :: Maybe Text -> Flow Bool
isRequestorFleetOwnerOrOperator mbRequestorId = case mbRequestorId of
  Nothing -> pure False
  Just requestorId -> do
    mbRequestor <- runInReplica $ QP.findById (Id requestorId)
    pure $ maybe False (\r -> DCommon.checkFleetOwnerRole r.role || r.role == DP.OPERATOR) mbRequestor

-- No fleetOwnerId in request: fleet owner => own fleet, no customer info; operator => only a driver linked to them (directly or via a linked fleet), no customer info; other roles => no fleet filter, show customer info.
resolveRoleAndEffectiveFleet :: Maybe Text -> Maybe Text -> Flow (Bool, Maybe Text)
resolveRoleAndEffectiveFleet mbRequestorId mbDriverId = case mbRequestorId of
  Nothing -> pure (True, Nothing)
  Just requestorId -> do
    mbRequestor <- runInReplica $ QP.findById (Id requestorId)
    case mbRequestor of
      Nothing -> pure (True, Nothing)
      Just requestor ->
        case requestor.role of
          DP.FLEET_OWNER -> pure (False, Just requestorId)
          DP.FLEET_BUSINESS -> pure (False, Just requestorId)
          DP.OPERATOR -> case mbDriverId of
            Nothing -> throwError AccessDenied
            Just driverId -> do
              isLinked <- checkFleetDriverAndDriverOperatorAssociation (Id driverId) requestor.id
              unless isLinked $ throwError AccessDenied
              pure (False, Nothing)
          _ -> pure (True, Nothing)

getRideListV2 :: Bool -> Maybe Text -> Bool -> ShortId DM.Merchant -> Context.City -> Maybe Currency -> Maybe Text -> Maybe (Id Common.Driver) -> Maybe Text -> Maybe UTCTime -> Maybe HighPrecMoney -> Maybe Int -> Maybe Int -> Maybe Common.PaymentMode -> Maybe (Id Common.Ride) -> Maybe (ShortId Common.Ride) -> Maybe DRide.RideStatus -> Maybe UTCTime -> Maybe HighPrecMoney -> Maybe Text -> Text -> Flow Common.RideListResV2
getRideListV2 allCities mbCities ownDriverOnly merchantShortId opCity mbCurrency mbCustomerPhone _mbDriverId mbDriverPhone mbfrom _mbFromAmount mbLimit mbOffset _mbPaymentMode mbRideId mbReqShortRideId mbRideStatus mbto _mbToAmount _mbFleetOwnerId requestorId = do
  let mbDriverIdText = getId <$> _mbDriverId
  withRideListCommonParams merchantShortId opCity mbCurrency mbCustomerPhone mbDriverPhone Nothing Nothing mbfrom mbLimit mbOffset mbRideId mbReqShortRideId mbto mbDriverIdText _mbFromAmount _mbToAmount Nothing _mbFleetOwnerId Nothing _mbPaymentMode (isJust mbRideStatus) $ \RideListCommonParams {..} -> do
    -- Role-scope: fleet owner => own fleet, admin => all city, operator => only a linked driver (mirrors V1 getRideList).
    (_, effectiveFleetOwnerId) <- resolveFleetAndCustomerVisibility ownDriverOnly (Just requestorId) mbFleetOwnerId mbDriverId
    opCities <- resolveRideCities merchant merchantOpCity allCities mbCities
    rideItems <-
      if useClickhouse
        then BppT.findAllRideItemsV2 merchant opCities limit offset mbRideStatus mbPaymentMode mbShortRideId mbResolvedRideId mbCustomerPhoneDBHash mbDriverPhoneDBHash mbDriverId from to mbFromAmount mbToAmount effectiveFleetOwnerId
        else QRide.findAllRideItemsV2 (narrowedCityIds merchantOpCity opCities) merchant opCities limit offset mbRideStatus mbPaymentMode mbShortRideId mbResolvedRideId mbCustomerPhoneDBHash mbDriverPhoneDBHash mbDriverId mbDriverPhone now mbfrom mbto mbFromAmount mbToAmount effectiveFleetOwnerId
    logDebug (T.pack "rideItems: " <> T.pack (show $ length rideItems))
    -- Ride-level cancellation attribution: batch the ride rows + BCRs for cancelled rides only (by rideId).
    let cancelledRideIds = map (.rideId) (filter (\i -> i.rideStatus == DRide.CANCELLED) rideItems)
    (cancelledRides, bcrs) <-
      if null cancelledRideIds
        then pure ([], [])
        else (,) <$> runInReplica (QRide.findByIds cancelledRideIds) <*> runInReplica (QBCReason.findAllByRideIds cancelledRideIds)
    let rideById = map (\r -> (r.id, r)) cancelledRides
        bcrByRideId = [(rid, bcr) | bcr <- bcrs, Just rid <- [bcr.rideId]]
    rideListItems <- traverse (buildRideListItemV2 rideById bcrByRideId) rideItems
    let count = length rideListItems
    let summary = Common.Summary {totalCount = 10000, count}
    pure Common.RideListResV2 {totalItems = count, summary, rides = rideListItems}

buildRideListItem :: EncFlow m r => Maybe Text -> QRide.RideItem -> m Common.RideListItem
buildRideListItem cityName' QRide.RideItem {..} = do
  customerPhoneNo <- decrypt riderDetails.mobileNumber
  driverPhoneNo <- mapM decrypt rideDetails.driverNumber
  fleetNumber' <- mapM decrypt fleetNumber
  pure
    Common.RideListItem
      { rideId = cast @DRide.Ride @Common.Ride rideDetails.id,
        rideShortId = coerce @(ShortId DRide.Ride) @(ShortId Common.Ride) rideShortId,
        cityId = Just merchantOperatingCityId.getId,
        cityName = cityName',
        displayBookingId = displayBookingId,
        customerName,
        customerPhoneNo,
        customerCountryCode = Just riderDetails.mobileCountryCode,
        driverName = rideDetails.driverName,
        driverPhoneNo,
        driverCountryCode = rideDetails.driverCountryCode,
        tripCategory = castTripCategory tripCategory, -- TODO :: Deprecated, please do not maintain this in future. `tripCategory` is replaced with `tripCategoryV2`
        tripCategoryV2 = tripCategory,
        vehicleNo = rideDetails.vehicleNumber,
        fareDiff = fareDiff <&> (.amountInt),
        fareDiffWithCurrency = mkPriceAPIEntity <$> fareDiff,
        fareWithCurrency = mkPriceAPIEntity <$> fare,
        estimatedFareWithCurrency = mkPriceAPIEntity <$> estimatedFare,
        rideDistanceEstimatedWithUnit = convertMetersToDistance <$> bookingDistanceUnit <*> estimatedDistance,
        rideDistanceActualWithUnit = convertHighPrecMetersToDistance <$> rideDistanceUnit <*> traveledDistance,
        paymentInstrument = BecknACL.castDPaymentInstrument <$> paymentInstrument,
        bookingStatus,
        rideCreatedAt = rideCreatedAt,
        customerPickupLocation = mkLocationAPIEntity <$> customerPickupLocation,
        customerDropLocation = mkLocationAPIEntity <$> customerDropLocation,
        payoutRequestId = cast <$> payoutRequestId,
        vehicleServiceTierName = vehicleServiceTierName,
        driverArrivalTime = driverArrivalTime,
        tripStartTime = tripStartTime,
        tripEndTime = tripEndTime,
        fleetName = fleetName,
        fleetNumber = fleetNumber',
        vehicleManufacturer = vehicleManufacturer,
        vehicleModel = vehicleModel,
        rideTags = rideTags,
        invoiceId = financeInvoiceId,
        fleetOwnerId = Nothing,
        fleetOwnerName = Nothing,
        driverId = Nothing,
        driverDeviatedFromRoute = Nothing,
        hasSos = Nothing,
        sosStatus = Nothing,
        safetyAlertTriggered = Nothing,
        gstAmount = Nothing,
        tdsAmount = Nothing,
        isDashboardRequest = isDashboardRequest
      }

-- | Fills the list fields behind the requested detail groups; each group runs only its own lookups.
enrichRideListItems :: [Common.RideDetailGroup] -> [(QRide.RideItem, Common.RideListItem)] -> Flow [Common.RideListItem]
enrichRideListItems [] rows = pure $ map snd rows
enrichRideListItems detailGroups rows = do
  let hasGroup = (`elem` detailGroups)
      rideItems = map fst rows
      bookingIds = map getId $ mapMaybe (.rideBookingId) rideItems
  gstByBookingId <-
    if hasGroup Common.TAX
      then HM.fromList . map (\txn -> (txn.referenceId, txn.totalGstAmount)) <$> QIndirectTaxExtra.findByReferenceIdsAndTransactionType bookingIds FinanceIndirectTax.RideFare
      else pure HM.empty
  tdsByBookingId <-
    if hasGroup Common.TAX
      then HM.fromList . map (\txn -> (txn.referenceId, txn.tdsAmount)) <$> QDirectTaxExtra.findByReferenceIdsAndTransactionType bookingIds FinanceDirectTax.RideFare
      else pure HM.empty
  sosStatusById <-
    if hasGroup Common.SAFETY
      then HM.fromList . map (\sos -> (sos.id.getId, sos.status)) <$> QSafetySos.findAllByIds (mapMaybe (.rideSosId) rideItems)
      else pure HM.empty
  let inGroup :: Common.RideDetailGroup -> Maybe a -> Maybe a
      inGroup group value = if hasGroup group then value else Nothing
      enrich (rideItem, item) =
        let bookingKey = getId <$> rideItem.rideBookingId
         in ( item
                { MGMT.driverId = inGroup Common.DRIVER_INFO $ cast @DP.Person @Common.Driver <$> rideItem.rideDriverId,
                  MGMT.fleetOwnerId = inGroup Common.FLEET_INFO $ getId <$> rideItem.fleetOwnerId,
                  MGMT.fleetOwnerName = inGroup Common.FLEET_INFO rideItem.fleetOwnerName,
                  MGMT.driverDeviatedFromRoute = inGroup Common.SAFETY rideItem.rideDriverDeviatedFromRoute,
                  MGMT.hasSos = inGroup Common.SAFETY $ Just (isJust rideItem.rideSosId),
                  MGMT.sosStatus = inGroup Common.SAFETY $ rideItem.rideSosId >>= \sosId -> HM.lookup sosId.getId sosStatusById,
                  MGMT.safetyAlertTriggered = inGroup Common.SAFETY rideItem.rideSafetyAlertTriggered,
                  MGMT.gstAmount = inGroup Common.TAX $ bookingKey >>= (`HM.lookup` gstByBookingId),
                  MGMT.tdsAmount = inGroup Common.TAX $ bookingKey >>= (`HM.lookup` tdsByBookingId)
                } ::
                Common.RideListItem
            )
  pure $ map enrich rows

-- | Display name the BAP registered with us (bap_metadata), if any.
getBapName :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => Text -> m (Maybe Text)
getBapName bapId = fmap (.name) <$> CQBapMetadata.findBySubscriberIdAndDomain (Id bapId) Context.MOBILITY

-- | Who collects the fare (BAP/BPP), from the merchant payment method matched at /init.
getPaymentCollectedBy :: (CacheFlow m r, EsqDBFlow m r) => SRB.Booking -> m (Maybe Common.PaymentCollector)
getPaymentCollectedBy booking = do
  mbPaymentMethod <- join <$> mapM CQMPM.findById booking.paymentMethodId
  pure $ castPaymentCollectorToCommon . (.collectedBy) <$> mbPaymentMethod

castPaymentCollector :: Common.PaymentCollector -> DMPM.PaymentCollector
castPaymentCollector = \case
  Common.BAP -> DMPM.BAP
  Common.BPP -> DMPM.BPP

castPaymentCollectorToCommon :: DMPM.PaymentCollector -> Common.PaymentCollector
castPaymentCollectorToCommon = \case
  DMPM.BAP -> Common.BAP
  DMPM.BPP -> Common.BPP

getFleetOwnerContact :: (MonadFlow m, EncFlow m r, CacheFlow m r, EsqDBFlow m r) => Maybe (Id DP.Person) -> m (Maybe Text, Maybe Text, Maybe Text)
getFleetOwnerContact Nothing = pure (Nothing, Nothing, Nothing)
getFleetOwnerContact (Just fleetOwnerId) = do
  (fleetOwnerInfoMap, fleetOwnerPersonMap) <- QRide.findFleetOwnerDetails [fleetOwnerId]
  let mbFleetOwnerInfo = HM.lookup fleetOwnerId fleetOwnerInfoMap
      mbFleetOwner = HM.lookup fleetOwnerId fleetOwnerPersonMap
  fleetOwnerPhoneNo <- mapM decrypt (mbFleetOwner >>= (.mobileNumber))
  pure (QRide.personFullName <$> mbFleetOwner, mbFleetOwnerInfo >>= (.fleetName), fleetOwnerPhoneNo)

-- | (planned pickup, planned drop, actual pickup, actual drop) special location names for the SPECIAL_LOCATIONS detail group.
getRideSpecialLocations :: (BeamFlow m r, Transactionable m, EsqDBReplicaFlow m r) => SRB.Booking -> DRide.Ride -> m (Maybe Text, Maybe Text, Maybe Text, Maybe Text)
getRideSpecialLocations booking ride = do
  specialLocations <- QSpecialLocation.getAllEnabledSpecialLocationsWithGeom
  let specialLocationOf = findSpecialLocationName specialLocations ride.merchantOperatingCityId
      locationLatLong location = KEMT.LatLong location.lat location.lon
  pure
    ( specialLocationOf (locationLatLong booking.fromLocation),
      specialLocationOf . locationLatLong =<< booking.toLocation,
      specialLocationOf =<< ride.tripStartPos,
      specialLocationOf =<< ride.tripEndPos
    )

getPickupEdits :: (CacheFlow m r, EsqDBFlow m r) => Id SRB.Booking -> m [Common.PickupEditInfo]
getPickupEdits bookingId = do
  pickupMappings <- sortOn (.createdAt) <$> QLM.findAllByEntityIdAndOrder bookingId.getId 0
  pickupLocations <- forM pickupMappings $ \mapping -> (mapping.createdAt,) <$> QL.findById mapping.locationId
  pure
    [ Common.PickupEditInfo
        { editedAt = editedAt,
          previousPickupLocation = mkLocationAPIEntity <$> previousPickup,
          newPickupLocation = mkLocationAPIEntity <$> newPickup
        }
      | ((_, previousPickup), (editedAt, newPickup)) <- zip pickupLocations (drop 1 pickupLocations)
    ]

getDestinationEdits :: (CacheFlow m r, EsqDBFlow m r) => Id SRB.Booking -> Currency -> m [Common.DestinationEditInfo]
getDestinationEdits bookingId currency = do
  updateRequests <- runInReplica $ QBUR.findAllLocationEditsByBookingId bookingId
  forM updateRequests $ \updateRequest -> do
    previousDrop <- mkLocationFromLocationMapping updateRequest.id.getId 1
    newDrop <- mkLocationFromLocationMapping updateRequest.id.getId 2
    pure
      Common.DestinationEditInfo
        { bookingUpdateRequestId = updateRequest.id.getId,
          status = T.pack (show updateRequest.status),
          createdAt = updateRequest.createdAt,
          validTill = updateRequest.validTill,
          previousDropLocation = mkLocationAPIEntity <$> previousDrop,
          newDropLocation = mkLocationAPIEntity <$> newDrop,
          driverLocationAtEdit = KEMT.LatLong <$> updateRequest.currentPointLat <*> updateRequest.currentPointLon,
          oldEstimatedDistance = highPrecMetersToMeters <$> updateRequest.oldEstimatedDistance,
          estimatedDistance = highPrecMetersToMeters <$> updateRequest.estimatedDistance,
          oldMaxEstimatedDistance = highPrecMetersToMeters <$> updateRequest.oldMaxEstimatedDistance,
          maxEstimatedDistance = highPrecMetersToMeters <$> updateRequest.maxEstimatedDistance,
          oldEstimatedFare = PriceAPIEntity updateRequest.oldEstimatedFare currency,
          estimatedFare = PriceAPIEntity updateRequest.estimatedFare currency,
          estimatedDuration = updateRequest.estimatedDuration,
          snapToRoadFailed = updateRequest.snapToRoadFailed,
          oldFareParamsId = updateRequest.oldFareParamsId.getId,
          fareParamsId = updateRequest.fareParamsId.getId,
          farePolicyId = updateRequest.farePolicyId.getId
        }

findSpecialLocationName :: [(SL.SpecialLocation, [[[KEMT.LatLong]]])] -> Id DMOC.MerchantOperatingCity -> KEMT.LatLong -> Maybe Text
findSpecialLocationName specialLocations merchantOpCityId point =
  listToMaybe
    [ specialLocation.locationName
      | (specialLocation, polygons) <- specialLocations,
        (getId <$> specialLocation.merchantOperatingCityId) == Just merchantOpCityId.getId,
        any (pointInPolygon point) polygons
    ]

buildRideListItemV2 :: EncFlow m r => [(Id DRide.Ride, DRide.Ride)] -> [(Id DRide.Ride, DBCReason.BookingCancellationReason)] -> QRide.RideItemV2 -> m Common.RideListItemV2
buildRideListItemV2 rideById bcrByRideId QRide.RideItemV2 {..} = do
  driverPhoneNumber <- mapM decrypt driverPhoneNo
  -- per-ride columns preferred (correct under reallocation), BCR by rideId as fallback; mirrors the rideInfo detail view
  let mbRide = lookup rideId rideById
      mbBCReason = lookup rideId bcrByRideId
      cancellationReasonCode =
        (coerce @DCReason.CancellationReasonCode @Common.CancellationReasonCode <$>) $ maybe (join $ mbBCReason <&> (.reasonCode)) Just (mbRide >>= (.cancellationReasonCode))
      cancelledBy = castCancellationSource <$> maybe (mbBCReason <&> (.source)) Just ((mbRide >>= (.cancelledBy)) >>= (readMaybe . T.unpack))
  pure
    Common.RideListItemV2
      { rideId = cast @DRide.Ride @Common.Ride rideId,
        rideShortId = coerce @(ShortId DRide.Ride) @(ShortId Common.Ride) rideShortId,
        rideCreatedAt = rideCreatedAt,
        rideStatus = castRideStatus' rideStatus,
        driverName = driverName,
        driverPhoneNo = driverPhoneNumber,
        cancelledBy = cancelledBy,
        cancellationReasonCode = cancellationReasonCode
      }

castRideStatus' :: DRide.RideStatus -> Common.RideStatus
castRideStatus' = \case
  DRide.UPCOMING -> Common.RIDE_UPCOMING
  DRide.NEW -> Common.RIDE_NEW
  DRide.INPROGRESS -> Common.RIDE_INPROGRESS
  DRide.COMPLETED -> Common.RIDE_COMPLETED
  DRide.CANCELLED -> Common.RIDE_CANCELLED

---------------------------------------------------------------------------------------------------
ticketRideList :: ShortId DM.Merchant -> Context.City -> Maybe (ShortId Common.Ride) -> Maybe Text -> Maybe Text -> Maybe Text -> Flow Common.TicketRideListRes
ticketRideList merchantShortId opCity mbRideShortId countryCode mbPhoneNumber _ = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let totalRides = 5
  let mbShortId = coerce @(ShortId Common.Ride) @(ShortId DRide.Ride) <$> mbRideShortId
  case (mbShortId, mbPhoneNumber) of
    (Just shortId, _) -> do
      ride <- QRide.findRideByRideShortId shortId >>= fromMaybeM (InvalidRequest "Ride ShortId Not Found")
      rideDetail <- rideInfo merchant.id merchantOpCityId Nothing (cast ride.id) Nothing []
      let ticketRideDetail = makeRequiredRideDetail ride.driverId (ride, rideDetail)
      return Common.TicketRideListRes {rides = [ticketRideDetail]}
    (Nothing, Just number) -> do
      no <- getDbHash number
      let code = fromMaybe "+91" countryCode
      person <- runInReplica $ QPerson.findByMobileNumberAndMerchantAndRole code no merchant.id DP.DRIVER >>= fromMaybeM (PersonWithPhoneNotFound number)
      ridesAndBooking <- QRide.findAllByDriverId person.id (Just totalRides) (Just 0) Nothing [] Nothing Nothing 19800
      let lastNRides = map fst ridesAndBooking
      ridesDetail <- mapM (\ride -> rideInfo merchant.id merchantOpCityId Nothing (cast ride.id) Nothing []) lastNRides
      let rdList = zipWith (curry (makeRequiredRideDetail person.id)) lastNRides ridesDetail
      return Common.TicketRideListRes {rides = rdList}
    (Nothing, Nothing) -> throwError $ InvalidRequest "Ride Short Id or Phone Number Not Received"
  where
    makeRequiredRideDetail :: Id DP.Person -> (DRide.Ride, Common.RideInfoRes) -> Common.RideInfo
    makeRequiredRideDetail personId (ride, detail) =
      Common.RideInfo
        { rideShortId = coerce @(ShortId DRide.Ride) @(ShortId Common.Ride) ride.shortId,
          customerName = detail.customerName,
          customerPhoneNo = detail.customerPhoneNo,
          driverName = detail.driverName,
          driverPhoneNo = detail.driverPhoneNo,
          vehicleNo = detail.vehicleNo,
          status = detail.bookingStatus,
          rideCreatedAt = ride.createdAt,
          pickupLocationLat = Just detail.customerPickupLocation.lat,
          pickupLocationLon = Just detail.customerPickupLocation.lon,
          pickupLocationStreet = detail.customerPickupLocation.street,
          pickupLocationCity = detail.customerPickupLocation.city,
          pickupLocationState = detail.customerPickupLocation.state,
          pickupLocationCountry = detail.customerPickupLocation.country,
          pickupLocationBuilding = detail.customerPickupLocation.building,
          pickupLocationAreaCode = detail.customerPickupLocation.areaCode,
          pickupLocationArea = detail.customerPickupLocation.area,
          dropLocationLat = (.lat) <$> detail.customerDropLocation,
          dropLocationLon = (.lon) <$> detail.customerDropLocation,
          dropLocationStreet = (.street) =<< detail.customerDropLocation,
          dropLocationCity = (.city) =<< detail.customerDropLocation,
          dropLocationState = (.state) =<< detail.customerDropLocation,
          dropLocationCountry = (.country) =<< detail.customerDropLocation,
          dropLocationBuilding = (.building) =<< detail.customerDropLocation,
          dropLocationAreaCode = (.areaCode) =<< detail.customerDropLocation,
          dropLocationArea = (.area) =<< detail.customerDropLocation,
          fare = detail.actualFare,
          fareWithCurrency = detail.actualFareWithCurrency,
          personId = cast personId,
          classification = Ticket.DRIVER
        }

---------------------------------------------------------------------------------------------------
getActualRoute :: MonadFlow m => (Maybe Double, Maybe Double, UTCTime, Maybe Double, Maybe CHDriverEda.Status) -> m Common.ActualRoute
getActualRoute (lat, lon, timestamp, accuracy, rideStatus) =
  case (lat, lon) of
    (Just lat', Just lon') -> do
      let rideStatus' = castRideStatus <$> rideStatus
      pure Common.ActualRoute {lat = lat', lon = lon', rideStatus = rideStatus', ..}
    _ -> throwError $ InvalidRequest "Couldn't find driver's location."
  where
    castRideStatus :: CHDriverEda.Status -> Common.Status
    castRideStatus CHDriverEda.ON_RIDE = Common.ON_RIDE
    castRideStatus CHDriverEda.ON_PICKUP = Common.ON_PICKUP
    castRideStatus CHDriverEda.IDLE = Common.IDLE

rideRoute :: ShortId DM.Merchant -> Context.City -> Id Common.Ride -> Flow Common.RideRouteRes
rideRoute merchantShortId opCity reqRideId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let rideId = cast @Common.Ride @DRide.Ride reqRideId
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  unless (merchant.id == booking.providerId && merchantOpCity.id == booking.merchantOperatingCityId) $ throwError (RideDoesNotExist rideId.getId)
  -- version 2
  let firstDate = ride.createdAt
      lastDate = addUTCTime (intToNominalDiffTime 86400) ride.createdAt
  driverEdaKafkaList <- CHDriverEda.findAllTuple firstDate lastDate ride.driverId (Just rideId)
  logDebug $ "clickhouse driverEdaKafka res v2: " <> show driverEdaKafkaList
  actualRoute <- mapM getActualRoute driverEdaKafkaList

  when (null actualRoute) $ throwError $ InvalidRequest "No route found for this ride."

  pure
    Common.RideRouteRes
      { actualRoute
      }

---------------------------------------------------------------------
rideInfo ::
  ( EncFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    BeamFlow m r,
    Transactionable m,
    EsqDBReplicaFlow m r,
    HasFlowEnv m r '["ltsCfg" ::: LT.LocationTrackingeServiceConfig],
    HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    CH.HasClickhouseEnv CH.ATLAS_KAFKA m,
    HasShortDurationRetryCfg r c
  ) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Language ->
  Id Common.Ride ->
  Maybe Bool ->
  [Common.RideDetailGroup] ->
  m Common.RideInfoRes
rideInfo merchantId merchantOpCityId mbLanguage reqRideId mbFinanceData detailGroups = do
  let hasGroup = (`elem` detailGroups)
  let rideId = cast @Common.Ride @DRide.Ride reqRideId
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  rideDetails <- runInReplica $ QRideDetails.findById rideId >>= fromMaybeM (RideNotFound rideId.getId) -- FIXME RideDetailsNotFound
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound rideId.getId)
  mQuote <- runInReplica $ DQ.findById (Id booking.quoteId)
  let driverId = ride.driverId
  city <- CQMOC.findById ride.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantOpCityId: " <> ride.merchantOperatingCityId.getId)
  -- merchant access checking
  unless (merchantId == booking.providerId && merchantOpCityId == booking.merchantOperatingCityId) $ throwError (RideDoesNotExist rideId.getId)

  riderId <- booking.riderId & fromMaybeM (BookingFieldNotPresent "rider_id")
  riderDetails <- runInReplica $ QRiderDetails.findById riderId >>= fromMaybeM (RiderDetailsNotFound rideId.getId)
  mDriverLocation <- do
    driverLocations <- LF.driversLocationByCloudType [driverId] ride.cloudType
    return $ listToMaybe driverLocations

  mbBCReason <-
    if ride.status == DRide.CANCELLED
      then runInReplica $ QBCReason.findByRideId (Just rideId) -- it can be Nothing if cancelled by user
      else pure Nothing
  -- per-ride columns preferred (correct under reallocation), BCR as fallback for old rides
  let cancellationReason =
        (coerce @DCReason.CancellationReasonCode @Common.CancellationReasonCode <$>) $ maybe (join $ mbBCReason <&> (.reasonCode)) Just ride.cancellationReasonCode
  let cancelledBy = castCancellationSource <$> maybe (mbBCReason <&> (.source)) Just (ride.cancelledBy >>= (readMaybe . T.unpack))
  let cancelledTime = case ride.status of
        DRide.CANCELLED -> Just ride.updatedAt
        _ -> Nothing
  customerPhoneNo <- decrypt riderDetails.mobileNumber
  driverPhoneNo <- mapM decrypt rideDetails.driverNumber
  (nextStopLoc, lastStopLoc) <- case booking.tripCategory of
    DTC.Rental _ -> rentalNextAndLastStop ride booking
    DTC.IntercityRental _ _ -> rentalNextAndLastStop ride booking
    _ -> return (Nothing, Nothing)
  now <- getCurrentTime
  let firstDate = addUTCTime (intToNominalDiffTime (-300)) ride.createdAt
      lastDate = addUTCTime (intToNominalDiffTime 300) ride.createdAt
  driverEdaKafkaList <- CHDriverEda.findAllTuple firstDate lastDate ride.driverId (Just ride.id)
  let driverEdaKafka = listToMaybe driverEdaKafkaList
  let driverStartLocation = (\(lat, lon, _, _, _) -> KEMT.LatLong <$> lat <*> lon) =<< driverEdaKafka
  mbIsDestinationEdited <- case booking.isPickupOrDestinationEdited of
    Just True -> do
      mbBookingUpdateReq <- runInReplica $ QBUR.findLocationEditByBookingIdAndStatus ride.bookingId DBUR.DRIVER_ACCEPTED
      case mbBookingUpdateReq of
        Just _ -> return $ Just True
        Nothing -> return Nothing
    _ -> pure Nothing
  stopInformationDomain <- runInReplica $ QSI.findAllByRideId ride.id
  let stopInformation = Just $ mkStopInformation <$> stopInformationDomain
  -- Finance data (populated only when financeData=true)
  (grossRideValue, subscriptionOffsetAmount, cancellationCharges, gstApplicableFlag, gstRate, gstAmount, cgstAmount, sgstAmount, igstAmount, vatApplicableFlag, vatRate, vatAmount, tdsApplicableFlag, tdsRate, tdsAmount, netPayableToDriver, paymentMode, paymentStatus, paymentReferenceInternal, walletTransactions, invoiceIds) <-
    -- the FINANCE group is the detail-group equivalent of financeData=true
    if mbFinanceData == Just True || hasGroup Common.FINANCE
      then do
        let bookingIdStr = booking.id.getId
        -- All ledger entries for this booking
        allLedgerEntries <- QLedgerExtra.findAllByReferenceId bookingIdStr
        -- Filter to wallet credit reference types only
        let walletCreditEntries = filter (\e -> e.referenceType `elem` FinanceWallet.walletCreditRefs) allLedgerEntries
        -- Determine the owner's wallet account for amount signing
        mbFinanceFleetOwnerId <- QFDA.resolveFinanceFleetOwner ride.driverId ride.fleetOwnerId
        let (ownerCounterpartyType, ownerId) = case mbFinanceFleetOwnerId of
              Just fleetOwnerId -> (Lib.Finance.Domain.Types.Account.FLEET_OWNER, fleetOwnerId.getId)
              Nothing -> (Lib.Finance.Domain.Types.Account.DRIVER, ride.driverId.getId)
        mbOwnerAccount <- FinanceWallet.getWalletAccountByOwner ownerCounterpartyType ownerId
        let mbOwnerAccId = mbOwnerAccount <&> (.id)
        -- Sign amount: positive if toAccountId == owner, negative if fromAccountId
        -- == owner, and Nothing when the entry does not touch the owner at all.
        --
        -- That last case is not hypothetical and must not fall through to a
        -- positive credit. Online ride earnings are posted as a two-leg
        -- pass-through (EndRide.Internal.postEarning): BuyerAsset -> BuyerExternal,
        -- then BuyerExternal -> OwnerLiability, BOTH carrying the same
        -- referenceType and amount. Counting the first leg doubled every online
        -- ride's net payable. GST is worse still -- online GST runs
        -- BuyerAsset -> BuyerExternal -> GovtIndirect, so neither leg touches the
        -- driver and both were being credited to them.
        let signedAmount ownerAccId e
              | e.toAccountId == ownerAccId = Just e.amount
              | e.fromAccountId == ownerAccId = Just (negate e.amount)
              | otherwise = Nothing
        -- Driver payout view: only legs the owner is actually party to.
        let ownerEntries = case mbOwnerAccId of
              Just ownerAccId -> mapMaybe (\e -> (e,) <$> signedAmount ownerAccId e) walletCreditEntries
              Nothing -> []
        let walletTxns =
              map
                ( \(e, amt) ->
                    Common.WalletTransactionItem
                      { ledgerEntryId = e.id.getId,
                        referenceType = e.referenceType,
                        amount = amt,
                        createdAt = e.createdAt
                      }
                )
                ownerEntries
        -- Subscription offset: sum of RideSubscriptionDebit entries
        let subEntries = filter (\e -> e.referenceType == FinancePrepaid.prepaidRideDebitReferenceType) allLedgerEntries
        let subOffset = if null subEntries then Nothing else Just (sum (map (.amount) subEntries))
        -- Cancellation charges: sum of cancellation-related entries
        let cancelEntries = filter (\e -> e.referenceType `elem` [FinanceWallet.walletReferenceDriverCancellationCharges, FinanceWallet.walletReferenceCustomerCancellationCharges]) allLedgerEntries
        let cancelCharges = if null cancelEntries then Nothing else Just (sum (map (.amount) cancelEntries))
        -- Net payable to driver: signed sum over the owner's own legs only.
        -- Nothing when the owner's wallet account cannot be resolved -- summing
        -- raw amounts there would reproduce the same double-count silently.
        let netPayable =
              if isNothing mbOwnerAccId || null ownerEntries
                then Nothing
                else Just (sum (map snd ownerEntries))
        -- Payment info from wallet credit entries settlement status only
        let settledEntry = listToMaybe $ filter (\e -> isJust e.settlementStatus) walletCreditEntries
        let payStatus = settledEntry >>= (fmap show . (.settlementStatus))
        let payRef = settledEntry >>= (.settlementId)
        -- Indirect tax (GST). Summarise across all RideFare rows for the
        -- booking: each row now carries only a scaled slice of cgst/sgst/igst
        -- and a per-component taxable_value after the invoice service's
        -- per-entry allocation. Keep only rows belonging to an active
        -- (non-Voided, non-Cancelled) invoice — tip regeneration voids the
        -- prior invoice without deleting its ITT rows and writes a fresh set
        -- for the replacement, so summing both would double-count. Matches
        -- the "is this invoice live" convention used by the invoice list.
        indirectTaxTxns <- QIndirectTax.findByReferenceId bookingIdStr
        bookingInvoices <- QFinanceInvoice.findByReferenceId (Just bookingIdStr)
        let activeInvoiceNums = [inv.invoiceNumber | inv <- bookingInvoices, inv.status `notElem` [FInvoice.Voided, FInvoice.Cancelled]]
            isFromActive mbNum = maybe False (`elem` activeInvoiceNums) mbNum
            mbRideFareTxn =
              summariseInvoiceTaxTxns $
                filter
                  (\txn -> txn.transactionType == FinanceIndirectTax.RideFare && isFromActive txn.invoiceNumber)
                  indirectTaxTxns
        let isCancelledRide = ride.status == DRide.CANCELLED
            isVatBooking = maybe False ((== Tax.VAT) . (.regime)) booking.taxRates
        mbRideCancellationDues <-
          if isCancelledRide
            then runInReplica (QCDD.findByRideId ride.id)
            else pure Nothing
        let mbCancellationDues = if isVatBooking then Nothing else mbRideCancellationDues
            mbCancellationFeeTax = mfilter (> 0) (mbCancellationDues >>= (.cancellationFeeTax))
            mbCancellationFee = mfilter (> 0) (mbCancellationDues >>= (.cancellationFee))
            mbCancellationTaxBreakup = mbCancellationDues >>= (.cancellationFeeTaxBreakup)
            mbVatCancellationDues = if isVatBooking then mbRideCancellationDues else Nothing
            mbVatCancellationTax = mfilter (> 0) (mbVatCancellationDues >>= (.cancellationFeeTax))
            mbVatCancellationFee = mfilter (> 0) (mbVatCancellationDues >>= (.cancellationFee))
            mbVatRideFareTxn = if isVatBooking then mbRideFareTxn else Nothing
        let gvRideValue = mbRideFareTxn <&> (.taxableValue)
        let gstFlag = Just (if isCancelledRide then isJust mbCancellationFeeTax else isJust mbRideFareTxn)
        let gstR =
              if isCancelledRide
                then (\feeTax feeBase -> realToFrac (feeTax / feeBase) * 100) <$> mbCancellationFeeTax <*> mbCancellationFee
                else mbRideFareTxn <&> (.gstRate)
        let gstAmt = if isCancelledRide then mbCancellationFeeTax else mbRideFareTxn <&> (.totalGstAmount)
        let cgstAmt = if isCancelledRide then mbCancellationTaxBreakup >>= (.cgst) else mbRideFareTxn <&> (.cgstAmount)
        let sgstAmt = if isCancelledRide then mbCancellationTaxBreakup >>= (.sgst) else mbRideFareTxn <&> (.sgstAmount)
        let igstAmt = if isCancelledRide then mbCancellationTaxBreakup >>= (.igst) else mbRideFareTxn <&> (.igstAmount)
        let vatFlag = if isVatBooking then Just (if isCancelledRide then isJust mbVatCancellationTax else isJust mbVatRideFareTxn) else Nothing
        let vatR =
              if isCancelledRide
                then (\feeTax feeBase -> realToFrac (feeTax / feeBase) * 100) <$> mbVatCancellationTax <*> mbVatCancellationFee
                else mbVatRideFareTxn >>= (.taxRate)
        let vatAmt = if isCancelledRide then mbVatCancellationTax else mbVatRideFareTxn >>= (.totalTaxAmount)
        let invoiceNums = mapMaybe (.invoiceNumber) indirectTaxTxns
        let instrumentIsCash = maybe False (`elem` [DMPM.Cash, DMPM.BoothOnline]) booking.paymentInstrument
            mbInstrumentText = T.pack . show <$> booking.paymentInstrument
            resolvedPaymentMode = case booking.ledgerWriteMode of
              Just True | instrumentIsCash -> Just "Online"
              Just False | isJust booking.paymentInstrument && not instrumentIsCash -> Just "Cash"
              _ -> mbInstrumentText
        -- Direct tax (TDS)
        directTaxTxns <- QDirectTax.findByReferenceId bookingIdStr
        let mbTdsTxn = listToMaybe directTaxTxns
        let tdsFlag = Just (isJust mbTdsTxn)
        let tdsR = mbTdsTxn <&> (.tdsRate)
        let tdsAmt = mbTdsTxn <&> (.tdsAmount)
        pure
          ( gvRideValue,
            subOffset,
            cancelCharges,
            gstFlag,
            gstR,
            gstAmt,
            cgstAmt,
            sgstAmt,
            igstAmt,
            vatFlag,
            vatR,
            vatAmt,
            tdsFlag,
            tdsR,
            tdsAmt,
            netPayable,
            resolvedPaymentMode,
            payStatus,
            payRef,
            walletTxns,
            invoiceNums
          )
      else pure (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, [], [])

  feedbacks <- runInReplica $ QFeedback.findFeedbackFromRatings [ride.id]
  let mbFeedback = listToMaybe feedbacks
  -- With no reader's language (the issue flow, the ticket ride list) the stored texts are shown as
  -- stored; a badge without a key is the text the rider platform sent.
  translatedTierName <- DRideCommon.translatedTierName mbLanguage booking
  translatedBadges <- forM feedbacks $ \feedback -> case (,) <$> mbLanguage <*> feedback.badgeKey of
    Just (language, badgeKey) -> translatedTextWithFallback feedback.badge <$> CQTranslations.findTextByKey (Just merchantOpCityId) language (FeedbackBadge_Name badgeKey)
    Nothing -> pure (textAsReceived feedback.badge)
  mbBapName <- if hasGroup Common.BUYER_APP then getBapName booking.bapId else pure Nothing
  mbPaymentCollectedBy <- if hasGroup Common.PAYMENT then getPaymentCollectedBy booking else pure Nothing
  (mbFleetOwnerName, mbFleetName, mbFleetOwnerPhoneNo) <- if hasGroup Common.FLEET_INFO then getFleetOwnerContact ride.fleetOwnerId else pure (Nothing, Nothing, Nothing)
  mbSos <- if hasGroup Common.SAFETY then maybe (pure Nothing) QSafetySos.findById ride.sosId else pure Nothing
  (mbPlannedPickupSpecialLocation, mbPlannedDropSpecialLocation, mbActualPickupSpecialLocation, mbActualDropSpecialLocation) <-
    if hasGroup Common.SPECIAL_LOCATIONS then getRideSpecialLocations booking ride else pure (Nothing, Nothing, Nothing, Nothing)
  (mbPickupEdits, mbDestinationEdits) <-
    if booking.isPickupOrDestinationEdited == Just True
      then do
        pickupEdits <- getPickupEdits booking.id
        destinationEdits <- getDestinationEdits booking.id ride.currency
        pure (mfilter (not . null) (Just pickupEdits), mfilter (not . null) (Just destinationEdits))
      else pure (Nothing, Nothing)
  let inGroup :: Common.RideDetailGroup -> Maybe a -> Maybe a
      inGroup group value = if hasGroup group then value else Nothing

  pure
    Common.RideInfoRes
      { rideId = cast @DRide.Ride @Common.Ride ride.id,
        customerName = booking.riderName,
        customerPhoneNo,
        customerCountryCode = Just riderDetails.mobileCountryCode,
        rideOtp = ride.otp,
        customerPickupLocation = mkLocationAPIEntity booking.fromLocation,
        customerDropLocation = mkLocationAPIEntity <$> booking.toLocation,
        actualDropLocation = ride.tripEndPos,
        isDestinationEdited = mbIsDestinationEdited,
        driverId = cast @DP.Person @Common.Driver driverId,
        driverName = rideDetails.driverName,
        pickupDropOutsideOfThreshold = ride.pickupDropOutsideOfThreshold,
        driverPhoneNo,
        driverCountryCode = rideDetails.driverCountryCode,
        vehicleNo = rideDetails.vehicleNumber,
        driverStartLocation = driverStartLocation,
        driverCurrentLocation = getCoordinates <$> mDriverLocation,
        rideBookingTime = booking.createdAt,
        estimatedDriverArrivalTime = (\quote -> realToFrac quote.durationToPickup `addUTCTime` ride.createdAt) <$> mQuote,
        actualDriverArrivalTime = ride.driverArrivalTime,
        fleetOwnerId = fmap getId ride.fleetOwnerId,
        rideStartTime = ride.tripStartTime,
        rideEndTime = ride.tripEndTime,
        rideDistanceEstimated = booking.estimatedDistance,
        rideDistanceActual = roundToIntegral ride.traveledDistance,
        chargeableDistance = ride.chargeableDistance,
        maxEstimatedDistance = highPrecMetersToMeters <$> booking.maxEstimatedDistance,
        rideDistanceEstimatedWithUnit = convertMetersToDistance booking.distanceUnit <$> booking.estimatedDistance,
        rideDistanceActualWithUnit = convertHighPrecMetersToDistance ride.distanceUnit ride.traveledDistance,
        chargeableDistanceWithUnit = convertMetersToDistance ride.distanceUnit <$> ride.chargeableDistance,
        maxEstimatedDistanceWithUnit = convertHighPrecMetersToDistance booking.distanceUnit <$> booking.maxEstimatedDistance,
        estimatedRideDuration = secondsToMinutes <$> booking.estimatedDuration,
        estimatedFare = roundToIntegral booking.estimatedFare,
        estimatedFareWithCurrency = PriceAPIEntity booking.estimatedFare booking.currency,
        actualFare = roundToIntegral <$> ride.fare,
        actualFareWithCurrency = flip PriceAPIEntity ride.currency <$> ride.fare,
        driverOfferedFare = roundToIntegral <$> ((.fareParams.driverSelectedFare) =<< mQuote),
        driverOfferedFareWithCurrency = flip PriceAPIEntity ride.currency <$> ((.fareParams.driverSelectedFare) =<< mQuote),
        pickupDuration = timeDiffInMinutes <$> ride.tripStartTime <*> (Just ride.createdAt),
        rideDuration = timeDiffInMinutes <$> ride.tripEndTime <*> ride.tripStartTime,
        bookingStatus = mkBookingStatus ride now,
        cancelledTime,
        cancelledBy,
        cancellationReason,
        driverInitiatedCallCount = -1,
        scheduledAt = Just booking.startTime,
        tripCategory = castTripCategory booking.tripCategory, -- TODO :: Deprecated, please do not maintain this in future. `tripCategory` is replaced with `tripCategoryV2`
        tripCategoryV2 = booking.tripCategory,
        bookingToRideStartDuration = timeDiffInMinutes <$> ride.tripStartTime <*> (Just booking.createdAt),
        distanceCalculationFailed = ride.distanceCalculationFailed,
        driverDeviatedFromRoute = ride.driverDeviatedFromRoute,
        vehicleVariant = rideDetails.vehicleVariant,
        nextStopLocation = mkLocationAPIEntity <$> nextStopLoc,
        lastStopLocation = mkLocationAPIEntity <$> lastStopLoc,
        vehicleServiceTierName = translatedTierName,
        endOtp = ride.endOtp,
        mbDefaultServiceTierName = rideDetails.defaultServiceTierName,
        rideCity = Just $ show city.city,
        merchantOperatingCityId = Just ride.merchantOperatingCityId.getId,
        rideCreatedAt = ride.createdAt,
        rideStatus = mkCommonRideStatus ride.status,
        roundTrip = booking.roundTrip,
        deliveryParcelImageId = ride.deliveryFileIds >>= lastMay & fmap getId,
        estimatedReservedDuration = timeDiffInMinutes <$> booking.returnTime <*> (Just booking.startTime),
        isPetRide = Just ride.isPetRide,
        cancellationPenaltyAmount = ride.driverCancellationPenaltyAmount,
        cancellationPenaltyWaivedReason = ride.driverCancellationPenaltyWaivedReason,
        stopInformation = stopInformation,
        grossRideValue,
        platformFee = Nothing,
        platformFeeGst = Nothing,
        subscriptionOffsetAmount,
        incentivesAmount = Nothing,
        cancellationCharges,
        gstApplicableFlag,
        gstRate,
        gstAmount,
        cgstAmount,
        sgstAmount,
        igstAmount,
        vatApplicableFlag,
        vatRate,
        vatAmount,
        tdsApplicableFlag,
        tdsRate,
        tdsAmount,
        netPayableToDriver,
        netPlatformRevenue = Nothing,
        paymentMode,
        paymentStatus,
        paymentReferenceInternal,
        walletTransactions,
        invoiceIds,
        badge = translatedBadges,
        rating = mbFeedback >>= (.rating),
        estimatedTollInfo = mkTollInfoEntities ride.estimatedTollIds ride.estimatedTollNames,
        actualTollInfo = mkTollInfoEntities ride.tollIds ride.tollNames,
        actualPickupLocation = inGroup Common.TRIP ride.tripStartPos,
        isScheduled = inGroup Common.TRIP $ Just booking.isScheduled,
        bapId = inGroup Common.BUYER_APP $ Just booking.bapId,
        bapName = mbBapName,
        paymentCollectedBy = mbPaymentCollectedBy,
        fleetOwnerName = mbFleetOwnerName,
        fleetName = mbFleetName,
        fleetOwnerPhoneNo = mbFleetOwnerPhoneNo,
        sosId = (.id.getId) <$> mbSos,
        sosStatus = (.status) <$> mbSos,
        sosCreatedAt = (.createdAt) <$> mbSos,
        sosTicketId = mbSos >>= (.ticketId),
        safetyAlertTriggered = inGroup Common.SAFETY $ Just ride.safetyAlertTriggered,
        plannedPickupSpecialLocation = mbPlannedPickupSpecialLocation,
        plannedDropSpecialLocation = mbPlannedDropSpecialLocation,
        actualPickupSpecialLocation = mbActualPickupSpecialLocation,
        actualDropSpecialLocation = mbActualDropSpecialLocation,
        recomputeReason = ride.recomputeReason,
        passedThroughDestination = ride.passedThroughDestination,
        finalFarePolicyId = (.getId) <$> ride.finalFarePolicyId,
        estimatedStaticDuration = booking.estimatedStaticDuration,
        pickupEdits = mbPickupEdits,
        destinationEdits = mbDestinationEdits
      }

mkTollInfoEntities :: Maybe [Text] -> Maybe [Text] -> Maybe [Common.TollInfoAPIEntity]
mkTollInfoEntities mbTollIds mbTollNames =
  case (mbTollIds, mbTollNames) of
    (Nothing, Nothing) -> Nothing
    _ ->
      Just $
        zipWith
          (\tollId tollName -> Common.TollInfoAPIEntity {id = tollId, name = tollName})
          (fromMaybe [] mbTollIds)
          (fromMaybe [] mbTollNames)

mkStopInformation :: DSI.StopInformation -> Common.StopInformation
mkStopInformation stopInfo =
  Common.StopInformation
    { stopId = stopInfo.id.getId,
      stopLocId = stopInfo.stopLocId.getId,
      stopOrder = stopInfo.stopOrder,
      waitingTimeStart = stopInfo.waitingTimeStart,
      waitingTimeEnd = stopInfo.waitingTimeEnd,
      stopStartLatLng = stopInfo.stopStartLatLng,
      stopEndLatLng = stopInfo.stopEndLatLng
    }

-- TODO :: Deprecated, please do not maintain this in future. `DeprecatedTripCategory` is replaced with `TripCategory`
castTripCategory :: DTC.TripCategory -> Common.DeprecatedTripCategory
castTripCategory = \case
  DTC.Rental _ -> Common.Rental
  DTC.IntercityRental _ _ -> Common.Rental
  DTC.RideShare _ -> Common.RideShare
  DTC.InterCity _ _ -> Common.InterCity
  DTC.CrossCity _ _ -> Common.CrossCity
  DTC.Ambulance _ -> Common.Ambulance
  _ -> Common.OneWay

mkLocationAPIEntity :: DLoc.Location -> Common.LocationAPIEntity
mkLocationAPIEntity loc@DLoc.Location {..} = do
  let DLoc.LocationAddress {..} = address
      id' = loc.id.getId
  Common.LocationAPIEntity {id = id', ..}

mkLocationFromLocationMapping ::
  ( CacheFlow m r,
    EsqDBFlow m r
  ) =>
  Text ->
  Int ->
  m (Maybe DLoc.Location)
mkLocationFromLocationMapping bookingId order = do
  locMap <- listToMaybe <$> QLM.findByEntityIdOrderAndVersion bookingId order QLM.latestTag
  case locMap of
    Nothing -> pure Nothing
    Just locMap_ -> QL.findById locMap_.locationId

castCancellationSource :: DBCReason.CancellationSource -> Common.CancellationSource
castCancellationSource = \case
  DBCReason.ByUser -> Common.ByUser
  DBCReason.ByDriver -> Common.ByDriver
  DBCReason.ByMerchant -> Common.ByMerchant
  DBCReason.ByAllocator -> Common.ByAllocator
  DBCReason.ByApplication -> Common.ByApplication
  DBCReason.ByFleetOwner -> Common.ByFleetOwner

timeDiffInMinutes :: UTCTime -> UTCTime -> Minutes
timeDiffInMinutes t1 = secondsToMinutes . nominalDiffTimeToSeconds . diffUTCTime t1

-- ride considered as ONGOING_6HRS if ride.status = INPROGRESS, but somehow ride.tripStartTime = Nothing
mkBookingStatus :: DRide.Ride -> UTCTime -> Common.BookingStatus
mkBookingStatus ride now = do
  let sixHours = secondsToNominalDiffTime $ Seconds 21600
  let ongoing6HrsCond = maybe True (\tripStartTime -> diffUTCTime now tripStartTime >= sixHours) ride.tripStartTime
  let upcoming6HrsCond = diffUTCTime now ride.createdAt >= sixHours
  case ride.status of
    DRide.UPCOMING -> Common.UPCOMING
    DRide.NEW | not upcoming6HrsCond -> Common.UPCOMING
    DRide.NEW -> Common.UPCOMING_6HRS
    DRide.INPROGRESS | not ongoing6HrsCond -> Common.ONGOING
    DRide.INPROGRESS -> Common.ONGOING_6HRS
    DRide.COMPLETED -> Common.COMPLETED
    DRide.CANCELLED -> Common.CANCELLED

mkCommonRideStatus :: DRide.RideStatus -> Common.RideStatus
mkCommonRideStatus rs = case rs of
  DRide.UPCOMING -> Common.RIDE_UPCOMING
  DRide.NEW -> Common.RIDE_NEW
  DRide.INPROGRESS -> Common.RIDE_INPROGRESS
  DRide.COMPLETED -> Common.RIDE_COMPLETED
  DRide.CANCELLED -> Common.RIDE_CANCELLED

---------------------------------------------------------------------
rideSync :: ShortId DM.Merchant -> Context.City -> Id Common.Ride -> Flow Common.RideSyncRes
rideSync merchantShortId opCity reqRideId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let rideId = cast @Common.Ride @DRide.Ride reqRideId
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound rideId.getId)

  -- merchant access checking
  unless (merchant.id == booking.providerId && merchantOpCity == booking.merchantOperatingCityId) $ throwError (RideDoesNotExist rideId.getId)

  logTagInfo "dashboard -> syncRide : " $ show rideId <> "; status: " <> show ride.status

  SyncRide.rideSync Nothing (Just ride) booking merchant True

---------------------------------------------------------------------

multipleRideSync :: ShortId DM.Merchant -> Context.City -> Common.MultipleRideSyncReq -> Flow Common.MultipleRideSyncRes
multipleRideSync merchantShortId opCity rideSyncReq = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  let rideIds = map (cast @Common.Ride @DRide.Ride) rideSyncReq.rideIds
  ridesBookingsZip <- QRide.findAllRidesBookingsByRideId merchant.id rideIds

  -- merchant access checking
  for_ ridesBookingsZip $ \(ride, booking) -> do unless (merchant.id == booking.providerId && merchantOpCity.id == booking.merchantOperatingCityId) $ throwError (RideDoesNotExist ride.id.getId)
  logTagInfo "dashboard -> syncRide : " $ show rideIds <> "; status: " <> show (map fun ridesBookingsZip)
  rideDataResult <-
    mapM
      ( \(ride, booking) ->
          mapLeft show
            <$> ( withTryCatch "mkMultipleRideData:multipleRideSync" $
                    mkMultipleRideData ride.id <$> SyncRide.rideSync Nothing (Just ride) booking merchant True
                )
      )
      ridesBookingsZip
  return
    Common.MultipleRideSyncRes
      { list = rideDataResult
      }
  where
    fun (ride, _) = ride.status

mkMultipleRideData :: Id DRide.Ride -> Common.RideSyncRes -> Common.MultipleRideData
mkMultipleRideData rideId Common.RideSyncRes {..} =
  Common.MultipleRideData
    { rideId = cast @DRide.Ride @Common.Ride rideId,
      ..
    }

---------------------------------------------------------------------
currentActiveRide :: ShortId DM.Merchant -> Text -> Flow (Id Common.Ride)
currentActiveRide _ vehicleNumber = do
  vehicle <- VQuery.findByRegistrationNo vehicleNumber >>= fromMaybeM (VehicleNotFound vehicleNumber)
  activeRide <- runInReplica $ QRideLite.getLatestActiveByDriverIdLite vehicle.driverId >>= fromMaybeM NoActiveRidePresent
  let rideId = cast @DRide.Ride @Common.Ride activeRide.id
  pure rideId

---------------------------------------------------------------------

bookingWithVehicleNumberAndPhone :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Common.BookingWithVehicleAndPhoneReq -> Flow Common.BookingWithVehicleAndPhoneRes
bookingWithVehicleNumberAndPhone merchant merchantOpCityId req = do
  alreadyInProcess :: Maybe Bool <- Redis.safeGet apiProcessKey
  if isNothing alreadyInProcess
    then do
      Redis.setExp apiProcessKey True 60
      phoneNumberHash <- getDbHash req.phoneNumber
      person <- QPerson.findByMobileNumberAndMerchantAndRole req.countryCode phoneNumberHash merchant.id DP.DRIVER >>= fromMaybeM (DriverNotFound req.phoneNumber)
      mblinkedVehicle <- VQuery.findById person.id
      mbRecentRide :: Maybe Text <- Redis.safeGet $ SRide.makeStartRideIdKey person.id
      when (isJust mbRecentRide) $ throwError RecentActiveRide
      when req.endRideForVehicle do
        mbvehicle <- VQuery.findByRegistrationNo req.vehicleNumber
        whenJust mbvehicle $ \vehicle -> do
          activeRideId <- runInReplica $ QRide.getLatestActiveByDriverId vehicle.driverId
          whenJust activeRideId $ \rideId -> endActiveRide rideId.id merchant.id merchantOpCityId
      when req.endRideForDriver do
        activeRideId <- runInReplica $ QRide.getLatestActiveByDriverId person.id
        whenJust activeRideId $ \rideId -> endActiveRide rideId.id merchant.id merchantOpCityId
      now <- getCurrentTime
      case mblinkedVehicle of
        Just vehicle -> do
          unless (vehicle.registrationNo == req.vehicleNumber) $ do
            tryLinkinRC person.id merchant.id now
        Nothing -> do
          tryLinkinRC person.id merchant.id now
      Redis.del apiProcessKey
      return
        Common.BookingWithVehicleAndPhoneRes
          { driverId = person.id.getId
          }
    else throwError $ InvalidRequest "Multiple call for same API"
  where
    apiProcessKey = "bookingWithVehicleNumberAndPhone:phoneNumber-" <> (show req.phoneNumber)
    tryLinkinRC personId merchantId now = do
      vehicleRC <- RCQuery.findLastVehicleRCWrapper req.vehicleNumber >>= fromMaybeM VehicleIsNotRegistered
      mRCAssociation <- DAQuery.findLatestByRCIdAndDriverId vehicleRC.id personId
      case mRCAssociation of
        Just assoc -> do
          when (maybe True (now >) assoc.associatedTill) $ -- if that association is old, create new association for that driver
            createRCAssociation personId vehicleRC
        Nothing -> createRCAssociation personId vehicleRC
      let rcStatusReq =
            DomainRC.RCStatusReq
              { rcNo = req.vehicleNumber,
                isActivate = True,
                supportsTakeoverPhoto = Nothing
              }
      void $ DomainRC.linkRCStatus (personId, merchantId, merchantOpCityId) DomainRC.TaxiBooth rcStatusReq
    createRCAssociation driverId rc = do
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
      createDriverRCAssociationIfPossible transporterConfig driverId rc

endActiveRide :: Id DRide.Ride -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Flow ()
endActiveRide rideId merchantId merchantOperatingCityId = do
  let dashboardReq = EHandler.DashboardEndRideReq {point = Nothing, merchantId, merchantOperatingCityId, odometer = Nothing}
  shandle <- EHandler.buildEndRideHandle merchantId merchantOperatingCityId (Just rideId) False
  void $ EHandler.dashboardEndRide shandle rideId dashboardReq

fareBreakUp :: ShortId DM.Merchant -> Context.City -> Id Common.Ride -> Flow Common.FareBreakUpRes
fareBreakUp merchantShortId opCity reqRideId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant (Just opCity)
  let rideId = cast @Common.Ride @DRide.Ride reqRideId
  ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound rideId.getId)
  unless (merchant.id == booking.providerId && merchantOpCityId == booking.merchantOperatingCityId) $ throwError (RideDoesNotExist rideId.getId)
  actualFareBreakUp <- case ride.fareParametersId of
    Just fareParamsId -> runInReplica $ SQFP.findById fareParamsId
    Nothing -> pure Nothing
  -- The policy the ride was priced with, as snapshotted at quote time. It is cached, not
  -- stored, so both fields are absent once that snapshot has expired.
  mbFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
  mbRideDetails <- runInReplica $ QRideDetails.findById rideId
  let mbWaitingChargeInfo = mbFarePolicy >>= DRideCommon.getWaitingChargeInfo booking.estimatedDistance (mbRideDetails >>= (.vehicleAge))
  return
    Common.FareBreakUpRes
      { estimatedFareBreakUp = Just $ buildFareBreakUp mbWaitingChargeInfo booking.discountAmount booking.fareParams,
        actualFareBreakUp = case actualFareBreakUp of
          Just fareParams -> Just $ buildFareBreakUp mbWaitingChargeInfo ride.discountAmount fareParams
          Nothing -> Nothing
      }

-- | The ride's gross / net fares and cash / online amounts, and its charges grouped for the fare breakup.
-- The ride must already be checked to belong to the dashboard's merchant and city.
rideFinanceInfo :: Maybe Language -> DRide.Ride -> Flow Common.RideFinanceInfoRes
rideFinanceInfo mbLanguage ride = do
  booking <- runInReplica $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  finalFareParams <- maybe (pure Nothing) (runInReplica . SQFP.findById) ride.fareParametersId
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing
  mbCancellationDues <- if isJust ride.cancellationChargesOnCancel then runInReplica (QCDD.findByRideId ride.id) else pure Nothing
  -- A city without a groups config gets no charges at all, so the dashboard can keep its own fare table.
  charges <- maybe (pure []) (chargeGroups (fromMaybe ENGLISH mbLanguage) booking ride finalFareParams mbCancellationDues mbTransporterConfig) (mbTransporterConfig >>= (.customerPayableFareBreakupSubItemsDashboardConfig))
  -- Net, cash and online are worked out by the driver app's own function, so they always match what the driver sees.
  let amounts = DRideCommon.computeRideAmounts finalFareParams mbCancellationDues booking ride
      price cur amt = PriceAPIEntity amt cur
      -- Gross is what the customer is charged: the fare before discount minus the discount.
      gross cur fareAmount mbDiscount = price cur (fareAmount - fromMaybe 0 mbDiscount)
  pure
    Common.RideFinanceInfoRes
      { fare =
          Common.RideFinanceInfoFare
            { fareBeforeDiscountEstimated = price booking.currency booking.estimatedFare,
              discountEstimated = price booking.currency <$> booking.discountAmount,
              grossEstimated = gross booking.currency booking.estimatedFare booking.discountAmount,
              fareBeforeDiscountActual = price ride.currency <$> ride.fare,
              discountActual = price ride.currency <$> ride.discountAmount,
              grossActual = (\actualFare -> gross ride.currency actualFare ride.discountAmount) <$> ride.fare,
              driverGrossEstimated = price booking.currency amounts.estimatedBaseFareGross,
              driverGrossActual = price ride.currency <$> (amounts.computedFareGross <|> amounts.cancellationCompensationGross),
              netEstimated = price booking.currency amounts.estimatedBaseFareNet,
              netActual = price ride.currency <$> (amounts.computedFareNet <|> amounts.cancellationCompensationNet),
              amountToCollectInCash = price ride.currency <$> amounts.mbAmountToCollectInCash,
              amountToBeSettledOnline = price ride.currency <$> amounts.mbAmountToBeSettledOnline
            },
        charges
      }

-- | The groups of the driver app's earnings card for "fare paid by customer", grouped by the dashboard's config:
-- estimated from the booking alone, actual from the ride once it has a final fare. The buyer discount is put,
-- unchanged, in an adjustments group of its own.
chargeGroups :: Language -> SRB.Booking -> DRide.Ride -> Maybe DFP.FareParameters -> Maybe DCDD.CancellationDuesDetails -> Maybe DTConf.TransporterConfig -> [FareBreakupNode] -> Flow [Common.RideFinanceInfoChargeGroup]
chargeGroups language booking ride finalFareParams mbCancellationDues mbTransporterConfig groupsConfig = do
  labels <- DRideCommon.fetchEarningsLabels ride.merchantOperatingCityId language
  mbFullFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
  adjustmentsTitle <- storedText <$> CQTranslations.findTextByKey (Just ride.merchantOperatingCityId) language (Earnings_Label Adjustments)
  let mbTaxRates = DRideCommon.rideDriverTaxRates booking mbFullFarePolicy mbTransporterConfig
      (customerBearsCharge, driverBearsCharge) = DRideCommon.paymentChargeBearers ride.paymentChargeBearer
  estimatedEarnings <- DRideCommon.buildBookingEarnings language labels booking (Just groupsConfig) mbTaxRates
  mbActualEarnings <-
    if isJust ride.fare
      then Just <$> DRideCommon.buildRideEarnings language labels booking ride booking.fareParams finalFareParams (mfilter (not . SCD.carriedInRiderBalance) mbCancellationDues) customerBearsCharge driverBearsCharge (Just groupsConfig) mbTaxRates Nothing
      else pure Nothing
  let farePaidGroups earnings = maybe [] (concatMap (inAdjustments (Just (fromMaybe "Adjustments" adjustmentsTitle))) . (.subItems)) (find ((== "FARE_PAID_BY_CUSTOMER") . (.title)) earnings.fareBreakup)
  pure
    [ Common.RideFinanceInfoChargeGroup {key, title = titleOf key mbEstimated mbActual, estimated = amountOf <$> mbEstimated, actual = amountOf <$> mbActual, rows}
      | (key, mbEstimated, mbActual) <- pairByKey (farePaidGroups estimatedEarnings) (foldMap farePaidGroups mbActualEarnings),
        let rows = [Common.RideFinanceInfoChargeRow {key = rowKey, title = titleOf rowKey mbEstimatedRow mbActualRow, estimated = amountOf <$> mbEstimatedRow, actual = amountOf <$> mbActualRow} | (rowKey, mbEstimatedRow, mbActualRow) <- pairByKey (foldMap (.subItems) mbEstimated) (foldMap (.subItems) mbActual)]
    ]
  where
    inAdjustments title item
      | item.title == "BUYER_DISCOUNT" = [FareUISubItem {title = "ADJUSTMENTS", price = item.price, uiTranslation = title, _type = item._type, subItems = [item]}]
      | otherwise = [item]
    -- Each key with its estimated and actual line, in the order the lines come.
    pairByKey estimatedLines actualLines = [(key, lineOf key estimatedLines, lineOf key actualLines) | key <- nub (map (.title) (estimatedLines <> actualLines))]
    lineOf key = find ((== key) . (.title))
    -- The card shows deductions as positive amounts.
    amountOf line = PriceItemAPIEntity (if line._type == Deduction then negate line.price.amount else line.price.amount) line.price.currency
    -- The label the earnings card read, else the key.
    titleOf key mbEstimated mbActual = textAsReceived (fromMaybe key ((mbActual <|> mbEstimated) >>= (.uiTranslation)))

buildFareBreakUp :: Maybe DFPC.WaitingChargeInfo -> Maybe HighPrecMoney -> DFP.FareParameters -> Common.FareBreakUp
buildFareBreakUp mbWaitingChargeInfo mbDiscount DFP.FareParameters {..} = do
  Common.FareBreakUp
    { fareParametersDetails = buildFareParametersDetails fareParametersDetails,
      driverSelectedFare = roundToIntegral <$> driverSelectedFare,
      customerExtraFee = roundToIntegral <$> customerExtraFee,
      serviceCharge = roundToIntegral <$> serviceCharge,
      govtCharges = roundToIntegral <$> govtCharges,
      baseFare = roundToIntegral baseFare,
      waitingCharge = roundToIntegral <$> waitingCharge,
      rideExtraTimeFare = roundToIntegral <$> rideExtraTimeFare,
      nightShiftCharge = roundToIntegral <$> nightShiftCharge,
      congestionCharge = roundToIntegral <$> congestionCharge,
      driverSelectedFareWithCurrency = flip PriceAPIEntity currency <$> driverSelectedFare,
      customerExtraFeeWithCurrency = flip PriceAPIEntity currency <$> customerExtraFee,
      serviceChargeWithCurrency = flip PriceAPIEntity currency <$> serviceCharge,
      govtChargesWithCurrency = flip PriceAPIEntity currency <$> govtCharges,
      baseFareWithCurrency = PriceAPIEntity baseFare currency,
      waitingChargeWithCurrency = flip PriceAPIEntity currency <$> waitingCharge,
      rideExtraTimeFareWithCurrency = flip PriceAPIEntity currency <$> rideExtraTimeFare,
      nightShiftChargeWithCurrency = flip PriceAPIEntity currency <$> nightShiftCharge,
      customerCancellationDuesWithCurrency = flip PriceAPIEntity currency <$> customerCancellationDues,
      tollChargesWithCurrency = flip PriceAPIEntity currency <$> tollCharges,
      congestionChargeWithCurrency = flip PriceAPIEntity currency <$> congestionCharge,
      parkingChargeWithCurrency = flip PriceAPIEntity currency <$> (if edcCollectsParking || (isNothing parkingCharge && isNothing airportEntryFee) then Nothing else Just (fromMaybe 0 parkingCharge + fromMaybe 0 airportEntryFee + fromMaybe 0 airportEntryFeeTax)),
      tollFareTaxWithCurrency = flip PriceAPIEntity currency <$> tollFareTax,
      discountWithCurrency = flip PriceAPIEntity currency <$> mbDiscount,
      negotiatedFareDeltaWithCurrency = flip PriceAPIEntity currency <$> negotiatedFareDelta,
      schedulingChargeWithCurrency = flip PriceAPIEntity currency <$> schedulingCharge,
      petChargesWithCurrency = flip PriceAPIEntity currency <$> petCharges,
      luggageChargeWithCurrency = flip PriceAPIEntity currency <$> luggageCharge,
      stopChargesWithCurrency = flip PriceAPIEntity currency <$> stopCharges,
      priorityChargesWithCurrency = flip PriceAPIEntity currency <$> priorityCharges,
      addOnChargesWithCurrency = flip PriceAPIEntity currency <$> addOnCharges,
      driverAllowanceWithCurrency = flip PriceAPIEntity currency <$> driverAllowance,
      airportConvenienceFeeWithCurrency = flip PriceAPIEntity currency <$> airportConvenienceFee,
      insuranceChargeWithCurrency = flip PriceAPIEntity currency <$> insuranceCharge,
      returnFeeChargeWithCurrency = flip PriceAPIEntity currency <$> returnFeeCharge,
      boothChargeWithCurrency = flip PriceAPIEntity currency <$> boothCharge,
      rideEditChargeWithCurrency = flip PriceAPIEntity currency <$> rideEditCharge,
      fareRoundOffWithCurrency = (\roundOff -> PriceItemAPIEntity (HighPrecMoneyItem roundOff) currency) <$> fareRoundOff,
      minimumFareAdditionWithCurrency = flip PriceAPIEntity currency <$> minimumFareAddition,
      acUpgradeChargeWithCurrency = flip PriceAPIEntity currency <$> acUpgradeCharge,
      cardChargeWithCurrency = flip PriceAPIEntity currency <$> (cardCharge >>= \card -> if isNothing card.onFare && isNothing card.fixed then Nothing else Just (fromMaybe 0 card.onFare + fromMaybe 0 card.fixed)),
      paymentProcessingFeeWithCurrency = flip PriceAPIEntity currency <$> paymentProcessingFee,
      paymentProcessingFeeTaxWithCurrency = flip PriceAPIEntity currency <$> paymentProcessingFeeTax,
      parkingChargeTaxWithCurrency = if edcCollectsParking then Nothing else flip PriceAPIEntity currency <$> parkingChargeTax,
      conditionalChargesWithCurrency = if null conditionalCharges then Nothing else Just (PriceAPIEntity (sum (map (.charge) conditionalCharges)) currency),
      customerGateFeesWithCurrency = (\items -> PriceAPIEntity (sum (map (.amount) items)) currency) <$> mfilter (not . null) customerGateFeeItems,
      negativeFareAdjustmentWithCurrency = flip PriceAPIEntity currency <$> negativeFareAdjustment,
      businessDiscountWithCurrency = if shouldApplyBusinessDiscount then flip PriceAPIEntity currency . negate <$> businessDiscount else Nothing,
      personalDiscountWithCurrency = if shouldApplyPersonalDiscount then flip PriceAPIEntity currency . negate <$> personalDiscount else Nothing,
      -- How the waiting charge is priced. The rate is absent for a flat (constant) waiting
      -- charge, which has no per-minute rate.
      waitingChargePerMin =
        mbWaitingChargeInfo >>= \info -> case info.waitingCharge of
          DFPC.PerMinuteWaitingCharge rate -> Just rate
          DFPC.ConstantWaitingCharge _ -> Nothing,
      freeWaitingTimeInMinutes = mbWaitingChargeInfo <&> (.freeWaitingTime.getMinutes),
      ..
    }
  where
    -- Parking the EDC collects is not part of the fare, as in 'fareSum'.
    edcCollectsParking = SL.edcCollectsParking fareSettlementType

buildFareParametersDetails :: DFP.FareParametersDetails -> Common.FareParametersDetails
buildFareParametersDetails = makeFareParam

makeFareParam :: DFP.FareParametersDetails -> Common.FareParametersDetails
makeFareParam (DFP.ProgressiveDetails DFP.FParamsProgressiveDetails {..}) =
  Common.ProgressiveDetails
    Common.FParamsProgressiveDetails
      { deadKmFare = roundToIntegral deadKmFare,
        extraKmFare = roundToIntegral <$> extraKmFare,
        deadKmFareWithCurrency = PriceAPIEntity deadKmFare currency,
        extraKmFareWithCurrency = flip PriceAPIEntity currency <$> extraKmFare,
        rideDurationFareWithCurrency = flip PriceAPIEntity currency <$> rideDurationFare
      }
makeFareParam (DFP.AmbulanceDetails DFP.FParamsAmbulanceDetails {..}) =
  Common.AmbulanceDetails
    Common.FParamsAmbulanceDetails
      { platformFee = flip PriceAPIEntity currency <$> platformFee,
        sgst = flip PriceAPIEntity currency <$> sgst,
        distBasedFare = PriceAPIEntity distBasedFare currency,
        cgst = flip PriceAPIEntity currency <$> cgst
      }
makeFareParam (DFP.SlabDetails DFP.FParamsSlabDetails {..}) =
  Common.SlabDetails
    Common.FParamsSlabDetails
      { platformFeeWithCurrency = flip PriceAPIEntity currency <$> platformFee,
        sgstWithCurrency = flip PriceAPIEntity currency <$> sgst,
        cgstWithCurrency = flip PriceAPIEntity currency <$> cgst,
        ..
      }
makeFareParam (DFP.RentalDetails DFP.FParamsRentalDetails {..}) =
  Common.RentalDetails
    Common.FParamsRentalDetails
      { timeFare = PriceAPIEntity timeBasedFare currency,
        distanceFare = PriceAPIEntity distBasedFare currency,
        deadKmFare = PriceAPIEntity deadKmFare currency,
        extraDistanceWithUnit = convertMetersToDistance distanceUnit extraDistance,
        ..
      }
makeFareParam (DFP.SharedRouteDetails DFP.FParamsSharedRouteDetails {..}) =
  Common.SharedRouteDetails
    Common.FParamsSharedRouteDetails
      { distanceFare = PriceAPIEntity distanceFare currency,
        timeFare = PriceAPIEntity timeFare currency,
        seatsFare = PriceAPIEntity seatsFare currency,
        occupancyDiscount = PriceAPIEntity occupancyDiscount currency,
        ..
      }
makeFareParam (DFP.InterCityDetails DFP.FParamsInterCityDetails {..}) =
  Common.InterCityDetails
    Common.FParamsInterCityDetails
      { timeFare = PriceAPIEntity timeFare currency,
        distanceFare = PriceAPIEntity distanceFare currency,
        pickupCharge = PriceAPIEntity pickupCharge currency,
        extraDistanceFare = PriceAPIEntity extraDistanceFare currency,
        extraTimeFare = PriceAPIEntity extraTimeFare currency,
        stateEntryPermitCharges = flip PriceAPIEntity currency <$> stateEntryPermitCharges
      }

---------------------------------------------------------------------
getNearby ::
  ShortId DM.Merchant ->
  Context.City ->
  Id Common.Driver ->
  Flow Common.NearbyResp
getNearby merchantShortId opCity driverId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <- CQMOC.findByMerchantIdAndCity merchant.id opCity >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> merchant.id.getId <> " city: " <> show opCity)
  driver <- QP.findById (cast driverId) >>= fromMaybeM (PersonDoesNotExist driverId.getId)
  unless (driver.merchantId == merchant.id && driver.merchantOperatingCityId == merchantOpCity.id) $
    throwError (PersonDoesNotExist driverId.getId)
  -- Read config values; both counts are gated on hotspot config presence and enableDemandHotspots
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
  let mbHotspotsConfig = transporterConfig >>= (.demandHotspotsConfig)
  case mbHotspotsConfig of
    Just configs | configs.enableDemandHotspots -> do
      let radiusMeters = fromMaybe 2000 configs.nearbyRadiusMeters
          stalenessMinutes = fromMaybe 15 configs.nearbySearchStalenessMinutes
          geohashPrecision = configs.precisionOfGeohash
      -- Get driver's current location from LTS
      driverLocs <- LF.driversLocationByCloudType [cast driverId] driver.cloudType
      driverLatLong <- case driverLocs of
        (loc : _) -> pure $ KEMT.LatLong loc.lat loc.lon
        [] -> throwError $ InvalidRequest "Driver location not found"
      -- Get nearby idle (not on ride) drivers from LTS, excluding the requesting driver
      nearbyLocs <- LF.nearBy driverLatLong.lat driverLatLong.lon (Just False) Nothing radiusMeters merchant.id Nothing Nothing Nothing
      let nearbyDriverCount = Just $ length $ filter (\loc -> loc.driverId /= cast driverId) nearbyLocs
      -- Compute cutoff score once and pass to helper (avoids repeated getCurrentTime)
      now <- getCurrentTime
      let cutoffScore = utcToMilliseconds (Time.addUTCTime (- fromIntegral (stalenessMinutes * 60)) now)
      -- Get active unserved search counts from DemandHotspots Redis (bbox-scoped, read-only)
      nearbySearchLocs <- DH.getActiveSearchLocations merchantOpCity.id driverLatLong radiusMeters cutoffScore geohashPrecision
      let nearbyCustomerCount = Just $ length nearbySearchLocs
      pure Common.NearbyResp {nearbyDriverCount, nearbyCustomerCount}
    _ -> pure Common.NearbyResp {nearbyDriverCount = Nothing, nearbyCustomerCount = Nothing}
