{-# LANGUAGE AllowAmbiguousTypes #-}

module API.UI.Issue where

import qualified "this" API.Types.RiderPlatform.Management.Ride as DRR
import qualified AWS.S3 as S3
import qualified Beckn.ACL.IGM.Issue as ACL
import qualified Beckn.ACL.IGM.IssueStatus as ACL
import Beckn.ACL.IGM.Utils
import qualified BecknV2.FRFS.Enums
import qualified BecknV2.OnDemand.Enums as OnDemandSpec
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.Ride as DRide
import Domain.Action.UI.IGM
import qualified Domain.Action.UI.Person as Fields
import qualified Domain.Action.UI.Sos as Sos
import qualified Domain.Action.UI.SupportBot as SupportBot
import Domain.Types.Booking
import qualified Domain.Types.BookingStatus as DBS
import Domain.Types.FRFSTicketBooking
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBooking
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as SP
import qualified Domain.Types.Ride as DR
import Domain.Types.TranslationKey (translatedTextToText)
import Environment
import EulerHS.Prelude hiding (elem, forM_, id)
import qualified IGM.Enums as Spec
import IssueManagement.API.UI.Issue as IA
import IssueManagement.Common.UI.Issue hiding (Booking, FRFSTicketBooking, Ride)
import qualified IssueManagement.Common.UI.Issue as Common
import qualified IssueManagement.Domain.Action.UI.Issue as Common
import qualified IssueManagement.Domain.Types.Issue.IGMIssue as DIGM
import qualified IssueManagement.Domain.Types.Issue.IssueCategory as Domain
import qualified IssueManagement.Domain.Types.Issue.IssueOption as Domain
import qualified IssueManagement.Domain.Types.Issue.IssueReport as Domain
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.CachedQueries.Issue.IssueCategory as QIC
import qualified IssueManagement.Storage.CachedQueries.Issue.IssueOption as QIO
import qualified IssueManagement.Storage.Queries.Issue.IGMConfig as QIGMConfig
import qualified IssueManagement.Storage.Queries.Issue.IGMIssue as QIGM
import qualified IssueManagement.Storage.Queries.Issue.IssueReport as QIR
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Ticket.Interface.Types as TIT
import qualified Kernel.External.Ticket.Types as TicketTypes
import Kernel.External.Types (Language)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Servant hiding (throwError)
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.CallIGMBPP as CallBPP
import SharedLogic.FRFSUtils
import qualified SharedLogic.FareBreakdown as SFareBreakdown
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import Storage.Beam.IssueManagement ()
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant as QMerchant
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.CachedQueries.Person as CQPerson
import Storage.ConfigPilot.Config.IssueConfig (IssueConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QB
import qualified Storage.Queries.BookingExtra as QBE
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory
import qualified Storage.Queries.FRFSTicketBooking as QFTB
import qualified Storage.Queries.Merchant as QM
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QR
import qualified Storage.Queries.RideExtra as QRE
import Tools.Auth
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify
import Tools.Ticket as TT

type API =
  "issue" :> TokenAuth :> IA.IssueAPI

handler :: FlowServer API
handler = externalHandler
  where
    externalHandler (personId, merchantId) =
      createIssueReport (personId, merchantId)
        :<|> issueReportCustomerList (personId, merchantId)
        :<|> issueMediaUpload (personId, merchantId)
        :<|> fetchMedia (personId, merchantId)
        :<|> mediaFileDownloadLink (personId, merchantId)
        :<|> getIssueCategory (personId, merchantId)
        :<|> getIssueOption (personId, merchantId)
        :<|> issueInfo (personId, merchantId)
        :<|> updateIssueOption (personId, merchantId)
        :<|> deleteIssue (personId, merchantId)
        :<|> updateIssueStatus (personId, merchantId)
        :<|> igmIssueStatus (personId, merchantId)
        :<|> postChatMessage (personId, merchantId)
        :<|> getChatMessages (personId, merchantId)
        :<|> postChatRead (personId, merchantId)
        :<|> getChatState' (personId, merchantId)
        :<|> getIssueTicketDetails' (personId, merchantId)

customerIssueHandle :: Common.ServiceHandle Flow
customerIssueHandle =
  Common.ServiceHandle
    { findPersonById = castPersonById,
      findRideById = castRideById,
      findMOCityById = castMOCityById,
      findMOCityByMerchantShortIdAndCity = castMOCityByMerchantShortIdAndCity,
      getRideInfo = castRideInfo,
      createTicket = castCreateTicket,
      updateTicket = castUpdateTicket,
      kaptureGetTicket = Just castKaptureGetTicket,
      getTicketStatus = Just castGetTicketStatus,
      findMerchantConfig = buildMerchantConfig,
      mbGetRideCardInfoByRideIds = Just castRideCardInfoByRideIds,
      mbCounterpartDashboardInfo = Just $ \merchantId -> do
        mbMerchant <- CQM.findById (cast merchantId)
        pure $ mbMerchant >>= \merchant -> (merchant.driverOfferBaseUrl,) <$> merchant.driverOfferMerchantShortId,
      selfLookupToken = asks (.issueLookupToken),
      mbReportACIssue = Just reportACIssue,
      mbReportIssue = Just reportIssue,
      mbFindLatestBookingByPersonId = Just findLatestBookingByRiderId,
      mbFindRideByBookingId = Just findRideByBookingId,
      mbSyncRide = Just syncRide,
      findByBookingId = castBookingById,
      findOneByBookingId = castRideByBookingId,
      findByMerchantId = castMerchantById,
      mbSendUnattendedTicketAlert = Just Sos.sendUnattendedSosTicketAlert,
      findRideByRideShortId = castRideByRideShortId,
      findByMobileNumberAndMerchantId = castPersonByMobileNumberAndMerchant,
      mbFindFRFSTicketBookingById = Just castFindFRFSTicketBookingById,
      mbFindStationByIdWithContext = Just castFindStationByIdWithContext,
      mbSendChatNotification = Just (\pid payload -> Notify.notifyOnIssueChatMessage (cast pid) payload),
      mbShouldForwardChatToTicketService = Just isXyneTicketService,
      mbFetchMediaBase64 = Just fetchMediaBase64FromS3,
      mbProbeSupportBot = Just $ \personId merchantId _mocId mbLanguage -> SupportBot.probeSupportBot (cast personId) (cast merchantId) mbLanguage,
      findIssueConfig = \mocId issueIdentifier ->
        getConfig (IssueConfigDimensions {merchantOperatingCityId = mocId.getId, identifier = show issueIdentifier}) Nothing,
      mbUpdateTicketOnService = Just castUpdateTicketOnService,
      mbUpdateTicketStatus = Just castUpdateTicketStatus,
      mbUpdateTicketCsat = Just castUpdateTicketCsat,
      mbKapturePullTicket = Nothing,
      mbUseKaptureAsSourceForOngoingIssues = Nothing,
      mbGetBookingIssueInfo = Just bookingIssueInfo
    }

-- | Fetch a MediaFile's bytes directly from S3 (returning the base64 payload
-- 'AWS.S3.get' produces). Used by the shared handler to embed attachments as
-- @data:@ URIs on outbound ticket calls so Xyne (or any HTTP-fetch-based
-- provider) doesn't have to hit rider-app's TokenAuth-protected
-- @/v2/issue/media@ endpoint. Returns 'Nothing' when the MediaFile row lacks
-- an S3 object key (e.g. inbound Xyne CDN attachments) — the caller then
-- falls back to @mediaFile.url@.
fetchMediaBase64FromS3 :: DMF.MediaFile -> Flow (Maybe Text)
fetchMediaBase64FromS3 mf = case mf.s3FilePath of
  Just s3Key -> Just <$> S3.get (T.unpack s3Key)
  Nothing -> pure Nothing

-- | Forward customer chat messages to the ticket service whenever XyneSpaces
-- is part of the merchant's issue-ticket fan-out (primary OR secondary).
-- Zendesk / Kapture receive dashboard-side updates and doubling up their
-- comment threads would duplicate content on every customer message, but
-- Xyne always needs the message appended via its threadId API, even when it
-- is running alongside another provider as a secondary.
isXyneTicketService :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> Flow Bool
isXyneTicketService _merchantId mocId = do
  mbUsage <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing
  pure $ maybe False xyneInUse mbUsage
  where
    xyneInUse c =
      c.issueTicketService == TicketTypes.XyneSpaces
        || TicketTypes.XyneSpaces `elem` fromMaybe [] c.additionalIssueTicketServices

castFindFRFSTicketBookingById :: Id Common.FRFSTicketBooking -> Flow (Maybe Common.FRFSTicketBooking)
castFindFRFSTicketBookingById ticketBookingId = do
  frfsTicketBooking <- runInReplica $ QFTB.findById (cast ticketBookingId)
  mapM
    ( \booking -> do
        quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId booking.quoteId
        let fareParameters = mkFareParameters (mkCategoryPriceItemFromQuoteCategories quoteCategories)
        return $ castFRFSTicketBooking fareParameters booking
    )
    frfsTicketBooking
  where
    castFRFSTicketBooking fareParameters booking =
      Common.FRFSTicketBooking
        { id = cast booking.id,
          merchantOperatingCityId = cast booking.merchantOperatingCityId,
          merchantId = cast booking.merchantId,
          riderId = cast booking.riderId,
          fromStationCode = booking.fromStationCode,
          toStationCode = booking.toStationCode,
          vehicleType = castVehicleType booking.vehicleType,
          price = booking.totalPrice,
          quantity = fareParameters.totalQuantity,
          status = castFRFSStatus booking.status,
          createdAt = booking.createdAt,
          updatedAt = booking.updatedAt,
          stationsJson = booking.stationsJson
        }

    castVehicleType :: BecknV2.FRFS.Enums.VehicleCategory -> Common.VehicleCategory
    castVehicleType = \case
      BecknV2.FRFS.Enums.METRO -> Common.METRO
      BecknV2.FRFS.Enums.BUS -> Common.BUS
      _ -> Common.METRO

    castFRFSStatus :: DFRFSTicketBooking.FRFSTicketBookingStatus -> Common.FRFSTicketBookingStatus
    castFRFSStatus = \case
      DFRFSTicketBooking.NEW -> Common.FRFS_NEW
      DFRFSTicketBooking.CONFIRMED -> Common.FRFS_CONFIRMED
      DFRFSTicketBooking.CANCELLED -> Common.FRFS_CANCELLED
      _ -> Common.FRFS_NEW

castFindStationByIdWithContext :: Id Common.MerchantOperatingCity -> Common.VehicleCategory -> Text -> Flow (Maybe Common.Station)
castFindStationByIdWithContext merchantOpCityId vehicleType stationId = do
  integratedBPPConfig <- SIBC.findIntegratedBPPConfig Nothing (cast merchantOpCityId) (castVehicleCategoryToOnDemand vehicleType) DIBC.APPLICATION
  mbStation <- OTPRest.getStationByGtfsIdAndStopCode stationId integratedBPPConfig

  case mbStation of
    Just station ->
      return $
        Just $
          Common.Station
            { code = station.code,
              name = station.name,
              lat = station.lat,
              lon = station.lon
            }
    Nothing -> return Nothing
  where
    castVehicleCategoryToOnDemand :: Common.VehicleCategory -> OnDemandSpec.VehicleCategory
    castVehicleCategoryToOnDemand = \case
      Common.METRO -> OnDemandSpec.METRO
      Common.BUS -> OnDemandSpec.BUS
      Common.SUBWAY -> OnDemandSpec.SUBWAY

castBookingById :: Id Common.Booking -> Flow (Maybe Common.Booking)
castBookingById bookingId = do
  booking <- runInReplica $ QB.findById (cast bookingId)
  return $ fmap castBooking booking
  where
    castBooking booking =
      Common.Booking
        { id = cast booking.id,
          bapId = Nothing,
          bapUri = Nothing,
          bppId = Just booking.providerId,
          bppUri = Just booking.providerUrl,
          quoteId = Nothing,
          providerId = cast $ Id booking.providerId,
          merchantOperatingCityId = cast booking.merchantOperatingCityId
        }

castRideByBookingId :: Id Common.Booking -> Id Common.Merchant -> Flow (Maybe Common.Ride)
castRideByBookingId bookingId merchantId = do
  ride <- runInReplica $ QR.findOneByBookingId (cast bookingId)
  merchantOpCityId <- case (.merchantOperatingCityId) =<< ride of
    Just moCityId -> return moCityId
    Nothing -> (.id) <$> CQM.getDefaultMerchantOperatingCity (fromMaybe (cast merchantId) ((.merchantId) =<< ride))
  return $ fmap (castRide merchantOpCityId) ride
  where
    castRide moCityId ride = Common.Ride (cast ride.id) (ShortId ride.shortId.getShortId) (cast moCityId) ride.createdAt (Just ride.bppRideId.getId) (maybe merchantId cast ride.merchantId) Nothing

castMerchantById :: Id Common.Merchant -> Flow (Maybe Common.Merchant)
castMerchantById merchantId = do
  merchant <- runInReplica $ QM.findById (cast merchantId)
  return $ fmap castMerchant merchant
  where
    castMerchant merchant =
      Common.Merchant
        { id = cast merchant.id,
          shortId = ShortId merchant.shortId.getShortId,
          subscriberId = ShortId merchant.subscriberId.getShortId
        }

castPersonById :: Id Common.Person -> Flow (Maybe Common.Person)
castPersonById personId = do
  person <- runInReplica $ QP.findById (cast personId)
  return $ mkPerson <$> person

castPersonByMobileNumberAndMerchant :: Text -> DbHash -> Id Common.Merchant -> Flow (Maybe Common.Person)
castPersonByMobileNumberAndMerchant mobileCountryCode numHash merchantId = do
  mbPerson <- runInReplica $ QP.findByMobileNumberAndMerchantId mobileCountryCode numHash (cast merchantId)
  return $ mkPerson <$> mbPerson

mkPerson :: SP.Person -> Common.Person
mkPerson person =
  Common.Person
    { id = cast person.id,
      language = person.language,
      firstName = person.firstName,
      lastName = person.lastName,
      middleName = person.middleName,
      mobileNumber = person.mobileNumber,
      merchantOperatingCityId = cast person.merchantOperatingCityId,
      blocked = Just person.blocked,
      merchantId = cast person.merchantId
    }

castRideById :: Id Common.Ride -> Id Common.Merchant -> Flow (Maybe Common.Ride)
castRideById rideId merchantId = do
  mbRide <- runInReplica $ QR.findById (cast rideId)
  traverse (mkRide merchantId) mbRide

castRideByRideShortId :: Id Common.Merchant -> ShortId Common.Ride -> Flow (Maybe Common.Ride)
castRideByRideShortId merchantId (ShortId rideShortId) = do
  mbRide <- runInReplica $ QR.findRideByRideShortId (ShortId rideShortId)
  traverse (mkRide merchantId) mbRide

mkRide :: Id Common.Merchant -> DR.Ride -> Flow Common.Ride
mkRide merchantId ride = do
  merchantOpCityId <- case ride.merchantOperatingCityId of
    Just moCityId -> return moCityId
    Nothing -> (.id) <$> CQM.getDefaultMerchantOperatingCity (fromMaybe (cast merchantId) ride.merchantId)
  pure $
    Common.Ride
      { id = cast ride.id,
        shortId = ShortId ride.shortId.getShortId,
        merchantOperatingCityId = cast merchantOpCityId,
        counterPartyRideId = Just ride.bppRideId.getId,
        createdAt = ride.createdAt,
        merchantId = maybe merchantId cast ride.merchantId,
        driverId = Nothing
      }

castMOCityById :: Id Common.MerchantOperatingCity -> Flow (Maybe Common.MerchantOperatingCity)
castMOCityById moCityId = do
  moCity <- CQMOC.findById (cast moCityId)
  return $ fmap castMOCity moCity

castMOCityByMerchantShortIdAndCity :: ShortId Common.Merchant -> Context.City -> Flow (Maybe Common.MerchantOperatingCity)
castMOCityByMerchantShortIdAndCity (ShortId merchantShortId) opCity = do
  merchantOpCity <- CQMOC.findByMerchantShortIdAndCity (ShortId merchantShortId) opCity
  return $ fmap castMOCity merchantOpCity

castMOCity :: DMOC.MerchantOperatingCity -> Common.MerchantOperatingCity
castMOCity moCity =
  Common.MerchantOperatingCity
    { id = cast moCity.id,
      city = moCity.city,
      merchantId = cast moCity.merchantId,
      merchantShortId = ShortId moCity.merchantShortId.getShortId
    }

castRideInfo :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> Id Common.Ride -> Flow Common.RideInfoRes
castRideInfo merchantId _ rideId = do
  rideInfoRes <-
    Redis.safeGet makeRideInfoCacheKey >>= \case
      Just res -> pure res
      Nothing -> cacheRideInfo /=<< DRide.rideInfo (cast merchantId) Nothing (cast rideId)
  mbBooking <- runInReplica $ QB.findById (Id rideInfoRes.bookingId.getId)
  mbRide <- runInReplica $ QR.findById (cast rideId)
  fareBreakdown <- forM mbBooking $ \booking -> SFareBreakdown.buildFareBreakdown booking mbRide >>= SFareBreakdown.withOfferTotals booking mbRide
  return $ castRideInfoRes fareBreakdown rideInfoRes
  where
    castRideInfoRes fareBreakdown res =
      Common.RideInfoRes
        { customerName = res.customerName,
          customerPhoneNo = fromMaybe "" res.customerPhoneNo,
          customerPickupLocation = castLocationAPIEntity res.customerPickupLocation,
          customerDropLocation = castLocationAPIEntity <$> res.customerDropLocation,
          driverName = res.driverName,
          driverPhoneNo = res.driverPhoneNo,
          vehicleNo = res.vehicleNo,
          vehicleVariant = Just res.vehicleVariant,
          vehicleServiceTierName = translatedTextToText <$> res.vehicleServiceTierName,
          actualFare = res.actualFare,
          bookingStatus = Nothing,
          merchantOperatingCityId = res.merchantOperatingCityId,
          estimatedDistance = res.estimatedDistance,
          chargeableDistance = res.chargeableDistance,
          estimatedFare = toHighPrecMoney res.estimatedFare,
          computedPrice = res.computedPrice,
          fareBreakup = transformFareBreakup <$> res.fareBreakup,
          fareBreakdown = castFareBreakdown <$> fareBreakdown,
          fareLabels = mempty,
          estimateFareBreakup = maybe [] ((\bp -> Common.EstimateFareBreakup {title = bp.title, amount = bp.price.value.amount}) <$>) res.estimateFareBP,
          rideCreatedAt = res.rideCreatedAt,
          driverArrivalTime = res.actualDriverArrivalTime,
          rideStartTime = res.rideStartTime,
          rideStatus = castRideStatus res.rideStatus,
          -- "OneWay_OneWayOnDemandDynamicOffer" -> "OneWay"
          rideType = Just $ T.takeWhile (/= '_') (T.pack (show res.tripCategory)),
          mobileCountryCode = res.mobileCountryCode
        }

    castFareBreakdown breakdown =
      Common.FareBreakdown
        { items = (\item -> Common.FareBreakdownItem {code = item.code, estimated = item.estimated, final = item.final}) <$> breakdown.items,
          estimatedTotal = breakdown.estimatedTotal,
          finalTotal = breakdown.finalTotal,
          currency = breakdown.currency,
          estimatedDistance = breakdown.estimatedDistance,
          finalDistance = breakdown.finalDistance
        }

    castLocationAPIEntity ent =
      Common.LocationAPIEntity
        { lat = ent.lat,
          lon = ent.lon,
          street = ent.address.street,
          city = ent.address.city,
          state = ent.address.state,
          country = ent.address.country,
          building = ent.address.building,
          areaCode = ent.address.areaCode,
          area = ent.address.area
        }

    transformFareBreakup :: DRR.FareBreakup -> Common.FareBreakup
    transformFareBreakup DRR.FareBreakup {..} = do
      Common.FareBreakup
        { entityType = mkEntityType entityType,
          ..
        }

    mkEntityType :: DRR.FareBreakupEntityType -> Common.FareBreakupEntityType
    mkEntityType = \case
      DRR.BOOKING_UPDATE_REQUEST -> Common.BOOKING_UPDATE_REQUEST
      DRR.BOOKING -> Common.BOOKING
      DRR.RIDE -> Common.RIDE
      DRR.INITIAL_BOOKING -> Common.INITIAL_BOOKING
      DRR.ESTIMATE -> Common.ESTIMATE
      DRR.QUOTE -> Common.QUOTE

    castRideStatus :: DRR.RideStatus -> Common.RideStatus
    castRideStatus = \case
      DRR.UPCOMING_RIDE -> Common.R_UPCOMING
      DRR.NEW -> Common.R_NEW
      DRR.INPROGRESS -> Common.R_INPROGRESS
      DRR.COMPLETED -> Common.R_COMPLETED
      DRR.CANCELLED -> Common.R_CANCELLED

    makeRideInfoCacheKey :: Text
    makeRideInfoCacheKey = "CachedQueries:RideInfo:RideId-" <> show rideId.getId

    cacheRideInfo :: DRR.RideInfoRes -> Flow ()
    cacheRideInfo rideInfoRes = do
      let shouldCacheRideInfo = elem (rideInfoRes.rideStatus) [DRR.COMPLETED, DRR.CANCELLED]
      bool (return ()) (Redis.setExp makeRideInfoCacheKey rideInfoRes 259200) shouldCacheRideInfo

castRideCardInfoByRideIds :: [Id Common.Ride] -> Flow [(Id Common.Ride, Common.IssueReportRideInfo)]
castRideCardInfoByRideIds rideIds =
  fmap catMaybes . forM rideIds $ \rideId -> do
    mbRide <- runInReplica $ QR.findById (cast rideId)
    case mbRide of
      Nothing -> pure Nothing
      Just ride -> do
        mbBooking <- runInReplica $ QB.findById ride.bookingId
        pure $
          mbBooking <&> \booking ->
            ( rideId,
              Common.IssueReportRideInfo
                { pickupAddress = locationAddressText booking.fromLocation,
                  dropAddress = bookingDropLocation booking >>= locationAddressText,
                  fare = (ride.totalFare <|> ride.fare) <&> (.amount),
                  rideDate = ride.createdAt,
                  vehicleServiceTierType = (show <$> ride.vehicleServiceTierType) <|> Just (show booking.vehicleServiceTierType)
                }
            )

-- | A cab booking as the issue flows see it: a scheduled ride without a driver
-- gets the trip details a ride would.
bookingIssueInfo :: Id Common.Booking -> Flow (Maybe Common.BookingIssueInfo)
bookingIssueInfo rideBookingId = do
  mbBooking <- runInReplica (QB.findById (cast rideBookingId))
  case mbBooking of
    Just booking -> do
      mbRide <- runInReplica (QR.findOneByBookingId booking.id)
      mbPerson :: Maybe SP.Person <- runInReplica (QP.findById booking.riderId)
      phoneNo <- case mbPerson of
        Just person -> mapM decrypt person.mobileNumber
        Nothing -> pure Nothing
      pure . Just $
        Common.BookingIssueInfo
          { bookingId = cast booking.id,
            rideId = cast . (.id) <$> mbRide,
            isScheduled = booking.isScheduled,
            scheduledTime = booking.startTime,
            bookingRideInfo = mkRideInfo booking mbPerson phoneNo,
            bookingCard = mkCard booking
          }
    Nothing -> pure Nothing
  where
    mkRideInfo booking mbPerson phoneNo =
      Common.RideInfoRes
        { customerName = mbPerson >>= personName,
          customerPhoneNo = fromMaybe "" phoneNo,
          customerPickupLocation = mkLocation booking.fromLocation,
          customerDropLocation = mkLocation <$> bookingDropLocation booking,
          driverName = "",
          driverPhoneNo = Nothing,
          vehicleNo = "",
          -- always set: the ticket build reads it unconditionally
          vehicleVariant = Just (castServiceTierToVariant booking.vehicleServiceTierType),
          vehicleServiceTierName = booking.serviceTierName,
          actualFare = Nothing,
          bookingStatus = Nothing,
          rideStatus = bookingRideStatus booking.status,
          rideType = T.takeWhile (/= '_') . T.pack . show <$> booking.tripCategory,
          merchantOperatingCityId = Just booking.merchantOperatingCityId.getId,
          estimatedDistance = distanceToHighPrecMeters <$> booking.estimatedDistance,
          chargeableDistance = Nothing,
          estimatedFare = booking.estimatedFare.amount,
          computedPrice = Nothing,
          fareBreakup = [],
          fareBreakdown = Nothing,
          fareLabels = mempty,
          estimateFareBreakup = [],
          rideCreatedAt = booking.startTime,
          driverArrivalTime = Nothing,
          rideStartTime = Nothing,
          mobileCountryCode = mbPerson >>= (.mobileCountryCode)
        }

    mkCard booking =
      Common.IssueReportRideInfo
        { pickupAddress = locationAddressText booking.fromLocation,
          dropAddress = bookingDropLocation booking >>= locationAddressText,
          fare = Just booking.estimatedFare.amount,
          rideDate = booking.startTime :: UTCTime,
          vehicleServiceTierType = Just (show booking.vehicleServiceTierType)
        }

    personName person = case catMaybes [person.firstName, person.middleName, person.lastName] of
      [] -> Nothing
      parts -> Just (T.unwords parts)

    mkLocation (loc :: DL.Location) =
      Common.LocationAPIEntity
        { lat = loc.lat,
          lon = loc.lon,
          street = loc.address.street,
          city = loc.address.city,
          state = loc.address.state,
          country = loc.address.country,
          building = loc.address.building,
          areaCode = loc.address.areaCode,
          area = loc.address.area
        }

    -- No ride means no driver yet: the booking is still upcoming unless it ended.
    bookingRideStatus = \case
      DBS.CANCELLED -> Common.R_CANCELLED
      DBS.COMPLETED -> Common.R_COMPLETED
      _ -> Common.R_UPCOMING

bookingDropLocation :: Booking -> Maybe DL.Location
bookingDropLocation booking = case booking.bookingDetails of
  OneWayDetails d -> Just d.toLocation
  DriverOfferDetails d -> Just d.toLocation
  OneWaySpecialZoneDetails d -> Just d.toLocation
  InterCityDetails d -> Just d.toLocation
  AmbulanceDetails d -> Just d.toLocation
  DeliveryDetails d -> Just d.toLocation
  MeterRideDetails d -> d.toLocation
  RentalDetails _ -> Nothing
  EasyBookingDetails _ -> Nothing

locationAddressText :: DL.Location -> Maybe Text
locationAddressText loc =
  let addr = loc.address
   in case catMaybes [addr.building, addr.area, addr.street] of
        [] -> Nothing
        parts -> Just (T.intercalate ", " parts)

castCreateTicket :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> TIT.CreateTicketReq -> Flow (TIT.CreateTicketResp, Maybe Text)
castCreateTicket merchantId merchantOperatingCityId = TT.createTicket (cast merchantId) (cast merchantOperatingCityId)

castUpdateTicket :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> Maybe Text -> TIT.UpdateTicketReq -> Flow TIT.UpdateTicketResp
castUpdateTicket merchantId merchantOperatingCityId = TT.updateTicket (cast merchantId) (cast merchantOperatingCityId)

castUpdateTicketOnService :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> TicketTypes.IssueTicketService -> TIT.UpdateTicketReq -> Flow TIT.UpdateTicketResp
castUpdateTicketOnService merchantId merchantOperatingCityId = TT.updateTicketOnService (cast merchantId) (cast merchantOperatingCityId)

castUpdateTicketStatus :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> TIT.UpdateTicketStatusReq -> Flow ()
castUpdateTicketStatus merchantId merchantOperatingCityId = TT.updateTicketStatus (cast merchantId) (cast merchantOperatingCityId)

castUpdateTicketCsat :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> TIT.UpdateTicketCsatReq -> Flow ()
castUpdateTicketCsat merchantId merchantOperatingCityId = TT.updateTicketCsat (cast merchantId) (cast merchantOperatingCityId)

castKaptureGetTicket :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> TIT.GetTicketReq -> Flow [TIT.GetTicketResp]
castKaptureGetTicket merchantId merchantOperatingCityId = TT.kaptureGetTicket (cast merchantId) (cast merchantOperatingCityId)

castGetTicketStatus :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> TIT.SearchTicketByIdReq -> Flow [TIT.GetTicketStatusResp]
castGetTicketStatus merchantId merchantOperatingCityId = TT.getTicketStatus (cast merchantId) (cast merchantOperatingCityId)

reportACIssue :: BaseUrl -> Text -> Text -> Flow APISuccess
reportACIssue driverOfferBaseUrl driverOfferApiKey bppRideId = do
  void $ CallBPPInternal.reportACIssue driverOfferApiKey driverOfferBaseUrl bppRideId
  return Success

reportIssue :: BaseUrl -> Text -> Text -> Common.IssueReportType -> Flow APISuccess
reportIssue driverOfferBaseUrl driverOfferApiKey bppRideId issueReportType = do
  void $ CallBPPInternal.reportIssue driverOfferApiKey driverOfferBaseUrl bppRideId issueReportType
  return Success

buildMerchantConfig :: Id Common.Merchant -> Id Common.MerchantOperatingCity -> Maybe (Id Common.Person) -> Flow MerchantConfig
buildMerchantConfig merchantId merchantOpCityId _mbPersonId = do
  merchant <- CQM.findById (cast merchantId) >>= fromMaybeM (MerchantNotFound merchantId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOpCityId.getId)
  return
    MerchantConfig
      { mediaFileSizeUpperLimit = merchant.mediaFileSizeUpperLimit,
        mediaFileUrlPattern = merchant.mediaFileUrlPattern,
        dashboardMediaFileUrlPattern = riderConfig.dashboardMediaFileUrlPattern,
        kaptureDisposition = riderConfig.kaptureConfig.disposition,
        kaptureQueue = riderConfig.kaptureConfig.queue,
        counterPartyUrl = merchant.driverOfferBaseUrl,
        counterPartyApiKey = merchant.driverOfferApiKey,
        sensitiveWords = riderConfig.sensitiveWords,
        sensitiveWordsForExactMatch = riderConfig.sensitiveWordsForExactMatch
      }

findLatestBookingByRiderId :: Id Common.Person -> Flow (Maybe Common.Booking)
findLatestBookingByRiderId personId = do
  mbLatestBooking <- QBE.findLatestSelfAndPartyBookingByRiderId (cast personId)
  return $ castBooking <$> mbLatestBooking
  where
    castBooking booking =
      Common.Booking
        { id = cast booking.id,
          bapId = Nothing,
          bapUri = Nothing,
          bppId = Just booking.providerId,
          bppUri = Just booking.providerUrl,
          quoteId = Nothing,
          providerId = cast $ Id booking.providerId,
          merchantOperatingCityId = cast booking.merchantOperatingCityId
        }

findRideByBookingId :: Id Common.Booking -> Id Common.Merchant -> Flow (Maybe Common.Ride)
findRideByBookingId bookingId merchantId = do
  mbRide <- QRE.findActiveByRBId (cast bookingId)
  traverse (mkRide merchantId) mbRide

syncRide :: Id Common.Merchant -> Id Common.Ride -> Flow ()
syncRide merchantId rideId = do
  merchant <- CQM.findById (cast merchantId) >>= fromMaybeM (MerchantNotFound merchantId.getId)
  void $ DRide.rideSync merchant (cast rideId)

issueReportCustomerList :: (Id SP.Person, Id DM.Merchant) -> Maybe Language -> Maybe Common.IssueListType -> Maybe Int -> Maybe Int -> FlowHandler Common.IssueReportListRes
issueReportCustomerList (personId, merchantId) language _mbIssueListType mbLimit mbOffset = withFlowHandlerAPI $ do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  Common.issueReportList (cast personId, cast merchantId, cast person.merchantOperatingCityId) language customerIssueHandle CUSTOMER Nothing mbLimit mbOffset

fetchMedia :: (Id SP.Person, Id DM.Merchant) -> Text -> FlowHandler Text
fetchMedia (personId, merchantId) = withFlowHandlerAPI . Common.fetchMedia (cast personId, cast merchantId) customerIssueHandle

mediaFileDownloadLink :: (Id SP.Person, Id DM.Merchant) -> Id Domain.IssueReport -> Text -> FlowHandler Common.MediaFileDownloadLinkRes
mediaFileDownloadLink (personId, merchantId) issueReportId =
  withFlowHandlerAPI . Common.mediaFileDownloadLink (cast personId, cast merchantId) Common.CUSTOMER issueReportId

createIssueReport :: (Id SP.Person, Id DM.Merchant) -> Maybe Language -> Common.IssueReportReq -> FlowHandler Common.IssueReportRes
createIssueReport (personId, merchantId) mbLanguage req = withFlowHandlerAPI $ do
  when (isJust req.ticketBookingId && isJust req.rideId) $
    throwError $ InvalidRequest "Only one issue can be raised at a time."

  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)

  mbIGMReq <- case (req.rideId, req.ticketBookingId) of
    (Just rideId, _) -> buildOnDemandIGMIssueReq rideId
    (_, Just ticketBookingId) -> buildFRFSIGMIssueReq ticketBookingId
    _ -> pure Nothing

  becknIssueId <-
    if riderConfig.enableIGMIssueFlow
      then case mbIGMReq of
        Just (OnDemandIGMIssueReq onDemandReq) ->
          if not (onDemandReq.isValueAddNP)
            then processIssueRequest (OnDemandIGMIssueReq onDemandReq) person req
            else return Nothing
        Just (FRFSIGMIssueReq frfsReq) -> processIssueRequest (FRFSIGMIssueReq frfsReq) person req
        Nothing -> return Nothing
      else return Nothing

  Common.createIssueReport (cast personId, cast merchantId) mbLanguage req customerIssueHandle CUSTOMER becknIssueId Nothing
  where
    processIssueRequest igmReq person reqBody = do
      merchant <- QMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
      igmConfig <- QIGMConfig.findByMerchantId (cast merchantId) >>= fromMaybeM (InternalError $ "IGMConfig not found " <> show merchantId)
      reqCategoryId <- reqBody.categoryId & fromMaybeM (InvalidRequest "categoryId is required for IGM issues")
      category <- QIC.findById reqCategoryId CUSTOMER >>= fromMaybeM (InvalidRequest "Issue Category not found")
      option <- maybe (return Nothing) (`QIO.findById` CUSTOMER) req.optionId
      validateSubcategory option igmReq

      case igmReq of
        FRFSIGMIssueReq frfsReq -> processTicketBookingIssue frfsReq.ticketBooking category option merchant person igmConfig reqBody
        OnDemandIGMIssueReq onDemandReq -> processBookingIssue onDemandReq.booking category option merchant person igmConfig reqBody

    validateSubcategory mbOption igmReq =
      case mbOption of
        Just opt ->
          case opt.igmSubCategory of
            Just subcatCode ->
              if isValidSubcategory subcatCode igmReq
                then pure ()
                else do
                  case igmReq of
                    FRFSIGMIssueReq _ -> throwError $ InternalError "Invalid Metro SubCategory for the given issue option"
                    OnDemandIGMIssueReq _ -> throwError $ InternalError "Invalid OnDemand SubCategory for the given issue option"
            Nothing -> throwError $ InternalError "SubCategory is empty"
        Nothing -> pure ()
    isValidSubcategory subcatCode = \case
      FRFSIGMIssueReq _ -> Set.member subcatCode Spec.metroSubcategories
      OnDemandIGMIssueReq _ -> Set.member subcatCode Spec.onDemandSubcategories

    processBookingIssue booking category option merchant person igmConfig reqBody = do
      merchantOperatingCity <- CQMOC.findById booking.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantOperatingCityId- " <> show booking.merchantOperatingCityId)
      (becknIssueReq, issueId, igmIssue) <- ACL.buildIssueReq (fromBooking booking) category option reqBody.description merchant person igmConfig merchantOperatingCity Nothing Nothing Nothing
      QIGM.create igmIssue
      fork "sending beckn issue" . withShortRetry $ do
        void $ CallBPP.issue booking.providerUrl becknIssueReq
      pure $ Just issueId

    processTicketBookingIssue ticketBooking category option merchant person igmConfig reqBody = do
      quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId ticketBooking.quoteId
      let fareParameters = mkFareParameters (mkCategoryPriceItemFromQuoteCategories quoteCategories)
      frfsTicketBookingDetails <- fromFRFSTicketBooking ticketBooking fareParameters
      merchantOperatingCity <- CQMOC.findById frfsTicketBookingDetails.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantOperatingCityId- " <> show frfsTicketBookingDetails.merchantOperatingCityId)
      (becknIssueReq, issueId, igmIssue) <- ACL.buildIssueReq frfsTicketBookingDetails category option reqBody.description merchant person igmConfig merchantOperatingCity Nothing Nothing Nothing
      QIGM.create igmIssue
      providerUrl <- parseBaseUrl ticketBooking.bppSubscriberUrl
      logDebug $ "Sending beckn issue for ticket booking" <> show becknIssueReq
      fork "sending beckn issue" . withShortRetry $ do
        void $ CallBPP.issue providerUrl becknIssueReq
      pure $ Just issueId

issueMediaUpload :: (Id SP.Person, Id DM.Merchant) -> Common.IssueMediaUploadReq -> FlowHandler Common.IssueMediaUploadRes
issueMediaUpload (personId, merchantId) req = withFlowHandlerAPI $ Common.issueMediaUpload (cast personId, cast merchantId) customerIssueHandle req

issueInfo :: (Id SP.Person, Id DM.Merchant) -> Id Domain.IssueReport -> Maybe Language -> FlowHandler Common.IssueInfoRes
issueInfo (personId, merchantId) issueReportId language = withFlowHandlerAPI $ do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  Common.issueInfo issueReportId (cast personId, cast merchantId, cast person.merchantOperatingCityId) language customerIssueHandle CUSTOMER

updateIssueOption :: (Id SP.Person, Id DM.Merchant) -> Id Domain.IssueReport -> Common.IssueUpdateReq -> FlowHandler APISuccess
updateIssueOption (personId, merchantId) issueReportId req = withFlowHandlerAPI $ Common.updateIssueOption issueReportId (cast personId, cast merchantId) req CUSTOMER

deleteIssue :: (Id SP.Person, Id DM.Merchant) -> Id Domain.IssueReport -> FlowHandler APISuccess
deleteIssue (personId, merchantId) issueReportId = withFlowHandlerAPI $ Common.deleteIssue issueReportId (cast personId, cast merchantId) CUSTOMER

getIssueCategory :: (Id SP.Person, Id DM.Merchant) -> Maybe Language -> Maybe Bool -> FlowHandler Common.IssueCategoryListRes
getIssueCategory (personId, merchantId) language enableXyne = withFlowHandlerAPI $ do
  personCityInfo <- CQPerson.findCityInfoById personId >>= fromMaybeM (PersonCityInformationNotFound personId.getId)
  Common.getIssueCategory (cast personId, cast merchantId, cast personCityInfo.merchantOperatingCityId) language enableXyne customerIssueHandle CUSTOMER

getIssueOption :: (Id SP.Person, Id DM.Merchant) -> Id Domain.IssueCategory -> Maybe (Id Domain.IssueOption) -> Maybe (Id Domain.IssueReport) -> Maybe (Id Common.Ride) -> Maybe (Id Common.Booking) -> Maybe Language -> FlowHandler Common.IssueOptionListRes
getIssueOption (personId, merchantId) issueCategoryId issueOptionId issueReportId mbRideId mbRideBookingId language = withFlowHandlerAPI $ do
  personCityInfo <- CQPerson.findCityInfoById personId >>= fromMaybeM (PersonCityInformationNotFound personId.getId)

  Common.getIssueOption (cast personId, cast merchantId, cast personCityInfo.merchantOperatingCityId) issueCategoryId issueOptionId issueReportId mbRideId mbRideBookingId language customerIssueHandle CUSTOMER

updateIssueStatus :: (Id SP.Person, Id DM.Merchant) -> Id Domain.IssueReport -> Maybe Language -> Common.IssueStatusUpdateReq -> FlowHandler Common.IssueStatusUpdateRes
updateIssueStatus (personId, merchantId) issueReportId language req = withFlowHandlerAPI $ do
  personCityInfo <- CQPerson.findCityInfoById personId >>= fromMaybeM (PersonCityInformationNotFound personId.getId)
  case req.status of
    CLOSED -> resolveIGMIssue (personId, merchantId) issueReportId req.customerResponse req.customerRating
    RESOLVED -> resolveIGMIssue (personId, merchantId) issueReportId req.customerResponse req.customerRating
    _ -> pure ()
  Common.updateIssueStatus (cast personId, cast merchantId, cast personCityInfo.merchantOperatingCityId) issueReportId language req customerIssueHandle CUSTOMER

igmIssueStatus :: (Id SP.Person, Id DM.Merchant) -> FlowHandler APISuccess
igmIssueStatus (personId, merchantId) = withFlowHandlerAPI $ do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  merchant <- QMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  issues <- QIGM.findAllByStatus DIGM.OPEN

  forM_ issues $ \issue -> do
    let mopCid = fromMaybe person.merchantOperatingCityId (cast <$> issue.merchantOperatingCityId)
    merchantOperatingCity <- CQMOC.findById mopCid >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantOperatingCityId- " <> show issue.merchantOperatingCityId)

    (bookingDetails, providerUrl) <-
      if issue.domain == Spec.ON_DEMAND
        then QB.findById (Id issue.bookingId) >>= fromMaybeM (BookingNotFound issue.bookingId) >>= \b -> pure (fromBooking b, b.providerUrl)
        else
          QFTB.findById (Id issue.bookingId) >>= fromMaybeM (TicketBookingNotFound issue.bookingId) >>= \tb -> do
            quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId tb.quoteId
            let fareParameters = mkFareParameters (mkCategoryPriceItemFromQuoteCategories quoteCategories)
            liftA2 (,) (fromFRFSTicketBooking tb fareParameters) (parseBaseUrl tb.bppSubscriberUrl)

    becknIssueStatusReq <- ACL.buildIssueStatusReq merchant merchantOperatingCity bookingDetails issue.id.getId issue.transactionId
    fork "sending beckn issue_status" . withShortRetry $ void $ CallBPP.issueStatus providerUrl becknIssueStatusReq

  pure Success

resolveIGMIssue :: (Id SP.Person, Id DM.Merchant) -> Id Domain.IssueReport -> Maybe CustomerResponse -> Maybe Common.CustomerRating -> Flow ()
resolveIGMIssue (personId, merchantId) issueReportId response rating = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  issueReport <- QIR.findById issueReportId >>= fromMaybeM (InternalError $ "Issue Report not found " <> show issueReportId.getId)
  case issueReport.becknIssueId of
    Nothing -> pure ()
    Just becknIssueId -> do
      mbIGMIssue <- QIGM.findByPrimaryKey (Id becknIssueId)
      maybe (throwError $ InvalidRequest "IGM Issue not found") (\igmIssue -> processIGMIssue igmIssue issueReport person) mbIGMIssue
  where
    processIGMIssue igmIssue issueReport person = do
      merchant <- QMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
      igmConfig <- QIGMConfig.findByMerchantId (cast merchantId) >>= fromMaybeM (InternalError $ "IGMConfig not found " <> show merchantId)
      let mopCid = fromMaybe person.merchantOperatingCityId (cast <$> igmIssue.merchantOperatingCityId)
      merchantOperatingCity <- CQMOC.findById mopCid >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantOperatingCityId- " <> show igmIssue.merchantOperatingCityId)
      rideBooking <- case igmIssue.domain of
        Spec.ON_DEMAND -> do
          booking <- QB.findById (Id igmIssue.bookingId) >>= fromMaybeM (BookingNotFound igmIssue.bookingId)
          return $ fromBooking booking
        Spec.PUBLIC_TRANSPORT -> do
          frfsBooking <- QFTB.findById (Id igmIssue.bookingId) >>= fromMaybeM (FRFSTicketBookingNotFound igmIssue.bookingId)
          quoteCategories <- QFRFSQuoteCategory.findAllByQuoteId frfsBooking.quoteId
          let fareParameters = mkFareParameters (mkCategoryPriceItemFromQuoteCategories quoteCategories)
          fromFRFSTicketBooking frfsBooking fareParameters
      option <- maybe (return Nothing) (`QIO.findById` CUSTOMER) issueReport.optionId
      category <- case issueReport.categoryId of
        Nothing -> throwError $ InvalidRequest "Issue Category not found"
        Just catId -> QIC.findById catId CUSTOMER >>= fromMaybeM (InvalidRequest "Issue Category not found")
      (becknIssueReq, _, updatedIgmIssue) <- ACL.buildIssueReq rideBooking category option issueReport.description merchant person igmConfig merchantOperatingCity response rating (Just igmIssue)
      QIGM.updateByPrimaryKey updatedIgmIssue
      fork "sending beckn issue" . withShortRetry $ do
        void $ CallBPP.issue rideBooking.providerUrl becknIssueReq

fromBooking :: Booking -> RideBooking
fromBooking b = do
  RideBooking
    { bookingId = b.id.getId,
      providerId = b.providerId,
      providerUrl = b.providerUrl,
      merchantOperatingCityId = b.merchantOperatingCityId,
      merchantId = b.merchantId,
      bppBookingId = b.bppBookingId <&> getId,
      status = Nothing,
      bppItemId = b.bppEstimateId,
      contactPhone = Just $ b.primaryExophone,
      domain = Spec.ON_DEMAND,
      quantity = Nothing,
      bppOrderId = Nothing
    }

-- Live chat handlers ----------------------------------------------------

postChatMessage ::
  (Id SP.Person, Id DM.Merchant) ->
  Id Domain.IssueReport ->
  Common.CreateChatMessageReq ->
  FlowHandler Common.ChatMessageItem
postChatMessage (personId, _) issueReportId req =
  withFlowHandlerAPI $ Common.createChatMessage (cast personId) issueReportId CUSTOMER customerIssueHandle req

getChatMessages ::
  (Id SP.Person, Id DM.Merchant) ->
  Id Domain.IssueReport ->
  Maybe UTCTime ->
  Maybe Int ->
  FlowHandler [Common.ChatMessageItem]
getChatMessages (personId, _) issueReportId mbSince mbLimit =
  withFlowHandlerAPI $ Common.listChatMessages (cast personId) issueReportId CUSTOMER mbSince mbLimit

postChatRead ::
  (Id SP.Person, Id DM.Merchant) ->
  Id Domain.IssueReport ->
  Common.MarkChatReadReq ->
  FlowHandler APISuccess
postChatRead (personId, _) issueReportId req =
  withFlowHandlerAPI $ Common.markChatRead (cast personId) issueReportId CUSTOMER req

getChatState' ::
  (Id SP.Person, Id DM.Merchant) ->
  Id Domain.IssueReport ->
  FlowHandler Common.ChatStateRes
getChatState' (personId, _) issueReportId =
  withFlowHandlerAPI $ Common.getChatState (cast personId) issueReportId

getIssueTicketDetails' ::
  (Id SP.Person, Id DM.Merchant) ->
  Id Domain.IssueReport ->
  FlowHandler Common.IssueTicketDetailsRes
getIssueTicketDetails' (personId, _merchantId) issueReportId = withFlowHandlerAPI $ do
  issueReport <- QIR.findById (cast issueReportId) >>= fromMaybeM (InvalidRequest "Issue report not found")
  unless (issueReport.personId == cast personId) $
    throwError (InvalidRequest "This issue does not belong to the caller.")
  Common.getTicketDetails (cast issueReportId) customerIssueHandle False

fromFRFSTicketBooking :: (MonadFlow m) => FRFSTicketBooking -> FRFSFareParameters -> m RideBooking
fromFRFSTicketBooking b fareParameters = do
  providerUrl <- parseBaseUrl b.bppSubscriberUrl
  pure $
    RideBooking
      { bookingId = b.id.getId,
        providerId = b.providerId,
        providerUrl = providerUrl,
        merchantOperatingCityId = b.merchantOperatingCityId,
        merchantId = b.merchantId,
        bppBookingId = Just $ getId b.searchId,
        status = Just $ show b.status,
        bppItemId = b.bppItemId,
        contactPhone = Nothing,
        domain = Spec.PUBLIC_TRANSPORT,
        quantity = Just fareParameters.totalQuantity,
        bppOrderId = b.bppOrderId
      }
