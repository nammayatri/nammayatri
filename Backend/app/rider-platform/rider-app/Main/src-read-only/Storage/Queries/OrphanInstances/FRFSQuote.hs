{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.FRFSQuote where

import qualified Domain.Types.FRFSQuote
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Maps.Types
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Storage.Beam.FRFSQuote as Beam

instance FromTType' Beam.FRFSQuote Domain.Types.FRFSQuote.FRFSQuote where
  fromTType' (Beam.FRFSQuoteT {..}) = do
    pure $
      Just
        Domain.Types.FRFSQuote.FRFSQuote
          { _type = _type,
            bppDelayedInterest = bppDelayedInterest,
            bppItemId = bppItemId,
            bppSubscriberId = bppSubscriberId,
            bppSubscriberUrl = bppSubscriberUrl,
            busLocationData = fromMaybe [] (Kernel.Utils.JSON.valueToMaybe =<< busLocationData),
            discountedTickets = discountedTickets,
            eventDiscountAmount = eventDiscountAmount,
            fareClassId = Kernel.Types.Id.Id <$> fareClassId,
            fareDetails = Domain.Types.FRFSQuote.FRFSFareDetails <$> appSession <*> distance <*> providerRouteId <*> ticketTypeCode <*> trainTypeCode <*> via,
            fromStationAddress = fromStationAddress,
            fromStationCode = fromStationId,
            fromStationName = fromStationName,
            fromStationPoint = Kernel.External.Maps.Types.LatLong <$> fromStationLat <*> fromStationLon,
            id = Kernel.Types.Id.Id id,
            integratedBppConfigId = Kernel.Types.Id.Id integratedBppConfigId,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            multimodalSearchRequestId = multimodalSearchRequestId,
            offerSegment = offerSegment,
            oldCacheDump = oldCacheDump,
            partnerOrgId = Kernel.Types.Id.Id <$> partnerOrgId,
            partnerOrgTransactionId = Kernel.Types.Id.Id <$> partnerOrgTransactionId,
            providerDescription = providerDescription,
            providerId = providerId,
            providerName = providerName,
            riderId = Kernel.Types.Id.Id riderId,
            routeGroupKey = routeGroupKey,
            routeStationsJson = routeStationsJson,
            searchId = Kernel.Types.Id.Id searchId,
            stationsJson = stationsJson,
            toStationAddress = toStationAddress,
            toStationCode = toStationId,
            toStationName = toStationName,
            toStationPoint = Kernel.External.Maps.Types.LatLong <$> toStationLat <*> toStationLon,
            validTill = validTill,
            vehicleNumber = vehicleNumber,
            vehicleType = vehicleType,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.FRFSQuote Domain.Types.FRFSQuote.FRFSQuote where
  toTType' (Domain.Types.FRFSQuote.FRFSQuote {..}) = do
    Beam.FRFSQuoteT
      { Beam._type = _type,
        Beam.bppDelayedInterest = bppDelayedInterest,
        Beam.bppItemId = bppItemId,
        Beam.bppSubscriberId = bppSubscriberId,
        Beam.bppSubscriberUrl = bppSubscriberUrl,
        Beam.busLocationData = Just $ toJSON busLocationData,
        Beam.discountedTickets = discountedTickets,
        Beam.eventDiscountAmount = eventDiscountAmount,
        Beam.fareClassId = Kernel.Types.Id.getId <$> fareClassId,
        Beam.appSession = fareDetails <&> Domain.Types.FRFSQuote.appSession,
        Beam.distance = fareDetails <&> Domain.Types.FRFSQuote.distance,
        Beam.providerRouteId = fareDetails <&> Domain.Types.FRFSQuote.providerRouteId,
        Beam.ticketTypeCode = fareDetails <&> Domain.Types.FRFSQuote.ticketTypeCode,
        Beam.trainTypeCode = fareDetails <&> Domain.Types.FRFSQuote.trainTypeCode,
        Beam.via = fareDetails <&> Domain.Types.FRFSQuote.via,
        Beam.fromStationAddress = fromStationAddress,
        Beam.fromStationId = fromStationCode,
        Beam.fromStationName = fromStationName,
        Beam.fromStationLat = Kernel.External.Maps.Types.lat <$> fromStationPoint,
        Beam.fromStationLon = Kernel.External.Maps.Types.lon <$> fromStationPoint,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.integratedBppConfigId = Kernel.Types.Id.getId integratedBppConfigId,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.multimodalSearchRequestId = multimodalSearchRequestId,
        Beam.offerSegment = offerSegment,
        Beam.oldCacheDump = oldCacheDump,
        Beam.partnerOrgId = Kernel.Types.Id.getId <$> partnerOrgId,
        Beam.partnerOrgTransactionId = Kernel.Types.Id.getId <$> partnerOrgTransactionId,
        Beam.providerDescription = providerDescription,
        Beam.providerId = providerId,
        Beam.providerName = providerName,
        Beam.riderId = Kernel.Types.Id.getId riderId,
        Beam.routeGroupKey = routeGroupKey,
        Beam.routeStationsJson = routeStationsJson,
        Beam.searchId = Kernel.Types.Id.getId searchId,
        Beam.stationsJson = stationsJson,
        Beam.toStationAddress = toStationAddress,
        Beam.toStationId = toStationCode,
        Beam.toStationName = toStationName,
        Beam.toStationLat = Kernel.External.Maps.Types.lat <$> toStationPoint,
        Beam.toStationLon = Kernel.External.Maps.Types.lon <$> toStationPoint,
        Beam.validTill = validTill,
        Beam.vehicleNumber = vehicleNumber,
        Beam.vehicleType = vehicleType,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
