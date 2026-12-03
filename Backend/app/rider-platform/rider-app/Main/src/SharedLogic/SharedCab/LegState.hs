module SharedLogic.SharedCab.LegState
  ( isSharedCabAgency,
    isSharedCabBooking,
    legAgencyGtfsId,
    searchAgencyKey,
    sharedCabLegMode,
    waybillMovesBooking,
    sharedCabFareTiers,
    seatsHeld,
  )
where

import BecknV2.FRFS.Enums (ServiceTierType (SHARED_CAB))
import Domain.Types.FRFSRouteDetails (gtfsIdtoDomainCode)
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketStatus as DFRFSTicket
import qualified Domain.Types.Trip as DTrip
import Kernel.External.MultiModal.Interface.Types (MultiModalAgency)
import qualified Kernel.External.MultiModal.Interface.Types as Fields
import Kernel.Prelude

isSharedCabAgency :: Text -> Bool
isSharedCabAgency agencyGtfsId = gtfsIdtoDomainCode agencyGtfsId == "SHARED_CAB"

-- | The agency gtfsId a standalone or interchange leg stores. A shared-cab feed's legs carry its agency key, as OTP legs do and as the cab
-- paths look the config up by; every other feed keeps main's value, the feed key.
legAgencyGtfsId :: Text -> Text -> Text
legAgencyGtfsId agencyKey feedKey = if isSharedCabAgency agencyKey then agencyKey else feedKey

-- | The key the FRFS search looks a leg's config up by: a shared-cab leg's agency gtfsId; every other leg main's, the agency name.
searchAgencyKey :: Maybe MultiModalAgency -> Maybe Text
searchAgencyKey = \case
  Just agency | maybe False isSharedCabAgency agency.gtfsId -> agency.gtfsId
  mbAgency -> (.name) <$> mbAgency

-- | A booking on the SHARED_CAB tier has the last word on the leg's mode, whatever the search stamped.
sharedCabLegMode :: Maybe ServiceTierType -> DTrip.MultimodalTravelMode -> DTrip.MultimodalTravelMode
sharedCabLegMode (Just SHARED_CAB) _ = DTrip.SharedCab
sharedCabLegMode _ mode = mode

-- | A waybill names the bus running a service; a shared cab's plate comes only from a claim or a boarding under its plate lock.
waybillMovesBooking :: DTrip.MultimodalTravelMode -> Bool
waybillMovesBooking = (/= DTrip.SharedCab)

-- | Shared cabs are frequency-based GTFS, so the bus-schedule availability filter returns nothing for them; their fares resolve under the SHARED_CAB tier.
sharedCabFareTiers :: Maybe Text -> Maybe [ServiceTierType]
sharedCabFareTiers mbAgencyGtfsId = [SHARED_CAB] <$ guard (maybe False isSharedCabAgency mbAgencyGtfsId)

isSharedCabBooking :: DFRFSTicketBooking.FRFSTicketBooking -> Bool
isSharedCabBooking booking = booking.serviceTierType == Just SHARED_CAB

isDroppable :: DFRFSTicket.FRFSTicketStatus -> Bool
isDroppable status = status `elem` [DFRFSTicket.ACTIVE, DFRFSTicket.INPROGRESS]

seatsHeld :: [DFRFSTicket.FRFSTicketStatus] -> Int
seatsHeld = length . filter isDroppable
