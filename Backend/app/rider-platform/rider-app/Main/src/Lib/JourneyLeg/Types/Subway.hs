module Lib.JourneyLeg.Types.Subway where

import API.Types.UI.FRFSTicketService
import qualified API.Types.UI.MultimodalConfirm as ApiTypes
import qualified BecknV2.FRFS.Enums as Spec
import Domain.Types.FRFSQuote
import qualified Domain.Types.FRFSQuote as DFRFSQuote
import Domain.Types.FRFSRouteDetails
import qualified Domain.Types.FRFSSearch as FRFSSearch
import qualified Domain.Types.JourneyLeg as DJourneyLeg
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.PurchasedPassPayment as DPPP
import qualified Domain.Types.RecentLocation as DRecentLocation
import Kernel.External.Maps.Google.MapsClient.Types
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import qualified Lib.JourneyModule.Types as JL
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride

data SubwayLegRequestSearchData = SubwayLegRequestSearchData
  { quantity :: Int,
    personId :: Id DPerson.Person,
    merchantId :: Id DMerchant.Merchant,
    city :: Context.City,
    journeyLeg :: DJourneyLeg.JourneyLeg,
    multimodalSearchRequestId :: Maybe Text,
    recentLocationId :: Maybe (Id DRecentLocation.RecentLocation),
    upsertJourneyLegAction :: forall m r c. JL.SearchRequestFlow m r c => Text -> m (),
    blacklistedServiceTiers :: [Spec.ServiceTierType],
    blacklistedFareQuoteTypes :: [DFRFSQuote.FRFSQuoteType],
    isSingleMode :: Bool,
    mbHasPasses :: Maybe Bool,
    mbEnforceFRFSPass :: Maybe Bool
  }

data SubwayLegRequestUpdateData = SubwayLegRequestUpdateData

data SubwayLegRequestConfirmData = SubwayLegRequestConfirmData
  { quoteId :: Maybe (Id FRFSQuote),
    searchId :: Id FRFSSearch.FRFSSearch,
    bookLater :: Bool,
    bookingAllowed :: Bool,
    personId :: Id DPerson.Person,
    merchantId :: Id DMerchant.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    crisSdkResponse :: Maybe CrisSdkResponse,
    isSingleMode :: Maybe Bool,
    mbEnableOffer :: Maybe Bool,
    categorySelectionReq :: [FRFSCategorySelectionReq],
    mbIsMockPayment :: Maybe Bool,
    mbPurchasedPassPaymentId :: Maybe (Id DPPP.PurchasedPassPayment)
  }

data SubwayLegRequestCancelData = SubwayLegRequestCancelData
  { searchId :: Id FRFSSearch.FRFSSearch,
    cancellationType :: Spec.CancellationType,
    isDashboard :: Bool
  }

data SubwayLegRequestGetStateData = SubwayLegRequestGetStateData
  { searchId :: Id FRFSSearch.FRFSSearch,
    riderLastPoints :: [ApiTypes.RiderLocationReq],
    journeyLeg :: DJourneyLeg.JourneyLeg
  }

data SubwayLegRequestGetInfoData = SubwayLegRequestGetInfoData
  { searchId :: Id FRFSSearch.FRFSSearch,
    journeyLeg :: DJourneyLeg.JourneyLeg,
    journeyLegs :: [DJourneyLeg.JourneyLeg],
    passCandidates :: Maybe [FRFSPassOverride.PassCandidate]
  }

data SubwayLegRequest
  = SubwayLegRequestSearch SubwayLegRequestSearchData
  | SubwayLegRequestConfirm SubwayLegRequestConfirmData
  | SubwayLegRequestUpdate SubwayLegRequestUpdateData
  | SubwayLegRequestCancel SubwayLegRequestCancelData
  | SubwayLegRequestGetFare SubwayLegRequestGetFareData
  | SubwayLegRequestGetState SubwayLegRequestGetStateData
  | SubwayLegRequestGetInfo SubwayLegRequestGetInfoData

data SubwayLegRequestGetFareData = SubwayLegRequestGetFareData
  { startLocation :: LatLngV2,
    endLocation :: LatLngV2,
    agencyGtfsId :: Maybe Text,
    routeDetails :: [FRFSRouteDetails],
    fromArrivalTime :: Maybe UTCTime,
    merchant :: DMerchant.Merchant,
    merchantOpCity :: DMOC.MerchantOperatingCity,
    riderId :: Id DPerson.Person,
    searchReqId :: Maybe Text,
    mbProviderRouteId :: Maybe Text,
    blacklistedServiceTiers :: [Spec.ServiceTierType],
    blacklistedFareQuoteTypes :: [DFRFSQuote.FRFSQuoteType],
    isSingleMode :: Bool
  }
