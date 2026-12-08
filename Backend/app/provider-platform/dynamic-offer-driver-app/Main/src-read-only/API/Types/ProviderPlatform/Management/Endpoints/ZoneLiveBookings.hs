{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.ZoneLiveBookings where

import qualified API.Types.ProviderPlatform.Management.ScheduledBooking
import qualified Dashboard.Common
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Domain.Types
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.Prelude
import Kernel.Types.Common
import qualified Kernel.Types.Common
import Servant
import Servant.Client

data CancelledBy
  = RIDER
  | DRIVER
  | OPS
  | SYSTEM
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CannotAssignReason
  = NO_BOOKING_YET
  | OTP_START_NOT_AVAILABLE
  | NOT_A_SCHEDULED_BOOKING
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NeedsActionLabel
  = WAITING_FOR_DRIVER
  | OTP_NO_DRIVER
  | SCHEDULED_NO_DRIVER
  | OTHER_NO_DRIVER
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneBookingInfoRes = ZoneBookingInfoRes
  { info :: API.Types.ProviderPlatform.Management.ScheduledBooking.ScheduledBookingInfoRes,
    isScheduled :: Kernel.Prelude.Bool,
    isOtpBooking :: Kernel.Prelude.Bool,
    gateName :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneBookingItem = ZoneBookingItem
  { booking :: API.Types.ProviderPlatform.Management.ScheduledBooking.ScheduledBookingListItem,
    isScheduled :: Kernel.Prelude.Bool,
    isOtpBooking :: Kernel.Prelude.Bool,
    gateName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bookedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneBookingsRes = ZoneBookingsRes {bookings :: [ZoneBookingItem], hasMore :: Kernel.Prelude.Bool, totalCount :: Kernel.Prelude.Int, isPartial :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneCancellationCounts = ZoneCancellationCounts {rider :: Kernel.Prelude.Int, driver :: Kernel.Prelude.Int, ops :: Kernel.Prelude.Int, system :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneCancellationItem = ZoneCancellationItem
  { transactionId :: Kernel.Prelude.Text,
    bookingId :: Kernel.Prelude.Text,
    cancelledAt :: Kernel.Prelude.UTCTime,
    riderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riderPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cancelledBy :: CancelledBy,
    reasonCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    additionalInfo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    secondsAfterBooking :: Kernel.Prelude.Int,
    driverDistToPickup :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    rebooked :: Kernel.Prelude.Bool,
    gateName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleServiceTierName :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneCancellationsRes = ZoneCancellationsRes {items :: [ZoneCancellationItem], counts :: ZoneCancellationCounts, hasMore :: Kernel.Prelude.Bool, isPartial :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneGateItem = ZoneGateItem {gateId :: Kernel.Prelude.Text, name :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneItem = ZoneItem {specialLocationId :: Kernel.Prelude.Text, name :: Kernel.Prelude.Text, category :: Kernel.Prelude.Text, gates :: [ZoneGateItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneListRes = ZoneListRes {zones :: [ZoneItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneNeedsActionItem = ZoneNeedsActionItem
  { label :: NeedsActionLabel,
    waitingSince :: Kernel.Prelude.UTCTime,
    pickupAt :: Kernel.Prelude.UTCTime,
    transactionId :: Kernel.Prelude.Text,
    bookingId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riderPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    gateName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tripCategory :: Kernel.Prelude.Maybe Domain.Types.TripCategory,
    vehicleServiceTier :: Kernel.Prelude.Maybe Dashboard.Common.ServiceTierType,
    vehicleServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    canAssign :: Kernel.Prelude.Bool,
    cannotAssignReason :: Kernel.Prelude.Maybe CannotAssignReason
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneNeedsActionRes = ZoneNeedsActionRes {items :: [ZoneNeedsActionItem], waitLimitMin :: Kernel.Prelude.Int, isPartial :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneRequestItem = ZoneRequestItem
  { transactionId :: Kernel.Prelude.Text,
    searchRequestId :: Kernel.Prelude.Text,
    requestedAt :: Kernel.Prelude.UTCTime,
    riderName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    riderPhoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    gateName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleServiceTier :: Kernel.Prelude.Maybe Dashboard.Common.ServiceTierType,
    vehicleServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    attempts :: Kernel.Prelude.Int,
    state :: ZoneRequestState
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneRequestState
  = LOOKING_FOR_DRIVER
  | DRIVER_FOUND
  | CANCELLED
  | EXPIRED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneRequestStateCounts = ZoneRequestStateCounts {lookingForDriver :: Kernel.Prelude.Int, driverFound :: Kernel.Prelude.Int, cancelled :: Kernel.Prelude.Int, expired :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ZoneRequestsRes = ZoneRequestsRes {requests :: [ZoneRequestItem], stateCounts :: ZoneRequestStateCounts, hasMore :: Kernel.Prelude.Bool, isPartial :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type API = "zoneLiveBookings" :> (GetZoneLiveBookingsMyZones :<|> (GetZoneLiveBookingsBookings :<|> (GetZoneLiveBookingsNeedsAction :<|> (GetZoneLiveBookingsCancellations :<|> (GetZoneLiveBookingsRequests :<|> (GetZoneLiveBookingsInfo :<|> GetZoneLiveBookingsNearbyDrivers))))))

type GetZoneLiveBookingsMyZones = "myZones" :> Get '[JSON] ZoneListRes

type GetZoneLiveBookingsBookings =
  "bookings"
    :> ( QueryParam "specialLocationId" Kernel.Prelude.Text
           :> ( QueryParam "gateId" Kernel.Prelude.Text
                  :> ( QueryParam
                         "tripCategory"
                         Kernel.Prelude.Text
                         :> ( QueryParam
                                "assignmentStatus"
                                API.Types.ProviderPlatform.Management.ScheduledBooking.AssignmentStatus
                                :> ( QueryParam
                                       "from"
                                       Kernel.Prelude.UTCTime
                                       :> ( QueryParam
                                              "to"
                                              Kernel.Prelude.UTCTime
                                              :> ( QueryParam
                                                     "limit"
                                                     Kernel.Prelude.Int
                                                     :> ( QueryParam
                                                            "offset"
                                                            Kernel.Prelude.Int
                                                            :> Get
                                                                 '[JSON]
                                                                 ZoneBookingsRes
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetZoneLiveBookingsNeedsAction =
  "needsAction"
    :> ( QueryParam "specialLocationId" Kernel.Prelude.Text
           :> ( QueryParam "gateId" Kernel.Prelude.Text
                  :> ( QueryParam
                         "tripCategory"
                         Kernel.Prelude.Text
                         :> (QueryParam "waitLimitMin" Kernel.Prelude.Int :> Get '[JSON] ZoneNeedsActionRes)
                     )
              )
       )

type GetZoneLiveBookingsCancellations =
  "cancellations"
    :> ( QueryParam "specialLocationId" Kernel.Prelude.Text
           :> ( QueryParam "gateId" Kernel.Prelude.Text
                  :> ( QueryParam
                         "from"
                         Kernel.Prelude.UTCTime
                         :> ( QueryParam "to" Kernel.Prelude.UTCTime
                                :> ( QueryParam
                                       "limit"
                                       Kernel.Prelude.Int
                                       :> ( QueryParam
                                              "offset"
                                              Kernel.Prelude.Int
                                              :> Get
                                                   '[JSON]
                                                   ZoneCancellationsRes
                                          )
                                   )
                            )
                     )
              )
       )

type GetZoneLiveBookingsRequests =
  "requests"
    :> ( QueryParam "specialLocationId" Kernel.Prelude.Text
           :> ( QueryParam "gateId" Kernel.Prelude.Text
                  :> ( QueryParam
                         "windowMin"
                         Kernel.Prelude.Int
                         :> ( QueryParam "limit" Kernel.Prelude.Int
                                :> ( QueryParam "offset" Kernel.Prelude.Int
                                       :> Get
                                            '[JSON]
                                            ZoneRequestsRes
                                   )
                            )
                     )
              )
       )

type GetZoneLiveBookingsInfo = Capture "transactionId" Kernel.Prelude.Text :> ("info" :> Get '[JSON] ZoneBookingInfoRes)

type GetZoneLiveBookingsNearbyDrivers =
  Capture "transactionId" Kernel.Prelude.Text
    :> ( "nearbyDrivers"
           :> ( QueryParam "radiusKm" Kernel.Prelude.Double
                  :> ( QueryParam
                         "limit"
                         Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "tags"
                                       Kernel.Prelude.Text
                                       :> ( QueryParam
                                              "onlyFavourites"
                                              Kernel.Prelude.Bool
                                              :> ( QueryParam
                                                     "minRating"
                                                     Kernel.Prelude.Double
                                                     :> ( QueryParam
                                                            "maxCancellationRatePercent"
                                                            Kernel.Prelude.Int
                                                            :> ( QueryParam
                                                                   "minCompletedRides"
                                                                   Kernel.Prelude.Int
                                                                   :> ( QueryParam
                                                                          "sortBy"
                                                                          API.Types.ProviderPlatform.Management.ScheduledBooking.NearbyDriverSortBy
                                                                          :> Get
                                                                               '[JSON]
                                                                               API.Types.ProviderPlatform.Management.ScheduledBooking.NearbyDriversRes
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

data ZoneLiveBookingsAPIs = ZoneLiveBookingsAPIs
  { getZoneLiveBookingsMyZones :: EulerHS.Types.EulerClient ZoneListRes,
    getZoneLiveBookingsBookings :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.ScheduledBooking.AssignmentStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient ZoneBookingsRes))))))),
    getZoneLiveBookingsNeedsAction :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient ZoneNeedsActionRes))),
    getZoneLiveBookingsCancellations :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient ZoneCancellationsRes))))),
    getZoneLiveBookingsRequests :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient ZoneRequestsRes)))),
    getZoneLiveBookingsInfo :: Kernel.Prelude.Text -> EulerHS.Types.EulerClient ZoneBookingInfoRes,
    getZoneLiveBookingsNearbyDrivers :: Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Double -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Double -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.ScheduledBooking.NearbyDriverSortBy -> EulerHS.Types.EulerClient API.Types.ProviderPlatform.Management.ScheduledBooking.NearbyDriversRes)))))))))
  }

mkZoneLiveBookingsAPIs :: Client EulerHS.Types.EulerClient API -> ZoneLiveBookingsAPIs
mkZoneLiveBookingsAPIs zoneLiveBookingsClient = (ZoneLiveBookingsAPIs {..})
  where
    getZoneLiveBookingsMyZones :<|> getZoneLiveBookingsBookings :<|> getZoneLiveBookingsNeedsAction :<|> getZoneLiveBookingsCancellations :<|> getZoneLiveBookingsRequests :<|> getZoneLiveBookingsInfo :<|> getZoneLiveBookingsNearbyDrivers = zoneLiveBookingsClient

data ZoneLiveBookingsUserActionType
  = GET_ZONE_LIVE_BOOKINGS_MY_ZONES
  | GET_ZONE_LIVE_BOOKINGS_BOOKINGS
  | GET_ZONE_LIVE_BOOKINGS_NEEDS_ACTION
  | GET_ZONE_LIVE_BOOKINGS_CANCELLATIONS
  | GET_ZONE_LIVE_BOOKINGS_REQUESTS
  | GET_ZONE_LIVE_BOOKINGS_INFO
  | GET_ZONE_LIVE_BOOKINGS_NEARBY_DRIVERS
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''ZoneLiveBookingsUserActionType])
