{-# OPTIONS_GHC -Wno-orphans #-}

-- | What the audit trail stores for the Zone Live Bookings requests (the generated DashboardAuth handler
-- writes every non-GET request body there through 'hideSecrets').
module Dashboard.ProviderPlatform.Management.ZoneLiveBookings (module ReExport) where

import API.Types.ProviderPlatform.Management.Endpoints.ZoneLiveBookings
import Dashboard.Common as ReExport

-- | The rider's ride code never reaches the audit trail: an agent's wrong tries would otherwise sit there
-- next to the booking. Who tried, on which booking and with which driver stays.
instance HideSecrets StartOtpRideReq where
  hideSecrets StartOtpRideReq {driverId} = StartOtpRideReq {driverId, rideOtp = "******"}
