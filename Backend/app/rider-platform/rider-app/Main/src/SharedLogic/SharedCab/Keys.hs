module SharedLogic.SharedCab.Keys
  ( bookingLockKey,
    dropClockKey,
    demandKey,
    demandStandsKey,
    waitHitsKey,
    activeDemandRoutesKey,
    sessionSeenKey,
    nudgeJobGuardKey,
    nudgeTickKey,
  )
where

import qualified Domain.Types.FRFSTicketBooking as DFTB
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import Kernel.Types.Id

type BookingId = Id DFTB.FRFSTicketBooking

type CityId = Id DMOC.MerchantOperatingCity

bookingLockKey :: BookingId -> Text
bookingLockKey bookingId = "sharedcab:lock:booking:" <> bookingId.getId

dropClockKey :: BookingId -> Text
dropClockKey bookingId = "sharedcab:dropclock:" <> bookingId.getId

demandKey :: Text -> Text -> Int -> Text
demandKey cityId stopCode bucket = "sharedcab:demand:" <> cityId <> ":" <> stopCode <> ":" <> show bucket

demandStandsKey :: Text -> Int -> Text
demandStandsKey cityId bucket = "sharedcab:demand:stands:" <> cityId <> ":" <> show bucket

waitHitsKey :: Text -> Text -> Int -> Text
waitHitsKey cityId stopCode bucket = "sharedcab:waithits:" <> cityId <> ":" <> stopCode <> ":" <> show bucket

activeDemandRoutesKey :: Text -> Text
activeDemandRoutesKey cityId = "sharedcab:demand:active:" <> cityId

sessionSeenKey :: Text -> Text
sessionSeenKey cityId = "sharedcab:sessionseen:" <> cityId

nudgeJobGuardKey :: CityId -> Text
nudgeJobGuardKey cityId = "sharedcab:nudgeJob:" <> cityId.getId

nudgeTickKey :: CityId -> Text
nudgeTickKey cityId = "sharedcab:nudgeTick:" <> cityId.getId
