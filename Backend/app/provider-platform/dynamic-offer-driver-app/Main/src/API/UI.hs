{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI
  ( API,
    handler,
    uiApiPrefix,
  )
where

import qualified API.Action.UI.AvailableForRides as AvailableForRides
import qualified API.Action.UI.Cac as Cac
import qualified API.Action.UI.CallFeedback as CallFeedback
import qualified API.Action.UI.CancellationDetails as CancellationDetails
import qualified API.Action.UI.CancellationReasonLookup as CancellationReasonLookup
import qualified API.Action.UI.DemandHotspots as DemandHotspots
import qualified API.Action.UI.Dispatcher as Dispatcher
import qualified API.Action.UI.DriverAreaPreference as DriverAreaPreference
import qualified API.Action.UI.DriverCommunication as DriverCommunication
import qualified API.Action.UI.DriverDocument as DriverDocument
import qualified API.Action.UI.DriverFyEarnings as DriverFyEarnings
import qualified API.Action.UI.DriverGovtScheme as DriverGovtScheme
import qualified API.Action.UI.DriverIncentiveCoins as DriverIncentiveCoins
import qualified API.Action.UI.DriverOnboardingV2 as DriverOnboardingV2
import qualified API.Action.UI.DriverProfile as DriverProfile
import qualified API.Action.UI.DriverProfileQuestions as DriverProfileQuestions
import qualified API.Action.UI.DriverRideRequestList as DriverRideRequestList
import qualified API.Action.UI.DriverRideRequestStats as DriverRideRequestStats
import qualified API.Action.UI.DriverSafetySettings as DriverSafetySettings
import qualified API.Action.UI.DriverTag as DriverTag
import qualified API.Action.UI.DriverWallet as DriverWallet
import qualified API.Action.UI.EShram as EShram
import qualified API.Action.UI.EditBooking as EditBooking
import qualified API.Action.UI.FRFSFleetOperator as FRFSFleetOperator
import qualified API.Action.UI.Faq as Faq
import qualified API.Action.UI.FareCalculator as FareCalculator
import qualified API.Action.UI.File as File
import qualified API.Action.UI.FinanceInvoice as FinanceInvoice
import qualified API.Action.UI.FleetOwnerList as FleetOwnerList
import qualified API.Action.UI.Insurance as Insurance
import qualified API.Action.UI.Invoice as Invoice
import qualified API.Action.UI.LmsModule as LmsModule
import qualified API.Action.UI.Merchant as Merchant
import qualified API.Action.UI.MerchantDocument as MerchantDocument
import qualified API.Action.UI.MeterRide as MeterRide
import qualified API.Action.UI.NudgeRide as NudgeRide
import qualified API.Action.UI.OnlineHours as OnlineHours
import qualified API.Action.UI.OnlineTime as OnlineTime
import qualified API.Action.UI.OperationHub as OH
import qualified API.Action.UI.Operator as Operator
import qualified API.Action.UI.PaymentCustomer as PaymentCustomer
import qualified API.Action.UI.PayoutDriverStatus as PayoutDriverStatus
import qualified API.Action.UI.Penalty as Penalty
import qualified API.Action.UI.Permit as CitizenPermit
import qualified API.Action.UI.PersonDefaultEmergencyContact as PersonDefaultEmergencyContact
import qualified API.Action.UI.PickupInstructions as PickupInstructions
import qualified API.Action.UI.PolicyDocument as PolicyDocument
import qualified API.Action.UI.PriceBreakup as PriceBreakup
import qualified API.Action.UI.PublicTransport as PublicTransport
import qualified API.Action.UI.Reels as Reels
import qualified API.Action.UI.ReferralPayout as ReferralPayout
import qualified API.Action.UI.RideEvidence as RideEvidence
import qualified API.Action.UI.SearchRoute as SearchRoute
import qualified API.Action.UI.SocialLogin as SocialLogin
import qualified API.Action.UI.SpecialLocation as SpecialLocation
import qualified API.Action.UI.SpecialLocationWarrior as SpecialLocationWarrior
import qualified API.Action.UI.SpecialZoneQueue as SpecialZoneQueue
import qualified API.Action.UI.StclMembership as StclMembership
import qualified API.Action.UI.SubscriptionTransaction as SubscriptionTransaction
import qualified API.Action.UI.TicketKapture as TicketKapture
import qualified API.Action.UI.TicketVerify as TicketVerify
import qualified API.Action.UI.Tokenization as Tokenization
import qualified API.Action.UI.VehicleDetails as VehicleDetails
import qualified API.Action.UI.WMB as WMB
import qualified API.FleetEngineToken as FleetEngineToken
import qualified API.UI.Aarokya as Aarokya
import qualified API.UI.Call as Call
import qualified API.UI.CallEvent as CallEvent
import qualified API.UI.CancellationReason as CancellationReason
import qualified API.UI.City as City
import qualified API.UI.Driver as Driver
import qualified API.UI.DriverCoins as DriverCoins
import qualified API.UI.DriverInsurance as DriverInsurance
import qualified API.UI.DriverOnboarding as DriverOnboarding
import qualified API.UI.DriverProfileSummary as DriverProfileSummary
import qualified API.UI.DriverReferral as DriverReferral
import qualified API.UI.ExotelEndRide as ExotelEndRide
import qualified API.UI.IncentiveJourney as IncentiveJourney
import qualified API.UI.Issue as Issue
import qualified API.UI.KioskLocation as KioskLocation
import qualified API.UI.LeaderBoard as LeaderBoard
import qualified API.UI.LiwipStore as LiwipStore
import qualified API.UI.Maps as Maps
import qualified API.UI.Message as Message
import qualified API.UI.OnMessage as OnMessage
import qualified API.UI.OrgAdmin as OrgAdmin
import qualified API.UI.Payment as Payment
import qualified API.UI.Performance as Performance
import qualified API.UI.Plan as Plan
import qualified API.UI.QueueRank as QueueRank
import qualified API.UI.Rating as Rating
import qualified API.UI.Registration as Registration
import qualified API.UI.Ride as Ride
import qualified API.UI.RideRoute as RideRoute
import qualified API.UI.RideSummary as RideSummary
import qualified API.UI.Route as Route
import qualified API.UI.Sos as Sos
import qualified API.UI.Transporter as Transporter
import qualified API.UI.Whatsapp as Whatsapp
import qualified Data.Text as T
import Environment
import GHC.TypeLits (symbolVal)
import Kernel.Prelude
import Kernel.Utils.Servant.Server (healthCheck, livenessCheck)
import Servant

type HealthCheckAPI = Get '[JSON] Text

-- Dependency-free liveness probe target (see Kernel.Utils.Servant.Server.livenessCheck).
-- Served at /ui/live; readiness stays on /ui/ (HealthCheckAPI, which pings DB+Redis).
type LivenessCheckAPI = "live" :> Get '[JSON] Text

--for multi-cloud proxy
type UIAPIPrefix = "ui"

uiApiPrefix :: Text
uiApiPrefix = T.pack $ symbolVal (Proxy @UIAPIPrefix)

type API =
  UIAPIPrefix
    :> ( HealthCheckAPI
           :<|> LivenessCheckAPI
           :<|> Merchant.API
           :<|> MerchantDocument.API
           :<|> Registration.API
           :<|> DemandHotspots.API
           :<|> DriverOnboarding.API
           :<|> DriverOnboardingV2.API
           :<|> DriverProfileQuestions.API
           :<|> OrgAdmin.API
           :<|> Payment.API
           :<|> Driver.API
           :<|> DriverProfile.API
           :<|> DriverProfileSummary.API
           :<|> Transporter.API
           :<|> Route.API
           :<|> Maps.API
           :<|> Ride.API
           :<|> Call.API
           :<|> CancellationReason.API
           :<|> Whatsapp.API
           :<|> Message.API
           :<|> Performance.API
           :<|> Rating.API
           :<|> DriverReferral.API
           :<|> File.API
           :<|> RideEvidence.API
           :<|> Issue.API
           :<|> TicketKapture.API
           :<|> ExotelEndRide.API
           :<|> LeaderBoard.API
           :<|> OnMessage.API
           :<|> RideRoute.API
           :<|> CallEvent.API
           :<|> Sos.API
           :<|> Plan.API
           :<|> KioskLocation.API
           :<|> DriverCoins.API
           :<|> DriverIncentiveCoins.API
           :<|> IncentiveJourney.API
           :<|> CitizenPermit.API
           :<|> RideSummary.API
           :<|> City.API
           :<|> LmsModule.API
           :<|> SpecialLocation.API
           :<|> SpecialZoneQueue.API
           :<|> Reels.API
           :<|> Faq.API
           :<|> Cac.API
           :<|> EditBooking.API
           :<|> SocialLogin.API
           :<|> VehicleDetails.API
           :<|> PriceBreakup.API
           :<|> MeterRide.API
           :<|> Tokenization.API
           :<|> FareCalculator.API
           :<|> ReferralPayout.API
           :<|> SpecialLocationWarrior.API
           :<|> WMB.API
           :<|> OH.API
           :<|> Operator.API
           :<|> DriverGovtScheme.API
           :<|> EShram.API
           :<|> PickupInstructions.API
           :<|> CallFeedback.API
           :<|> Invoice.API
           :<|> Insurance.API
           :<|> DriverInsurance.API
           :<|> DriverWallet.API
           :<|> SubscriptionTransaction.API
           :<|> FinanceInvoice.API
           :<|> Penalty.API
           :<|> FleetOwnerList.API
           :<|> PayoutDriverStatus.API
           :<|> StclMembership.API
           :<|> DriverSafetySettings.API
           :<|> PersonDefaultEmergencyContact.API
           :<|> CancellationReasonLookup.API
           :<|> CancellationDetails.API
           :<|> QueueRank.API
           :<|> Aarokya.API
           :<|> LiwipStore.API
           :<|> FRFSFleetOperator.API
           :<|> DriverCommunication.API
           :<|> FleetEngineToken.API
           :<|> DriverDocument.API
           :<|> DriverAreaPreference.API
           :<|> AvailableForRides.API
           :<|> DriverTag.API
           :<|> PolicyDocument.API
           :<|> DriverFyEarnings.API
           :<|> PaymentCustomer.API
           :<|> SearchRoute.API
           :<|> OnlineTime.API
           :<|> OnlineHours.API
           :<|> DriverRideRequestStats.API
           :<|> DriverRideRequestList.API
           :<|> Dispatcher.API
           :<|> PublicTransport.API
           :<|> TicketVerify.API
           :<|> NudgeRide.API
       )

handler :: FlowServer API
handler =
  healthCheck
    :<|> livenessCheck
    :<|> Merchant.handler
    :<|> MerchantDocument.handler
    :<|> Registration.handler
    :<|> DemandHotspots.handler
    :<|> DriverOnboarding.handler
    :<|> DriverOnboardingV2.handler
    :<|> DriverProfileQuestions.handler
    :<|> OrgAdmin.handler
    :<|> Payment.handler
    :<|> Driver.handler
    :<|> DriverProfile.handler
    :<|> DriverProfileSummary.handler
    :<|> Transporter.handler
    :<|> Route.handler
    :<|> Maps.handler
    :<|> Ride.handler
    :<|> Call.handler
    :<|> CancellationReason.handler
    :<|> Whatsapp.handler
    :<|> Message.handler
    :<|> Performance.handler
    :<|> Rating.handler
    :<|> DriverReferral.handler
    :<|> File.handler
    :<|> RideEvidence.handler
    :<|> Issue.handler
    :<|> TicketKapture.handler
    :<|> ExotelEndRide.handler
    :<|> LeaderBoard.handler
    :<|> OnMessage.handler
    :<|> RideRoute.handler
    :<|> CallEvent.handler
    :<|> Sos.handler
    :<|> Plan.handler
    :<|> KioskLocation.handler
    :<|> DriverCoins.handler
    :<|> DriverIncentiveCoins.handler
    :<|> IncentiveJourney.handler
    :<|> CitizenPermit.handler
    :<|> RideSummary.handler
    :<|> City.handler
    :<|> LmsModule.handler
    :<|> SpecialLocation.handler
    :<|> SpecialZoneQueue.handler
    :<|> Reels.handler
    :<|> Faq.handler
    :<|> Cac.handler
    :<|> EditBooking.handler
    :<|> SocialLogin.handler
    :<|> VehicleDetails.handler
    :<|> PriceBreakup.handler
    :<|> MeterRide.handler
    :<|> Tokenization.handler
    :<|> FareCalculator.handler
    :<|> ReferralPayout.handler
    :<|> SpecialLocationWarrior.handler
    :<|> WMB.handler
    :<|> OH.handler
    :<|> Operator.handler
    :<|> DriverGovtScheme.handler
    :<|> EShram.handler
    :<|> PickupInstructions.handler
    :<|> CallFeedback.handler
    :<|> Invoice.handler
    :<|> Insurance.handler
    :<|> DriverInsurance.handler
    :<|> DriverWallet.handler
    :<|> SubscriptionTransaction.handler
    :<|> FinanceInvoice.handler
    :<|> Penalty.handler
    :<|> FleetOwnerList.handler
    :<|> PayoutDriverStatus.handler
    :<|> StclMembership.handler
    :<|> DriverSafetySettings.handler
    :<|> PersonDefaultEmergencyContact.handler
    :<|> CancellationReasonLookup.handler
    :<|> CancellationDetails.handler
    :<|> QueueRank.handler
    :<|> Aarokya.handler
    :<|> LiwipStore.handler
    :<|> FRFSFleetOperator.handler
    :<|> DriverCommunication.handler
    :<|> FleetEngineToken.handler
    :<|> DriverDocument.handler
    :<|> DriverAreaPreference.handler
    :<|> AvailableForRides.handler
    :<|> DriverTag.handler
    :<|> PolicyDocument.handler
    :<|> DriverFyEarnings.handler
    :<|> PaymentCustomer.handler
    :<|> SearchRoute.handler
    :<|> OnlineTime.handler
    :<|> OnlineHours.handler
    :<|> DriverRideRequestStats.handler
    :<|> DriverRideRequestList.handler
    :<|> Dispatcher.handler
    :<|> PublicTransport.handler
    :<|> TicketVerify.handler
    :<|> NudgeRide.handler
