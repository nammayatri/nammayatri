module API.Internal
  ( API,
    handler,
  )
where

import qualified API.Action.UI.SharedCabInternal as SharedCabInternal
import qualified API.Internal.Auth as Auth
import qualified API.Internal.BetterDriverSearch as BetterDriverSearch
import qualified API.Internal.BlackListedDrivers as BlackListedDrivers
import qualified API.Internal.BulkLocPickupUpdate as BulkLocPickupUpdate
import qualified API.Internal.BulkLocUpdate as BulkLocUpdate
import qualified API.Internal.Cac as Cac
import qualified API.Internal.CallCustomerFCM as CallCustomerFCM
import qualified API.Internal.CancellationDues as CancellationDues
import qualified API.Internal.CorporateShuttle as CorporateShuttle
import qualified API.Internal.CustomerCancellationDues as CustomerCancellationDues
import qualified API.Internal.DriverCoordinates as DriverCoordinates
import qualified API.Internal.DriverInactiveFCM as DriverInactiveFCM
import qualified API.Internal.DriverReachedDestination as DriverReachedDestination
import qualified API.Internal.DriverReferee as DriverReferee
import qualified API.Internal.DriverSourceDeparted as DriverSourceDeparted
import qualified API.Internal.EmailEvents as EmailEvents
import qualified API.Internal.Estimate as Estimate
import qualified API.Internal.FavouriteDrivers as FavouriteDrivers
import qualified API.Internal.FeedbackForm as FeedbackForm
import qualified API.Internal.FleetBookingInformation as FleetBookingInformation
import qualified API.Internal.FleetVehiclesAssociation as FleetVehiclesAssociation
import qualified API.Internal.GeometryList as GeometryList
import qualified API.Internal.GeometryUpdate as GeometryUpdate
import qualified API.Internal.InMemManagement as InMemManagement
import qualified API.Internal.KnowYourDriver as KnowYourDriver
import qualified API.Internal.Multimodal as Multimodal
import qualified API.Internal.NotificationWebhook as NotificationWebhook
import qualified API.Internal.PersonCreate as PersonCreate
import qualified API.Internal.PickupInstruction as PickupInstruction
import qualified API.Internal.PopulateTipAmount as PopulateTipAmount
import qualified API.Internal.QuoteRespond as QuoteRespond
import qualified API.Internal.RadarXyneWebhook as RadarXyneWebhook
import qualified API.Internal.RefundLedger as RefundLedger
import qualified API.Internal.ReportACIssue as ReportACIssue
import qualified API.Internal.ReportIssue as ReportIssue
import qualified API.Internal.Ride as Ride
import qualified API.Internal.RideFeedback as RideFeedback
import qualified API.Internal.RideRun as RideRun
import qualified API.Internal.RiderConsent as RiderConsent
import qualified API.Internal.SearchTryPoolStats as SearchTryPoolStats
import qualified API.Internal.SendEmailOTP as SendEmailOTP
import qualified API.Internal.SendPasswordResetEmail as SendPasswordResetEmail
import qualified API.Internal.SendSMS as SendSMS
import qualified API.Internal.SendWelcomeEmail as SendWelcomeEmail
import qualified API.Internal.SpecialLocationList as SpecialLocationList
import qualified API.Internal.SpecialLocationUpsert as SpecialLocationUpsert
import qualified API.Internal.StopDetection as StopDetection
import qualified API.Internal.TollChargeApproval as TollChargeApproval
import qualified API.Internal.TollList as TollList
import qualified API.Internal.TollUpsert as TollUpsert
import qualified API.Internal.VehicleServiceTierList as VehicleServiceTierList
import qualified API.Internal.VehicleTripOwner as VehicleTripOwner
import qualified API.Internal.VerifyEmailUpdate as VerifyEmailUpdate
import qualified API.Internal.ViolationDetection as ViolationDetection
import qualified API.Internal.XyneWebhook as XyneWebhook
import Environment
import Servant
import Tools.Auth ()

type API =
  "internal"
    :> ( DriverReferee.API
           :<|> FeedbackForm.API
           :<|> ReportACIssue.API -- Deprecated
           :<|> ReportIssue.API
           :<|> Auth.API
           :<|> BulkLocUpdate.API
           :<|> BulkLocPickupUpdate.API
           :<|> CustomerCancellationDues.API
           :<|> DriverInactiveFCM.API
           :<|> CallCustomerFCM.API
           :<|> RideRun.API
           :<|> CorporateShuttle.API
           :<|> Cac.API
           :<|> FavouriteDrivers.API
           :<|> RiderConsent.API
           :<|> BlackListedDrivers.API
           :<|> KnowYourDriver.API
           :<|> DriverCoordinates.API
           :<|> PickupInstruction.API
           :<|> PopulateTipAmount.API
           :<|> RefundLedger.API
           :<|> Ride.API
           :<|> StopDetection.API
           :<|> Multimodal.API
           :<|> DriverReachedDestination.API
           :<|> QuoteRespond.API
           :<|> DriverSourceDeparted.API
           :<|> ViolationDetection.API
           :<|> RideFeedback.API
           :<|> Estimate.API
           :<|> FleetBookingInformation.API
           :<|> FleetVehiclesAssociation.API
           :<|> CancellationDues.CustomerCancellationDuesWaiveOffAPI
           :<|> SpecialLocationList.API
           :<|> SpecialLocationUpsert.API
           :<|> TollList.API
           :<|> TollUpsert.API
           :<|> TollChargeApproval.API
           :<|> GeometryList.API
           :<|> GeometryUpdate.API
           :<|> SendSMS.API
           :<|> SendEmailOTP.API
           :<|> SendWelcomeEmail.API
           :<|> SendPasswordResetEmail.API
           :<|> VerifyEmailUpdate.API
           :<|> PersonCreate.API
           :<|> InMemManagement.API
           :<|> XyneWebhook.API
           :<|> XyneWebhook.BearerAPI
           :<|> XyneWebhook.IssuesAPI
           :<|> RadarXyneWebhook.API
           :<|> NotificationWebhook.API
           :<|> EmailEvents.API
           :<|> SearchTryPoolStats.API
           :<|> VehicleServiceTierList.API
           :<|> BetterDriverSearch.API
           :<|> SharedCabInternal.API
           :<|> VehicleTripOwner.API
       )

handler :: FlowServer API
handler =
  DriverReferee.handler
    :<|> FeedbackForm.handler
    :<|> ReportACIssue.handler
    :<|> ReportIssue.handler
    :<|> Auth.handler
    :<|> BulkLocUpdate.handler
    :<|> BulkLocPickupUpdate.handler
    :<|> CustomerCancellationDues.handler
    :<|> DriverInactiveFCM.handler
    :<|> CallCustomerFCM.handler
    :<|> RideRun.handler
    :<|> CorporateShuttle.handler
    :<|> Cac.handler
    :<|> FavouriteDrivers.handler
    :<|> RiderConsent.handler
    :<|> BlackListedDrivers.handler
    :<|> KnowYourDriver.handler
    :<|> DriverCoordinates.handler
    :<|> PickupInstruction.handler
    :<|> PopulateTipAmount.handler
    :<|> RefundLedger.handler
    :<|> Ride.handler
    :<|> StopDetection.handler
    :<|> Multimodal.handler
    :<|> DriverReachedDestination.handler
    :<|> QuoteRespond.handler
    :<|> DriverSourceDeparted.handler
    :<|> ViolationDetection.handler
    :<|> RideFeedback.handler
    :<|> Estimate.handler
    :<|> FleetBookingInformation.handler
    :<|> FleetVehiclesAssociation.handler
    :<|> CancellationDues.handler
    :<|> SpecialLocationList.handler
    :<|> SpecialLocationUpsert.handler
    :<|> TollList.handler
    :<|> TollUpsert.handler
    :<|> TollChargeApproval.handler
    :<|> GeometryList.handler
    :<|> GeometryUpdate.handler
    :<|> SendSMS.handler
    :<|> SendEmailOTP.handler
    :<|> SendWelcomeEmail.handler
    :<|> SendPasswordResetEmail.handler
    :<|> VerifyEmailUpdate.handler
    :<|> PersonCreate.handler
    :<|> InMemManagement.handler
    :<|> XyneWebhook.handler
    :<|> XyneWebhook.bearerHandler
    :<|> XyneWebhook.issuesHandler
    :<|> RadarXyneWebhook.handler
    :<|> NotificationWebhook.handler
    :<|> EmailEvents.handler
    :<|> SearchTryPoolStats.handler
    :<|> VehicleServiceTierList.handler
    :<|> BetterDriverSearch.handler
    :<|> SharedCabInternal.handler
    :<|> VehicleTripOwner.handler
