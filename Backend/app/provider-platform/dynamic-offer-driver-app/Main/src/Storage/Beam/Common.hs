{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.Beam.Common where

import qualified Database.Beam as B
import Kernel.Prelude (Generic)
import qualified Lib.Finance.Storage.Beam.Account as BeamAccount
import qualified Lib.Finance.Storage.Beam.DirectTaxTransaction as BeamDTT
import qualified Lib.Finance.Storage.Beam.IndirectTaxTransaction as BeamITT
import qualified Lib.Finance.Storage.Beam.Invoice as BeamFInvoice
import qualified Lib.Finance.Storage.Beam.LedgerEntry as BeamLE
import qualified Lib.Finance.Storage.Beam.PgPaymentSettlementReport as BeamPgReport
import qualified Lib.Finance.Storage.Beam.SapJournalEntry as BeamSapJournal
import Storage.Beam.Booking
import Storage.Beam.BookingCancellationReason
import Storage.Beam.CallStatus
import Storage.Beam.CommonDriverOnboardingDocuments
import Storage.Beam.Communication
import Storage.Beam.CommunicationDelivery
import Storage.Beam.DailyStats (DailyStatsT, dailyStatsTable)
import Storage.Beam.DepotManager (DepotManagerT, depotManagerTable)
import Storage.Beam.DriverFee
import Storage.Beam.DriverFyEarnings
import Storage.Beam.DriverGoHomeRequest
import Storage.Beam.DriverInformation
import Storage.Beam.DriverLicense
import Storage.Beam.DriverOperatorAssociation
import Storage.Beam.DriverRCAssociation
import Storage.Beam.DriverReferral
import Storage.Beam.DriverStats (DriverStatsT, driverStatsTable)
import Storage.Beam.Exophone
import Storage.Beam.Finance ()
import Storage.Beam.FleetBadge
import Storage.Beam.FleetBadgeAssociation
import Storage.Beam.FleetBookingAssignments
import Storage.Beam.FleetBookingInformation
import Storage.Beam.FleetDriverAssociation
import Storage.Beam.FleetOperatorAssociation
import Storage.Beam.FleetOperatorDailyStats
import Storage.Beam.FleetOwnerInformation
import Storage.Beam.FleetRcDailyStats
import Storage.Beam.Geometry
import Storage.Beam.Geometry.GeometryGeom as BeamGeomG
import Storage.Beam.IdfyVerification
import Storage.Beam.Image
import Storage.Beam.InterCityTravelCities
import Storage.Beam.Invoice
import Storage.Beam.Message
import Storage.Beam.MessageReport
import Storage.Beam.MessageTranslation
import Storage.Beam.Notification
import Storage.Beam.OperationHub
import Storage.Beam.OperationHubRequests
import Storage.Beam.Person
import Storage.Beam.Quote
import Storage.Beam.Rating (RatingT, ratingTable)
import Storage.Beam.Ride
import Storage.Beam.RideDetails
import Storage.Beam.RiderDetails
import Storage.Beam.Route
import qualified Storage.Beam.RsfOrderState as BeamRsfOrderState
import qualified Storage.Beam.RsfReconLedgerEntry as BeamRsfLedger
import qualified Storage.Beam.RsfUtrState as BeamRsfUtrState
import Storage.Beam.SubscriptionPurchase
import Storage.Beam.TripTransaction
import Storage.Beam.Vehicle
import Storage.Beam.VehicleRegistrationCertificate

atlasDB :: B.DatabaseSettings be AtlasDB
atlasDB =
  B.defaultDbSettings
    `B.withDbModification` B.dbModification
      { exophone = exophoneTable,
        geometry = geometryTable,
        geometryGeom = geometryGeomTable,
        interCityTravelCities = interCityTravelCitiesTable,
        vehicle = vehicleTable,
        image = imageTable,
        person = personTable,
        driverLicense = driverLicenseTable,
        idfyVerification = idfyVerificationTable,
        driverRCAssociation = driverRcAssociationTable,
        vehicleRegistrationCertificate = vehicleRegistrationCertificateTable,
        driverInformation = driverInformationTable,
        booking = bookingTable,
        ride = rideTable,
        rideDetails = rideDetailsTable,
        rDetails = riderDetailsTable,
        callStatus = callStatusTable,
        quote = quoteSpecialZoneTable,
        messageReport = messageReportTable,
        bookingCancellationReason = bookingCancellationReasonTable,
        driverFee = driverFeeTable,
        notification = notificationTable,
        invoice = invoiceTable,
        rating = ratingTable,
        message = messageTable,
        messageTranslation = messageTranslationTable,
        driverGoHomeRequest = driverGoHomeRequestTable,
        driverReferral = driverReferralTable,
        driverStats = driverStatsTable,
        fleetDriverAssociation = fleetDriverAssociationTable,
        fleetOperatorAssociation = fleetOperatorAssociationTable,
        fleetOperatorDailyStats = fleetOperatorDailyStatsTable,
        driverFyEarnings = driverFyEarningsTable,
        driverOperatorAssociation = driverOperatorAssociationTable,
        dailyStats = dailyStatsTable,
        route = routeTable,
        operationHub = operationHubTable,
        operationHubRequests = operationHubRequestsTable,
        fleetBadge = fleetBadgeTable,
        tripTransaction = tripTransactionTable,
        fleetBadgeAssociation = fleetBadgeAssociationTable,
        fleetOwnerInformation = fleetOwnerInformationTable,
        fleetBookingAssignments = fleetBookingAssignmentsTable,
        fleetBookingInformation = fleetBookingInformationTable,
        fleetRcDailyStats = fleetRcDailyStatsTable,
        communication = communicationTable,
        communicationDelivery = communicationDeliveryTable,
        commonDriverOnboardingDocuments = commonDriverOnboardingDocumentsTable,
        subscriptionPurchase = subscriptionPurchaseTable,
        indirectTaxTransaction = BeamITT.indirectTaxTransactionTable,
        directTaxTransaction = BeamDTT.directTaxTransactionTable,
        financeAccount = BeamAccount.accountTable,
        financeInvoice = BeamFInvoice.invoiceTable,
        financeLedgerEntry = BeamLE.ledgerEntryTable,
        pgPaymentSettlementReport = BeamPgReport.pgPaymentSettlementReportTable,
        sapJournalEntry = BeamSapJournal.sapJournalEntryTable,
        rsfReconLedgerEntry = BeamRsfLedger.rsfReconLedgerEntryTable,
        depotManager = depotManagerTable,
        rsfOrderState = BeamRsfOrderState.rsfOrderStateTable,
        rsfUtrState = BeamRsfUtrState.rsfUtrStateTable
      }

data AtlasDB f = AtlasDB
  { exophone :: f (B.TableEntity ExophoneT),
    geometry :: f (B.TableEntity GeometryT),
    geometryGeom :: f (B.TableEntity BeamGeomG.GeometryGeomT),
    interCityTravelCities :: f (B.TableEntity InterCityTravelCitiesT),
    vehicle :: f (B.TableEntity VehicleT),
    image :: f (B.TableEntity ImageT),
    person :: f (B.TableEntity PersonT),
    driverLicense :: f (B.TableEntity DriverLicenseT),
    idfyVerification :: f (B.TableEntity IdfyVerificationT),
    driverRCAssociation :: f (B.TableEntity DriverRCAssociationT),
    vehicleRegistrationCertificate :: f (B.TableEntity VehicleRegistrationCertificateT),
    driverInformation :: f (B.TableEntity DriverInformationT),
    booking :: f (B.TableEntity BookingT),
    ride :: f (B.TableEntity RideT),
    rideDetails :: f (B.TableEntity RideDetailsT),
    rDetails :: f (B.TableEntity RiderDetailsT),
    callStatus :: f (B.TableEntity CallStatusT),
    quote :: f (B.TableEntity QuoteSpecialZoneT),
    messageReport :: f (B.TableEntity MessageReportT),
    bookingCancellationReason :: f (B.TableEntity BookingCancellationReasonT),
    rating :: f (B.TableEntity RatingT),
    message :: f (B.TableEntity MessageT),
    messageTranslation :: f (B.TableEntity MessageTranslationT),
    driverGoHomeRequest :: f (B.TableEntity DriverGoHomeRequestT),
    driverReferral :: f (B.TableEntity DriverReferralT),
    driverStats :: f (B.TableEntity DriverStatsT),
    driverFee :: f (B.TableEntity DriverFeeT),
    notification :: f (B.TableEntity NotificationT),
    invoice :: f (B.TableEntity InvoiceT),
    fleetDriverAssociation :: f (B.TableEntity FleetDriverAssociationT),
    fleetOperatorAssociation :: f (B.TableEntity FleetOperatorAssociationT),
    fleetOperatorDailyStats :: f (B.TableEntity FleetOperatorDailyStatsT),
    driverFyEarnings :: f (B.TableEntity DriverFyEarningsT),
    driverOperatorAssociation :: f (B.TableEntity DriverOperatorAssociationT),
    dailyStats :: f (B.TableEntity DailyStatsT),
    route :: f (B.TableEntity RouteT),
    operationHub :: f (B.TableEntity OperationHubT),
    operationHubRequests :: f (B.TableEntity OperationHubRequestsT),
    fleetBadge :: f (B.TableEntity FleetBadgeT),
    tripTransaction :: f (B.TableEntity TripTransactionT),
    fleetBadgeAssociation :: f (B.TableEntity FleetBadgeAssociationT),
    fleetOwnerInformation :: f (B.TableEntity FleetOwnerInformationT),
    fleetBookingAssignments :: f (B.TableEntity FleetBookingAssignmentsT),
    fleetBookingInformation :: f (B.TableEntity FleetBookingInformationT),
    fleetRcDailyStats :: f (B.TableEntity FleetRcDailyStatsT),
    communication :: f (B.TableEntity CommunicationT),
    communicationDelivery :: f (B.TableEntity CommunicationDeliveryT),
    commonDriverOnboardingDocuments :: f (B.TableEntity CommonDriverOnboardingDocumentsT),
    subscriptionPurchase :: f (B.TableEntity SubscriptionPurchaseT),
    indirectTaxTransaction :: f (B.TableEntity BeamITT.IndirectTaxTransactionT),
    directTaxTransaction :: f (B.TableEntity BeamDTT.DirectTaxTransactionT),
    financeAccount :: f (B.TableEntity BeamAccount.AccountT),
    financeInvoice :: f (B.TableEntity BeamFInvoice.InvoiceT),
    financeLedgerEntry :: f (B.TableEntity BeamLE.LedgerEntryT),
    pgPaymentSettlementReport :: f (B.TableEntity BeamPgReport.PgPaymentSettlementReportT),
    sapJournalEntry :: f (B.TableEntity BeamSapJournal.SapJournalEntryT),
    rsfReconLedgerEntry :: f (B.TableEntity BeamRsfLedger.RsfReconLedgerEntryT),
    depotManager :: f (B.TableEntity DepotManagerT),
    rsfOrderState :: f (B.TableEntity BeamRsfOrderState.RsfOrderStateT),
    rsfUtrState :: f (B.TableEntity BeamRsfUtrState.RsfUtrStateT)
  }
  deriving (Generic, B.Database be)
