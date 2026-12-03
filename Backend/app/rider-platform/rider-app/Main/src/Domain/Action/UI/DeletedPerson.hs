module Domain.Action.UI.DeletedPerson (postDeletedPerson) where

import qualified API.Types.UI.DeletedPerson
import qualified API.Types.UI.RidePayment as Fields
import qualified Domain.Action.UI.OpenMeter as DOpenMeter
import Domain.Types.DeletedPerson
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Encryption (decrypt)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.Common (fromMaybeM, throwError)
import SharedLogic.FavouriteBusCardSender (endCard)
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.PersonPTStats as SPersonPTStats
import qualified SharedLogic.SocialLogin as SSocialLogin
import qualified SharedLogic.Utils as SLUtils
import qualified Storage.Queries.DeletedPerson as QD
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.SavedReqLocation as QSRL
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Notifications (notifyAboutDeletedPerson)

postDeletedPerson ::
  ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.DeletedPerson.DeletedPersonReq ->
  Environment.Flow APISuccess.APISuccess
postDeletedPerson (mbPersonId, merchantId) (API.Types.UI.DeletedPerson.DeletedPersonReq {reasonToDelete}) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  dues <- SPayment.getDuesForPerson person
  when (dues.totalDueAmount > 0) $
    throwError (PersonHasPendingDues dues.totalDueAmount)
  now <- getCurrentTime
  -- Decrypt mobile number and derive the static customer ID (the same opaque
  -- UUID used by the payment system). Stored as Text so we can look up this
  -- record if the same number re-registers in future (for pass restoration).
  mbMobileNumber <- mapM decrypt person.mobileNumber
  let mbStaticPersonId = case mbMobileNumber of
        Just mobileNumber -> Just $ SLUtils.getPureStaticCustomerId person mobileNumber
        Nothing -> Nothing
  void $ notifyAboutDeletedPerson personId
  QD.create (createDeletedPerson person now mbStaticPersonId)
  SPersonPTStats.stampPersonCreatedAt person mbStaticPersonId
  SSocialLogin.deleteSocialIdentities personId
  -- Open meter rides are kept. A running one is auto-ended, because no device can end it once the account is gone.
  DOpenMeter.autoEndRunningRides personId
  -- End any running favourite-bus card before the rows and the person are gone.
  QSRL.findAllBusRouteByRiderId personId >>= mapM_ (endCard person)
  _ <- QP.deleteById personId
  _ <- QSRL.deleteAllByRiderId personId
  pure APISuccess.Success
  where
    createDeletedPerson ::
      Domain.Types.Person.Person ->
      Kernel.Prelude.UTCTime ->
      Kernel.Prelude.Maybe Kernel.Prelude.Text ->
      Domain.Types.DeletedPerson.DeletedPerson
    createDeletedPerson person now mbStaticPersonId =
      Domain.Types.DeletedPerson.DeletedPerson
        { clientOsType = person.clientDevice <&> (.deviceType),
          createdAt = now,
          deviceId = person.deviceId,
          merchantId = merchantId,
          merchantOperatingCityId = person.merchantOperatingCityId,
          personId = person.id,
          updatedAt = now,
          reasonToDelete,
          staticPersonId = mbStaticPersonId
        }
