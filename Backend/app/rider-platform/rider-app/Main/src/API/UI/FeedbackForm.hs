{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module API.UI.FeedbackForm where

import qualified Domain.Action.UI.FeedbackForm as DF
import qualified Domain.Types.Booking as Booking
import Domain.Types.FeedbackForm
import qualified Domain.Types.Journey as Journey
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.Person as Person
import Environment
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import Tools.Auth
import Tools.FlowHandling (withFlowHandlerAPIPersonId)

type API =
  "feedback"
    :> ( "form"
           :> TokenAuth
           :> QueryParam "rating" Int
           :> QueryParam "bookingId" (Id Booking.Booking)
           :> QueryParam "journeyId" (Id Journey.Journey)
           :> Get '[JSON] FeedbackFormList
           :<|> "submit"
             :> TokenAuth
             :> ReqBody '[JSON] FeedbackFormReq
             :> Post '[JSON] APISuccess
       )

handler :: FlowServer API
handler =
  getFeedbackForm
    :<|> submitFeedbackForm

getFeedbackForm :: (Id Person.Person, Id Merchant.Merchant) -> Maybe Int -> Maybe (Id Booking.Booking) -> Maybe (Id Journey.Journey) -> FlowHandler FeedbackFormList
getFeedbackForm (personId, _) rating mbBookingId mbJourneyId = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DF.feedbackForm personId rating mbBookingId mbJourneyId

submitFeedbackForm :: (Id Person.Person, Id Merchant.Merchant) -> FeedbackFormReq -> FlowHandler APISuccess
submitFeedbackForm (personId, _) feedbackFormReq = withFlowHandlerAPIPersonId personId . withPersonIdLogTag personId $ DF.submitFeedback feedbackFormReq
