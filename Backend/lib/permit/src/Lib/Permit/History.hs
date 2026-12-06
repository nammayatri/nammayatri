-- | What an application's history says about it. Every function takes the events oldest
-- first, as 'findAllByApplicationId' returns them. Everything here is pure.
module Lib.Permit.History
  ( submittedAction,
    resubmittedAction,
    rejectedAction,
    forwardedToDcAction,
    checkpointRejectedAction,
    editedAfterRejectionAction,
    reviewOpenedAction,
    rejections,
    checkpointRejection,
    resubmissionsLeft,
    openedSinceSubmission,
    editedSinceRejection,
    acceptedAt,
    resubmissionRefusal,
    dateRefusal,
  )
where

import Data.Time (Day)
import Kernel.Prelude
import Lib.Permit.Domain.Types.PermitApplicationEvent

submittedAction, resubmittedAction, rejectedAction, forwardedToDcAction, checkpointRejectedAction, editedAfterRejectionAction, reviewOpenedAction :: Text
submittedAction = "SUBMITTED"
resubmittedAction = "RESUBMITTED"
rejectedAction = "REJECTED"
forwardedToDcAction = "FORWARDED_TO_DC"
checkpointRejectedAction = "CHECKPOINT_REJECTED"
editedAfterRejectionAction = "EDITED_AFTER_REJECTION"
reviewOpenedAction = "REVIEW_OPENED"

rejections :: [PermitApplicationEvent] -> [PermitApplicationEvent]
rejections = filter (\event -> event.action == rejectedAction)

-- | The checkpoint officer's cancellation of the pass, if there was one.
checkpointRejection :: [PermitApplicationEvent] -> Maybe PermitApplicationEvent
checkpointRejection = find (\event -> event.action == checkpointRejectedAction) . reverse

-- | How many more times the application may be submitted again after a rejection.
resubmissionsLeft :: Int -> [PermitApplicationEvent] -> Int
resubmissionsLeft allowed events = max 0 (allowed - length (filter (\event -> event.action == resubmittedAction) events))

-- | Whether an official opened the version that was submitted last.
openedSinceSubmission :: [PermitApplicationEvent] -> Bool
openedSinceSubmission = happenedSince [submittedAction, resubmittedAction] reviewOpenedAction

-- | Whether the citizen already changed the details after the latest rejection.
editedSinceRejection :: [PermitApplicationEvent] -> Bool
editedSinceRejection = happenedSince [rejectedAction] editedAfterRejectionAction

-- | Whether 'wanted' came after the latest of the actions in 'starts'.
happenedSince :: [Text] -> Text -> [PermitApplicationEvent] -> Bool
happenedSince starts wanted events =
  any (\event -> event.action == wanted) (takeWhile (\event -> event.action `notElem` starts) (reverse events))

-- | When the travel date was accepted: the last submission that was not a resubmission.
-- After a rejection the date can only stay or move later, so notice is counted from here.
acceptedAt :: [PermitApplicationEvent] -> Maybe UTCTime
acceptedAt events = (.createdAt) <$> find (\event -> event.action == submittedAction) (reverse events)

-- | Why a rejected application cannot be changed and submitted again, if it cannot.
resubmissionRefusal :: Int -> UTCTime -> UTCTime -> [PermitApplicationEvent] -> Maybe Text
resubmissionRefusal allowed now departure events
  | allowed <= 0 = Just "A rejected application cannot be changed. Start a new application."
  | resubmissionsLeft allowed events == 0 = Just "This application has been rejected too many times to submit again. Start a new application."
  | departure <= now = Just "The departure time has passed, so this application cannot be submitted again."
  | otherwise = Nothing

-- | Why a rejected application cannot move from its last chosen travel date to the new one, if it cannot.
dateRefusal :: Day -> Day -> Maybe Text
dateRefusal lastChosen new
  | new < lastChosen = Just ("After a rejection, the travel date can only stay the same or move later. Choose " <> show lastChosen <> " or a later date.")
  | otherwise = Nothing
