-- | What an RC or licence check found, and what is kept of it. No names or dates of birth.
module Lib.Permit.Verification.Types where

import Data.Time (Day)
import Kernel.Prelude

-- | What the RC check found. Names are kept only as hashes, to compare with the form.
data RcFacts = RcFacts
  { ownerNameHash :: Maybe Text,
    blacklisted :: Bool,
    vehicleClass :: Maybe Text,
    vehicleCategory :: Maybe Text,
    seatingCapacity :: Maybe Int,
    insuranceUntil :: Maybe Day,
    pucUntil :: Maybe Day,
    taxUntil :: Maybe Day,
    fitnessUntil :: Maybe Day,
    permitUntil :: Maybe Day
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data DlFacts = DlFacts
  { holderNameHash :: Maybe Text,
    nonTransportUntil :: Maybe Day,
    transportUntil :: Maybe Day,
    classes :: [Text],
    hillUntil :: Maybe Day
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data CheckFacts = RcFound RcFacts | DlFound DlFacts | NotFound | SourceDown
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data CheckOutcome = FOUND | NOT_FOUND | SOURCE_DOWN | NOT_STARTED | CHECK_LIMIT | DAILY_LIMIT
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

data CheckFlag
  = BLACKLISTED
  | SEATING_DIFFERS
  | OWNER_NAME_DIFFERS
  | DRIVER_NAME_DIFFERS
  | INSURANCE_EXPIRED
  | PUC_EXPIRED
  | TAX_EXPIRED
  | FITNESS_EXPIRED
  | PERMIT_EXPIRED
  | LICENCE_EXPIRED
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

-- | Stored in verification_result: no names or dates of birth.
data CheckSummary = CheckSummary
  { outcome :: CheckOutcome,
    vehicleClass :: Maybe Text,
    vehicleCategory :: Maybe Text,
    seatingCapacity :: Maybe Int,
    insuranceUntil :: Maybe Day,
    pucUntil :: Maybe Day,
    taxUntil :: Maybe Day,
    fitnessUntil :: Maybe Day,
    permitUntil :: Maybe Day,
    licenceValidUntil :: Maybe Day,
    licenceClasses :: [Text],
    hillDrivingUntil :: Maybe Day,
    flags :: [CheckFlag]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)
