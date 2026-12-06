-- | District rules. A rule's conditions are a limited form of JSON Logic over named facts
-- that each permit type computes, evaluated at each stage. Everything here is pure.
module Lib.Permit.Rules
  ( Verdict (..),
    evaluateRules,
    conjuncts,
    factsUsed,
    comparisonWith,
    singleComparison,
    numberValue,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import Data.List (sortOn)
import qualified Data.Scientific as Scientific
import qualified Data.Text as T
import qualified Data.Vector as V
import JsonLogic (jsonLogicEither)
import Kernel.Prelude
import Lib.Permit.Domain.Types.PermitApplication (ApprovalLevel)
import Lib.Permit.Domain.Types.PermitApplicationDocument (PermitDocumentType)
import Lib.Permit.Domain.Types.PermitRule (PermitRule)
import qualified Lib.Permit.Domain.Types.PermitRule as Fields
import Lib.Permit.Types

data Verdict = Verdict
  { blocks :: [RuleFinding],
    warnings :: [RuleFinding],
    flags :: [RuleFinding],
    escalateTo :: Maybe ApprovalLevel,
    extraDocuments :: [PermitDocumentType]
  }

emptyVerdict :: Verdict
emptyVerdict = Verdict {blocks = [], warnings = [], flags = [], escalateTo = Nothing, extraDocuments = []}

evaluateRules :: PermitRuleStage -> [PermitRule] -> A.Value -> Verdict
evaluateRules stage rules facts = foldl' apply emptyVerdict (sortOn (.priority) (filter applies rules))
  where
    applies rule = rule.enabled && stage `elem` rule.stages
    apply verdict rule = case jsonLogicEither rule.conditions facts of
      Left _ -> verdict
      Right result
        | truthy result -> matched verdict rule
        | otherwise -> verdict
    matched verdict rule = case rule.outcome of
      BLOCK -> verdict {blocks = verdict.blocks <> [finding rule]}
      WARN -> verdict {warnings = verdict.warnings <> [finding rule]}
      FLAG -> verdict {flags = verdict.flags <> [finding rule]}
      ESCALATE -> verdict {escalateTo = max verdict.escalateTo (readOutcomeValue rule)}
      REQUIRE_DOCUMENT -> verdict {extraDocuments = verdict.extraDocuments <> maybeToList (readOutcomeValue rule)}

readOutcomeValue :: Read a => PermitRule -> Maybe a
readOutcomeValue rule = rule.outcomeValue >>= readMaybe . T.unpack

truthy :: A.Value -> Bool
truthy = \case
  A.Bool b -> b
  A.Null -> False
  A.Number n -> n /= 0
  A.String t -> not (T.null t)
  A.Array values -> not (V.null values)
  A.Object _ -> True

finding :: PermitRule -> RuleFinding
finding rule =
  RuleFinding
    { code = rule.code,
      outcome = rule.outcome,
      clause = rule.clause,
      conditions = Just rule.conditions,
      message = Nothing
    }

operatorOf :: A.Value -> Maybe (Text, A.Value)
operatorOf = \case
  A.Object o | [(key, value)] <- AKM.toList o -> Just (AK.toText key, value)
  _ -> Nothing

varName :: A.Value -> Maybe Text
varName value = case operatorOf value of
  Just ("var", A.String name) -> Just name
  _ -> Nothing

isVar :: A.Value -> Bool
isVar = isJust . varName

-- | Every fact a condition mentions.
factsUsed :: A.Value -> [Text]
factsUsed value = case value of
  A.Object o -> maybe [] pure (varName value) <> concatMap factsUsed (AKM.elems o)
  A.Array values -> concatMap factsUsed (V.toList values)
  _ -> []

-- | The parts of a condition that must all hold.
conjuncts :: A.Value -> [A.Value]
conjuncts value = case operatorOf value of
  Just ("and", A.Array parts) -> concatMap conjuncts (V.toList parts)
  _ -> [value]

-- | The operator and value a condition compares the fact with: ("<", 7) for
-- {"<": [{"var": fact}, 7]}, or ("!in", list) for "!" around "in".
comparisonWith :: Text -> A.Value -> Maybe (Text, A.Value)
comparisonWith fact value = case operatorOf value of
  Just ("!", A.Array (V.toList -> [inner])) -> negate' inner
  Just ("!", inner) -> negate' inner
  Just (op, A.Array (V.toList -> [lhs, rhs]))
    | varName lhs == Just fact && not (isVar rhs) -> Just (op, rhs)
  _ -> Nothing
  where
    negate' inner = case comparisonWith fact inner of
      Just ("in", list) -> Just ("!in", list)
      _ -> Nothing

-- | The comparison when a rule's whole condition is one comparison of the fact with a value.
singleComparison :: Text -> PermitRule -> Maybe (Text, A.Value)
singleComparison fact rule = case conjuncts rule.conditions of
  [only] -> comparisonWith fact only
  _ -> Nothing

numberValue :: A.Value -> Maybe Int
numberValue = \case
  A.Number n -> Scientific.toBoundedInteger n
  _ -> Nothing
