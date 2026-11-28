-- | District rules. A rule's conditions are a limited form of JSON Logic over named facts
-- that each permit type computes; they are checked when a rule is saved and evaluated at
-- each stage. Everything here is pure.
module Lib.Permit.Rules
  ( Fact (..),
    FactKind (..),
    Verdict (..),
    evaluateRules,
    finding,
    ruleView,
    validateRule,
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
import qualified Data.ByteString.Lazy as BSL
import Data.List (sortOn)
import qualified Data.Scientific as Scientific
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import JsonLogic (jsonLogicEither)
import Kernel.Prelude
import Lib.Permit.Domain.Types.PermitApplication (ApprovalLevel)
import Lib.Permit.Domain.Types.PermitApplicationDocument (PermitDocumentType)
import Lib.Permit.Domain.Types.PermitRule (PermitRule)
import qualified Lib.Permit.Domain.Types.PermitRule as Fields
import Lib.Permit.Types

data FactKind = NumberFact | BoolFact | TextFact | ChoiceFact [Text]
  deriving (Show, Eq)

-- | A value code computes from an application for rules to test. A checkpoint fact
-- exists only when a pass is scanned.
data Fact = Fact
  { name :: Text,
    kind :: FactKind,
    scanOnly :: Bool
  }

data Verdict = Verdict
  { blocks :: [RuleFinding],
    warnings :: [RuleFinding],
    flags :: [RuleFinding],
    escalateTo :: Maybe ApprovalLevel,
    extraDocuments :: [PermitDocumentType],
    errors :: [Text]
  }

emptyVerdict :: Verdict
emptyVerdict = Verdict {blocks = [], warnings = [], flags = [], escalateTo = Nothing, extraDocuments = [], errors = []}

evaluateRules :: PermitRuleStage -> [PermitRule] -> A.Value -> Verdict
evaluateRules stage rules facts = foldl' apply emptyVerdict (sortOn (.priority) (filter applies rules))
  where
    applies rule = rule.enabled && stage `elem` rule.stages
    apply verdict rule = case jsonLogicEither rule.conditions facts of
      Left err -> verdict {errors = verdict.errors <> [rule.code <> ": " <> show err]}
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

ruleView :: PermitRule -> RuleView
ruleView rule =
  RuleView
    { code = rule.code,
      stages = rule.stages,
      conditions = rule.conditions,
      outcome = rule.outcome,
      outcomeValue = rule.outcomeValue,
      clause = rule.clause
    }

-- | Why a rule cannot be saved. Conditions are an "and" of comparisons, each between a fact
-- and a value or another fact, a fact "in" a list, or "!" around "in". 'documents' are the
-- document types the district has settings for.
validateRule :: [Fact] -> [PermitDocumentType] -> PermitRule -> [Text]
validateRule facts documents rule =
  map ((label <> ": ") <>) $
    ["Give the rule a code." | T.null (T.strip rule.code)]
      <> ["Choose at least one stage." | null rule.stages]
      <> outcomeProblems
      <> conditionProblems facts scanRule rule.conditions
  where
    label = if T.null (T.strip rule.code) then "Rule" else rule.code
    scanRule = all (== SCAN) rule.stages
    atScan = SCAN `elem` rule.stages
    outcomeProblems = case rule.outcome of
      ESCALATE ->
        ["Escalation happens on submission, not at a checkpoint." | atScan]
          <> ["Name the approval level to send the application to, like DC." | isNothing (readOutcomeValue rule :: Maybe ApprovalLevel)]
      REQUIRE_DOCUMENT -> case readOutcomeValue rule :: Maybe PermitDocumentType of
        Nothing -> ["Name the document to ask for, like FITNESS."]
        Just document ->
          ["Documents are asked for before approval, not at a checkpoint." | atScan]
            <> ["Add settings for " <> show document <> " to the document settings first." | document `notElem` documents]
      FLAG -> ["A flag is only for checkpoints." | not scanRule]
      _ -> []

conditionProblems :: [Fact] -> Bool -> A.Value -> [Text]
conditionProblems facts scanRule = condition
  where
    condition value = case operatorOf value of
      Just ("and", A.Array parts) | not (V.null parts) -> concatMap condition (V.toList parts)
      Just ("!", A.Array (V.toList -> [inner])) -> negated inner
      Just ("!", inner) -> negated inner
      Just ("in", A.Array (V.toList -> [subject, A.Array list])) -> membership subject (V.toList list)
      Just (op, A.Array (V.toList -> [lhs, rhs])) | op `elem` comparisons -> comparison op lhs rhs
      Just (op, _) -> ["The operator " <> op <> " is not allowed here."]
      Nothing -> ["Each condition is an object with one operator, not " <> encodeText value <> "."]
    negated inner = case operatorOf inner of
      Just ("in", _) -> condition inner
      _ -> ["\"!\" can only be used around \"in\"."]
    comparison op lhs rhs = case factOf lhs of
      Left problem -> [problem]
      Right fact
        | isVar rhs -> case factOf rhs of
          Left problem -> [problem]
          Right other ->
            ["Only facts of the same kind can be compared: " <> fact.name <> " and " <> other.name <> "." | not (sameKind fact.kind other.kind)]
              <> orderable op fact
        | otherwise -> literalProblems fact rhs <> orderable op fact
    membership subject list = case factOf subject of
      Left problem -> [problem]
      Right fact
        | null list -> ["The list after \"in\" is empty."]
        | otherwise -> concatMap (literalProblems fact) list
    orderable op fact = ["Only numbers can be compared with " <> op <> ": " <> fact.name <> "." | op `elem` ["<", "<=", ">", ">="], fact.kind /= NumberFact]
    factOf value = case varName value of
      Nothing -> Left ("Start each comparison with a fact, like {\"var\": \"trip.driveMinutes\"}, not " <> encodeText value <> ".")
      Just wanted -> case find (\fact -> fact.name == wanted) facts of
        Nothing -> Left ("There is no fact called " <> wanted <> ".")
        Just fact
          | fact.scanOnly && not scanRule -> Left (wanted <> " is known only at a checkpoint, so the rule can only run at SCAN.")
          | otherwise -> Right fact
    literalProblems fact value = case (fact.kind, value) of
      (NumberFact, A.Number _) -> []
      (BoolFact, A.Bool _) -> []
      (TextFact, A.String _) -> []
      (ChoiceFact choices, A.String choice)
        | choice `elem` choices -> []
        | otherwise -> [choice <> " is not one of " <> T.intercalate ", " choices <> " for " <> fact.name <> "."]
      _ -> ["The value " <> encodeText value <> " does not fit " <> fact.name <> "."]
    sameKind (ChoiceFact _) (ChoiceFact _) = True
    sameKind a b = a == b

comparisons :: [Text]
comparisons = ["==", "!=", "<", "<=", ">", ">="]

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

encodeText :: A.Value -> Text
encodeText = TE.decodeUtf8 . BSL.toStrict . A.encode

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
