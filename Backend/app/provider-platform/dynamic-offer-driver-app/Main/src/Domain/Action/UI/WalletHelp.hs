module Domain.Action.UI.WalletHelp
  ( getWalletHelpLine,
    getWalletHelpGeneral,
    getWalletHelpAnswer,
  )
where

import qualified API.Types.UI.DriverWallet as DW
import qualified API.Types.UI.WalletHelp as WH
import qualified Data.Text as T
import qualified Data.Time
import qualified Domain.Action.UI.DriverWallet as DDriverWallet
import qualified Domain.Types.DriverFee as DDF
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Notification as DNotification
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Plan as DPlan
import qualified Domain.Types.PlanTranslation as DPlanTranslation
import Domain.Types.TranslationKey (KeyText, TranslatedText, translatedTextToText, translatedTextWithFallback)
import Domain.Types.TranslationKeys (TranslationKey (..))
import qualified Domain.Types.TransporterConfig as DTConf
import qualified Domain.Types.Vehicle as DVehicle
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Types (Language (..))
import Kernel.Prelude (listToMaybe)
import qualified Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Domain.Types.Account as FAccount
import qualified Lib.Finance.Domain.Types.LedgerEntry as FLedgerEntry
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerEntry
import qualified Lib.Payment.Domain.Types.PayoutRequest as DPayoutRequest
import qualified Lib.Payment.Storage.Queries.PayoutRequestExtra as QPayoutRequestExtra
import qualified SharedLogic.Finance.OfferPayout as OfferPayout
import SharedLogic.Finance.Prepaid (counterpartyDriver)
import qualified SharedLogic.Finance.WalletAccount as WA
import qualified SharedLogic.Finance.WalletAutopay as WalletAutopay
import SharedLogic.Finance.WalletHelp
import qualified SharedLogic.Finance.WalletSubscription as WalletSubscription
import qualified Storage.CachedQueries.PlanTranslation as CQPlanTranslation
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverFee as QDF
import qualified Storage.Queries.Notification as QNotification
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PlanExtra as QPlanExtra
import qualified Storage.Queries.Vehicle as QVehicle
import Tools.Error

type TokenInfo =
  ( Kernel.Prelude.Maybe (Id DP.Person),
    Id Domain.Types.Merchant.Merchant,
    Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  )

-- | What every help request reads first: the driver, the city's wallet settings, the wallet, the
--   minimum and the texts.
data HelpContext = HelpContext
  { person :: DP.Person,
    transporterConfig :: DTConf.TransporterConfig,
    walletAcc :: FAccount.Account,
    language :: Language,
    texts :: TranslationKey -> KeyText,
    minimumBalance :: Maybe HighPrecMoney,
    minimumEnforced :: Bool,
    autopayTrigger :: HighPrecMoney
  }

loadContext :: TokenInfo -> Environment.Flow HelpContext
loadContext (mbPersonId, _merchantId, mocId) = do
  driverId <- fromMaybeM (PersonDoesNotExist "Nothing") mbPersonId
  person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound mocId.getId)
  let dwc = transporterConfig.driverWalletConfig
  unless (dwc.enableWalletHelp == Just True) $ throwError (InvalidRequest "Wallet help is not available in this city")
  walletAcc <- WA.getWalletAccountByOwner (DDriverWallet.counterpartyFromRole person.role) driverId.getId >>= fromMaybeM (InvalidRequest "Wallet not found")
  let language = fromMaybe ENGLISH person.language
  texts <- CQTranslations.findTextsByKeysInBatch mocId language (map WalletHelp_Question [minBound .. maxBound] <> map WalletHelp_Answer [minBound .. maxBound])
  mbVariant <- fmap (.variant) <$> QVehicle.findById driverId
  tiers <- CQVST.findAllByMerchantOpCityId person.merchantOperatingCityId Nothing
  minimumEnforced <- WA.isMinBalanceEnforced counterpartyDriver transporterConfig
  pure
    HelpContext
      { person,
        transporterConfig,
        walletAcc,
        language,
        texts,
        minimumBalance = mbVariant >>= WA.tierMinimum tiers,
        minimumEnforced,
        autopayTrigger = WA.autopayTriggerBalance dwc tiers mbVariant
      }

--------------------------------------------------------------------------------
-- Endpoints
--------------------------------------------------------------------------------

getWalletHelpLine :: TokenInfo -> Kernel.Prelude.Text -> Environment.Flow WH.WalletHelpLineRes
getWalletHelpLine tokenInfo lineRef = do
  ctx <- loadContext tokenInfo
  line <- findLine ctx lineRef
  facts <- lineFacts ctx line
  pure
    WH.WalletHelpLineRes
      { line = line.item,
        reason = line.item.subtitle,
        balanceAfter = facts.balanceAfter,
        currency = ctx.transporterConfig.currency,
        questions = map (questionItem ctx) (lineQuestions facts)
      }

getWalletHelpGeneral :: TokenInfo -> Environment.Flow WH.WalletHelpGeneralRes
getWalletHelpGeneral tokenInfo = do
  ctx <- loadContext tokenInfo
  pure WH.WalletHelpGeneralRes {questions = map (questionItem ctx) generalQuestions}

getWalletHelpAnswer :: TokenInfo -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> WH.WalletHelpQuestion -> Environment.Flow WH.WalletHelpAnswerRes
getWalletHelpAnswer tokenInfo mbLineRef question = do
  ctx <- loadContext tokenInfo
  case mbLineRef of
    Just lineRef -> do
      line <- findLine ctx lineRef
      facts <- lineFacts ctx line
      let plan = answerForLine question facts
      related <- relatedItems ctx plan.relatedRefs
      pure (renderAnswer ctx question plan related)
    Nothing
      | isGeneralQuestion question ->
        pure (renderAnswer ctx question (answerForGeneral question (generalFacts ctx)) [])
      | otherwise -> throwError (InvalidRequest "lineRef is needed for this question")

generalFacts :: HelpContext -> GeneralFacts
generalFacts ctx =
  GeneralFacts
    { currency = ctx.transporterConfig.currency,
      minimumBalance = ctx.minimumBalance,
      autopayTrigger = Just ctx.autopayTrigger
    }

--------------------------------------------------------------------------------
-- The line
--------------------------------------------------------------------------------

-- | A history line as the history shows it, with the ledger entries it was built from: none for a
--   scheduled AutoPay recharge, which has no entry yet.
data HelpLine = HelpLine
  { item :: DW.WalletTransactionHistoryItem,
    entry :: Maybe FLedgerEntry.LedgerEntry,
    parts :: [FLedgerEntry.LedgerEntry]
  }

-- | The line of a lineRef: a ledger entry on the driver's wallet (the line its configured group
--   folds it into), else the open AutoPay recharge.
findLine :: HelpContext -> Text -> Environment.Flow HelpLine
findLine ctx lineRef = do
  mbEntry <- listToMaybe <$> QLedgerEntry.findByIds [Id lineRef]
  case mbEntry of
    Just e | onWallet e -> do
      sameReference <- sortOn (Down . (.timestamp)) . filter (\p -> onWallet p && not (OfferPayout.isRejectedOfferAmount p)) <$> QLedgerEntry.findByReferenceId e.referenceId
      items <- historyItems ctx sameReference
      item <- case find ((== lineRef) . (.lineRef)) items of
        Just found -> pure found
        Nothing -> historyItems ctx [e] >>= fromMaybeM (InvalidRequest "Wallet line not found") . listToMaybe
      let isCredit p = p.toAccountId == ctx.walletAcc.id
          parts
            | item.itemValue == e.amount = [e]
            | otherwise = [p | p <- sameReference, isCredit p == isCredit e, p.status == e.status]
      pure HelpLine {item, entry = Just e, parts}
    _ ->
      WalletAutopay.findOpenAutopayRecharge ctx.person.id >>= \case
        Just fee | fee.id.getId == lineRef -> do
          notifications <- QNotification.findAllByDriverFeeIds [fee.id]
          let executionAts = [Data.Time.addUTCTime DDriverWallet.pdnNoticePeriod n.createdAt | n <- notifications]
          nameOf <- DDriverWallet.walletItemNamer ctx.transporterConfig.merchantOperatingCityId ctx.language [WalletSubscription.walletReferenceAutopayRecharge]
          let name = DDriverWallet.translatedRowItemName nameOf (DDriverWallet.isVatMerchant ctx.transporterConfig) WalletSubscription.walletReferenceAutopayRecharge Nothing
          pure HelpLine {item = DDriverWallet.scheduledAutopayLine name fee (maximum <$> nonEmpty executionAts), entry = Nothing, parts = []}
        _ -> throwError (InvalidRequest "Wallet line not found")
  where
    onWallet e = e.toAccountId == ctx.walletAcc.id || e.fromAccountId == ctx.walletAcc.id

historyItems :: HelpContext -> [FLedgerEntry.LedgerEntry] -> Environment.Flow [DW.WalletTransactionHistoryItem]
historyItems ctx = DDriverWallet.walletHistoryItems (.walletItemGroupsConfig) ctx.language ctx.person ctx.transporterConfig ctx.walletAcc

relatedItems :: HelpContext -> [Text] -> Environment.Flow [DW.WalletTransactionHistoryItem]
relatedItems _ [] = pure []
relatedItems ctx refs = do
  entries <- filter (\e -> e.toAccountId == ctx.walletAcc.id || e.fromAccountId == ctx.walletAcc.id) <$> QLedgerEntry.findByIds (map Id refs)
  historyItems ctx (sortOn (Down . (.timestamp)) entries)

-- | The facts the answers to a line are built from.
lineFacts :: HelpContext -> HelpLine -> Environment.Flow LineFacts
lineFacts ctx line = do
  now <- getCurrentTime
  let item = line.item
      kind = maybe (lineKindOf item.itemReference) (lineKindOf . (.referenceType)) line.entry
      dwc = ctx.transporterConfig.driverWalletConfig
      timeDiff = secondsToNominalDiffTime ctx.transporterConfig.timeDiffFromUtc
      cityTime fmt t = T.pack (Data.Time.formatTime Data.Time.defaultTimeLocale fmt (Data.Time.addUTCTime timeDiff t))
      dateText = cityTime "%-d %b"
      timeText = cityTime "%-I:%M %p"
      -- The driver's side of an entry: the wallet's balance before and after it.
      sideBalances e
        | e.toAccountId == ctx.walletAcc.id = (e.toStartingBalance, e.toEndingBalance)
        | otherwise = (e.fromStartingBalance, e.fromEndingBalance)
      settled = item.displayStatus `elem` [DW.DONE, DW.MONEY_RETURNED]
      (balanceBefore, balanceAfter) = case (nonEmpty line.parts, settled) of
        (Just parts, True) ->
          ( fst (sideBalances (minimumBy (comparing (.timestamp)) parts)),
            snd (sideBalances (maximumBy (comparing (.timestamp)) parts))
          )
        _ -> (Nothing, Nothing)
      startedAt = (item.payment >>= (.initiatedAt)) <|> Just item.date
      waitingTooLong = case (kind, dwc.walletHelpPayoutDelayMinutes, startedAt) of
        (Withdrawal, Just minutes, Just started) -> item.displayStatus == DW.WAITING && Data.Time.diffUTCTime now started > fromIntegral (minutes * 60)
        _ -> False
  planFee <- case line.entry of
    Just e | kind == PlanFee -> planFeeFacts ctx dateText (Id e.referenceId)
    _ -> pure Nothing
  payout <- if kind == Withdrawal then payoutFacts item else pure Nothing
  duplicates <- case (line.entry, dwc.walletHelpDuplicateWindowMinutes) of
    (Just e, Just minutes) -> duplicatesOf ctx minutes e
    _ -> pure []
  pure
    LineFacts
      { lineRef = item.lineRef,
        kind,
        isCredit = item.isCredit,
        status = item.displayStatus,
        amount = item.itemValue,
        currency = ctx.transporterConfig.currency,
        itemName = translatedTextToText item.itemName,
        lineDate = dateText item.date,
        balanceBefore,
        balanceAfter,
        currentBalance = Just ctx.walletAcc.balance,
        minimumBalance = ctx.minimumBalance,
        minimumEnforced = ctx.minimumEnforced,
        rideIsOnline = if kind == Ride then line.entry >>= (.isOnline) else Nothing,
        planFee,
        payout,
        paidAt = timeText <$> (item.payment >>= (.completedAt)),
        scheduledAt = (\t -> dateText t <> ", " <> timeText t) <$> (item.payment >>= (.scheduledAt)),
        waitingTooLong,
        failedRefundWorkingDays = dwc.walletHelpFailedRefundWorkingDays,
        reversalRef = (.getId) <$> (line.entry >>= \e -> e.reversedBy <|> e.reversalOf),
        duplicateCheck = isJust line.entry && isJust dwc.walletHelpDuplicateWindowMinutes,
        duplicates
      }

-- | The wallet's entries like this one within the city's window.
duplicatesOf :: HelpContext -> Int -> FLedgerEntry.LedgerEntry -> Environment.Flow [DuplicateFacts]
duplicatesOf ctx minutes e = do
  let window = fromIntegral (minutes * 60)
  nearby <- QLedgerEntry.findByAccountsWithOptions [ctx.walletAcc.id] [e.referenceType] (Just (Data.Time.addUTCTime (negate window) e.timestamp)) (Just (Data.Time.addUTCTime window e.timestamp)) Nothing Nothing
  pure (findDuplicates minutes (candidate e) (map candidate nearby))
  where
    candidate entry =
      DuplicateCandidate
        { ref = entry.id.getId,
          referenceType = entry.referenceType,
          referenceId = entry.referenceId,
          amount = entry.amount,
          time = entry.timestamp,
          isCredit = entry.toAccountId == ctx.walletAcc.id,
          counts = entry.status /= FLedgerEntry.VOIDED && isNothing entry.reversedBy && isNothing entry.reversalOf
        }

-- | The plan fee a line paid, from its driver fee (the entry's reference) and plan.
planFeeFacts :: HelpContext -> (UTCTime -> Text) -> Id DDF.DriverFee -> Environment.Flow (Maybe PlanFeeFacts)
planFeeFacts ctx dateText feeId =
  QDF.findById feeId >>= \case
    Nothing -> pure Nothing
    Just fee -> do
      mbPlan <- maybe (pure Nothing) QPlanExtra.findById fee.planId
      mbTranslation <- maybe (pure Nothing) (\plan -> CQPlanTranslation.findByPlanIdAndLanguage plan.id ctx.language) mbPlan
      pure $
        Just
          PlanFeeFacts
            { forDate = Just (dateText fee.startTime),
              planName = ((.name) <$> mbTranslation) <|> ((.name) <$> mbPlan),
              isDaily = maybe False ((== DPlan.DAILY) . (.frequency)) mbPlan,
              fee = fee.platformFee.fee,
              tax = fee.platformFee.cgst + fee.platformFee.sgst,
              paidByCoins = fromMaybe 0 fee.amountPaidByCoin
            }

-- | A withdrawal's payout: where it went and the bank's reference.
payoutFacts :: DW.WalletTransactionHistoryItem -> Environment.Flow (Maybe PayoutFacts)
payoutFacts item = case item.payment of
  Nothing -> pure Nothing
  Just payment -> do
    mbRequest <- listToMaybe <$> QPayoutRequestExtra.findByIds [payment.referenceId]
    pure $
      Just
        PayoutFacts
          { upiId = payment.payoutVpa <|> (mbRequest >>= (.customerVpa)),
            bankReference = payment.transactionId,
            amountSent = mbRequest >>= (.amount),
            withdrawalFee = mbRequest >>= (.payoutFee)
          }

--------------------------------------------------------------------------------
-- Rendering
--------------------------------------------------------------------------------

questionItem :: HelpContext -> WH.WalletHelpQuestion -> WH.WalletHelpQuestionItem
questionItem ctx question = WH.WalletHelpQuestionItem {question, text = questionText ctx question}

questionText :: HelpContext -> WH.WalletHelpQuestion -> TranslatedText
questionText ctx question =
  let k = questionKey question
   in translatedTextWithFallback (englishQuestion k) (ctx.texts (WalletHelp_Question k))

renderAnswer :: HelpContext -> WH.WalletHelpQuestion -> AnswerPlan -> [DW.WalletTransactionHistoryItem] -> WH.WalletHelpAnswerRes
renderAnswer ctx question plan related =
  WH.WalletHelpAnswerRes
    { question,
      questionText = questionText ctx question,
      headline = render plan.headline,
      body = map render plan.body,
      unsure = plan.unsure,
      unsureText = render <$> plan.unsureText,
      details = map (\d -> WH.WalletHelpDetail {label = render d.label, amount = d.amount, value = d.value, isTotal = d.isTotal}) plan.details,
      nextStep = (\s -> WH.WalletHelpNextStep {action = s.action, text = render s.text, amount = s.amount}) <$> plan.nextStep,
      balance = (\b -> WH.WalletHelpBalance {before = b.before, change = b.change, amount = b.amount, after = b.after, note = render <$> b.note}) <$> plan.balance,
      relatedTitle = render <$> plan.relatedTitle,
      related,
      currency = currencyOf
    }
  where
    render = renderHelpText ctx.texts
    currencyOf :: Currency
    currencyOf = ctx.transporterConfig.currency
