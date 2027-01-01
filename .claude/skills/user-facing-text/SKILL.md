---
name: user-facing-text
description: Add or change any text a rider or driver can see (push, SMS, API response, labels). Mandatory before writing such text.
---

# User-visible text

- **User-visible text comes from a translation key**, never a literal in a push, SMS or API response: add a constructor in `Domain/Types/TranslationKeys.hs` (driver or rider) and read it with `Storage.CachedQueries.Translations.findTextByKey`, the reader of a key: the caller takes what it needs from the result with `storedText` (the text, or nothing when the key has no row), `translatedTextWithFallback english` (an API field, keeping the existing English as the fallback) or `optionalTranslatedText` (an optional API field).
- Pushes and SMS have their own rows (pushes: a `DriverPushKey`/`RiderPushKey` row via `buildMerchantPNContentWithFallback` / `createKeyedNotificationReq`; SMS: a `MessageKey` row via `SharedLogic.MessageBuilder`).
- Driver push senders take a `PushContent` and both apps' `Tools.SMS.sendSMS` takes a `SendSMSReq` whose body is an `SmsBody`; only a row builds them, and `prebuiltPushContent` / `prebuiltSmsBody` are the escape for text that is final already (typed by ops, sent by another service, never displayed), never for a literal.
- A push row is looked up by a key's names (`createKeyedNotificationReq`, `findMatchingMerchantPNByKey`); the `DriverPush_Untyped` / `RiderPush_Untyped` constructor is only for a push name that a config row holds or another service sends, never for a literal.
- Don't show display text a row stores (a history label, a status line): store the key, or derive the text when the row is read; a row that already stores the English (the campaign coin label) is shown through its key's text.
- Untyped keys, the names a config row holds or builds (cancellation reasons, coin events, pass texts), are read with the same readers as `Untyped_Key name`, never with a literal.
- Never import `Storage.Queries.Translations*`, `Storage.Beam.Translations` or `Storage.ConfigPilot.Config.Translation` outside that gateway, the dashboard translation editors and config tooling; the `translation-keys-only` pre-commit hook enforces this.
- In an API spec (`spec/**/API/*.yaml`) a type that a response returns has no plain `Text` field: translatable text is `TranslatedText`, filled only with `translatedTextWithFallback` / `optionalTranslatedText` from a `findTextByKey` read (the English, or the text ops typed, as the fallback argument), or by `textAsReceived` for text typed by ops or a user or sent by another service, never for a literal; data (a name, id, phone, plate, code, number) is marked `!Text` on the field, always double-quoted: `"!Text"`, `"Maybe !Text"`, `"[!Text]"`.
- A type that only a request takes keeps plain `Text`, and no type that a request takes has `TranslatedText`: when a request and a response would share a type with translatable text, the request gets its own type.
- NammaDSL stops generation on a new or changed spec that breaks either rule.
- Choosing a key: reuse a domain already in `TranslationKeys.hs` when the text belongs to it (`Document`, `OnboardingStage`, `ServiceTier`, `Wallet`, `Earnings`, …); otherwise add a constructor `Domain_Field Value`, give it its `Domain.Field.Value` name and its place in `allKeys`, and add the domain to the `domains` list of the dashboard `Translation` module so ops can edit its rows.
