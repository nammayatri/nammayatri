let common = ./common.dhall

let sec = ./secrets/dynamic-offer-driver-app.dhall

let globalCommon = ../generic/common.dhall

let riderAppPort = Natural/show (env:RIDER_APP_PORT ? 8013)

let driverAppPort = Natural/show (env:DRIVER_APP_PORT ? 8016)

let mockServerPort = Natural/show (env:MOCK_SERVER_PORT ? 8080)

let ltsPort = Natural/show (env:LOCATION_TRACKING_SERVICE_PORT ? 8081)

let mockRegistryPort = Natural/show (env:MOCK_REGISTRY_PORT ? 8020)

let sosAlertsTopicARN =
      "arn:aws:chatbot::463356420488:chat-configuration/slack-channel/sos-notifications"

let slackNotificationConfig =
      { snsTopicArn = Some sosAlertsTopicARN
      , gcpProjectId = Some "ny-sandbox"
      , gcpTopicId = Some "slack-alerts"
      , isForcedAWS = True
      }

let esqDBCfg =
      { connectHost = "localhost"
      , connectPort = env:DB_PRIMARY_PORT ? 5434
      , connectUser = sec.dbUserId
      , connectPassword = sec.dbPassword
      , connectDatabase = "atlas_dev"
      , connectSchemaName = "atlas_driver_offer_bpp"
      , connectionPoolCount = +25
      }

let esqDBReplicaCfg =
      { connectHost = esqDBCfg.connectHost
      , connectPort = env:DB_PRIMARY_PORT ? 5434
      , connectUser = esqDBCfg.connectUser
      , connectPassword = esqDBCfg.connectPassword
      , connectDatabase = esqDBCfg.connectDatabase
      , connectSchemaName = esqDBCfg.connectSchemaName
      , connectionPoolCount = esqDBCfg.connectionPoolCount
      }

let esqDashboardDBCfg =
      { connectHost = env:DASHBOARD_DB_HOST ? "localhost"
      , connectPort = env:DASHBOARD_DB_PORT ? 5434
      , connectUser = sec.dbUserId
      , connectPassword = sec.dbPassword
      , connectDatabase = env:DASHBOARD_DB_NAME as Text ? "atlas_dev"
      , connectSchemaName = "atlas_dashboard"
      , connectionPoolCount = +10
      }

let esqDashboardDBReplicaCfg =
          esqDashboardDBCfg
      //  { connectHost =
                env:DASHBOARD_DB_REPLICA_HOST
              ? env:DASHBOARD_DB_HOST
              ? "localhost"
          , connectPort =
              env:DASHBOARD_DB_REPLICA_PORT ? env:DASHBOARD_DB_PORT ? 5434
          }

let esqLocationDBCfg = esqDBCfg

let esqLocationDBRepCfg =
      { connectHost = esqLocationDBCfg.connectHost
      , connectPort = env:DB_PRIMARY_PORT ? 5434
      , connectUser = esqLocationDBCfg.connectUser
      , connectPassword = esqLocationDBCfg.connectPassword
      , connectDatabase = esqLocationDBCfg.connectDatabase
      , connectSchemaName = esqLocationDBCfg.connectSchemaName
      , connectionPoolCount = esqLocationDBCfg.connectionPoolCount
      }

let kafkaClickhouseCfg =
      { username = sec.clickHouseUsername
      , host = "localhost"
      , port = env:CLICKHOUSE_PORT ? 8123
      , password = sec.clickHousePassword
      , database = "atlas_kafka"
      , tls = False
      , retryInterval = [ +0 ]
      }

let driverClickhouseCfg =
      { username = sec.clickHouseUsername
      , host = "localhost"
      , port = env:CLICKHOUSE_PORT ? 8123
      , password = sec.clickHousePassword
      , database = "atlas_driver_offer_bpp"
      , tls = False
      , retryInterval = [ +0 ]
      }

let dashboardClickhouseCfg = driverClickhouseCfg

let rcfg =
      { connectHost = "localhost"
      , connectPort = env:REDIS_PORT ? 6379
      , connectAuth = None Text
      , connectDatabase = +0
      , connectMaxConnections = +50
      , connectMaxIdleTime = +30
      , connectTimeout = None Integer
      , connectReadOnly = True
      }

let rccfg =
      { connectHost = "localhost"
      , connectPort = env:REDIS_CLUSTER_PORT ? 30001
      , connectAuth = None Text
      , connectDatabase = +0
      , connectMaxConnections = +50
      , connectMaxIdleTime = +30
      , connectTimeout = None Integer
      , connectReadOnly = True
      }

let rccfgSecondary =
      { connectHost = "localhost"
      , connectPort = env:REDIS_SECONDARY_CLUSTER_PORT ? 30002
      , connectAuth = None Text
      , connectDatabase = +0
      , connectMaxConnections = +50
      , connectMaxIdleTime = +30
      , connectTimeout = None Integer
      , connectReadOnly = True
      }

let ltsrcfg =
      { connectHost = "localhost"
      , connectPort = env:REDIS_PORT ? 6379
      , connectAuth = None Text
      , connectDatabase = +0
      , connectMaxConnections = +50
      , connectMaxIdleTime = +30
      , connectTimeout = None Integer
      , connectReadOnly = True
      }

let smsConfig =
      { sessionConfig = common.smsSessionConfig
      , credConfig =
        { username = common.smsUserName
        , password = common.smsPassword
        , otpHash = sec.smsOtpHash
        , token = None Text
        }
      , useFakeSms = Some 7891
      , url = "http://localhost:${mockServerPort}/sms"
      , sender = "JUSPAY"
      }

let sampleKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "dynamic-offer-driver-events-updates"
      , kafkaKey = "dynamic-offer-driver"
      }

let exophoneKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "ExophoneData"
      , kafkaKey = "dynamic-offer-driver-exophone-events"
      }

let eventTrackerKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "EventTracker"
      , kafkaKey = "dynamic-offer-driver-event-tracker-events"
      }

let marketingParamsKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "MarketingParamsData"
      , kafkaKey = "dynamic-offer-driver-app-marketing-events"
      }

let marketingParamsPreLoginKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "MarketingParamsPreLoginData"
      , kafkaKey = "dynamic-offer-driver-app-marketing-events"
      }

let sampleLogConfig
    : Text
    = "log-stream"

let eventStreamMappings =
      [ { streamName = globalCommon.eventStreamNameType.KAFKA_STREAM
        , streamConfig = globalCommon.streamConfig.KafkaStream sampleKafkaConfig
        , eventTypes =
          [ globalCommon.eventType.RideCreated
          , globalCommon.eventType.RideStarted
          , globalCommon.eventType.RideEnded
          , globalCommon.eventType.RideCancelled
          , globalCommon.eventType.BookingCreated
          , globalCommon.eventType.BookingCancelled
          , globalCommon.eventType.BookingCompleted
          , globalCommon.eventType.SearchRequest
          , globalCommon.eventType.Quotes
          , globalCommon.eventType.Estimate
          ]
        }
      , { streamName = globalCommon.eventStreamNameType.KAFKA_STREAM
        , streamConfig =
            globalCommon.streamConfig.KafkaStream exophoneKafkaConfig
        , eventTypes = [ globalCommon.eventType.ExophoneData ]
        }
      , { streamName = globalCommon.eventStreamNameType.LOG_STREAM
        , streamConfig = globalCommon.streamConfig.LogStream sampleLogConfig
        , eventTypes =
          [ globalCommon.eventType.RideEnded
          , globalCommon.eventType.RideCancelled
          ]
        }
      , { streamName = globalCommon.eventStreamNameType.KAFKA_STREAM
        , streamConfig = globalCommon.streamConfig.LogStream sampleLogConfig
        , eventTypes =
          [ globalCommon.eventType.RideEnded
          , globalCommon.eventType.RideCancelled
          ]
        }
      , { streamName = globalCommon.eventStreamNameType.KAFKA_STREAM
        , streamConfig =
            globalCommon.streamConfig.KafkaStream eventTrackerKafkaConfig
        , eventTypes = [ globalCommon.eventType.EventTracker ]
        }
      , { streamName = globalCommon.eventStreamNameType.KAFKA_STREAM
        , streamConfig =
            globalCommon.streamConfig.KafkaStream marketingParamsKafkaConfig
        , eventTypes = [ globalCommon.eventType.MarketingParamsData ]
        }
      , { streamName = globalCommon.eventStreamNameType.KAFKA_STREAM
        , streamConfig =
            globalCommon.streamConfig.KafkaStream
              marketingParamsPreLoginKafkaConfig
        , eventTypes = [ globalCommon.eventType.MarketingParamsPreLoginData ]
        }
      ]

let apiRateLimitOptions = { limit = +20, limitResetTimeInSec = +1 }

let sendOtpRateLimitOptions = { limit = +100, limitResetTimeInSec = +1 }

let externalServiceRateLimitOptions = { limit = +100, limitResetTimeInSec = +1 }

let encTools = { service = common.passetto, hashSalt = sec.encHashSalt }

let slackCfg =
      { channelName = "beckn-driver-onboard-test"
      , slackToken = common.slackToken
      }

let driverLocationUpdateRateLimitOptions =
      { limit = +100, limitResetTimeInSec = +1 }

let cacheConfig = { configsExpTime = +86400 }

let cacheTranslationConfig = { expTranslationTime = +3600 }

let kafkaProducerCfg =
      { brokers =
        [ "localhost:${Natural/show (env:KAFKA_BROKER_PORT ? 29092)}" ]
      , kafkaCompression = common.kafkaCompression.LZ4
      }

let secondaryKafkaProducerCfg = Some kafkaProducerCfg

let kvConfigUpdateFrequency = +10

let appBackendBapInternal =
      { name = "APP_BACKEND"
      , url = "http://localhost:${riderAppPort}/"
      , apiKey = sec.appBackendApikey
      , internalKey = sec.internalKey
      }

let registryMap =
      [ { mapKey = "localhost/beckn/cab/v1/da4e23a5-3ce6-4c37-8b9b-41377c3c1a51"
        , mapValue = "http://localhost:${mockRegistryPort}/"
        }
      , { mapKey = "localhost/beckn/cab/v1/da4e23a5-3ce6-4c37-8b9b-41377c3c1a52"
        , mapValue = "http://localhost:${mockRegistryPort}/"
        }
      , { mapKey = "JUSPAY.BG.1"
        , mapValue = "http://localhost:${mockRegistryPort}/"
        }
      ]

let AllocatorJobType =
      < SendSearchRequestToDriver
      | SendScheduledSearchRequestToDriver
      | SendScheduledSearchRequestToTopDrivers
      | UnblockDriver
      | UnblockAirportDriver
      | UnblockSoftBlockedDriver
      | SoftBlockNotifyDriver
      | SendPDNNotificationToDriver
      | CheckExotelCallStatusAndNotifyBAP
      | MandateExecution
      | CalculateDriverFees
      | OrderAndNotificationStatusUpdate
      | RetryAutopayCollection
      | SendOverlay
      | SupplyDemand
      | CongestionCharge
      | BadDebtCalculation
      | RetryDocumentVerification
      | SendManualPaymentLink
      | ScheduledRideNotificationsToDriver
      | ScheduleTagActionNotification
      | DriverReferralPayout
      | ScheduledRideAssignedOnUpdate
      | CheckDriverPickupProgress
      | Daily
      | Weekly
      | Monthly
      | Quarterly
      | DailyUpdateTag
      | MonthlyUpdateTag
      | QuarterlyUpdateTag
      | WeeklyUpdateTag
      | FleetAlert
      | SendWebhookToExternal
      | ScheduledFCMS
      | CheckDashCamInstallationStatus
      | MediaFileDocumentComplete
      | SendFeedbackPN
      | SpecialZonePayout
      | ProcessReminder
      | ExpireSubscriptionPurchase
      | Reconciliation
      | ScheduledBatchPayout
      | PayoutStatusCheck
      | BulkPayoutStatusCheck
      | SettlementReportIngestion
      | PgSettlementIngestion
      | CheckPickupZoneArrival
      | ScheduledTDSDistribution
      | IffcoTokioInsurance
      | AggregatedCommissionInvoiceCreation
      | TriggerSpecialZoneNotify
      | SAPPGSettlementDispatch
      | SAPSubscriptionPurchaseDispatch
      | SAPRideRevenueDispatch
      | ReconciliationScheduler
      | ReconciliationSweep
      | ConnectAccountChargeDeduction
      | BulkUserCohortMappingUpload
      | FleetAnalyticsRedisRecon
      | FleetEngineRetry
      | DeleteUnreferencedFarePolicies
      | GenerateInvoicePdf
      | SendLegalPolicyNotification
      | CheckBetterDriverSearchProximity
      | MigratePendingDuesToWallet
      | ProcessEndRideFinance
      | WalletIntegrityCheck
      | ChargeWalletPenalty
      | MaterialiseSharedRuns
      | CompleteStaleNudgeRide
      | ApplyPreferencePolicy
      >

let jobRetryOnExceptionMapx =
      [ { mapKey = AllocatorJobType.FleetAnalyticsRedisRecon, mapValue = True }
      , { mapKey = AllocatorJobType.MigratePendingDuesToWallet
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.ProcessEndRideFinance, mapValue = True }
      , { mapKey = AllocatorJobType.WalletIntegrityCheck, mapValue = True }
      , { mapKey = AllocatorJobType.ChargeWalletPenalty, mapValue = True }
      ]

let jobInfoMapx =
      [ { mapKey = AllocatorJobType.SendSearchRequestToDriver, mapValue = True }
      , { mapKey = AllocatorJobType.MigratePendingDuesToWallet
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.ProcessEndRideFinance, mapValue = True }
      , { mapKey = AllocatorJobType.WalletIntegrityCheck, mapValue = True }
      , { mapKey = AllocatorJobType.ChargeWalletPenalty, mapValue = True }
      , { mapKey = AllocatorJobType.SendScheduledSearchRequestToDriver
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.SendScheduledSearchRequestToTopDrivers
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.UnblockDriver, mapValue = False }
      , { mapKey = AllocatorJobType.UnblockAirportDriver, mapValue = False }
      , { mapKey = AllocatorJobType.UnblockSoftBlockedDriver, mapValue = False }
      , { mapKey = AllocatorJobType.SoftBlockNotifyDriver, mapValue = False }
      , { mapKey = AllocatorJobType.SupplyDemand, mapValue = True }
      , { mapKey = AllocatorJobType.CongestionCharge, mapValue = True }
      , { mapKey = AllocatorJobType.SendPDNNotificationToDriver
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.CheckExotelCallStatusAndNotifyBAP
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.MandateExecution, mapValue = True }
      , { mapKey = AllocatorJobType.CalculateDriverFees, mapValue = True }
      , { mapKey = AllocatorJobType.OrderAndNotificationStatusUpdate
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.RetryAutopayCollection, mapValue = True }
      , { mapKey = AllocatorJobType.SendOverlay, mapValue = True }
      , { mapKey = AllocatorJobType.BadDebtCalculation, mapValue = True }
      , { mapKey = AllocatorJobType.RetryDocumentVerification
        , mapValue = False
        }
      , { mapKey = AllocatorJobType.SendManualPaymentLink, mapValue = True }
      , { mapKey = AllocatorJobType.ScheduledRideNotificationsToDriver
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.ScheduleTagActionNotification
        , mapValue = False
        }
      , { mapKey = AllocatorJobType.ScheduledRideAssignedOnUpdate
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.CheckDriverPickupProgress
        , mapValue = False
        }
      , { mapKey = AllocatorJobType.DriverReferralPayout, mapValue = True }
      , { mapKey = AllocatorJobType.Daily, mapValue = True }
      , { mapKey = AllocatorJobType.Weekly, mapValue = True }
      , { mapKey = AllocatorJobType.Monthly, mapValue = True }
      , { mapKey = AllocatorJobType.Quarterly, mapValue = True }
      , { mapKey = AllocatorJobType.DailyUpdateTag, mapValue = True }
      , { mapKey = AllocatorJobType.MonthlyUpdateTag, mapValue = True }
      , { mapKey = AllocatorJobType.QuarterlyUpdateTag, mapValue = True }
      , { mapKey = AllocatorJobType.WeeklyUpdateTag, mapValue = True }
      , { mapKey = AllocatorJobType.FleetAlert, mapValue = False }
      , { mapKey = AllocatorJobType.SendWebhookToExternal, mapValue = True }
      , { mapKey = AllocatorJobType.ScheduledFCMS, mapValue = True }
      , { mapKey = AllocatorJobType.CheckDashCamInstallationStatus
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.MediaFileDocumentComplete, mapValue = True }
      , { mapKey = AllocatorJobType.SendFeedbackPN, mapValue = True }
      , { mapKey = AllocatorJobType.SpecialZonePayout, mapValue = True }
      , { mapKey = AllocatorJobType.ProcessReminder, mapValue = True }
      , { mapKey = AllocatorJobType.ExpireSubscriptionPurchase
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.Reconciliation, mapValue = True }
      , { mapKey = AllocatorJobType.ScheduledBatchPayout, mapValue = True }
      , { mapKey = AllocatorJobType.PayoutStatusCheck, mapValue = True }
      , { mapKey = AllocatorJobType.BulkPayoutStatusCheck, mapValue = True }
      , { mapKey = AllocatorJobType.ConnectAccountChargeDeduction
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.SettlementReportIngestion, mapValue = True }
      , { mapKey = AllocatorJobType.PgSettlementIngestion, mapValue = True }
      , { mapKey = AllocatorJobType.CheckPickupZoneArrival, mapValue = True }
      , { mapKey = AllocatorJobType.ScheduledTDSDistribution, mapValue = True }
      , { mapKey = AllocatorJobType.IffcoTokioInsurance, mapValue = True }
      , { mapKey = AllocatorJobType.AggregatedCommissionInvoiceCreation
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.TriggerSpecialZoneNotify, mapValue = True }
      , { mapKey = AllocatorJobType.SAPSubscriptionPurchaseDispatch
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.SAPPGSettlementDispatch, mapValue = True }
      , { mapKey = AllocatorJobType.SAPRideRevenueDispatch, mapValue = True }
      , { mapKey = AllocatorJobType.ReconciliationScheduler, mapValue = True }
      , { mapKey = AllocatorJobType.ReconciliationSweep, mapValue = True }
      , { mapKey = AllocatorJobType.BulkUserCohortMappingUpload
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.FleetEngineRetry, mapValue = True }
      , { mapKey = AllocatorJobType.SendLegalPolicyNotification
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.CheckBetterDriverSearchProximity
        , mapValue = True
        }
      , { mapKey = AllocatorJobType.MaterialiseSharedRuns, mapValue = True }
      , { mapKey = AllocatorJobType.CompleteStaleNudgeRide, mapValue = True }
      , { mapKey = AllocatorJobType.ApplyPreferencePolicy, mapValue = True }
      ]

let LocationTrackingeServiceConfig =
      { clouds =
        [ { cloud = common.CloudType.AWS, url = "http://localhost:${ltsPort}/" }
        ]
      }

let VocaliticsConfig = { url = "http://0.0.0.0:8000/", token = "secret-key" }

let cacConfig =
      { host = "http://localhost:${mockServerPort}"
      , interval = 10
      , tenant = "test"
      , retryConnection = False
      , cacExpTime = +86400
      , enablePolling = True
      , enableCac = False
      }

let cacTenants = [ "dev", "test" ]

let superPositionConfig =
      { host = "http://localhost:${mockServerPort}"
      , interval = 10
      , tenants = [ "dev", "test" ]
      , retryConnection = False
      , enablePolling = True
      , enableSuperPosition = False
      }

let maxMessages
    : Text
    = "5000"

let modelNamesMap =
      [ { mapKey = "MARUTI ALTO (Some random verioning)"
        , mapValue = "MARUTI ALTO"
        }
      , { mapKey = "MARUTI ALTO (another random verioning)"
        , mapValue = "MARUTI ALTO"
        }
      ]

let tsServiceConfig = { url = "http://0.0.0.0:3001/" }

let inMemConfig = { enableInMem = True, maxInMemSize = +100000000 }

let driverFleetLocationListAPIRateLimitOptions =
      { limit = +5, limitResetTimeInSec = +30 }

let noSignatureSubscribers =
      [ "pre-prod-ondc-ticketing-api-delhi.transportstack.in" ]

let bapHostRedirectMap =
      [ { mapKey = "staging.localhost"
        , mapValue = Some "http://localhost:8010"
        }
      , { mapKey = "cloudType.GCP", mapValue = Some "http://localhost:8010" }
      ]

let emailServiceConfig =
      { sendGridUrl = Some "https://api.sendgrid.com/v3/mail/send"
      , isForcedAWS = True
      , maxAttachmentBytes = +10485760
      }

let GCSGcpConfig =
      { gcpProjectId : Text
      , bucketName : Text
      , pathPrefix : Text
      , metadataServerUrl : Optional Text
      , gcsBaseUrl : Optional Text
      , gcsUploadBaseUrl : Optional Text
      , iamCredentialsBaseUrl : Optional Text
      }

let storageServiceConfig =
      { isForcedAWS = True
      , awsConfig = Some common.s3Config
      , gcsConfig = None GCSGcpConfig
      }

let storagePublicServiceConfig =
      { isForcedAWS = True
      , awsConfig = Some common.s3PublicConfig
      , gcsConfig = None GCSGcpConfig
      }

let documentVaultConfig =
      None
        { region : Text
        , processingKeyAliasPrefix : Text
        , processingWindowDays : Integer
        , processingRoleArns : List Text
        , keyAdminRoleArn : Text
        , archiveKeyArn : Text
        , kmsEndpoint : Optional Text
        , sealNewUploads : Bool
        , documentTypes : List Text
        }

let rideEventsRedisEnabled = env:RIDE_EVENTS_REDIS_PUBLISH_ENABLED ? True

let rideEventsKafkaEnabled = env:RIDE_EVENTS_KAFKA_PUBLISH_ENABLED ? False

let rideEventsRedisCfg =
      { streamPrefix = "ride_events_stream_", shardCount = +10 }

let rideEventsKafkaCfg = { kafkaTopic = "ride-events" }

let rideEventsPublisherCfg =
      Some
        { redisConfig =
            if    rideEventsRedisEnabled
            then  Some rideEventsRedisCfg
            else  None { streamPrefix : Text, shardCount : Integer }
        , kafkaConfig =
            if    rideEventsKafkaEnabled
            then  Some rideEventsKafkaCfg
            else  None { kafkaTopic : Text }
        }

let ijBehaviorTickRedisEnabled =
      env:IJ_BEHAVIOR_TICK_REDIS_PUBLISH_ENABLED ? True

let ijBehaviorTickKafkaEnabled =
      env:IJ_BEHAVIOR_TICK_KAFKA_PUBLISH_ENABLED ? False

let ijBehaviorTickRedisCfg =
      { streamPrefix = "ij_behavior_tick_stream_", shardCount = +10 }

let ijBehaviorTickKafkaCfg = { kafkaTopic = "ij-behavior-tick" }

let ijBehaviorTickPublisherCfg =
      Some
        { redisConfig =
            if    ijBehaviorTickRedisEnabled
            then  Some ijBehaviorTickRedisCfg
            else  None { streamPrefix : Text, shardCount : Integer }
        , kafkaConfig =
            if    ijBehaviorTickKafkaEnabled
            then  Some ijBehaviorTickKafkaCfg
            else  None { kafkaTopic : Text }
        }

let dashboardLoginRateLimitOptions =
      { limit = +100, limitResetTimeInSec = +600 }

let dashboardDataServers =
      [ { name = common.ServerName.DRIVER_OFFER_BPP
        , url = "http://localhost:${driverAppPort}/"
        , token = sec.driverOfferBppToken
        }
      , { name = common.ServerName.DRIVER_OFFER_BPP_MANAGEMENT
        , url = "http://localhost:${driverAppPort}/"
        , token = sec.driverOfferBppToken
        }
      , { name = common.ServerName.APP_BACKEND
        , url = "http://localhost:${riderAppPort}/"
        , token = sec.appBackendToken
        }
      , { name = common.ServerName.APP_BACKEND_MANAGEMENT
        , url = "http://localhost:${riderAppPort}/"
        , token = sec.appBackendToken
        }
      ]

in  { esqDBCfg
    , esqDBReplicaCfg
    , esqDashboardDBCfg = Some esqDashboardDBCfg
    , esqDashboardDBReplicaCfg = Some esqDashboardDBReplicaCfg
    , dataServers = dashboardDataServers
    , updateRestrictedBppRoles = [ "FLEET_OWNER", "OPERATOR" ]
    , loginRateLimitOptions = dashboardLoginRateLimitOptions
    , merchantUserAccountNumber = +100
    , enforceStrongPasswordPolicy = False
    , is2faMandatory = False
    , twoFaEnforcementDeadlineText = Some "2026-08-15T00:00:00Z"
    , twoFaOtpTTLInSecs = Some +900
    , twoFaMaxOtpVerifyAttempts = Some +5
    , totpStepSize = Some +30
    , totpClockSkew = Some +2
    , twoFaIssuerName = "Control Centre"
    , internalAuthAPIKey = "ae288466-2add-11ee-be56-0242ac120002"
    , internalAuthAPIOldKeys = [] : List Text
    , exotelToken = sec.exotelToken
    , kafkaClickhouseCfg
    , driverClickhouseCfg
    , dashboardClickhouseCfg
    , hedisCfg = rcfg
    , hedisClusterCfgs =
      [ { hedisCloud = common.CloudType.AWS, hedisCloudCfg = rccfg }
      , { hedisCloud = common.CloudType.GCP, hedisCloudCfg = rccfgSecondary }
      ]
    , ltsRedisCfgs =
      [ { hedisCloud = common.CloudType.AWS, hedisCloudCfg = ltsrcfg }
      , { hedisCloud = common.CloudType.GCP, hedisCloudCfg = ltsrcfg }
      ]
    , ltsReplicaRedisCfg = Some ltsrcfg
    , hedisNonCriticalCfg = rcfg
    , hedisNonCriticalClusterCfg = rccfg
    , hedisMigrationStage = False
    , cutOffHedisCluster = False
    , port = Natural/toInteger (env:SERVICE_PORT ? 8116)
    , metricsPort = Natural/toInteger (env:METRICS_PORT ? 9997)
    , hostName = "localhost"
    , nwAddress = "http://localhost:${driverAppPort}/beckn"
    , selfUIUrl = "http://localhost:${driverAppPort}/ui/"
    , selfBaseUrl = "http://localhost:${driverAppPort}/"
    , signingKey = sec.signingKey
    , signatureExpiry = common.signatureExpiry
    , s3Config = common.s3Config
    , s3PublicConfig = common.s3PublicConfig
    , migrationPath =
      [ "dev/migrations-read-only/dynamic-offer-driver-app"
      ,   env:DYNAMIC_OFFER_DRIVER_APP_MIGRATION_PATH as Text
        ? "dev/ddl-migrations/dynamic-offer-driver-app"
      , "dev/migrations-after-release/dynamic-offer-driver-app"
      ]
    , autoMigrate = True
    , coreVersion = "0.9.4"
    , loggerConfig =
            common.loggerConfig
        //  { logFilePath = "${common.logDir}/dynamic-offer-driver-app.log"
            , logRawSql = True
            }
    , googleTranslateUrl = common.googleTranslateUrl
    , googleTranslateKey = common.googleTranslateKey
    , appBackendBapInternal
    , graceTerminationPeriod = +90
    , encTools
    , authTokenCacheExpiry = +600
    , registrationTokenExpiry = +365
    , registrationTokenInactivityTimeout = None Integer
    , authTokenCacheKeyPrefix = "driver-app:dashboardAuthTokenCacheKey:"
    , passwordExpiryDays = None Integer
    , dashboardApiRateLimitOptions = { limit = +300, limitResetTimeInSec = +60 }
    , disableSignatureAuth = False
    , httpClientOptions = common.httpClientOptions
    , shortDurationRetryCfg = common.shortDurationRetryCfg
    , longDurationRetryCfg = common.longDurationRetryCfg
    , apiRateLimitOptions
    , sendOtpRateLimitOptions
    , externalServiceRateLimitOptions
    , slackCfg
    , jobInfoMapx
    , jobRetryOnExceptionMapx
    , smsCfg = smsConfig
    , searchRequestExpirationSeconds = +3600
    , searchRequestExpirationSecondsForMultimodal = +14400
    , driverQuoteExpirationSeconds = +60
    , driverUnlockDelay = +2
    , dashboardToken = sec.dashboardToken
    , issueLookupToken = Some sec.issueLookupToken
    , cloudSwitchPassword = sec.cloudSwitchPassword
    , cacheConfig
    , metricsSearchDurationTimeout = +45
    , driverLocationUpdateRateLimitOptions
    , cacheTranslationConfig
    , driverLocationUpdateTopic = "location-updates"
    , broadcastMessageTopic = "broadcast-messages"
    , fleetCommunicationDispatchTopic = "fleet-communication-dispatch"
    , kafkaProducerCfg
    , secondaryKafkaProducerCfg
    , snapToRoadSnippetThreshold = +300
    , droppedPointsThreshold = +2000
    , osrmMatchThreshold = +1500
    , maxShards = +5
    , maxNotificationShards = +128
    , gateNotifiedKeyShards = +16
    , activeDriversListKeyShards = +16
    , enableRedisLatencyLogging = False
    , enablePrometheusMetricLogging = True
    , enableAPILatencyLogging = True
    , enableAPIPrometheusMetricLogging = True
    , eventStreamMap = eventStreamMappings
    , kvConfigUpdateFrequency
    , locationTrackingServiceKey = sec.locationTrackingServiceKey
    , locationTrackingServiceOldKeys = [] : List Text
    , enforcingInternalAuth = False
    , schedulerSetName = "Scheduled_Jobs"
    , schedulerType = common.schedulerType.RedisBased
    , ltsCfg = LocationTrackingeServiceConfig
    , modelNamesMap
    , incomingAPIResponseTimeout = +15
    , internalEndPointMap = common.internalEndPointMap
    , _version = "2.1.0"
    , cacConfig
    , tsServiceConfig
    , cacTenants
    , superPositionConfig
    , maxStraightLineRectificationThreshold = +800
    , singleBatchProcessingTempDelay = +2
    , ondcTokenMap = sec.ondcTokenMap
    , iosValidateEnpoint = "http://localhost:3000/validateIosToken?idToken="
    , socialLoginConfig = common.socialLoginConfig
    , quoteRespondCoolDown = +10
    , sosAlertsTopicARN
    , slackNotificationConfig
    , ondcRegistryUrl = common.ondcRegistryUrl
    , ondcGatewayUrl = common.ondcGatewayUrl
    , nyRegistryUrl = common.nyRegistryUrl
    , nyGatewayUrl = common.nyGatewayUrl
    , fabricGatewayBaseUrl = common.fabricGatewayBaseUrl
    , nammayatriRegistryConfig = common.nammayatriRegistryConfig
    , urlShortnerConfig = common.urlShortnerConfig
    , vocalyticsCnfg = VocaliticsConfig
    , meterRideReferralLink =
        "https://nammayatri.in/refer?referrer=utm_source%3DChennai%26utm_medium%3Dqrcode%26utm_term%3Dreferral%26utm_content%3Dcoins%26utm_campaign%{referralCode}%26anid%3Dadmob&id=in.juspay.nammayatri"
    , minDistanceBetweenTwoPoints = +25
    , inMemConfig
    , driverFleetLocationListAPIRateLimitOptions
    , noSignatureSubscribers
    , bapHostRedirectMap
    , blackListedJobs = [] : List Text
    , emailServiceConfig
    , storageServiceConfig
    , storagePublicServiceConfig
    , documentVaultConfig
    , ttenTokenCacheExpiry = +86390
    , imageExtractionTimeoutSec = +20
    , bulkRcPlaceholderImagePath =
        "driver-onboarding/bulk-upload/rc-placeholder.jpg"
    , masterCloudProxyConfig =
      { masterUrl = None Text, masterSecret = Some "123" }
    , enableLtsPoolDataForPooling = True
    , rideEventsPublisherCfg
    , ijBehaviorTickPublisherCfg
    , xyneWebhookSigningSecret = "<XYNE_WEBHOOK_SIGNING_SECRET>"
    , xyneWebhookBearerToken = "<XYNE_WEBHOOK_BEARER_TOKEN>"
    }
