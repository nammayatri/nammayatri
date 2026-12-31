let common = ./common.dhall

let sec = ./secrets/rider-app.dhall

let globalCommon = ../generic/common.dhall

let riderAppPort = Natural/show (env:RIDER_APP_PORT ? (env:SERVICE_PORT ? 8013))

let mockServerPort = Natural/show (env:MOCK_SERVER_PORT ? 8080)

let ltsPort = Natural/show (env:LOCATION_TRACKING_SERVICE_PORT ? 8081)

let driverAppInternalPort = Natural/show (env:DRIVER_APP_INTERNAL_PORT ? 8116)

let driverAppPort = Natural/show (env:DRIVER_APP_PORT ? 8016)

let ondcUrl = "https://analytics-api.aws.ondc.org/v1/api/push-txn-logs"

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
      , connectSchemaName = "atlas_app"
      , connectionPoolCount = +10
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

let esqDBReplicaCfg =
      { connectHost = esqDBCfg.connectHost
      , connectPort = env:DB_PRIMARY_PORT ? 5434
      , connectUser = esqDBCfg.connectUser
      , connectPassword = esqDBCfg.connectPassword
      , connectDatabase = esqDBCfg.connectDatabase
      , connectSchemaName = esqDBCfg.connectSchemaName
      , connectionPoolCount = esqDBCfg.connectionPoolCount
      }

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

let hcfg =
      { connectHost = rcfg.connectHost
      , connectPort = rcfg.connectPort
      , connectAuth = rcfg.connectAuth
      , connectDatabase = rcfg.connectDatabase
      , connectMaxConnections = rcfg.connectMaxConnections
      , connectMaxIdleTime = rcfg.connectMaxIdleTime
      , connectTimeout = rcfg.connectTimeout
      , connectReadOnly = True
      }

let ltsRedis =
      { connectHost = "localhost"
      , connectPort = env:REDIS_PORT ? 6379
      , connectAuth = None Text
      , connectDatabase = +1
      , connectMaxConnections = +50
      , connectMaxIdleTime = +30
      , connectTimeout = None Integer
      , connectReadOnly = True
      }

let ltsSecondaryRedis =
      { connectHost = "localhost"
      , connectPort = env:REDIS_PORT ? 6379
      , connectAuth = None Text
      , connectDatabase = +0
      , connectMaxConnections = +50
      , connectMaxIdleTime = +30
      , connectTimeout = None Integer
      , connectReadOnly = True
      }

let ltsReplicaRedisCfg =
      { connectHost = "localhost"
      , connectPort = env:REDIS_PORT ? 6379
      , connectAuth = None Text
      , connectDatabase = +1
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

let InfoBIPConfig =
      { username = common.InfoBIPConfig.username
      , password = common.InfoBIPConfig.password
      , token = common.InfoBIPConfig.token
      , url = "https://gye1yw.api.infobip.com"
      , webhookurl = "http://localhost:${riderAppPort}/v2/update/status"
      , sender = "JUSPAY"
      }

let sampleKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "rider-app-events-updates", kafkaKey = "rider-app" }

let autoCompleteKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "AutoCompleteData"
      , kafkaKey = "rider-app-autocomplete-events"
      }

let marketingParamsKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "MarketingParamsData"
      , kafkaKey = "rider-app-marketing-events"
      }

let marketingParamsPreLoginKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "MarketingParamsPreLoginData"
      , kafkaKey = "rider-app-marketing-events"
      }

let routeDataKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "RouteCollection"
      , kafkaKey = "rider-app-route-data-events"
      }

let exophoneKafkaConfig
    : globalCommon.kafkaConfig
    = { topicName = "ExophoneData", kafkaKey = "rider-app-exophone-events" }

let sampleLogConfig
    : Text
    = "log-stream"

let samplePrometheusConfig
    : Text
    = "prometheus-stream"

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
      , { streamName = globalCommon.eventStreamNameType.PROMETHEUS_STREAM
        , streamConfig =
            globalCommon.streamConfig.PrometheusStream samplePrometheusConfig
        , eventTypes =
          [ globalCommon.eventType.RideCreated
          , globalCommon.eventType.SearchRequest
          ]
        }
      , { streamName = globalCommon.eventStreamNameType.KAFKA_STREAM
        , streamConfig =
            globalCommon.streamConfig.KafkaStream autoCompleteKafkaConfig
        , eventTypes = [ globalCommon.eventType.AutoCompleteData ]
        }
      , { streamName = globalCommon.eventStreamNameType.KAFKA_STREAM
        , streamConfig =
            globalCommon.streamConfig.KafkaStream routeDataKafkaConfig
        , eventTypes = [ globalCommon.eventType.RouteCollection ]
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

let apiRateLimitOptions = { limit = +8000, limitResetTimeInSec = +1 }

let searchRateLimitOptions = { limit = +8000, limitResetTimeInSec = +1 }

let slackCfg =
      { channelName = "#beckn-driver-onboard-test"
      , slackToken = common.slackToken
      }

let encTools = { service = common.passetto, hashSalt = sec.encHashSalt }

let kafkaProducerCfg =
      { brokers =
        [ "localhost:${Natural/show (env:KAFKA_BROKER_PORT ? 29092)}" ]
      , kafkaCompression = common.kafkaCompression.LZ4
      }

let secondaryKafkaProducerCfg = Some kafkaProducerCfg

let cacheConfig = { configsExpTime = +86400 }

let cacheTranslationConfig = { expTranslationTime = +3600 }

let cacheFeedbackFormConfig = { configsExpTime = +5184000 }

let hccfg =
      { connectHost = "localhost"
      , connectPort = env:REDIS_CLUSTER_PORT ? 30001
      , connectAuth = None Text
      , connectDatabase = +0
      , connectMaxConnections = +50
      , connectMaxIdleTime = +30
      , connectTimeout = None Integer
      , connectReadOnly = True
      }

let hccfgSecondary =
      { connectHost = "localhost"
      , connectPort = env:REDIS_SECONDARY_CLUSTER_PORT ? 30002
      , connectAuth = None Text
      , connectDatabase = +0
      , connectMaxConnections = +50
      , connectMaxIdleTime = +30
      , connectTimeout = None Integer
      , connectReadOnly = True
      }

let kvConfigUpdateFrequency = +10

let RiderJobType =
      < CheckPNAndSendSMS
      | ScheduledRidePopupToRider
      | ScheduledRideNotificationsToRider
      | ScheduleTagActionNotification
      | SafetyIVR
      | CallPoliceApi
      | SafetyCSAlert
      | CheckExotelCallStatusAndNotifyBPP
      | OtherJobTypes
      | MetroIncentivePayout
      | Daily
      | Weekly
      | Monthly
      | Quarterly
      | DailyUpdateTag
      | WeeklyUpdateTag
      | MonthlyUpdateTag
      | QuarterlyUpdateTag
      | PostRideSafetyNotification
      | UpdateCrisUtsData
      | CheckMultimodalConfirmFail
      | CheckRefundStatus
      | PayoutStatusCheck
      | ExecuteCashRideCashbackPayout
      | MetroBusinessHour
      | NyRegularMaster
      | NyRegularInstance
      | CrisRecon
      | PaymentOrderStatusCheck
      | PartnerInvoiceDataExport
      | UnblockCustomer
      | UpdateCRISRDSBalance
      | FRFSSeatHoldReaper
      | DailyPassStatusUpdate
      | PassExpiryReminderMaster
      | SettlementReportIngestion
      | ReconcileRewardInflight
      | RiderChargeDeadline
      | SilentReallocationExpiry
      | ParkingStayEndReminder
      | SendLegalPolicyNotification
      | SendRideInvoiceEmail
      | FinaliseShuttleSessions
      | FRFSTripCancel
      | FavouriteBusCardStart
      | FavouriteBusRouteTick
      | SendPickupEtaNotification
      | OnePassSweep
      >

let jobRetryOnExceptionMapx =
      [] : List { mapKey : RiderJobType, mapValue : Bool }

let jobInfoMapx =
      [ { mapKey = RiderJobType.CheckPNAndSendSMS, mapValue = True }
      , { mapKey = RiderJobType.ScheduledRidePopupToRider, mapValue = False }
      , { mapKey = RiderJobType.ScheduledRideNotificationsToRider
        , mapValue = True
        }
      , { mapKey = RiderJobType.ScheduleTagActionNotification
        , mapValue = False
        }
      , { mapKey = RiderJobType.SafetyIVR, mapValue = False }
      , { mapKey = RiderJobType.CallPoliceApi, mapValue = False }
      , { mapKey = RiderJobType.SafetyCSAlert, mapValue = False }
      , { mapKey = RiderJobType.CheckExotelCallStatusAndNotifyBPP
        , mapValue = False
        }
      , { mapKey = RiderJobType.OtherJobTypes, mapValue = False }
      , { mapKey = RiderJobType.MetroIncentivePayout, mapValue = True }
      , { mapKey = RiderJobType.Daily, mapValue = True }
      , { mapKey = RiderJobType.Weekly, mapValue = True }
      , { mapKey = RiderJobType.Monthly, mapValue = True }
      , { mapKey = RiderJobType.Quarterly, mapValue = True }
      , { mapKey = RiderJobType.DailyUpdateTag, mapValue = True }
      , { mapKey = RiderJobType.WeeklyUpdateTag, mapValue = True }
      , { mapKey = RiderJobType.MonthlyUpdateTag, mapValue = True }
      , { mapKey = RiderJobType.QuarterlyUpdateTag, mapValue = True }
      , { mapKey = RiderJobType.PostRideSafetyNotification, mapValue = False }
      , { mapKey = RiderJobType.UpdateCrisUtsData, mapValue = True }
      , { mapKey = RiderJobType.CheckMultimodalConfirmFail, mapValue = True }
      , { mapKey = RiderJobType.CheckRefundStatus, mapValue = True }
      , { mapKey = RiderJobType.PayoutStatusCheck, mapValue = True }
      , { mapKey = RiderJobType.ExecuteCashRideCashbackPayout, mapValue = True }
      , { mapKey = RiderJobType.MetroBusinessHour, mapValue = True }
      , { mapKey = RiderJobType.NyRegularInstance, mapValue = True }
      , { mapKey = RiderJobType.NyRegularMaster, mapValue = True }
      , { mapKey = RiderJobType.CrisRecon, mapValue = True }
      , { mapKey = RiderJobType.PaymentOrderStatusCheck, mapValue = True }
      , { mapKey = RiderJobType.PartnerInvoiceDataExport, mapValue = True }
      , { mapKey = RiderJobType.UnblockCustomer, mapValue = True }
      , { mapKey = RiderJobType.UpdateCRISRDSBalance, mapValue = True }
      , { mapKey = RiderJobType.FRFSSeatHoldReaper, mapValue = True }
      , { mapKey = RiderJobType.DailyPassStatusUpdate, mapValue = True }
      , { mapKey = RiderJobType.FinaliseShuttleSessions, mapValue = True }
      , { mapKey = RiderJobType.PassExpiryReminderMaster, mapValue = True }
      , { mapKey = RiderJobType.SettlementReportIngestion, mapValue = True }
      , { mapKey = RiderJobType.ReconcileRewardInflight, mapValue = False }
      , { mapKey = RiderJobType.RiderChargeDeadline, mapValue = True }
      , { mapKey = RiderJobType.SilentReallocationExpiry, mapValue = True }
      , { mapKey = RiderJobType.ParkingStayEndReminder, mapValue = True }
      , { mapKey = RiderJobType.SendLegalPolicyNotification, mapValue = True }
      , { mapKey = RiderJobType.SendRideInvoiceEmail, mapValue = True }
      , { mapKey = RiderJobType.FavouriteBusCardStart, mapValue = True }
      , { mapKey = RiderJobType.FavouriteBusRouteTick, mapValue = False }
      , { mapKey = RiderJobType.SendPickupEtaNotification, mapValue = False }
      , { mapKey = RiderJobType.OnePassSweep, mapValue = True }
      ]

let LocationTrackingeServiceConfig =
      { clouds =
        [ { cloud = common.CloudType.AWS, url = "http://localhost:${ltsPort}/" }
        ]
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

let riderClickhouseCfg =
      { username = sec.clickHouseUsername
      , host = "localhost"
      , port = env:CLICKHOUSE_PORT ? 8123
      , password = sec.clickHousePassword
      , database = "atlas_app"
      , tls = False
      , retryInterval = [ +0 ]
      }

let nearByDriverAPIRateLimitOptions = { limit = +5, limitResetTimeInSec = +30 }

let seatBookingConfirmAPIRateLimitOptions =
      { limit = +1, limitResetTimeInSec = +30 }

let passSelectAPIRateLimitOptions = { limit = +10, limitResetTimeInSec = +300 }

let sosTrackingRateLimitOptions = { limit = +60, limitResetTimeInSec = +60 }

let erssStatusUpdateRateLimitOptions =
      { limit = +20, limitResetTimeInSec = +60 }

let dashboardClickhouseCfg = riderClickhouseCfg

let tsServiceConfig = { url = "http://0.0.0.0:3001/" }

let inMemConfig = { enableInMem = False, maxInMemSize = +100000000 }

let disableViaPointTimetableCheck = False

let noSignatureSubscribers =
      [ "pre-prod-ondc-ticketing-api-delhi.transportstack.in" ]

let emailServiceConfig =
      { sendGridUrl = Some "https://api.sendgrid.com/v3/mail/send"
      , isForcedAWS = True
      , maxAttachmentBytes = +10485760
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

in  { esqDBCfg
    , esqDBReplicaCfg
    , esqDashboardDBCfg = Some esqDashboardDBCfg
    , esqDashboardDBReplicaCfg = Some esqDashboardDBReplicaCfg
    , dataServers = dashboardDataServers
    , updateRestrictedBppRoles = [ "FLEET_OWNER", "OPERATOR" ]
    , loginRateLimitOptions = dashboardLoginRateLimitOptions
    , merchantUserAccountNumber = +100
    , enforceStrongPasswordPolicy = False
    , twoFaOtpTTLInSecs = Some +900
    , twoFaMaxOtpVerifyAttempts = Some +5
    , totpStepSize = Some +30
    , totpClockSkew = Some +2
    , twoFaIssuerName = "Control Centre"
    , twoFaFixedCode = Some "123456"
    , controlCentreUrl = Some "http://localhost:5173"
    , hedisCfg = hcfg
    , hedisClusterCfgs =
      [ { hedisCloud = common.CloudType.AWS, hedisCloudCfg = hccfg }
      , { hedisCloud = common.CloudType.GCP, hedisCloudCfg = hccfgSecondary }
      ]
    , hedisNonCriticalCfg = hcfg
    , hedisNonCriticalClusterCfg = hccfg
    , hedisMigrationStage = False
    , ltsRedisCfgs =
      [ { hedisCloud = common.CloudType.AWS, hedisCloudCfg = ltsRedis }
      , { hedisCloud = common.CloudType.GCP, hedisCloudCfg = ltsSecondaryRedis }
      ]
    , ltsReplicaRedis = Some ltsReplicaRedisCfg
    , cutOffHedisCluster = False
    , cutOffNonCriticalHedisCluster = False
    , smsCfg = smsConfig
    , infoBIPCfg = InfoBIPConfig
    , port = Natural/toInteger (env:SERVICE_PORT ? 8013)
    , metricsPort = Natural/toInteger (env:METRICS_PORT ? 9999)
    , hostName = "localhost"
    , nwAddress = "http://localhost:${riderAppPort}/beckn/cab/v1"
    , selfUIUrl = "http://localhost:${riderAppPort}/v2/"
    , selfBaseUrl = "http://localhost:${riderAppPort}/"
    , signingKey = sec.signingKey
    , signatureExpiry = common.signatureExpiry
    , s3Config = common.s3Config
    , s3PublicConfig = common.s3PublicConfig
    , s3RewardsConfig = common.s3RewardsConfig
    , searchRequestExpiry = Some +600
    , migrationPath =
      [ "dev/migrations-read-only/rider-app"
      , "dev/ddl-migrations/scheduler"
      , env:RIDER_APP_MIGRATION_PATH as Text ? "dev/ddl-migrations/rider-app"
      , "dev/migrations-after-release/rider-app"
      ]
    , autoMigrate = True
    , coreVersion = "0.9.4"
    , loggerConfig =
            common.loggerConfig
        //  { logFilePath = "${common.logDir}/rider-app.log", logRawSql = True }
    , googleTranslateUrl = common.googleTranslateUrl
    , googleTranslateKey = common.googleTranslateKey
    , internalAPIKey = sec.internalAPIKey
    , internalClickhouseAPIKey = sec.internalClickhouseAPIKey
    , assetPublisherApiKey = sec.assetPublisherApiKey
    , cloudSwitchPassword = sec.cloudSwitchPassword
    , metricsSearchDurationTimeout = +45
    , graceTerminationPeriod = +90
    , apiRateLimitOptions
    , searchRateLimitOptions
    , slackCfg
    , searchLimitExceedNotificationTemplate =
        "Customer with {#cust-id#} is exceeding the search limit."
    , httpClientOptions = common.httpClientOptions
    , shortDurationRetryCfg = common.shortDurationRetryCfg
    , longDurationRetryCfg = common.longDurationRetryCfg
    , authTokenCacheExpiry = +600
    , registrationTokenExpiry = +365
    , registrationTokenInactivityTimeout = None Integer
    , dashboardSessionRotation = Some
      { tokenLifetime = +3600
      , rotateAfter = +1800
      , gracePeriod = +60
      , maxSessionDuration = +43200
      }
    , authTokenCacheKeyPrefix = "rider-app:dashboardAuthTokenCacheKey:"
    , passwordExpiryDays = None Integer
    , dashboardApiRateLimitOptions = { limit = +300, limitResetTimeInSec = +60 }
    , disableSignatureAuth = False
    , encTools
    , kafkaProducerCfg
    , secondaryKafkaProducerCfg
    , dashboardToken = sec.dashboardToken
    , driverDashboardToken = Some sec.driverDashboardToken
    , issueLookupToken = Some sec.issueLookupToken
    , routePolylinesAPIKey = Some sec.routePolylinesAPIKey
    , cacheConfig
    , cacheTranslationConfig
    , cacheFeedbackFormConfig
    , maxEmergencyNumberCount = +3
    , storeRidesTimeLimit = +3600
    , minTripDistanceForReferralCfg = Some +1000
    , enableRedisLatencyLogging = False
    , enablePrometheusMetricLogging = True
    , enableAPILatencyLogging = True
    , enableAPIPrometheusMetricLogging = True
    , eventStreamMap = eventStreamMappings
    , kvConfigUpdateFrequency
    , incomingAPIResponseTimeout = +15
    , maxShards = +5
    , jobInfoMapx
    , jobRetryOnExceptionMapx
    , internalEndPointMap = common.internalEndPointMap
    , schedulerSetName = "Scheduled_Jobs_Rider"
    , schedulerType = common.schedulerType.RedisBased
    , _version = "2.1.0"
    , hotSpotExpiry = +604800
    , tsServiceConfig
    , kafkaClickhouseCfg
    , riderClickhouseCfg
    , dashboardClickhouseCfg
    , ondcTokenMap = sec.ondcTokenMap
    , iosValidateEnpoint = "http://localhost:3000/validateIosToken?idToken="
    , socialLoginConfig = common.socialLoginConfig
    , isMetroTestTransaction = False
    , urlShortnerConfig = common.urlShortnerConfig
    , maxNotificationShards = +128
    , sosAlertsTopicARN
    , slackNotificationConfig
    , ondcRegistryUrl = common.ondcRegistryUrl
    , ondcGatewayUrl = common.ondcGatewayUrl
    , nyRegistryUrl = common.nyRegistryUrl
    , nyGatewayUrl = common.nyGatewayUrl
    , fabricGatewayBaseUrl = common.fabricGatewayBaseUrl
    , ltsCfg = LocationTrackingeServiceConfig
    , nammayatriRegistryConfig = common.nammayatriRegistryConfig
    , googleSAPrivateKey = sec.googleSAPrivateKey
    , locationTrackingServiceKey = sec.locationTrackingServiceKey
    , locationTrackingServiceOldKeys = [] : List Text
    , enforcingInternalAuth = False
    , exotelCallbackKeys = [] : List Text
    , enforceSecurityChecks = True
    , zendeskWebhookToken = sec.zendeskWebhookToken
    , nearByDriverAPIRateLimitOptions
    , seatBookingConfirmAPIRateLimitOptions
    , passSelectAPIRateLimitOptions
    , sosTrackingRateLimitOptions
    , erssStatusUpdateRateLimitOptions
    , inMemConfig
    , disableViaPointTimetableCheck
    , parkingApiKey = sec.parkingApiKey
    , frfsMetricsRateLimitHits = +100
    , frfsMetricsRateLimitWindowSec = +60
    , corporatePartnerApiToken = sec.corporatePartnerApiToken
    , noSignatureSubscribers
    , sftpConfig =
      { host = "localhost"
      , port = +22
      , username = "dev"
      , privateKeyPath = None Text
      , password = Some "dev_password"
      , remotePath = "/tmp/remote_path"
      }
    , blackListedJobs = [] : List Text
    , useCachedActiveRidesList = False
    , parkingVendors = [] : List { vendorId : Text, allowedIps : List Text }
    , emailServiceConfig
    , storageServiceConfig
    , storagePublicServiceConfig
    , masterCloudProxyConfig =
      { masterUrl = Some "http://localhost:${driverAppInternalPort}"
      , masterSecret = None Text
      }
    , bapHostRedirectMap = [] : List { mapKey : Text, mapValue : Optional Text }
    , xyneWebhookSigningSecret = "<XYNE_WEBHOOK_SIGNING_SECRET>"
    , xyneWebhookBearerToken = "<XYNE_WEBHOOK_BEARER_TOKEN>"
    , xyneDeskIngestUrl = "http://localhost:3001/"
    , xyneDeskMetaVerifyToken = sec.xyneDeskMetaVerifyToken
    , xyneDeskFacebookAppSecret = sec.xyneDeskFacebookAppSecret
    , xyneDeskInstagramAppSecret = sec.xyneDeskInstagramAppSecret
    }
