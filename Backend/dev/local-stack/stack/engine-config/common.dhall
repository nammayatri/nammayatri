-- Mova's copy of upstream's dev/common.dhall, mounted over it (docker-compose.yml).
-- Two differences. No address outside this server: a service Mova does not use
-- is pointed at a local port where nothing listens (docs/outgoing.md). And the
-- engine writes its warnings and errors only, to the container's log and to no
-- file (docs/logs.md).
let sec = ./secrets/common.dhall

let nobody = "http://localhost:9/"

let globalCommon = ../generic/common.dhall

let mockRegistryUrl = "http://localhost:8020/"

let googleCfg =
      { googleMapsUrl = nobody
      , googleRoadsUrl = nobody
      , googleKey = sec.googleKey
      }

let mockGoogleCfg =
      { googleMapsUrl = "http://localhost:8019/"
      , googleRoadsUrl = "http://localhost:8019/"
      , googleKey = "mock-google-key"
      }

in  { smsSessionConfig = globalCommon.smsSessionConfig
    , autoMigrate = globalCommon.autoMigrate
    , loggerConfig =
            globalCommon.loggerConfig
        //  { level = globalCommon.LogLevel.WARNING
            , logToFile = False
            , logRawSql = True
            , prettyPrinting = True
            }
    , LogLevel = globalCommon.LogLevel
    , ExotelCfg = globalCommon.ExotelCfg
    , exotelCfg = sec.exotelCfg
    , s3Config = sec.s3Config
    , idfyCfg = sec.idfyCfg
    , slackToken = sec.slackToken
    , signatureExpiry = globalCommon.signatureExpiry
    , httpClientOptions = globalCommon.httpClientOptions
    , shortDurationRetryCfg = globalCommon.shortDurationRetryCfg
    , longDurationRetryCfg = globalCommon.longDurationRetryCfg
    , ServerName = globalCommon.ServerName
    , periodType = globalCommon.periodType
    , smsUserName = sec.smsUserName
    , smsPassword = sec.smsPassword
    , InfoBIPConfig = sec.InfoBIPConfig
    , passetto = { _1 = "localhost", _2 = 8021 }
    , googleCfg
    , mockGoogleCfg
    , googleTranslateUrl = nobody
    , googleTranslateKey = sec.googleTranslateKey
    , registryUrl = mockRegistryUrl
    , authServiceUrl = "http://localhost:8013/"
    , consumerType = globalCommon.consumerType
    }
