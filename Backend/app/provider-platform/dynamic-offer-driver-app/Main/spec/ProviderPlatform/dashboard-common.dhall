let rootDir = env:GIT_ROOT_PATH

let outputPrefixCommonApisReadOnly =
          rootDir
      ++  "/Backend/app/provider-platform/dynamic-offer-driver-app/Main/src-read-only/"

let outputPrefixCommonApis =
          rootDir
      ++  "/Backend/app/provider-platform/dynamic-offer-driver-app/Main/src/"

let outputPrefixLibDashboard = rootDir ++ "/Backend/app/dashboard/Lib/src/"

let outputPrefixDriverAppReadOnly =
          rootDir
      ++  "/Backend/app/provider-platform/dynamic-offer-driver-app/Main/src-read-only/"

let outputPrefixDriverApp =
          rootDir
      ++  "/Backend/app/provider-platform/dynamic-offer-driver-app/Main/src/"

let migrationPath = rootDir ++ "/Backend/dev/migrations-read-only/dashboard/"

let outputPath =
      { _apiRelatedTypes =
          outputPrefixCommonApisReadOnly ++ "API/Types/ProviderPlatform"
      , _extraApiRelatedTypes =
          outputPrefixCommonApis ++ "Dashboard/ProviderPlatform"
      , _extraApiRelatedCommonTypes =
          outputPrefixLibDashboard ++ "Dashboard/Common"
      , -- provider-dashboard app retired: no storage/handler/client generation
        -- outside dynamic-offer-driver-app and lib-dashboard anymore, so these
        -- are inert.
        _beamQueries = ""
      , _extraBeamQueries = ""
      , _cachedQueries = ""
      , _extraCachedQueries = ""
      , _beamTable = ""
      , _domainHandler = outputPrefixDriverApp ++ "Domain/Action/Dashboard"
      , _domainHandlerDashboard = ""
      , _domainType = ""
      , -- static-token proxy tree retired along with the dashboard services;
        -- only the DashboardAuth (direct) tree is generated now.
        _servantApi = ""
      , _servantApiDashboardAuth =
          outputPrefixDriverAppReadOnly ++ "API/Action/DashboardAuth"
      , _servantApiDashboard = ""
      , _servantApiClient = ""
      , _sql = [ { _1 = migrationPath, _2 = "atlas_dashboard" } ]
      , _purescriptFrontend = ""
      , _configPilot = ""
      }

let GeneratorType =
      < SERVANT_API
      | SERVANT_API_DASHBOARD
      | SERVANT_API_DASHBOARD_AUTH
      | API_TREE
      | API_TREE_DASHBOARD
      | API_TREE_DASHBOARD_AUTH
      | API_TREE_COMMON
      | API_TREE_CLIENT
      | API_TYPES
      | DOMAIN_HANDLER
      | DOMAIN_HANDLER_DASHBOARD
      | BEAM_QUERIES
      | CACHED_QUERIES
      | BEAM_TABLE
      | DOMAIN_TYPE
      | SQL
      | PURE_SCRIPT_FRONTEND
      | CONFIG_PILOT
      >

let ImportType = < SIMPLE | QUALIFIED >

let PackageImport =
      { _importType : ImportType
      , _importPackageName : Text
      , _importModuleName : Text
      }

let DefaultImports =
      { _qualifiedImports : List Text
      , _simpleImports : List Text
      , _packageImports : List PackageImport
      , _generationType : GeneratorType
      }

let defaultTypeImportMapper =
      [ { _1 = "Text", _2 = "Kernel.Prelude" }
      , { _1 = "TranslatedText", _2 = "Domain.Types.TranslationKey" }
      , { _1 = "String", _2 = "Kernel.Prelude" }
      , { _1 = "Maybe", _2 = "Kernel.Prelude" }
      , { _1 = "Double", _2 = "Kernel.Prelude" }
      , { _1 = "Float", _2 = "Kernel.Prelude" }
      , { _1 = "TimeOfDay", _2 = "Kernel.Prelude" }
      , { _1 = "Day", _2 = "Data.Time.Calendar" }
      , { _1 = "Int", _2 = "Kernel.Prelude" }
      , { _1 = "Integer", _2 = "Kernel.Prelude" }
      , { _1 = "Bool", _2 = "Kernel.Prelude" }
      , { _1 = "NonEmpty", _2 = "Kernel.Prelude" }
      , { _1 = "Either", _2 = "Kernel.Prelude" }
      , { _1 = "Id", _2 = "Kernel.Types.Id" }
      , { _1 = "ShortId", _2 = "Kernel.Types.Id" }
      , { _1 = "UTCTime", _2 = "Kernel.Prelude" }
      , { _1 = "FilePath", _2 = "Kernel.Prelude" }
      , { _1 = "Meters", _2 = "Kernel.Types.Common" }
      , { _1 = "HighPrecMeters", _2 = "Kernel.Types.Common" }
      , { _1 = "Kilometers", _2 = "Kernel.Types.Common" }
      , { _1 = "Money", _2 = "Kernel.Types.Common" }
      , { _1 = "HighPrecMoney", _2 = "Kernel.Types.Common" }
      , { _1 = "Seconds", _2 = "Kernel.Types.Common" }
      , { _1 = "Minutes", _2 = "Kernel.Types.Common" }
      , { _1 = "Centesimal", _2 = "Kernel.Types.Common" }
      , { _1 = "Currency", _2 = "Kernel.Types.Common" }
      , { _1 = "Price", _2 = "Kernel.Types.Common" }
      , { _1 = "PriceAPIEntity", _2 = "Kernel.Types.Common" }
      , { _1 = "Distance", _2 = "Kernel.Types.Common" }
      , { _1 = "HighPrecDistance", _2 = "Kernel.Types.Common" }
      , { _1 = "DistanceUnit", _2 = "Kernel.Types.Common" }
      , { _1 = "APISuccess", _2 = "Kernel.Types.APISuccess" }
      ]

let extraDefaultFields =
      [ { _1 = "merchantId", _2 = "Maybe (Id Merchant)" }
      , { _1 = "merchantOperatingCityId"
        , _2 = "Maybe (Id MerchantOperatingCity)"
        }
      , { _1 = "createdAt", _2 = "UTCTime" }
      , { _1 = "updatedAt", _2 = "UTCTime" }
      ]

let sqlMapper =
      [ { _1 = "\\[Text\\]", _2 = "text[]" }
      , { _1 = "Text", _2 = "text" }
      , { _1 = "\\[Id ", _2 = "text[]" }
      , { _1 = "Id ", _2 = "character varying(36)" }
      , { _1 = "\\[ShortId ", _2 = "text[]" }
      , { _1 = "ShortId ", _2 = "character varying(36)" }
      , { _1 = "Int", _2 = "integer" }
      , { _1 = "Double", _2 = "double precision" }
      , { _1 = "HighPrecMoney", _2 = "double precision" }
      , { _1 = "Money", _2 = "integer" }
      , { _1 = "Bool", _2 = "boolean" }
      , { _1 = "UTCTime", _2 = "timestamp with time zone" }
      , { _1 = "TimeOfDay", _2 = "time without time zone" }
      , { _1 = "Day", _2 = "date" }
      , { _1 = "Seconds", _2 = "integer" }
      , { _1 = "Kilometers", _2 = "integer" }
      , { _1 = "Meters", _2 = "integer" }
      , { _1 = "Currency", _2 = "character varying(255)" }
      , { _1 = "HighPrecDistance", _2 = "double precision" }
      , { _1 = "DistanceUnit", _2 = "character varying(255)" }
      ]

let defaultImports =
      [ { _simpleImports =
          [ "EulerHS.Prelude hiding (sortBy, sortOn)"
          , "Servant"
          , "Tools.Auth"
          , "Kernel.Utils.Common"
          ]
        , _qualifiedImports =
          [ "Domain.Types.Person"
          , "Kernel.Prelude"
          , "Control.Lens"
          , "Domain.Types.Merchant"
          , "Environment"
          , "Kernel.Types.Id"
          , "Kernel.Types.Beckn.Context"
          ]
        , _packageImports = [] : List PackageImport
        , _generationType = GeneratorType.SERVANT_API
        }
      , { _simpleImports = [ "Servant" ]
        , _qualifiedImports =
          [ "Domain.Types.Merchant"
          , "Environment"
          , "Kernel.Types.Beckn.Context"
          , "Kernel.Types.Id"
          ]
        , _packageImports = [] : List PackageImport
        , _generationType = GeneratorType.API_TREE
        }
      , { _simpleImports =
          [ "EulerHS.Prelude hiding (id, state)"
          , "Servant"
          , "Data.OpenApi (ToSchema)"
          , "Servant.Client"
          , "Kernel.Types.Common"
          ]
        , _qualifiedImports =
          [ "Kernel.Prelude"
          , "Domain.Types.Person"
          , "Domain.Types.Merchant"
          , "Environment"
          , "Kernel.Types.Id"
          , "EulerHS.Types"
          , "Kernel.Types.APISuccess"
          , "Kernel.Types.HideSecrets"
          , "Kernel.Storage.Esqueleto"
          , "Data.Singletons.TH"
          ]
        , _packageImports = [] : List PackageImport
        , _generationType = GeneratorType.API_TYPES
        }
      , { _simpleImports = [ "EulerHS.Prelude", "Data.OpenApi (ToSchema)" ]
        , _qualifiedImports =
          [ "Kernel.Storage.Esqueleto"
          , "Text.Show"
          , "Text.Read"
          , "Dashboard.Common"
          , "Data.List"
          , "Data.Singletons.TH"
          ]
        , _packageImports = [] : List PackageImport
        , _generationType = GeneratorType.API_TREE_COMMON
        }
      , { _simpleImports =
          [ "EulerHS.Prelude hiding (id)"
          , "Servant"
          , "Tools.Auth"
          , "Data.OpenApi (ToSchema)"
          ]
        , _qualifiedImports =
          [ "Kernel.Prelude"
          , "Domain.Types.Person"
          , "Domain.Types.Merchant"
          , "Environment"
          , "Kernel.Types.Id"
          , "Kernel.Types.Beckn.Context"
          ]
        , _packageImports = [] : List PackageImport
        , _generationType = GeneratorType.DOMAIN_HANDLER
        }
      , { _simpleImports = [ "Data.Aeson" ] : List Text
        , _qualifiedImports = [ "!Tools.Beam.UtilsTH" ]
        , _packageImports = [] : List PackageImport
        , _generationType = GeneratorType.DOMAIN_TYPE
        }
      , { _simpleImports =
          [ "Kernel.Prelude"
          , "Tools.Beam.UtilsTH"
          , "Kernel.External.Encryption"
          ]
        , _qualifiedImports = [ "Database.Beam as B" ]
        , _packageImports = [] : List PackageImport
        , _generationType = GeneratorType.BEAM_TABLE
        }
      , { _simpleImports =
          [ "Kernel.Beam.Functions"
          , "Kernel.Prelude"
          , "Kernel.External.Encryption"
          , "Kernel.Utils.Common (MonadFlow, CacheFlow, EsqDBFlow, getCurrentTime, fromMaybeM)"
          , "Kernel.Types.Error"
          ]
        , _qualifiedImports = [ "Sequelize as Se" ]
        , _packageImports = [] : List PackageImport
        , _generationType = GeneratorType.BEAM_QUERIES
        }
      , { _simpleImports = [ "Kernel.Prelude", "Kernel.Utils.Common" ]
        , _qualifiedImports = [ "Kernel.Storage.Hedis as Hedis" ]
        , _packageImports = [] : List PackageImport
        , _generationType = GeneratorType.CACHED_QUERIES
        }
      ]

let ApiKind = < UI | DASHBOARD >

let ClientName = < OPERATIONS | FLEET | RIDE_BOOKING >

let defaultConfigs =
      { _output = outputPath
      , _storageConfig =
        { _sqlTypeMapper = sqlMapper
        , _extraDefaultFields = extraDefaultFields
        , _defaultCachedQueryKeyPrefix = "providerDashboard"
        , _cacheFlowType = None Text
        , _extraPiiFieldNames = [] : List Text
        }
      , _defaultImports = defaultImports
      , _defaultTypeImportMapper = defaultTypeImportMapper
      , _generate =
        [ GeneratorType.DOMAIN_HANDLER
        , GeneratorType.API_TYPES
        , GeneratorType.SERVANT_API_DASHBOARD_AUTH
        , GeneratorType.API_TREE_DASHBOARD_AUTH
        , GeneratorType.API_TREE_COMMON
        , GeneratorType.SQL
        ]
      , _packageMapping = [] : List { _1 : GeneratorType, _2 : Text }
      , _apiKind = ApiKind.DASHBOARD
      , _serverName = None
      , _endpointPrefix = Some "Provider"
      , _folderName = None Text
      , _apiDashboardPrefix = None Text
      , _serverNameTypePrefix = None Text
      , _appServerDashboardAuth = Some True
      , _capabilityBaseline = Some
          (rootDir ++ "/Backend/dev/dsl-capability-baseline.txt")
      , _migrationParams =
        [ { _migrationName = "localAccessForRoleId"
          , _migrationParam = Some "37947162-3b5d-4ed6-bcac-08841be1534d"
          }
        ]
      }

in  { defaultConfigs
    , ClientName
    , outputPrefixDriverApp
    , outputPrefixDriverAppReadOnly
    , GeneratorType
    }
