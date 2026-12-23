let ondclogsUrl = "https://logs.ondc.in"

let ondcTokenMap
    : List
        { mapKey : { merchantId : Text, domain : Text }
        , mapValue : { token : Text, ondcUrl : Text }
        }
    = [ { mapKey = { merchantId = "NAMMA_YATRI", domain = "MOBILITY" }
        , mapValue = { token = "abcd123", ondcUrl = ondclogsUrl }
        }
      , { mapKey = { merchantId = "YATRI", domain = "MOBILITY" }
        , mapValue = { token = "abcd123", ondcUrl = ondclogsUrl }
        }
      , { mapKey = { merchantId = "YATRI_SATHI", domain = "MOBILITY" }
        , mapValue = { token = "abcd123", ondcUrl = ondclogsUrl }
        }
      ]

in  { dbUserId = "atlas_driver_offer_bpp_user"
    , dbPassword = "atlas"
    , smsOtpHash = "xxxxxxx"
    , signingKey = "Lw9M+SHLY+yyTmqPVlbKxgvktZRfuIT8nHyE89Jmf+o="
    , encHashSalt =
        "How wonderful it is that nobody need wait a single moment before starting to improve the world"
    , dashboardToken = "some-secret-dashboard-token-for-driver-offer-bpp"
    , issueLookupToken = "some-secret-issue-lookup-token-for-rider-app"
    , cloudSwitchPassword = Some "test-cloud-switch-password"
    , appBackendToken = "some-secret-dashboard-token-for-rider-app"
    , driverOfferBppToken = "some-secret-dashboard-token-for-driver-offer-bpp"
    , exotelToken = "some-secret-exotel-token"
    , specialZoneToken = "some-secret-dashboard-token-for-special-zone"
    , clickHouseUsername = "default"
    , clickHousePassword = ""
    , locDBUserId = "atlas_person_location_user"
    , locationTrackingServiceKey = "ae288466-2add-11ee-be56-0242ac120002"
    , internalAuthServices =
      [ { name = "voice-assistant-service"
        , keys = [ "voice-assistant-service-dev-key" ]
        }
      ]
    , appBackendApikey = "test-bap-api-key"
    , internalKey = "test-bpp-api-key"
    , ondcTokenMap
    , navigationTilesKey = "AAAAAAAAAAAAAAAAAAAAAA=="
    }
