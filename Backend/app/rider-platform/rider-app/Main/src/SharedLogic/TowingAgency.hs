-- | The dashboard side of towing: who the caller is (a towing agency, a tow agent or any other staff), which agencies can work in a
-- cluster, and whether an agent belongs to an agency. Roles, entities and cluster grants live in the dashboard database, which the rider
-- app already reads to verify a dashboard session.
module SharedLogic.TowingAgency
  ( TowingCaller (..),
    callerKind,
    AgencyChoice (..),
    agenciesOfPlace,
    agencyForPlace,
    checkAgentOfAgency,
    AgentChoice (..),
    agentsOfAgency,
  )
where

import "lib-dashboard" Dashboard.Common ()
import qualified Data.List as L
import qualified Data.Text as T
import qualified "lib-dashboard" Domain.Types.EntityAccess as DEA
import qualified "lib-dashboard" Domain.Types.Merchant as DDashMerchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified "lib-dashboard" Domain.Types.Person as DDashPerson
import qualified "lib-dashboard" Domain.Types.ResourceScope as DRS
import qualified "lib-dashboard" Domain.Types.Role as DDashRole
import qualified Domain.Types.TicketPlace as DTP
import Environment
import Kernel.Beam.Functions (runInDashboardDb)
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import "lib-dashboard" Storage.Beam.SchemaInstances ()
import qualified "lib-dashboard" Storage.Queries.EntityAccess as QEntityAccess
import qualified "lib-dashboard" Storage.Queries.Merchant as QDashboardMerchant
import qualified "lib-dashboard" Storage.Queries.MerchantAccess as QMerchantAccess
import qualified "lib-dashboard" Storage.Queries.Person as QDashboardPerson
import qualified "lib-dashboard" Storage.Queries.PersonResourceAccess as QPersonResourceAccess
import qualified "lib-dashboard" Storage.Queries.Role as QDashboardRole

-- | What the caller is, for the towing rules: an agency works on the towings given to it, an agent on its own, and everyone else
-- (the city and area managers) is not narrowed.
data TowingCaller = CallerAgency | CallerAgent | CallerStaff
  deriving (Eq, Show)

towingAgencyRole :: Text
towingAgencyRole = "TOWING_AGENCY"

towingAgentRole :: Text
towingAgentRole = "TOWING_AGENT"

roleNameOf :: Id DDashPerson.Person -> Flow (Maybe Text)
roleNameOf personId = runInDashboardDb $ do
  mbPerson <- QDashboardPerson.findById personId
  maybe (pure Nothing) (\person -> fmap (\(role :: DDashRole.Role) -> role.name) <$> QDashboardRole.findById person.roleId) mbPerson

-- | A caller the dashboard cannot find, or whose role it cannot find, is refused rather than treated as staff.
callerKind :: Text -> Flow TowingCaller
callerKind personId = do
  mbRoleName <- roleNameOf (Id personId)
  case mbRoleName of
    Nothing -> throwError $ InvalidRequest "Your dashboard login or its role was not found"
    Just name
      | name == towingAgencyRole -> pure CallerAgency
      | name == towingAgentRole -> pure CallerAgent
      | otherwise -> pure CallerStaff

-- | A towing agency login of the merchant, and what its cluster grants say about one cluster.
data AgencyChoice = AgencyChoice
  { agencyId :: Text,
    agencyName :: Text,
    -- | Holds this cluster, or all clusters ("*"), explicitly.
    coversPlace :: Bool,
    -- | Has no cluster grant at all, which the dashboard reads as "may work in any cluster".
    unrestricted :: Bool
  }

-- | Every towing agency login of the merchant and city, oldest first so that a choice among several is always the same one.
agenciesOfPlace :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> Flow [AgencyChoice]
agenciesOfPlace city place = runInDashboardDb $ do
  mbMerchant <- QDashboardMerchant.findByShortId (ShortId city.merchantShortId.getShortId)
  mbRole <- QDashboardRole.findByName towingAgencyRole
  case (mbMerchant, mbRole) of
    (Just (merchant :: DDashMerchant.Merchant), Just role) -> do
      people <- QDashboardPerson.findAllByRole role.id
      -- The role is shared by every merchant: only the logins that have access to this merchant and city are its agencies.
      members <- filterM (\(person :: DDashPerson.Person) -> isJust <$> QMerchantAccess.findByPersonIdAndMerchantIdAndCity person.id merchant.id city.city) people
      forM (L.sortOn (.createdAt) members) $ \(person :: DDashPerson.Person) -> do
        granted <- QPersonResourceAccess.findResourceIds person.id merchant.id city.city DRS.TICKET_PLACE
        pure
          AgencyChoice
            { agencyId = person.id.getId,
              agencyName = T.strip (person.firstName <> " " <> person.lastName),
              coversPlace = any (`elem` granted) [place.id.getId, "*"],
              unrestricted = null granted
            }
    _ -> pure []

-- | The agency a new towing goes to: the first agency that holds the cluster explicitly. Nothing when none does, and then the city
-- manager chooses.
agencyForPlace :: DMOC.MerchantOperatingCity -> DTP.TicketPlace -> Flow (Maybe Text)
agencyForPlace city place = fmap (.agencyId) . find (.coversPlace) <$> agenciesOfPlace city place

-- | An agent is valid for an agency when they hold the TOWING_AGENT role and share an entity with the agency's login.
checkAgentOfAgency :: Text -> Text -> Flow ()
checkAgentOfAgency agencyLoginId agentLoginId = do
  roleName <- roleNameOf (Id agentLoginId)
  unless (roleName == Just towingAgentRole) $ throwError $ InvalidRequest "The agent must be a dashboard login with the TOWING_AGENT role"
  shared <- runInDashboardDb $ do
    agentEntities <- map (\(access :: DEA.EntityAccess) -> access.entityId) <$> QEntityAccess.findAllByPersonId (Id agentLoginId)
    agencyEntities <- map (\(access :: DEA.EntityAccess) -> access.entityId) <$> QEntityAccess.findAllByPersonId (Id agencyLoginId)
    pure (any (`elem` agencyEntities) agentEntities)
  unless shared $ throwError $ InvalidRequest "The agent does not belong to your agency"

-- | A tow agent an agency can give a towing to.
data AgentChoice = AgentChoice
  { agentId :: Text,
    agentName :: Text,
    agentPhone :: Text
  }

-- | The tow agents of an agency: the logins with the TOWING_AGENT role that share an entity with the agency's login (the same rule
-- 'checkAgentOfAgency' applies when it assigns), by name. None when the agency's login belongs to no entity.
agentsOfAgency :: Text -> Flow [AgentChoice]
agentsOfAgency agencyLoginId = do
  people <- runInDashboardDb $ do
    agencyEntities <- map (\(access :: DEA.EntityAccess) -> access.entityId) <$> QEntityAccess.findAllByPersonId (Id agencyLoginId)
    mbRole <- QDashboardRole.findByName towingAgentRole
    case mbRole of
      Just role | not (null agencyEntities) -> do
        agents <- QDashboardPerson.findAllByRole role.id
        flip filterM agents $ \(agent :: DDashPerson.Person) ->
          any ((`elem` agencyEntities) . (\(access :: DEA.EntityAccess) -> access.entityId)) <$> QEntityAccess.findAllByPersonId agent.id
      _ -> pure []
  forM (L.sortOn (T.toLower . fullName) people) $ \person -> do
    phone <- decrypt person.mobileNumber
    pure AgentChoice {agentId = person.id.getId, agentName = fullName person, agentPhone = T.strip (person.mobileCountryCode <> " " <> phone)}
  where
    fullName (person :: DDashPerson.Person) = T.strip (person.firstName <> " " <> person.lastName)
