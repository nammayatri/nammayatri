module Lib.Permit.Storage.Beam.BeamFlow where

import Kernel.Beam.Lib.UtilsTH as Reexport
import Kernel.Types.Common as Reexport hiding (id)
import Kernel.Utils.Common
import qualified Lib.Permit.Storage.Beam.PermitApplicant as BeamPA
import qualified Lib.Permit.Storage.Beam.PermitApplication as BeamPAp
import qualified Lib.Permit.Storage.Beam.PermitApplicationDocument as BeamPAD
import qualified Lib.Permit.Storage.Beam.PermitApplicationEvent as BeamPAE
import qualified Lib.Permit.Storage.Beam.PermitConfig as BeamPC
import qualified Lib.Permit.Storage.Beam.PermitDocumentConfig as BeamPDC
import qualified Lib.Permit.Storage.Beam.PermitRule as BeamPR

type BeamFlow m r =
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    HasPermitTablesSchema
  )

type HasPermitTablesSchema =
  ( HasSchemaName BeamPA.PermitApplicantT,
    HasSchemaName BeamPAp.PermitApplicationT,
    HasSchemaName BeamPAD.PermitApplicationDocumentT,
    HasSchemaName BeamPAE.PermitApplicationEventT,
    HasSchemaName BeamPC.PermitConfigT,
    HasSchemaName BeamPDC.PermitDocumentConfigT,
    HasSchemaName BeamPR.PermitRuleT
  )
