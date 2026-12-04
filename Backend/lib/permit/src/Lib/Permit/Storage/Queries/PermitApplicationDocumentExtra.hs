{-# OPTIONS_GHC -Wno-orphans #-}

module Lib.Permit.Storage.Queries.PermitApplicationDocumentExtra where

import Data.Aeson (Value)
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (getCurrentTime)
import qualified Lib.Permit.Domain.Types.PermitApplication as DApplication
import Lib.Permit.Domain.Types.PermitApplicationDocument (PermitApplicationDocument, PermitDocumentType, PermitVerificationStatus)
import qualified Lib.Permit.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Permit.Storage.Beam.PermitApplicationDocument as Beam
import Lib.Permit.Storage.Queries.OrphanInstances.PermitApplicationDocument ()
import qualified Sequelize as Se

deleteByApplicationIdAndTypes :: BeamFlow.BeamFlow m r => Id DApplication.PermitApplication -> [PermitDocumentType] -> m ()
deleteByApplicationIdAndTypes applicationId documentTypes =
  deleteWithKV
    [ Se.And
        [ Se.Is Beam.applicationId $ Se.Eq applicationId.getId,
          Se.Is Beam.documentType $ Se.In documentTypes
        ]
    ]

-- | A check result, saved only while the document is still checked for that number.
updateResultForKey :: BeamFlow.BeamFlow m r => Text -> PermitVerificationStatus -> Text -> Value -> Value -> UTCTime -> Id PermitApplicationDocument -> m ()
updateResultForKey key status requestId result facts checkedAt documentId = do
  now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.verificationStatus (Just status),
      Se.Set Beam.verificationRequestId (Just requestId),
      Se.Set Beam.verificationResult (Just result),
      Se.Set Beam.verificationFacts (Just facts),
      Se.Set Beam.verifiedAt (Just checkedAt),
      Se.Set Beam.updatedAt now
    ]
    [ Se.And
        [ Se.Is Beam.id $ Se.Eq documentId.getId,
          Se.Is Beam.verificationKey $ Se.Eq (Just key)
        ]
    ]
