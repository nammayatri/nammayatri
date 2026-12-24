{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.DriverOnboarding.ProfilePhoto
  ( storeDriverProfilePhoto,
    setProfilePhotoFromDL,
  )
where

import qualified AWS.S3 as S3
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Domain.Types.Image as Image
import qualified Domain.Types.Person as Person
import qualified Domain.Types.TransporterConfig as DTC
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.Queries.MediaFile as MFQuery
import qualified IssueManagement.Utils.RemoteFile as RemoteFile
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import SharedLogic.DriverOnboarding (getImageFromS3)
import SharedLogic.DriverOnboarding.OnboardingFlags.Types (OnboardingFlow)
import Storage.Beam.IssueManagement ()
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson
import qualified Tools.Verification as Verification

-- | Store a base64 image as the driver's profile photo: put it in S3, create its media_file
-- row and point person.face_image_id at it. A previous profile photo's media_file row is deleted.
-- Shared by the profile-photo upload API and the DL-photo flow.
storeDriverProfilePhoto ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, HasField "s3Env" r (S3.S3Env m)) =>
  DTC.TransporterConfig ->
  Person.Person ->
  Text -> -- base64 image
  Text -> -- file extension (jpg | png)
  m ()
storeDriverProfilePhoto transporterConfig person image imageExtension = do
  filePath <- S3.createFilePath "/driver-profile-picture/" ("driver-" <> getId person.id) S3.Image imageExtension
  let fileUrl =
        transporterConfig.mediaFileUrlPattern
          & T.replace "<DOMAIN>" "driver/profile/photo"
          & T.replace "<FILE_PATH>" filePath
  result <- withTryCatch "S3:put:storeDriverProfilePhoto" $ S3.put (T.unpack filePath) image
  case result of
    Left err -> throwError $ InternalError ("S3 Upload Failed: " <> show err)
    Right _ -> do
      whenJust person.faceImageId $ \mediaFileId -> do
        QPerson.updateMediaId person.id Nothing
        MFQuery.deleteById mediaFileId
      fileEntity <- mkMediaFile fileUrl filePath
      MFQuery.create fileEntity
      QPerson.updateMediaId person.id (Just fileEntity.id)
  where
    mkMediaFile fileUrl filePath = do
      id <- generateGUID
      now <- getCurrentTime
      pure
        DMF.MediaFile
          { id,
            _type = S3.Image,
            url = fileUrl,
            s3FilePath = Just filePath,
            status = Just DMF.COMPLETED,
            fileHash = Nothing,
            name = Nothing,
            size = Nothing,
            createdAt = now,
            updatedAt = Just now
          }

-- | Set the driver's photo cropped from the DL image as the profile photo. Called once the DL is verified,
-- whichever provider verified it. Only when the driver has no profile photo yet, so a selfie the driver
-- uploaded is never replaced. Never fails the caller.
--
-- Everything runs in the background: read the DL image, ask Ekatra again with return_photo=true, download the
-- photo (its signed URL only lives ~15 minutes) and store it. The caller may drop the access to the DL image
-- meanwhile: the key to read it comes from the dlImage passed in, so do not re-read the image row here.
setProfilePhotoFromDL :: OnboardingFlow m r => Person.Person -> Image.Image -> m ()
setProfilePhotoFromDL person dlImage =
  fork "setProfilePhotoFromDL" . logFailure $ do
    enabled <- Verification.isDLPhotoEnabled merchantOpCityId
    when (enabled && isNothing person.faceImageId) $ do
      dlImageBase64 <- getImageFromS3 dlImage
      if pdfBase64Prefix `T.isPrefixOf` dlImageBase64
        then logInfo $ "setProfilePhotoFromDL: DL is a PDF, skipping | personId=" <> person.id.getId
        else fetchAndStorePhoto dlImageBase64
  where
    merchantOpCityId = person.merchantOperatingCityId

    logFailure action =
      withTryCatch "setProfilePhotoFromDL" action >>= \case
        Left err -> logError $ "setProfilePhotoFromDL: failed to set profile photo from DL | personId=" <> person.id.getId <> " | error=" <> show err
        Right () -> pure ()

    fetchAndStorePhoto dlImageBase64 = do
      mbPhotoUrl <- Verification.extractDLPhoto merchantOpCityId (Verification.ExtractImageReq {image1 = dlImageBase64, image2 = Nothing, driverId = person.id.getId})
      case mbPhotoUrl of
        Nothing -> logInfo $ "setProfilePhotoFromDL: no photo in the Ekatra response | personId=" <> person.id.getId
        Just photoUrl ->
          withTryCatch "setProfilePhotoFromDL:fetchRemoteFile" (RemoteFile.fetchRemoteFile photoUrl maxPhotoBytes) >>= \case
            -- An http-client exception shows the request, signed query string included: keep it out of logs.
            Left err -> throwError $ InternalError ("DL photo download failed: " <> redactSignature photoUrl (show err))
            Right Nothing -> logWarning $ "setProfilePhotoFromDL: DL photo larger than " <> show maxPhotoBytes <> " bytes, skipping | personId=" <> person.id.getId
            Right (Just remote) -> case imageExtension remote of
              Nothing -> logWarning $ "setProfilePhotoFromDL: DL photo is not a JPEG or PNG (" <> remote.contentType <> "), skipping | personId=" <> person.id.getId
              Just ext -> do
                -- Re-read: the driver may have uploaded a photo while Ekatra was working.
                latestPerson <- QPerson.findById person.id >>= fromMaybeM (PersonNotFound person.id.getId)
                when (isNothing latestPerson.faceImageId) $ do
                  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
                  storeDriverProfilePhoto transporterConfig latestPerson (TE.decodeUtf8 $ B64.encode remote.content) ext
                  logInfo $ "setProfilePhotoFromDL: profile photo set from DL | personId=" <> person.id.getId

    -- "%PDF-" in base64. DigiLocker and pulled DLs are PDFs, and the Ekatra client sends every file as a JPEG.
    pdfBase64Prefix :: Text
    pdfBase64Prefix = "JVBERi"
    maxPhotoBytes :: Int
    maxPhotoBytes = 5 * 1024 * 1024
    redactSignature :: Text -> Text -> Text
    redactSignature photoUrl errText =
      let signedQuery = T.dropWhile (/= '?') photoUrl
       in if T.null signedQuery then errText else T.replace signedQuery "?<redacted>" errText
    -- Trust the Content-Type when it is an image type we serve, else sniff the magic bytes.
    imageExtension :: RemoteFile.RemoteFile -> Maybe Text
    imageExtension remote = case remote.contentType of
      "image/jpeg" -> Just "jpg"
      "image/png" -> Just "png"
      _
        | "\xFF\xD8\xFF" `BS.isPrefixOf` remote.content -> Just "jpg"
        | "\x89PNG" `BS.isPrefixOf` remote.content -> Just "png"
        | otherwise -> Nothing
