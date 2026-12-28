{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Beckn.InvoiceInfo
  ( BPPInvoiceInfo (..),
    emptyBPPInvoiceInfo,
    resolveBPPInvoiceInfoFor,
    mkBPPInvoiceInfoTagGroup,
  )
where

import qualified BecknV2.OnDemand.Tags as Tags
import qualified BecknV2.OnDemand.Types as Spec
import Control.Applicative ((<|>))
import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Kernel.External.Payment.Stripe.Types as Stripe
import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.FleetDriverAssociation as QFDA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import Tools.Encryption (decryptWithDefault)
import qualified Tools.Fields as Fields

data BPPInvoiceInfo = BPPInvoiceInfo
  { issuedById :: Maybe Text,
    issuedByName :: Maybe Text,
    issuedByAddress :: Maybe Text,
    supplierName :: Maybe Text,
    supplierAddress :: Maybe Text,
    supplierGSTIN :: Maybe Text,
    supplierTaxNo :: Maybe Text,
    supplierId :: Maybe Text,
    issuedByGstin :: Maybe Text,
    issuedByTaxNo :: Maybe Text,
    issuedByLogoUrl :: Maybe Text
  }

emptyBPPInvoiceInfo :: BPPInvoiceInfo
emptyBPPInvoiceInfo = BPPInvoiceInfo Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

formatStripeAddress :: Stripe.Address -> Text
formatStripeAddress addr =
  T.intercalate ", " $ catMaybes [addr.line1, addr.line2, addr.city, addr.state, addr.postal_code, addr.country]

resolveBPPInvoiceInfoFor :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r) => DM.Merchant -> DRB.Booking -> Maybe DP.Person -> m BPPInvoiceInfo
resolveBPPInvoiceInfoFor merchant booking mbDriver = do
  let mid = merchant.id.getId
      mName = merchant.name
  mbMerchantOpCity <- CQMOC.findById booking.merchantOperatingCityId
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
  let logoUrl = mbTransporterConfig >>= (.invoiceConfig) >>= (.logoUrl) <&> showBaseUrl
  let merchantAddress =
        mbMerchantOpCity <&> \city ->
          fromMaybe (show city.city <> ", " <> show city.state <> ", " <> show city.country) city.address
      merchantGstin = (mbMerchantOpCity >>= (.gstin)) <|> merchant.gstin
  mbFleetInfo <- case mbDriver of
    Just driver -> do
      mbFleetOwnerInfo <- maybe (pure Nothing) (QFOI.findByPrimaryKey . Id . (.fleetOwnerId)) =<< QFDA.findByDriverId driver.id True
      pure $ mfilter (\fleetInfo -> QFDA.companyOwnershipOfFleet (Just fleetInfo) /= DFO.DriverOwned) mbFleetOwnerInfo
    Nothing -> pure Nothing
  mbFleetGstin <- decryptWithDefault (mbFleetInfo >>= (.gstNumber)) (mbFleetInfo >>= (.gstNumberDec))
  pure $ case mbFleetInfo of
    Just fleetInfo ->
      BPPInvoiceInfo
        { issuedById = Just mid,
          issuedByName = Just mName,
          issuedByAddress = merchantAddress,
          supplierName = fleetInfo.fleetName,
          supplierAddress = fleetInfo.stripeAddress <&> formatStripeAddress,
          supplierGSTIN = mbFleetGstin,
          supplierTaxNo = fleetInfo.vatNumber,
          supplierId = Just fleetInfo.fleetOwnerPersonId.getId,
          issuedByGstin = merchantGstin,
          issuedByTaxNo = merchant.vatNumber,
          issuedByLogoUrl = logoUrl
        }
    Nothing -> case mbDriver of
      Just driver ->
        BPPInvoiceInfo
          { issuedById = Just mid,
            issuedByName = Just mName,
            issuedByAddress = merchantAddress,
            supplierName = Just (driver.firstName <> maybe "" (" " <>) driver.lastName),
            supplierAddress = Nothing,
            supplierGSTIN = Nothing,
            supplierTaxNo = Nothing,
            supplierId = Just driver.id.getId,
            issuedByGstin = merchantGstin,
            issuedByTaxNo = merchant.vatNumber,
            issuedByLogoUrl = logoUrl
          }
      Nothing ->
        BPPInvoiceInfo
          { issuedById = Just mid,
            issuedByName = Just mName,
            issuedByAddress = merchantAddress,
            supplierName = Just mName,
            supplierAddress = merchantAddress,
            supplierGSTIN = merchantGstin,
            supplierTaxNo = merchant.vatNumber <|> merchantGstin,
            supplierId = Just mid,
            issuedByGstin = merchantGstin,
            issuedByTaxNo = merchant.vatNumber,
            issuedByLogoUrl = logoUrl
          }

mkBPPInvoiceInfoTagGroup :: BPPInvoiceInfo -> Maybe [Spec.TagGroup]
mkBPPInvoiceInfoTagGroup info =
  Tags.convertToTagGroup
    [ (Tags.ISSUED_BY_ID, info.issuedById),
      (Tags.ISSUED_BY_NAME, info.issuedByName),
      (Tags.ISSUED_BY_ADDRESS, info.issuedByAddress),
      (Tags.SUPPLIER_NAME, info.supplierName),
      (Tags.SUPPLIER_ADDRESS, info.supplierAddress),
      (Tags.SUPPLIER_GSTIN, info.supplierGSTIN),
      (Tags.SUPPLIER_TAX_NO, info.supplierTaxNo),
      (Tags.SUPPLIER_ID, info.supplierId),
      (Tags.ISSUED_BY_GSTIN, info.issuedByGstin),
      (Tags.ISSUED_BY_TAX_NO, info.issuedByTaxNo),
      (Tags.ISSUED_BY_LOGO_URL, info.issuedByLogoUrl)
    ]
