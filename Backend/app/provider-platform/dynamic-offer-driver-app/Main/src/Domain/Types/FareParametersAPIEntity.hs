module Domain.Types.FareParametersAPIEntity (FareParametersAPIEntity (..), mkFareParametersAPIEntity) where

import Data.Coerce (coerce)
import qualified Domain.Types.ConditionalCharges as DAC
import qualified Domain.Types.FareParameters as DFP
import qualified Domain.Types.FarePolicy as FP
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import GHC.Generics (M1 (..), Rep, from, to)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Types.SpecialLocation as SL

data FareParametersAPIEntity = FareParametersAPIEntity
  { id :: Id DFP.FareParameters,
    driverSelectedFare :: Maybe HighPrecMoneyItem,
    customerExtraFee :: Maybe HighPrecMoneyItem,
    negativeFareAdjustment :: Maybe HighPrecMoneyItem,
    serviceCharge :: Maybe HighPrecMoneyItem,
    parkingCharge :: Maybe HighPrecMoneyItem,
    stopCharges :: Maybe HighPrecMoneyItem,
    govtCharges :: Maybe HighPrecMoneyItem,
    baseFare :: HighPrecMoneyItem,
    waitingCharge :: Maybe HighPrecMoneyItem,
    rideExtraTimeFare :: Maybe HighPrecMoneyItem,
    nightShiftCharge :: Maybe HighPrecMoneyItem,
    nightShiftRateIfApplies :: Maybe Double,
    fareParametersDetails :: DFP.FareParametersDetails,
    tollCharges :: Maybe HighPrecMoneyItem,
    congestionCharge :: Maybe HighPrecMoneyItem,
    petCharges :: Maybe HighPrecMoneyItem,
    driverAllowance :: Maybe HighPrecMoneyItem,
    airportConvenienceFee :: Maybe HighPrecMoneyItem,
    businessDiscount :: Maybe HighPrecMoneyItem,
    personalDiscount :: Maybe HighPrecMoneyItem,
    priorityCharges :: Maybe HighPrecMoneyItem,
    congestionChargeViaDp :: Maybe HighPrecMoneyItem,
    insuranceCharge :: Maybe HighPrecMoneyItem,
    cardCharge :: Maybe DFP.CardCharge,
    luggageCharge :: Maybe HighPrecMoneyItem,
    returnFeeCharge :: Maybe HighPrecMoneyItem,
    boothCharge :: Maybe HighPrecMoneyItem,
    schedulingCharge :: Maybe HighPrecMoneyItem,
    platformFee :: Maybe HighPrecMoneyItem,
    sgst :: Maybe HighPrecMoneyItem,
    cgst :: Maybe HighPrecMoneyItem,
    tdsAmount :: Maybe HighPrecMoneyItem,
    tdsRate :: Maybe Double,
    tdsProcessedAt :: Maybe UTCTime,
    platformFeeChargesBy :: FP.PlatformFeeMethods,
    currency :: Currency,
    updatedAt :: UTCTime,
    merchantId :: Maybe (Id DM.Merchant),
    merchantOperatingCityId :: Maybe (Id DMOC.MerchantOperatingCity),
    conditionalCharges :: [DAC.ConditionalCharges],
    customerGateFeeItems :: Maybe [DFP.CustomerGateFeeItem],
    shouldApplyBusinessDiscount :: Bool,
    shouldApplyPersonalDiscount :: Bool,
    driverCancellationNotAllowed :: Maybe Bool,
    paymentProcessingFee :: Maybe HighPrecMoneyItem,
    paymentProcessingFeeTax :: Maybe HighPrecMoneyItem,
    isVatTaxType :: Maybe Bool,
    discountApplicableRideFareTaxExclusive :: Maybe HighPrecMoneyItem,
    discountApplicableRideFareTax :: Maybe HighPrecMoneyItem,
    nonDiscountApplicableRideFareTaxExclusive :: Maybe HighPrecMoneyItem,
    nonDiscountApplicableRideFareTax :: Maybe HighPrecMoneyItem,
    tollFareTaxExclusive :: Maybe HighPrecMoneyItem,
    tollFareTax :: Maybe HighPrecMoneyItem,
    cancellationFeeTaxExclusive :: Maybe HighPrecMoneyItem,
    cancellationTax :: Maybe HighPrecMoneyItem,
    parkingChargeTaxExclusive :: Maybe HighPrecMoneyItem,
    parkingChargeTax :: Maybe HighPrecMoneyItem,
    fareSettlementType :: Maybe SL.FareSettlementType,
    negotiatedFareDelta :: Maybe HighPrecMoneyItem,
    bufferedFare :: Maybe HighPrecMoneyItem,
    addOnCharges :: Maybe HighPrecMoneyItem,
    rideEditCharge :: Maybe HighPrecMoneyItem,
    fareRoundOff :: Maybe HighPrecMoneyItem,
    minimumFareAddition :: Maybe HighPrecMoneyItem,
    acUpgradeCharge :: Maybe HighPrecMoneyItem,
    rideTaxCgst :: Maybe HighPrecMoneyItem,
    rideTaxSgst :: Maybe HighPrecMoneyItem,
    rideTaxIgst :: Maybe HighPrecMoneyItem,
    parkingTaxCgst :: Maybe HighPrecMoneyItem,
    parkingTaxSgst :: Maybe HighPrecMoneyItem,
    parkingTaxIgst :: Maybe HighPrecMoneyItem,
    tollTaxCgst :: Maybe HighPrecMoneyItem,
    tollTaxSgst :: Maybe HighPrecMoneyItem,
    tollTaxIgst :: Maybe HighPrecMoneyItem,
    airportEntryFee :: Maybe HighPrecMoneyItem,
    airportEntryFeeTax :: Maybe HighPrecMoneyItem,
    airportEntryFeeTaxCgst :: Maybe HighPrecMoneyItem,
    airportEntryFeeTaxSgst :: Maybe HighPrecMoneyItem,
    airportEntryFeeTaxIgst :: Maybe HighPrecMoneyItem,
    paymentChargeTaxCgst :: Maybe HighPrecMoneyItem,
    paymentChargeTaxSgst :: Maybe HighPrecMoneyItem,
    paymentChargeTaxIgst :: Maybe HighPrecMoneyItem,
    customerCancellationDues :: Maybe HighPrecMoneyItem,
    cancellationDuesTax :: Maybe HighPrecMoneyItem,
    cancellationDuesTaxCgst :: Maybe HighPrecMoneyItem,
    cancellationDuesTaxSgst :: Maybe HighPrecMoneyItem,
    cancellationDuesTaxIgst :: Maybe HighPrecMoneyItem
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

mkFareParametersAPIEntity :: DFP.FareParameters -> FareParametersAPIEntity
mkFareParametersAPIEntity = to . (coerce :: Rep DFP.FareParameters () -> Rep FareParametersAPIEntity ()) . from
