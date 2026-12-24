module SharedLogic.MerchantPaymentMethod where

import Domain.Types (BknPaymentParams)
import qualified Domain.Types.BecknConfig as DBC
import Domain.Types.MerchantPaymentMethod
import Kernel.Prelude
import Kernel.Utils.Common (decodeFromText)

mkPaymentMethodInfo :: MerchantPaymentMethod -> PaymentMethodInfo
mkPaymentMethodInfo MerchantPaymentMethod {..} = PaymentMethodInfo {..}

-- | The platform's payment terms for the BPP. When the city lets the rider's instrument decide the
--   funding (SharedLogic.RiderPayment.Policy.instrumentDecidesFunding) a cash or booth rider is not
--   platform-collected and gets none; otherwise the terms always go out.
mkBknPaymentParams :: Maybe PaymentMethodInfo -> DBC.BecknConfig -> Bool -> Maybe BknPaymentParams
mkBknPaymentParams mbPaymentMethodInfo bapConfig instrumentDecidesFunding = do
  if instrumentDecidesFunding
    then case mbPaymentMethodInfo of
      Just paymentMethodInfo ->
        if paymentMethodInfo.paymentInstrument == Cash || paymentMethodInfo.paymentInstrument == BoothOnline
          then Nothing
          else decodeFromText =<< bapConfig.paymentParamsJson
      Nothing -> Nothing
    else decodeFromText =<< bapConfig.paymentParamsJson
