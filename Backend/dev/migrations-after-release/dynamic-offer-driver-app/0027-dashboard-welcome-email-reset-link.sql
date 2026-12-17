UPDATE atlas_driver_offer_bpp.merchant_message
SET message = replace(
      message,
      'Change password from here: https://control-center.integ.moving.tech/dashboard',
      'Set your own password here (link valid for 7 days): {#resetPasswordLink#}

If the link has expired, go to Control Centre to reset your password: https://control-center.eu.moving.tech/login?forgotPassword={#emailEncoded#}'
    ),
    updated_at = now()
WHERE message_key = 'DASHBOARD_WELCOME_EMAIL'
  AND message NOT LIKE '%{#resetPasswordLink#}%';
