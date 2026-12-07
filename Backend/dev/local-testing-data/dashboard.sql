-- unencrypted: email: juspay_admin@dashboard.com, password: juspay_admin, mobile 7777777780
INSERT INTO atlas_dashboard.person (id, first_name, last_name, role_id, email_encrypted, email_hash, mobile_number_encrypted, mobile_number_hash, mobile_country_code, password_hash, created_at, updated_at) VALUES
	('3680f4b5-dce4-4d03-aa8c-5405690e87bd', 'juspay_admin', 'juspay_admin', '37947162-3b5d-4ed6-bcac-08841be1534d', '0.1.0|0|LhbMPLXsyXE0tjkVpk2AsylStET+zn3gLufYYvF+mWEGaXojqY71IUsw/gJWIIWzbQTGsY31FlnT3BL8o360B2kngyHgMg9A3Jnj0I4=', '\xef2654345b65cbe5230f3cc47ff26ff73cfd7023e10ac258b4b88bab8221a181', '0.1.0|0|oJOzop+9gdchzwbhz/EyxkSZ7s4z/irFEpsQrsNmSXbKnfe96m+P9xkFqy8/BFU1sGUhgszM1JKsuJNXBQ==', '\x26d21f3ddcce96b1fab220d6aea0b5341d4653e812d4e18d542577acbdeef640', '+91',	'\x8c03a02fbcb46d7f7624063574892f64f19b9871138edfcfeb4f0361362e567f', '2022-09-06 11:25:42.609155+00', '2022-09-06 11:25:42.609155+00')
ON CONFLICT DO NOTHING;

-- unencrypted: email: juspay_admin2@dashboard.com, password: juspay_admin2, mobile 7777777781
INSERT INTO atlas_dashboard.person (id, first_name, last_name, role_id, email_encrypted, email_hash, mobile_number_encrypted, mobile_number_hash, mobile_country_code, password_hash, created_at, updated_at) VALUES
	('juspay-admin-2-000000000000000000000', 'juspay_admin2', 'juspay_admin2', '37947162-3b5d-4ed6-bcac-08841be1534d', '0.1.0|1|deo+W2XBGgqaxBjG5dLpnDdafOVlB0e2YIsiHf8NDXYb939XCjo7y/L+Ve0pqHhx8yZZ/6EKcaDezGYLL9pBam0KnNI/fC6y8XW/A+xh', '\xc4cee68ee6ec7896ad8fb4ff1aab47f85e4831a5728f9dde1e263bf8a4523c43', '0.1.0|2|/1W1OzdDn8ly4q6Pb/IDAUOP0btDruGpKN6DiIXYSWB/mrZ8DB9IxGno/OBk2lfMvMbotmf3d3l2JBMjog==', '\xbb63874220d75c23f6b49a63e2c0232408d0dc49c0e1c1bd3c004400488f0db5', '+91', '\x64b674638686daefeadf13d7560b83177625446900786d1f46e43770998a27fd', '2022-09-06 11:25:42.609155+00', '2022-09-06 11:25:42.609155+00')
ON CONFLICT DO NOTHING;

-- Fixed local tokens (Postman env dashboard_token). UPSERT so a dashboard login
-- (which wipes all tokens for the person) or DB reset cannot leave collections on 401.
-- Also drop any other tokens for these people so verifyPerson always hits the known string.
DELETE FROM atlas_dashboard.registration_token
WHERE person_id IN (
    '3680f4b5-dce4-4d03-aa8c-5405690e87bd',
    'juspay-admin-2-000000000000000000000'
)
AND id NOT IN (
    'local-admin-token-blr-id-00000000000',
    'local-admin2-token-blr-id-0000000000'
);

INSERT INTO atlas_dashboard.registration_token (id, token, person_id, merchant_id, operating_city, enabled, created_at)
SELECT
    'local-admin-token-blr-id-00000000000',
    'local-admin-token-bangalore-namma-yatri',
    '3680f4b5-dce4-4d03-aa8c-5405690e87bd',
    m.id,
    'Bangalore',
    true,
    now()
FROM atlas_dashboard.merchant m
WHERE m.short_id = 'NAMMA_YATRI_PARTNER'
ON CONFLICT (id) DO UPDATE SET
    token = EXCLUDED.token,
    person_id = EXCLUDED.person_id,
    merchant_id = EXCLUDED.merchant_id,
    operating_city = EXCLUDED.operating_city,
    enabled = true,
    created_at = now();

INSERT INTO atlas_dashboard.registration_token (id, token, person_id, merchant_id, operating_city, enabled, created_at)
SELECT
    'local-admin2-token-blr-id-0000000000',
    'local-admin2-token-bangalore-namma-yatri',
    'juspay-admin-2-000000000000000000000',
    m.id,
    'Bangalore',
    true,
    now()
FROM atlas_dashboard.merchant m
WHERE m.short_id = 'NAMMA_YATRI_PARTNER'
ON CONFLICT (id) DO UPDATE SET
    token = EXCLUDED.token,
    person_id = EXCLUDED.person_id,
    merchant_id = EXCLUDED.merchant_id,
    operating_city = EXCLUDED.operating_city,
    enabled = true,
    created_at = now();

-- unencrypted: email: fleet@dashboard.com, password: fleet
INSERT INTO atlas_dashboard.person (id, first_name, last_name, role_id, email_encrypted, email_hash, mobile_number_encrypted, mobile_number_hash, mobile_country_code, password_hash, created_at, updated_at) VALUES
	('f1eef1ee-f1ee-f1ee-f1ee-f1eef1eef1ee', 'fleet', 'admin', 'e5a69a26-d165-455a-a711-33a41e0d4812', '0.1.0|0|FmlWDEUp8Ya8cKLaAFVOcynY2DOa+evTh51LvGcot0vVuFSDcG4NfiIUH8rGDi3ZS8BWIl83heEUhatu3d8yXXmc0+ARWQ==', '\x4d383194f7abb5422eed9d10feb4b30ac2ba06f88ff0e0aa35262d487db86d4a', '0.1.0|1|pxBx5cEmeWjlvXC9tbqoZLzcHMyQ4uQuVMXenbfVljWalGKeBsJKzcu8XFbi3BvdxX/moxwToQ7IhN9owA==', '\x0e0369d00c4209c0bdffeb830cbee1c56d57b3ad2794c5616c585e650de2653a', '+91', '\xec75c6cc9bee0b826ae77393d7e91558cc71ac943b7b37656bf057172eb791c5', '2022-09-06 11:25:42.609155+00', '2022-09-06 11:25:42.609155+00')
ON CONFLICT DO NOTHING;

DELETE FROM atlas_dashboard.registration_token
WHERE person_id = 'f1eef1ee-f1ee-f1ee-f1ee-f1eef1eef1ee'
  AND id <> 'local-fleet-token-blr-id-00000000000';

INSERT INTO atlas_dashboard.registration_token (id, token, person_id, merchant_id, operating_city, enabled, created_at)
SELECT
    'local-fleet-token-blr-id-00000000000',
    'local-fleet-token-bangalore-namma-yatri',
    'f1eef1ee-f1ee-f1ee-f1ee-f1eef1eef1ee',
    m.id,
    'Bangalore',
    true,
    now()
FROM atlas_dashboard.merchant m
WHERE m.short_id = 'NAMMA_YATRI_PARTNER'
ON CONFLICT (id) DO UPDATE SET
    token = EXCLUDED.token,
    person_id = EXCLUDED.person_id,
    merchant_id = EXCLUDED.merchant_id,
    operating_city = EXCLUDED.operating_city,
    enabled = true,
    created_at = now();

-- Grant the FLEET dev token cross-merchant + cross-city dashboard access.
-- (2FA columns moved from merchant_access to person after the refactor; access
-- rows carry no per-merchant 2FA state anymore.)
DO $$
DECLARE
    fleet_person_id TEXT := 'f1eef1ee-f1ee-f1ee-f1ee-f1eef1eef1ee';
BEGIN
    INSERT INTO atlas_dashboard.merchant_access
        (id, person_id, merchant_id, merchant_short_id, operating_city, created_at)
    SELECT gen_random_uuid()::text,
           fleet_person_id,
           m.id,
           m.short_id,
           c.city,
           now()
    FROM atlas_dashboard.merchant m
    CROSS JOIN LATERAL unnest(m.supported_operating_cities) AS c(city)
    WHERE NOT EXISTS (
        SELECT 1 FROM atlas_dashboard.merchant_access ma
        WHERE ma.person_id   = fleet_person_id
          AND ma.merchant_id = m.id
          AND ma.operating_city::text = c.city
    );
END $$;

-- Grant the JUSPAY_ADMIN dev token cross-merchant + cross-city dashboard access.
DO $$
DECLARE
    admin_person_id TEXT := '3680f4b5-dce4-4d03-aa8c-5405690e87bd';
BEGIN
    INSERT INTO atlas_dashboard.merchant_access
        (id, person_id, merchant_id, merchant_short_id, operating_city, created_at)
    SELECT gen_random_uuid()::text,
           admin_person_id,
           m.id,
           m.short_id,
           c.city,
           now()
    FROM atlas_dashboard.merchant m
    CROSS JOIN LATERAL unnest(m.supported_operating_cities) AS c(city)
    WHERE NOT EXISTS (
        SELECT 1 FROM atlas_dashboard.merchant_access ma
        WHERE ma.person_id   = admin_person_id
          AND ma.merchant_id = m.id
          AND ma.operating_city::text = c.city
    );
END $$;

-- Grant the JUSPAY_ADMIN2 dev token cross-merchant + cross-city dashboard access.
DO $$
DECLARE
    admin2_person_id TEXT := 'juspay-admin-2-000000000000000000000';
BEGIN
    INSERT INTO atlas_dashboard.merchant_access
        (id, person_id, merchant_id, merchant_short_id, operating_city, created_at)
    SELECT gen_random_uuid()::text,
           admin2_person_id,
           m.id,
           m.short_id,
           c.city,
           now()
    FROM atlas_dashboard.merchant m
    CROSS JOIN LATERAL unnest(m.supported_operating_cities) AS c(city)
    WHERE NOT EXISTS (
        SELECT 1 FROM atlas_dashboard.merchant_access ma
        WHERE ma.person_id   = admin2_person_id
          AND ma.merchant_id = m.id
          AND ma.operating_city::text = c.city
    );
END $$;