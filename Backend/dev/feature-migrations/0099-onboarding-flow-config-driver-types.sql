-- ************************************************************************************************************
-- **  DO NOT RUN THIS IN PROD.                                                                                 **
-- **  It needs the Control Center prod release first; it will be run separately after that release is live.     **
-- ************************************************************************************************************

-- Onboarding flow options for every city and vehicle category that has document configs:
-- Self-employed driver (individual set) and As part of a fleet (AnyFleet set), plus a rental fleet option
-- (Fleet_RENTAL_FLEET) in Amsterdam and Helsinki, with their translations
-- (OnboardingFlow.Title/Content.<vehicleCategory>.<onboardingType>) taken from Control Center.
-- Safe to re-run. Clear the onboarding flow config and translation caches after.

INSERT INTO atlas_driver_offer_bpp.document_onboarding_flow_config
  (merchant_id, merchant_operating_city_id, vehicle_category, onboarding_type, title, content, icon_url, "order", is_hidden, created_at, updated_at)
SELECT DISTINCT moc.merchant_id, moc.id, dvc.vehicle_category, f.onboarding_type, f.title, f.content, NULL::text, f.flow_order, false, now(), now()
  FROM atlas_driver_offer_bpp.merchant_operating_city moc
  JOIN atlas_driver_offer_bpp.document_verification_config dvc ON dvc.merchant_operating_city_id = moc.id
 CROSS JOIN (VALUES
  ('Individual_Commercial_DriverOwned_NoCompany', 'Self-employed driver', 'Runs their own vehicle under their own operator permit. All onboarding stages apply.', 1),
  ('AnyFleet', 'As part of a fleet', 'Employed or looking to be employed under a fleet. Only personal documents are required — the fleet handles the rest.', 2),
  ('Fleet_RENTAL_FLEET', 'Rent a vehicle from a rental fleet', 'Drives a vehicle rented from a rental fleet. Only personal documents are required — the fleet provides the vehicle.', 3)
 ) AS f(onboarding_type, title, content, flow_order)
 WHERE f.onboarding_type <> 'Fleet_RENTAL_FLEET'
    OR (moc.merchant_short_id, moc.city) IN (('BRIDGE_FINLAND_PARTNER', 'Helsinki'), ('BRIDGE_CABS_PARTNER', 'Amsterdam'), ('BRIDGE_NETHERLANDS_PARTNER', 'Amsterdam'))
ON CONFLICT DO NOTHING;

INSERT INTO atlas_driver_offer_bpp.translations (id, merchant_operating_city_id, message_key, language, message, created_at, updated_at)
SELECT md5(flow.merchant_operating_city_id || '-' || k.message_key || '-' || t.language), flow.merchant_operating_city_id, k.message_key, t.language, t.message, now(), now()
  FROM atlas_driver_offer_bpp.document_onboarding_flow_config flow
  JOIN (VALUES
  ('Individual_Commercial_DriverOwned_NoCompany', 'Title', 'ENGLISH', 'Self-employed driver'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Content', 'ENGLISH', 'Runs their own vehicle under their own operator permit. All onboarding stages apply.'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Title', 'DUTCH', 'Zelfstandige chauffeur'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Content', 'DUTCH', 'Rijdt met een eigen voertuig onder een eigen vervoersvergunning. Alle onboardingstappen zijn van toepassing.'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Title', 'SWEDISH', 'Egenföretagande förare'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Content', 'SWEDISH', 'Kör eget fordon med eget trafiktillstånd. Alla registreringssteg gäller.'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Title', 'GERMAN', 'Selbstständiger Fahrer'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Content', 'GERMAN', 'Betreibt ein eigenes Fahrzeug mit eigener Betreiberlizenz. Alle Onboarding-Phasen gelten.'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Title', 'FRENCH', 'Chauffeur indépendant'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Content', 'FRENCH', 'Exploite son propre véhicule sous sa propre licence d''exploitation. Toutes les étapes d''inscription s''appliquent.'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Title', 'FINNISH', 'Itsenäinen kuljettaja'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Content', 'FINNISH', 'Ajaa omalla ajoneuvollaan omalla liikenneluvallaan. Kaikki rekisteröitymisvaiheet koskevat häntä.'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Title', 'ARABIC', 'سائق يعمل لحسابه الخاص'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Content', 'ARABIC', 'يشغّل مركبته الخاصة بموجب تصريح المشغّل الخاص به. تنطبق جميع مراحل التسجيل.'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Title', 'SOMALI', 'Darawal shaqo-ka-shaqeyste ah'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Content', 'SOMALI', 'Wuxuu wadaa gaarigiisa isagoo isticmaalaya ruqsaddiisa hawlwadeenka. Dhammaan marxaladaha diiwaangelinta ayaa khuseeya.'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Title', 'HINDI', 'स्व-नियोजित ड्राइवर'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Content', 'HINDI', 'अपने ऑपरेटर परमिट के तहत अपना वाहन चलाते हैं। सभी ऑनबोर्डिंग चरण लागू होते हैं।'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Title', 'KANNADA', 'ಸ್ವಯಂ-ಉದ್ಯೋಗಿ ಚಾಲಕ'),
  ('Individual_Commercial_DriverOwned_NoCompany', 'Content', 'KANNADA', 'ತಮ್ಮದೇ ಆಪರೇಟರ್ ಪರವಾನಗಿಯ ಅಡಿಯಲ್ಲಿ ತಮ್ಮದೇ ವಾಹನವನ್ನು ನಡೆಸುತ್ತಾರೆ. ಎಲ್ಲಾ ಆನ್‌ಬೋರ್ಡಿಂಗ್ ಹಂತಗಳು ಅನ್ವಯಿಸುತ್ತವೆ.'),
  ('AnyFleet', 'Title', 'ENGLISH', 'As part of a fleet'),
  ('AnyFleet', 'Content', 'ENGLISH', 'Employed or looking to be employed under a fleet. Only personal documents are required — the fleet handles the rest.'),
  ('AnyFleet', 'Title', 'DUTCH', 'Als onderdeel van een wagenpark'),
  ('AnyFleet', 'Content', 'DUTCH', 'In dienst of op zoek naar werk bij een wagenpark. Alleen persoonlijke documenten zijn vereist — het wagenpark regelt de rest.'),
  ('AnyFleet', 'Title', 'SWEDISH', 'Som del av en flotta'),
  ('AnyFleet', 'Content', 'SWEDISH', 'Anställd eller vill bli anställd i en flotta. Endast personliga dokument krävs — flottan sköter resten.'),
  ('AnyFleet', 'Title', 'GERMAN', 'Als Teil einer Flotte'),
  ('AnyFleet', 'Content', 'GERMAN', 'Bei einer Flotte angestellt oder auf der Suche nach einer Anstellung. Nur persönliche Dokumente sind erforderlich — die Flotte kümmert sich um den Rest.'),
  ('AnyFleet', 'Title', 'FRENCH', 'Au sein d''une flotte'),
  ('AnyFleet', 'Content', 'FRENCH', 'Employé ou souhaitant être employé par une flotte. Seuls les documents personnels sont requis — la flotte s''occupe du reste.'),
  ('AnyFleet', 'Title', 'FINNISH', 'Osana kalustoa'),
  ('AnyFleet', 'Content', 'FINNISH', 'Työskentelee tai hakee työtä kaluston alaisuudessa. Vain henkilökohtaiset asiakirjat vaaditaan – kalusto hoitaa loput.'),
  ('AnyFleet', 'Title', 'ARABIC', 'كجزء من أسطول'),
  ('AnyFleet', 'Content', 'ARABIC', 'يعمل أو يسعى للعمل ضمن أسطول. المستندات الشخصية فقط مطلوبة — ويتولى الأسطول الباقي.'),
  ('AnyFleet', 'Title', 'SOMALI', 'Qayb ka ah fleet'),
  ('AnyFleet', 'Content', 'SOMALI', 'Wuxuu ka shaqeeyaa ama raadinayaa shaqo fleet hoostiisa. Dukumeentiyada shakhsiga ah oo keliya ayaa loo baahan yahay — fleet-ka ayaa qabta inta kale.'),
  ('AnyFleet', 'Title', 'HINDI', 'फ्लीट के हिस्से के रूप में'),
  ('AnyFleet', 'Content', 'HINDI', 'किसी फ्लीट के अंतर्गत कार्यरत या काम की तलाश में। केवल व्यक्तिगत दस्तावेज़ आवश्यक हैं — बाकी फ्लीट संभालता है।'),
  ('AnyFleet', 'Title', 'KANNADA', 'ಫ್ಲೀಟ್‌ನ ಭಾಗವಾಗಿ'),
  ('AnyFleet', 'Content', 'KANNADA', 'ಫ್ಲೀಟ್ ಅಡಿಯಲ್ಲಿ ಉದ್ಯೋಗದಲ್ಲಿರುವವರು ಅಥವಾ ಉದ್ಯೋಗ ಹುಡುಕುತ್ತಿರುವವರು. ವೈಯಕ್ತಿಕ ದಾಖಲೆಗಳು ಮಾತ್ರ ಅಗತ್ಯ — ಉಳಿದದ್ದನ್ನು ಫ್ಲೀಟ್ ನೋಡಿಕೊಳ್ಳುತ್ತದೆ.'),
  ('Fleet_RENTAL_FLEET', 'Title', 'ENGLISH', 'Rent a vehicle from a rental fleet'),
  ('Fleet_RENTAL_FLEET', 'Content', 'ENGLISH', 'Drives a vehicle rented from a rental fleet. Only personal documents are required — the fleet provides the vehicle.'),
  ('Fleet_RENTAL_FLEET', 'Title', 'DUTCH', 'Huur een voertuig van een verhuurwagenpark'),
  ('Fleet_RENTAL_FLEET', 'Content', 'DUTCH', 'Rijdt met een voertuig dat gehuurd is van een verhuurwagenpark. Alleen persoonlijke documenten zijn vereist — het wagenpark levert het voertuig.'),
  ('Fleet_RENTAL_FLEET', 'Title', 'SWEDISH', 'Hyr ett fordon från en uthyrningsflotta'),
  ('Fleet_RENTAL_FLEET', 'Content', 'SWEDISH', 'Kör ett fordon som hyrs från en uthyrningsflotta. Endast personliga dokument krävs — flottan tillhandahåller fordonet.'),
  ('Fleet_RENTAL_FLEET', 'Title', 'GERMAN', 'Fahrzeug von einer Mietflotte mieten'),
  ('Fleet_RENTAL_FLEET', 'Content', 'GERMAN', 'Fährt ein von einer Mietflotte gemietetes Fahrzeug. Nur persönliche Dokumente sind erforderlich — die Flotte stellt das Fahrzeug.'),
  ('Fleet_RENTAL_FLEET', 'Title', 'FRENCH', 'Louer un véhicule auprès d''une flotte de location'),
  ('Fleet_RENTAL_FLEET', 'Content', 'FRENCH', 'Conduit un véhicule loué auprès d''une flotte de location. Seuls les documents personnels sont requis — la flotte fournit le véhicule.'),
  ('Fleet_RENTAL_FLEET', 'Title', 'FINNISH', 'Vuokraa ajoneuvo vuokrakalustosta'),
  ('Fleet_RENTAL_FLEET', 'Content', 'FINNISH', 'Ajaa vuokrakalustosta vuokrattua ajoneuvoa. Vain henkilökohtaiset asiakirjat vaaditaan – kalusto tarjoaa ajoneuvon.'),
  ('Fleet_RENTAL_FLEET', 'Title', 'ARABIC', 'استئجار مركبة من أسطول تأجير'),
  ('Fleet_RENTAL_FLEET', 'Content', 'ARABIC', 'يقود مركبة مستأجرة من أسطول تأجير. المستندات الشخصية فقط مطلوبة — ويوفر الأسطول المركبة.'),
  ('Fleet_RENTAL_FLEET', 'Title', 'SOMALI', 'Kirayso gaari ka socda fleet kiro'),
  ('Fleet_RENTAL_FLEET', 'Content', 'SOMALI', 'Wuxuu wadaa gaari laga kireeyay fleet kiro. Dukumeentiyada shakhsiga ah oo keliya ayaa loo baahan yahay — fleet-ka ayaa bixiya gaariga.'),
  ('Fleet_RENTAL_FLEET', 'Title', 'HINDI', 'रेंटल फ्लीट से वाहन किराए पर लें'),
  ('Fleet_RENTAL_FLEET', 'Content', 'HINDI', 'रेंटल फ्लीट से किराए पर लिया गया वाहन चलाते हैं। केवल व्यक्तिगत दस्तावेज़ आवश्यक हैं — वाहन फ्लीट देता है।'),
  ('Fleet_RENTAL_FLEET', 'Title', 'KANNADA', 'ಬಾಡಿಗೆ ಫ್ಲೀಟ್‌ನಿಂದ ವಾಹನವನ್ನು ಬಾಡಿಗೆಗೆ ಪಡೆಯಿರಿ'),
  ('Fleet_RENTAL_FLEET', 'Content', 'KANNADA', 'ಬಾಡಿಗೆ ಫ್ಲೀಟ್‌ನಿಂದ ಬಾಡಿಗೆಗೆ ಪಡೆದ ವಾಹನವನ್ನು ಓಡಿಸುತ್ತಾರೆ. ವೈಯಕ್ತಿಕ ದಾಖಲೆಗಳು ಮಾತ್ರ ಅಗತ್ಯ — ವಾಹನವನ್ನು ಫ್ಲೀಟ್ ಒದಗಿಸುತ್ತದೆ.')
  ) AS t(onboarding_type, field, language, message) ON t.onboarding_type = flow.onboarding_type
 CROSS JOIN LATERAL (SELECT 'OnboardingFlow.' || t.field || '.' || flow.vehicle_category || '.' || flow.onboarding_type AS message_key) k
 WHERE NOT EXISTS (
         SELECT 1 FROM atlas_driver_offer_bpp.translations existing
          WHERE existing.merchant_operating_city_id = flow.merchant_operating_city_id
            AND existing.message_key = k.message_key
            AND existing.language = t.language);
