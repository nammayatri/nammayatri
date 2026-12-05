INSERT INTO atlas_driver_offer_bpp.translations (id, merchant_operating_city_id, message_key, language, message, created_at, updated_at)
SELECT md5('FleetType.' || t.field || '.' || t.fleet_type || '-' || t.language), NULL, 'FleetType.' || t.field || '.' || t.fleet_type, t.language, t.message, now(), now()
  FROM (VALUES
  ('RENTAL_FLEET', 'Title', 'ENGLISH', 'Rental Fleet'),
  ('RENTAL_FLEET', 'Description', 'ENGLISH', 'The fleet owns commercial vehicles and rents them to drivers who each run their own company. Rides are driven and invoiced under the driver''s company, so each driver submits personal and company documents. The fleet provides the vehicles and their documents.'),
  ('BUSINESS_FLEET', 'Title', 'ENGLISH', 'Business Fleet'),
  ('BUSINESS_FLEET', 'Description', 'ENGLISH', 'The fleet is a company that owns commercial vehicles and has drivers drive them for it. Rides are invoiced under the fleet''s company, so the fleet submits its company, tax and bank documents along with the vehicle documents. Drivers submit only personal documents.'),
  ('NORMAL_FLEET', 'Title', 'ENGLISH', 'Fleet'),
  ('NORMAL_FLEET', 'Description', 'ENGLISH', 'The fleet owns commercial vehicles and assigns drivers to them. No company is involved, so rides are not invoiced under a company. The fleet submits the vehicle documents and drivers submit only personal documents.'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Title', 'ENGLISH', 'Private Vehicle Fleet'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Description', 'ENGLISH', 'The fleet owns private (non-commercial) vehicles and assigns drivers to them. No company is involved, so rides are not invoiced under a company. The fleet submits the vehicle documents and drivers submit only personal documents.'),

  ('RENTAL_FLEET', 'Title', 'DUTCH', 'Verhuurvloot'),
  ('RENTAL_FLEET', 'Description', 'DUTCH', 'De vloot bezit bedrijfsvoertuigen en verhuurt die aan chauffeurs die elk hun eigen bedrijf hebben. Ritten worden gereden en gefactureerd onder het bedrijf van de chauffeur, dus elke chauffeur levert persoonlijke en bedrijfsdocumenten aan. De vloot levert de voertuigen en hun documenten.'),
  ('BUSINESS_FLEET', 'Title', 'DUTCH', 'Zakelijke vloot'),
  ('BUSINESS_FLEET', 'Description', 'DUTCH', 'De vloot is een bedrijf dat bedrijfsvoertuigen bezit en chauffeurs daarmee voor zich laat rijden. Ritten worden gefactureerd onder het bedrijf van de vloot, dus de vloot levert haar bedrijfs-, belasting- en bankdocumenten aan, samen met de voertuigdocumenten. Chauffeurs leveren alleen persoonlijke documenten aan.'),
  ('NORMAL_FLEET', 'Title', 'DUTCH', 'Vloot'),
  ('NORMAL_FLEET', 'Description', 'DUTCH', 'De vloot bezit bedrijfsvoertuigen en wijst er chauffeurs aan toe. Er is geen bedrijf bij betrokken, dus ritten worden niet onder een bedrijf gefactureerd. De vloot levert de voertuigdocumenten aan en chauffeurs leveren alleen persoonlijke documenten aan.'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Title', 'DUTCH', 'Vloot met privévoertuigen'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Description', 'DUTCH', 'De vloot bezit privévoertuigen (geen bedrijfsvoertuigen) en wijst er chauffeurs aan toe. Er is geen bedrijf bij betrokken, dus ritten worden niet onder een bedrijf gefactureerd. De vloot levert de voertuigdocumenten aan en chauffeurs leveren alleen persoonlijke documenten aan.'),

  ('RENTAL_FLEET', 'Title', 'SWEDISH', 'Uthyrningsflotta'),
  ('RENTAL_FLEET', 'Description', 'SWEDISH', 'Flottan äger kommersiella fordon och hyr ut dem till förare som var och en driver ett eget företag. Resorna körs och faktureras i förarens företag, så varje förare lämnar in personliga dokument och företagsdokument. Flottan tillhandahåller fordonen och deras dokument.'),
  ('BUSINESS_FLEET', 'Title', 'SWEDISH', 'Företagsflotta'),
  ('BUSINESS_FLEET', 'Description', 'SWEDISH', 'Flottan är ett företag som äger kommersiella fordon och låter förare köra dem åt sig. Resorna faktureras i flottans företag, så flottan lämnar in sina företags-, skatte- och bankdokument tillsammans med fordonsdokumenten. Förarna lämnar endast in personliga dokument.'),
  ('NORMAL_FLEET', 'Title', 'SWEDISH', 'Flotta'),
  ('NORMAL_FLEET', 'Description', 'SWEDISH', 'Flottan äger kommersiella fordon och tilldelar förare till dem. Inget företag är inblandat, så resorna faktureras inte i ett företag. Flottan lämnar in fordonsdokumenten och förarna lämnar endast in personliga dokument.'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Title', 'SWEDISH', 'Flotta med privatfordon'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Description', 'SWEDISH', 'Flottan äger privata (icke-kommersiella) fordon och tilldelar förare till dem. Inget företag är inblandat, så resorna faktureras inte i ett företag. Flottan lämnar in fordonsdokumenten och förarna lämnar endast in personliga dokument.'),

  ('RENTAL_FLEET', 'Title', 'FINNISH', 'Vuokrakalusto'),
  ('RENTAL_FLEET', 'Description', 'FINNISH', 'Kalusto omistaa ammattiajoneuvot ja vuokraa ne kuljettajille, joilla kullakin on oma yritys. Kyydit ajetaan ja laskutetaan kuljettajan yrityksen nimissä, joten jokainen kuljettaja toimittaa henkilö- ja yritysasiakirjansa. Kalusto tarjoaa ajoneuvot ja niiden asiakirjat.'),
  ('BUSINESS_FLEET', 'Title', 'FINNISH', 'Yrityskalusto'),
  ('BUSINESS_FLEET', 'Description', 'FINNISH', 'Kalusto on yritys, joka omistaa ammattiajoneuvot ja jonka puolesta kuljettajat ajavat niillä. Kyydit laskutetaan kaluston yrityksen nimissä, joten kalusto toimittaa yritys-, vero- ja pankkiasiakirjansa sekä ajoneuvojen asiakirjat. Kuljettajat toimittavat vain henkilöasiakirjat.'),
  ('NORMAL_FLEET', 'Title', 'FINNISH', 'Kalusto'),
  ('NORMAL_FLEET', 'Description', 'FINNISH', 'Kalusto omistaa ammattiajoneuvot ja määrittää niille kuljettajat. Mukana ei ole yritystä, joten kyytejä ei laskuteta yrityksen nimissä. Kalusto toimittaa ajoneuvojen asiakirjat ja kuljettajat vain henkilöasiakirjat.'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Title', 'FINNISH', 'Yksityisajoneuvojen kalusto'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Description', 'FINNISH', 'Kalusto omistaa yksityiskäytössä olevia (ei ammattikäyttöön rekisteröityjä) ajoneuvoja ja määrittää niille kuljettajat. Mukana ei ole yritystä, joten kyytejä ei laskuteta yrityksen nimissä. Kalusto toimittaa ajoneuvojen asiakirjat ja kuljettajat vain henkilöasiakirjat.'),

  ('RENTAL_FLEET', 'Title', 'GERMAN', 'Mietflotte'),
  ('RENTAL_FLEET', 'Description', 'GERMAN', 'Die Flotte besitzt gewerbliche Fahrzeuge und vermietet sie an Fahrer, die jeweils ein eigenes Unternehmen führen. Fahrten werden über das Unternehmen des Fahrers gefahren und abgerechnet, daher reicht jeder Fahrer persönliche und Unternehmensdokumente ein. Die Flotte stellt die Fahrzeuge und deren Dokumente.'),
  ('BUSINESS_FLEET', 'Title', 'GERMAN', 'Unternehmensflotte'),
  ('BUSINESS_FLEET', 'Description', 'GERMAN', 'Die Flotte ist ein Unternehmen, das gewerbliche Fahrzeuge besitzt und Fahrer für sich fahren lässt. Fahrten werden über das Unternehmen der Flotte abgerechnet, daher reicht die Flotte ihre Unternehmens-, Steuer- und Bankdokumente zusammen mit den Fahrzeugdokumenten ein. Fahrer reichen nur persönliche Dokumente ein.'),
  ('NORMAL_FLEET', 'Title', 'GERMAN', 'Flotte'),
  ('NORMAL_FLEET', 'Description', 'GERMAN', 'Die Flotte besitzt gewerbliche Fahrzeuge und teilt ihnen Fahrer zu. Es ist kein Unternehmen beteiligt, daher werden Fahrten nicht über ein Unternehmen abgerechnet. Die Flotte reicht die Fahrzeugdokumente ein und Fahrer reichen nur persönliche Dokumente ein.'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Title', 'GERMAN', 'Flotte mit Privatfahrzeugen'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Description', 'GERMAN', 'Die Flotte besitzt private (nicht gewerbliche) Fahrzeuge und teilt ihnen Fahrer zu. Es ist kein Unternehmen beteiligt, daher werden Fahrten nicht über ein Unternehmen abgerechnet. Die Flotte reicht die Fahrzeugdokumente ein und Fahrer reichen nur persönliche Dokumente ein.'),

  ('RENTAL_FLEET', 'Title', 'FRENCH', 'Flotte de location'),
  ('RENTAL_FLEET', 'Description', 'FRENCH', 'La flotte possède des véhicules commerciaux et les loue à des chauffeurs qui dirigent chacun leur propre entreprise. Les courses sont effectuées et facturées au nom de l''entreprise du chauffeur, donc chaque chauffeur fournit ses documents personnels et ceux de son entreprise. La flotte fournit les véhicules et leurs documents.'),
  ('BUSINESS_FLEET', 'Title', 'FRENCH', 'Flotte d''entreprise'),
  ('BUSINESS_FLEET', 'Description', 'FRENCH', 'La flotte est une entreprise qui possède des véhicules commerciaux et les fait conduire par des chauffeurs pour son compte. Les courses sont facturées au nom de l''entreprise de la flotte, donc la flotte fournit ses documents d''entreprise, fiscaux et bancaires ainsi que les documents des véhicules. Les chauffeurs ne fournissent que leurs documents personnels.'),
  ('NORMAL_FLEET', 'Title', 'FRENCH', 'Flotte'),
  ('NORMAL_FLEET', 'Description', 'FRENCH', 'La flotte possède des véhicules commerciaux et leur attribue des chauffeurs. Aucune entreprise n''intervient, donc les courses ne sont pas facturées au nom d''une entreprise. La flotte fournit les documents des véhicules et les chauffeurs ne fournissent que leurs documents personnels.'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Title', 'FRENCH', 'Flotte de véhicules privés'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Description', 'FRENCH', 'La flotte possède des véhicules privés (non commerciaux) et leur attribue des chauffeurs. Aucune entreprise n''intervient, donc les courses ne sont pas facturées au nom d''une entreprise. La flotte fournit les documents des véhicules et les chauffeurs ne fournissent que leurs documents personnels.'),

  ('RENTAL_FLEET', 'Title', 'ARABIC', 'أسطول تأجير'),
  ('RENTAL_FLEET', 'Description', 'ARABIC', 'يمتلك الأسطول مركبات تجارية ويؤجرها لسائقين يدير كل منهم شركته الخاصة. تُنفَّذ الرحلات وتُفوتَر باسم شركة السائق، لذا يقدّم كل سائق مستنداته الشخصية ومستندات شركته. ويوفّر الأسطول المركبات ومستنداتها.'),
  ('BUSINESS_FLEET', 'Title', 'ARABIC', 'أسطول شركة'),
  ('BUSINESS_FLEET', 'Description', 'ARABIC', 'الأسطول شركة تمتلك مركبات تجارية ويقودها السائقون لحسابها. تُفوتَر الرحلات باسم شركة الأسطول، لذا يقدّم الأسطول مستندات الشركة والضرائب والحساب البنكي إلى جانب مستندات المركبات. ولا يقدّم السائقون سوى مستنداتهم الشخصية.'),
  ('NORMAL_FLEET', 'Title', 'ARABIC', 'أسطول'),
  ('NORMAL_FLEET', 'Description', 'ARABIC', 'يمتلك الأسطول مركبات تجارية ويعيّن لها السائقين. لا توجد شركة، لذا لا تُفوتَر الرحلات باسم شركة. يقدّم الأسطول مستندات المركبات ولا يقدّم السائقون سوى مستنداتهم الشخصية.'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Title', 'ARABIC', 'أسطول مركبات خاصة'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Description', 'ARABIC', 'يمتلك الأسطول مركبات خاصة (غير تجارية) ويعيّن لها السائقين. لا توجد شركة، لذا لا تُفوتَر الرحلات باسم شركة. يقدّم الأسطول مستندات المركبات ولا يقدّم السائقون سوى مستنداتهم الشخصية.'),

  ('RENTAL_FLEET', 'Title', 'SOMALI', 'Fleet kiro'),
  ('RENTAL_FLEET', 'Description', 'SOMALI', 'Fleet-ku wuxuu leeyahay gaadiid ganacsi wuxuuna u kireeyaa darawallo mid walba uu leeyahay shirkad u gaar ah. Safarrada waxaa la wadaa oo biil looga dhigaa shirkadda darawalka, sidaa darteed darawal kastaa wuxuu soo gudbiyaa dukumeentiyadiisa shakhsiga ah iyo kuwa shirkadda. Fleet-ku wuxuu bixiyaa gaadiidka iyo dukumeentiyadooda.'),
  ('BUSINESS_FLEET', 'Title', 'SOMALI', 'Fleet ganacsi'),
  ('BUSINESS_FLEET', 'Description', 'SOMALI', 'Fleet-ku waa shirkad leh gaadiid ganacsi oo darawallo u wadaan. Safarrada biilka waxaa looga dhigaa shirkadda fleet-ka, sidaa darteed fleet-ku wuxuu soo gudbiyaa dukumeentiyada shirkadda, canshuurta iyo bangiga iyo sidoo kale dukumeentiyada gaadiidka. Darawalladu waxay soo gudbiyaan oo keliya dukumeentiyada shakhsiga ah.'),
  ('NORMAL_FLEET', 'Title', 'SOMALI', 'Fleet'),
  ('NORMAL_FLEET', 'Description', 'SOMALI', 'Fleet-ku wuxuu leeyahay gaadiid ganacsi wuxuuna u qoondeeyaa darawallo. Shirkad kuma lug leh, sidaa darteed safarrada biil looguma dhigo shirkad. Fleet-ku wuxuu soo gudbiyaa dukumeentiyada gaadiidka, darawalladuna waxay soo gudbiyaan oo keliya dukumeentiyada shakhsiga ah.'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Title', 'SOMALI', 'Fleet gaadiid gaar ah'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Description', 'SOMALI', 'Fleet-ku wuxuu leeyahay gaadiid gaar ah (aan ganacsi ahayn) wuxuuna u qoondeeyaa darawallo. Shirkad kuma lug leh, sidaa darteed safarrada biil looguma dhigo shirkad. Fleet-ku wuxuu soo gudbiyaa dukumeentiyada gaadiidka, darawalladuna waxay soo gudbiyaan oo keliya dukumeentiyada shakhsiga ah.'),

  ('RENTAL_FLEET', 'Title', 'HINDI', 'रेंटल फ्लीट'),
  ('RENTAL_FLEET', 'Description', 'HINDI', 'फ्लीट के पास कमर्शियल वाहन होते हैं और वह उन्हें ऐसे ड्राइवरों को किराए पर देता है जिनकी अपनी-अपनी कंपनी है। राइड्स ड्राइवर की कंपनी के नाम पर चलाई और बिल की जाती हैं, इसलिए हर ड्राइवर अपने व्यक्तिगत और कंपनी के दस्तावेज़ जमा करता है। वाहन और उनके दस्तावेज़ फ्लीट देता है।'),
  ('BUSINESS_FLEET', 'Title', 'HINDI', 'बिज़नेस फ्लीट'),
  ('BUSINESS_FLEET', 'Description', 'HINDI', 'फ्लीट एक कंपनी है जिसके पास कमर्शियल वाहन हैं और ड्राइवर उसके लिए उन्हें चलाते हैं। राइड्स फ्लीट की कंपनी के नाम पर बिल की जाती हैं, इसलिए फ्लीट अपनी कंपनी, टैक्स और बैंक के दस्तावेज़ वाहन के दस्तावेज़ों के साथ जमा करता है। ड्राइवर केवल व्यक्तिगत दस्तावेज़ जमा करते हैं।'),
  ('NORMAL_FLEET', 'Title', 'HINDI', 'फ्लीट'),
  ('NORMAL_FLEET', 'Description', 'HINDI', 'फ्लीट के पास कमर्शियल वाहन होते हैं और वह उन पर ड्राइवर नियुक्त करता है। इसमें कोई कंपनी शामिल नहीं है, इसलिए राइड्स किसी कंपनी के नाम पर बिल नहीं की जातीं। फ्लीट वाहन के दस्तावेज़ जमा करता है और ड्राइवर केवल व्यक्तिगत दस्तावेज़ जमा करते हैं।'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Title', 'HINDI', 'प्राइवेट वाहन फ्लीट'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Description', 'HINDI', 'फ्लीट के पास प्राइवेट (गैर-कमर्शियल) वाहन होते हैं और वह उन पर ड्राइवर नियुक्त करता है। इसमें कोई कंपनी शामिल नहीं है, इसलिए राइड्स किसी कंपनी के नाम पर बिल नहीं की जातीं। फ्लीट वाहन के दस्तावेज़ जमा करता है और ड्राइवर केवल व्यक्तिगत दस्तावेज़ जमा करते हैं।'),

  ('RENTAL_FLEET', 'Title', 'KANNADA', 'ಬಾಡಿಗೆ ಫ್ಲೀಟ್'),
  ('RENTAL_FLEET', 'Description', 'KANNADA', 'ಫ್ಲೀಟ್ ವಾಣಿಜ್ಯ ವಾಹನಗಳನ್ನು ಹೊಂದಿದ್ದು, ಪ್ರತಿಯೊಬ್ಬರೂ ತಮ್ಮದೇ ಕಂಪನಿ ನಡೆಸುವ ಚಾಲಕರಿಗೆ ಅವುಗಳನ್ನು ಬಾಡಿಗೆಗೆ ನೀಡುತ್ತದೆ. ರೈಡ್‌ಗಳನ್ನು ಚಾಲಕರ ಕಂಪನಿಯ ಹೆಸರಿನಲ್ಲಿ ಓಡಿಸಿ ಬಿಲ್ ಮಾಡಲಾಗುತ್ತದೆ, ಆದ್ದರಿಂದ ಪ್ರತಿಯೊಬ್ಬ ಚಾಲಕರೂ ವೈಯಕ್ತಿಕ ಮತ್ತು ಕಂಪನಿ ದಾಖಲೆಗಳನ್ನು ಸಲ್ಲಿಸುತ್ತಾರೆ. ವಾಹನಗಳು ಮತ್ತು ಅವುಗಳ ದಾಖಲೆಗಳನ್ನು ಫ್ಲೀಟ್ ಒದಗಿಸುತ್ತದೆ.'),
  ('BUSINESS_FLEET', 'Title', 'KANNADA', 'ಬಿಸಿನೆಸ್ ಫ್ಲೀಟ್'),
  ('BUSINESS_FLEET', 'Description', 'KANNADA', 'ಫ್ಲೀಟ್ ವಾಣಿಜ್ಯ ವಾಹನಗಳನ್ನು ಹೊಂದಿರುವ ಕಂಪನಿಯಾಗಿದ್ದು, ಚಾಲಕರು ಅದರ ಪರವಾಗಿ ಅವುಗಳನ್ನು ಓಡಿಸುತ್ತಾರೆ. ರೈಡ್‌ಗಳನ್ನು ಫ್ಲೀಟ್‌ನ ಕಂಪನಿಯ ಹೆಸರಿನಲ್ಲಿ ಬಿಲ್ ಮಾಡಲಾಗುತ್ತದೆ, ಆದ್ದರಿಂದ ಫ್ಲೀಟ್ ತನ್ನ ಕಂಪನಿ, ತೆರಿಗೆ ಮತ್ತು ಬ್ಯಾಂಕ್ ದಾಖಲೆಗಳನ್ನು ವಾಹನ ದಾಖಲೆಗಳೊಂದಿಗೆ ಸಲ್ಲಿಸುತ್ತದೆ. ಚಾಲಕರು ವೈಯಕ್ತಿಕ ದಾಖಲೆಗಳನ್ನು ಮಾತ್ರ ಸಲ್ಲಿಸುತ್ತಾರೆ.'),
  ('NORMAL_FLEET', 'Title', 'KANNADA', 'ಫ್ಲೀಟ್'),
  ('NORMAL_FLEET', 'Description', 'KANNADA', 'ಫ್ಲೀಟ್ ವಾಣಿಜ್ಯ ವಾಹನಗಳನ್ನು ಹೊಂದಿದ್ದು ಅವುಗಳಿಗೆ ಚಾಲಕರನ್ನು ನಿಯೋಜಿಸುತ್ತದೆ. ಯಾವುದೇ ಕಂಪನಿ ಒಳಗೊಂಡಿಲ್ಲ, ಆದ್ದರಿಂದ ರೈಡ್‌ಗಳನ್ನು ಕಂಪನಿಯ ಹೆಸರಿನಲ್ಲಿ ಬಿಲ್ ಮಾಡಲಾಗುವುದಿಲ್ಲ. ಫ್ಲೀಟ್ ವಾಹನ ದಾಖಲೆಗಳನ್ನು ಸಲ್ಲಿಸುತ್ತದೆ ಮತ್ತು ಚಾಲಕರು ವೈಯಕ್ತಿಕ ದಾಖಲೆಗಳನ್ನು ಮಾತ್ರ ಸಲ್ಲಿಸುತ್ತಾರೆ.'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Title', 'KANNADA', 'ಖಾಸಗಿ ವಾಹನ ಫ್ಲೀಟ್'),
  ('NORMAL_PRIVATE_VEHICLE_FLEET', 'Description', 'KANNADA', 'ಫ್ಲೀಟ್ ಖಾಸಗಿ (ವಾಣಿಜ್ಯೇತರ) ವಾಹನಗಳನ್ನು ಹೊಂದಿದ್ದು ಅವುಗಳಿಗೆ ಚಾಲಕರನ್ನು ನಿಯೋಜಿಸುತ್ತದೆ. ಯಾವುದೇ ಕಂಪನಿ ಒಳಗೊಂಡಿಲ್ಲ, ಆದ್ದರಿಂದ ರೈಡ್‌ಗಳನ್ನು ಕಂಪನಿಯ ಹೆಸರಿನಲ್ಲಿ ಬಿಲ್ ಮಾಡಲಾಗುವುದಿಲ್ಲ. ಫ್ಲೀಟ್ ವಾಹನ ದಾಖಲೆಗಳನ್ನು ಸಲ್ಲಿಸುತ್ತದೆ ಮತ್ತು ಚಾಲಕರು ವೈಯಕ್ತಿಕ ದಾಖಲೆಗಳನ್ನು ಮಾತ್ರ ಸಲ್ಲಿಸುತ್ತಾರೆ.')
  ) AS t(fleet_type, field, language, message)
 WHERE NOT EXISTS (
         SELECT 1 FROM atlas_driver_offer_bpp.translations existing
          WHERE existing.merchant_operating_city_id IS NULL
            AND existing.message_key = 'FleetType.' || t.field || '.' || t.fleet_type
            AND existing.language = t.language);
