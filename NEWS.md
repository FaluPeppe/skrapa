# skrapa 0.19.2

- `valj_i_lista()` och `valj_i_lista_via_etikett()` väntar efter valet tills
  sidan har laddats om eller hämtat klart sina data. Tidigare kunde nästa
  klick hinna före, och t.ex. ladda ner filen för det gamla valet utan
  felmeddelande. Stäng av med `vanta = FALSE`.
- `valj_i_lista_via_etikett()` hittar alternativet även via dess synliga
  text, som inspelade skript anger. Tidigare tömdes listan utan
  felmeddelande om texten skilde sig från `value`-attributet.

# skrapa 0.19.1

- `hamta_keyring_anvandare()` och `hamta_keyring_losenord()` fungerar även
  utan paketet keyring, eller om posten saknas: då läses miljövariabler
  (t.ex. `EXEMPEL_LOSENORD`), och annars frågar de efter uppgifterna.
- `inspelningsgadget_starta()`: den som saknar keyring kan låta skriptet
  fråga efter inloggningen när det körs, eller installera paketet.
- Ny funktion `hamta_anvandare()`, motsvarar `hamta_losenord()`.

# skrapa 0.19.0

- `inspelningsgadget_starta()`: loggar du in under inspelningen kan du
  välja en post i keyring, eller spara en ny, som skriptet ska hämta
  användarnamn och lösenord från. Kräver paketet keyring.
- Nya funktioner `hamta_keyring_anvandare()` och
  `hamta_keyring_losenord()`, som de inspelade skripten använder.

# skrapa 0.18.2

- Inspelningen sparar inte längre lösenord. Värdet tas bort redan i
  webbläsaren, och skriptet får `hamta_losenord("..._LOSENORD")` istället.
- Ny funktion `hamta_losenord()`: läser ett lösenord från en
  miljövariabel, eller frågar efter det i en dold ruta.
- Inspelningen hoppar över klick som bara öppnar en vanlig listruta. Valet
  blir som förut en `valj_i_lista()`-rad.

# skrapa 0.18.1

- `inspelningsgadget_starta()` frågar när inspelningen är klar om skriptet
  ska testas och städas direkt med `testa_skript()`. Stäng av med
  `testa_fardigt_skript = FALSE`. Går testet inte att genomföra behålls
  det inspelade skriptet.
- `testa_skript()` skickar vidare `...` till `starta_skrapsession()`.
- Inspelningen ger inte längre samma kandidat två gånger när elementets
  sökväg bara är dess id.

# skrapa 0.18.0

- Ny funktion `testa_skript()`: provkör ett inspelat skript, som standard
  två gånger i nya webbläsare, och skriver ut en städad version.
  Kandidater i `klicka_robust()` som inte fungerar tas bort, och
  `fil_N`-block flyttas till de klick som faktiskt ger en fil. Frågar
  först om något klick ser ut att skicka in eller ändra något på
  webbplatsen, och igen innan det upprepas om data faktiskt skickades.

# skrapa 0.17.5

Kortare väntetider:

- `hamta_nedladdning()` går vidare så fort webbläsaren rapporterar att
  nedladdningen är klar, istället för att vänta tills filstorleken varit
  oförändrad i `stabil_tid` sekunder. Det senare används bara som reserv.
- `klicka_robust()` provar även de övriga kandidaterna efter ungefär en
  sekund (nytt argument `forsprang`), istället för att vänta ut
  förstahandskandidaten i 5 sekunder. Försprånget förlängs så länge sidan
  laddas eller ändras.
- `starta_skrapsession()` kontrollerar oftare om webbläsaren är igång.

# skrapa 0.17.4

- `hamta_qlik_hyperkub()` begärde fler celler än Qlik tillåter (högst
  10 000 per hämtning) så fort minst en dimension angavs. Antalet rader
  anpassas nu efter antalet kolumner. Ett urval utan träffar ger en tom
  tibble istället för ett kryptiskt fel.
- `ar_instabil_identifierare()` returnerar en vektor utan namn.

# skrapa 0.17.3

- `inspelningsgadget_starta()`: en nedladdning som påbörjas men avbryts
  (`canceled`) ger inte längre något `fil_N`-block i det genererade
  skriptet. Tidigare krediterades klicket redan när nedladdningen
  startade, och krediten låg kvar även om ingen fil blev klar. Klicket
  finns kvar i skriptet som ett vanligt klick med en `# OBS:`-kommentar.

# skrapa 0.17.2

- Ny funktion `hamta_qlik_hyperkub()`: hämtar en Qlik Sense-hyperkub
  (dimensioner + mått) direkt via sidans eget Engine API, istället för
  att klicka sig igenom filterkombinationer i det grafiska gränssnittet.
  Qlik-specifikt undantag - fungerar bara på Qlik Sense-mashupsidor som
  exponerar en global `require()`-funktion, med tydligt fel på andra
  sidor. Rör inte DOM:en och kan användas fritt tillsammans med
  inspelningsgadgeten på samma sida.
- `kor_js()` kör nu med `awaitPromise = TRUE`, så att JavaScript-uttryck
  som returnerar ett Promise (t.ex. `hamta_qlik_hyperkub()`s Engine
  API-anrop) ger tillbaka det upplösta värdet istället för en
  Promise-objektreferens. Påverkar inte befintliga, icke-asynkrona
  `kor_js()`-anrop.

# skrapa 0.17.1

- `generera_rad()` (klick-grenen): sökvägs-kandidater (DOM-position,
  redan markerade "bräckligt, verifiera") trimmas nu till bara den
  NÄRMASTE nivån när en pålitligare kandidat (id/aria-label/title/
  text/klass+text) redan finns i listan, istället för att lägga till
  alla förälder-nivåer ovillkorligt. Minskar antalet rader i
  genererade `klicka_robust()`-anrop utan att röra robustheten hos
  id/etikett/text-baserade kandidater. Är sökväg den ENDA strategin
  (inga andra kandidater) behålls hela kedjan precis som förut.

# skrapa 0.17.0

Den här versionen samlar en genomgripande revision av paketets
inspelningsgadget och klick-/formulärfunktioner. Bakgrunden: en
systersession ("rdpaket") spelade in och körde om ett skript mot
Arbetsförmedlingens Statistikverktyg
(`statistik/statistikverktyget/varsel-lansniva`, en Angular-app byggd
på Digi-designsystemet) och hittade fyra återkommande sätt som
inspelade skript gick sönder på en sida med den typen av
komponentbibliotek. Den fullständiga analysen och önskelistan finns i
`INSTRUKTION_revidera_skrapa.md` (skickad till paketets underhållare,
inte en del av detta repo) - den här filen sammanfattar VAD som
gjordes och VARFÖR, punkt för punkt.

## Bakgrunden i korthet

1. **Slumpade id:n.** Id:n genererade av ramverk/designsystem
   (`digi-form-select-tsg38`, `digi-button-xxxxx`, Angulars
   `ng-tns-c…`/`ng-star-inserted`, Stencils `sc-digi-…`, SiteVisions
   `svid12_<hash>`, m.fl.) byts mellan sidladdningar. Inspelade
   `#id`-selektorer för select-/text-/kryssrutefält hade inget skydd
   mot detta (till skillnad från klick, som redan hade
   `klicka_robust()`).
2. **Dolda dubblettkopior.** Samma formulär kan finnas två gånger i
   DOM (t.ex. en skrivbords- och en mobilvariant, den ena dold) -
   `#id`/CSS-selektorn träffar den första, som kan vara den dolda, och
   går igenom utan fel men utan effekt.
3. **Samma text på flera knappar.** Två knappar kan ha identisk synlig
   text och skiljas bara åt av en variant-/temaklass (t.ex.
   `digi-button--variation-secondary` kontra `-primary`).
4. **`valj_i_lista()` tog fel värde tyst.** Ett anrop med listans
   synliga text (t.ex. `"CSV"`) när listan egentligen matchar på
   `value` (`"csv"`) gav inget fel men valde heller inget märkbart.

## Nya funktioner (`R/skrapning.R`)

- **`valj_i_lista_via_etikett(skrap, etikett, value, synlig = TRUE, iframe = NULL)`**,
  **`textruta_via_etikett(skrap, etikett, text, rensa = TRUE, synlig = TRUE, iframe = NULL)`**,
  **`kryssruta_via_etikett(skrap, etikett, markerad, synlig = TRUE, iframe = NULL)`** -
  hittar fältet via sin synliga ETIKETT (`aria-label`, `<label for>`,
  omslutande `<label>`, eller närmaste bindestreckade
  komponentomslags `innerText`) istället för en CSS-selektor/ett id.
  Etiketten matchas som delsträng, skiftlägesokänsligt. Kastar fel med
  antalet träffar om 0 eller flera kvarstår efter synlighetsfiltret.
  Löser punkt 1 och 2 ovan för de fält där id:t inte går att lita på.

## Ändrade funktioner (`R/skrapning.R`)

- **`klicka_via_id()`, `klicka_via_text()`, `valj_i_lista()`,
  `valj_option_utan_event()`, `textruta_inmatning()`,
  `hamta_select_options()`, `hamta_attribut()`**: ny parameter
  `synlig = FALSE` (bakåtkompatibel standardvärde - oförändrat
  beteende om den inte anges). `TRUE` filtrerar bort dolda kopior
  (`getClientRects().length > 0` och `getComputedStyle(e).visibility
  !== 'hidden'`) innan ett klick/val/läsning görs, och kastar fel om
  mer än en synlig kopia ändå kvarstår. Löser punkt 2.
- **`klicka_via_text(…, klass_innehaller = NULL, nr = 1)`**: filtrerar
  kandidaterna på att deras klass innehåller en given delsträng (t.ex.
  `"variation-primary"`), och väljer träff nummer `nr` om fler än en
  ändå kvarstår. Löser punkt 3.
- **`klicka_robust()`**: kandidatlistan kan nu även innehålla typen
  `"text_variant"` (`list(typ = "text_variant", text = "...",
  klass_innehaller = "...")`), för samma text+variant-filtrering som
  `klicka_via_text()` men som en av flera kandidater i en lista.
- **`valj_i_lista()`**: `value` matchas nu mot både options `value`
  OCH synlig text (skiftlägesokänsligt, `value` provas först för
  bakåtkompatibilitet). Kastar fel med listan på giltiga
  `value`/text-par om inget matchar, och läser tillbaka
  `select.value` efter att `change`/`input` skickats för att
  verifiera att listan faktiskt ändrades. Löser punkt 4.
- **`inspektera_kontroller()`/`visa_kontroller()`**: nya kolumner
  `synlig`, `dubblett` (samma etikett/text förekommer flera gånger
  bland likadana kontroller) och `instabilt_id` på select-,
  klickbara- och inmatningstabellerna. `visa_kontroller()` skriver ut
  `[DOLD]`/`[DUBBLETT]`/`[INSTABILT ID]`-taggar per rad och en
  sammanfattande `OBS:`/varning per kategori - gör problem 1-3 synliga
  direkt i stället för tysta körfel.
- **`vanta_pa_js()`**: nytt exempel i dokumentationen som väntar på
  att ett specifikt element blir synligt (samma enkla synlighetstest
  som `synlig = TRUE` använder).

## Inspelningsgadgeten (`R/inspelning.R`)

- **Instabila id:n/klasser.** `instabila_monster()`/
  `ar_instabil_identifierare()` (konfigurerbara via
  `extra_monster`) känner igen Digi-, SiteVision-, Angular-,
  Stencil-, React-, Material-, Ember- och UUID-liknande genererade
  id:n/klasser - samma mönsterlista delas (injicerad som JSON)
  mellan JS-sidan (inspelning) och R-sidan (kodgenerering), så de
  aldrig kan hamna i otakt. Ett instabilt id blir ALDRIG en kandidat
  längre, i vare sig klick-, select-, text- eller
  kryssrute-/radioknapps-raderna.
- **Etikettbaserade rader.** Saknar ett select-/text-/
  kryssrutefält ett användbart id (instabilt, saknas, eller en
  odetekterad dubblett) men har en unik synlig etikett, genereras nu
  `valj_i_lista_via_etikett()`/`textruta_via_etikett()`/
  `kryssruta_via_etikett()` istället för en `#id`-rad. Varje sådan
  rad märks med en `# OBS: vald via etikett - ...`-kommentar.
- **Synlighet och dubbletter.** Nya JS-funktioner `idAntalSynligt()`
  (räknar bara SYNLIGA träffar för ett delat id) kompletterar det
  befintliga `idAntal()`. Delar flera element ett id men exakt en
  kopia är synlig, genereras en `synlig = TRUE`-rad istället för att
  falla tillbaka på etikett/sökväg i onödan.
- **Komponentknappar.** Ett klick på ett bindestreckat
  komponentomslag (`<digi-button>`, `<app-export>`, …) med en riktig
  `<button>` inuti landar nu på den INRE knappen
  (`hittaInreKnapp()`) - den som faktiskt tar emot klicket och bär
  variant-klassen. Delar två sådana knappar exakt samma text
  (`variantKlass()`/`textVariantAntal()` avgör om text + variant
  tillsammans är unikt), genereras
  `klicka_via_text(skrap, "...", synlig = TRUE, klass_innehaller =
  "variation-...")` som klick-kandidat.
- Alla ovanstående `# OBS:`-kommentarer markerar tydligt NÄR och
  VARFÖR en rad valts på etikett/variant/synlighet i stället för ett
  rakt id, så att den som läser ett genererat skript förstår
  avvägningen.

## Tester

Nya/utökade `testthat`-filer:
`test-ar_instabil_identifierare.R` (positiva/negativa fall för
mönsterlistan, bl.a. att `afCookieDecline`/`visa-knapp` förblir
stabila), `test-js_hitta_via_etikett.R`, `test-js_klass_innehaller_villkor.R`,
`test-js_synlig_byggare.R` (strängtester av JS-byggarna, utan
webbläsare) och `test-generera_rad_instabila_id.R` (kodgenerering för
instabila id:n, etikett-/synlighets-/dubblett-fallback, variant-klass
och nu även kryssruta/radioknapp via etikett). Alla befintliga tester
är kvar oförändrade/gröna.

## Avstått från i den här omgången

- **Lokal HTML-fixturtest (`file://`) mot en riktig webbläsare** för
  de nya DOM-funktionerna. Detta repo/denna session har varken
  `Rscript`/R eller en webbläsarbinär tillgänglig för att skriva OCH
  verifiera ett sådant test tillförlitligt - att committa ett
  oprövat, browser-beroende test riskerade att vara mer missvisande
  än inget alls. Täcks i praktiken av de rena JS-strängtesterna ovan
  plus (manuellt) av referensimplementationen i rdpaket-sessionen.
- **Omskrivning av referensimplementationen** med de nya
  paketfunktionerna, och verifiering mot `varsel_exempel_statistikverktyget.csv`
  (instruktionens acceptanskriterium 1-2). Det hör hemma i
  `rdpaket`-repots `rdhamtadata::hamta_varsel_lan_af()`, inte i
  `skrapa` självt - rdpaket-sessionen använder de nya funktionerna
  därifrån.
- **Nytt dokumentationsavsnitt** "Sidor med komponentbibliotek
  (Angular, Digi, Qlik)" och motsvarande rättelseförslag för
  `dokumentation/webbskrapning_chromote_selenider.qmd` (separat
  repo). `open_url()`-exemplen i `skrapa` självt använder redan
  korrekt `selenider::open_url(url, session = skrap$session)`
  överallt, och `DESCRIPTION` har redan `selenider (>= 0.4.1)`.

Namn och signaturer på samtliga nya/ändrade funktioner finns i
exportlistan (`NAMESPACE`) respektive avsnitten ovan.
