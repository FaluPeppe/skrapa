#' Spela in klick/formulärval i en skrapsession och generera R-kod
#'
#' Bygger vidare på funktionerna i skrapning.R (samma paket). Tanken:
#'   1. injicera_inspelning() lägger en global JS-lyssnare i sidan som
#'      fångar klick och select/input-ändringar, sparat i sessionStorage.
#'   2. lasa_av_inspelning() läser av (och tömmer) loggen från R.
#'   3. generera_skript() översätter de inspelade händelserna till anrop
#'      mot klicka_via_id() / klicka_via_klass_och_text() / klicka_via_text()
#'      / selenider::elem_select() / kor_js()-fallback.
#'   4. inspelningsgadget_starta() är ett litet Shiny-gadget (miniUI) som körs
#'      LOKALT (inte deployat) och visar en enkel kontrollpanel bredvid det
#'      synliga Edge-fönstret: Starta, Stoppa, Visa/kopiera genererad kod.
#'
#' Utvecklarverktyg - shiny/miniUI/dplyr/tibble/purrr ligger i Suggests,
#' inte Imports, eftersom vanliga skrapskript (som bara använder
#' funktionerna i skrapning.R) inte ska behöva dra in dem.
#' @keywords internal
"_PACKAGE"

# dplyr::select() i inspelningsgadget_starta()s renderTable() refererar till
# kolumnnamn (hantelse, tag, id, ...) som bara finns i data-argumentet vid
# körning, inte i paketets namnrymd - utan den här skulle R CMD check tro
# att det är odefinierade globala variabler.
utils::globalVariables(c(
  "hantelse", "tag", "id", "klass", "text", "vald_text", "varde",
  "iframe", "sokvag", "aria_label", "etikett", "title"
))

# --- 0. Städa policy-styrda extra-flikar ------------------------------------

#' Stäng alla flikar utom den skrapsessionen faktiskt använder
#'
#' Edge öppnar ofta en policy-styrd startsida (t.ex. ett intranät) som en
#' egen flik vid start, utöver den flik chromote/selenider skapar åt sig
#' själv för skrapsessionen - även med en tom, temporär profil, eftersom
#' den typen av policy oftast är maskinbunden snarare än profilbunden.
#' Den här stänger allt utom vår egen flik.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @return Inget (osynligt TRUE).
#' @export
stang_extra_flikar <- function(skrap) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  egen_id <- skrap$session$driver$Target$getTargetInfo()$targetInfo$targetId
  alla <- skrap$session$driver$Target$getTargets()$targetInfos
  sidor <- Filter(function(t) identical(t$type, "page"), alla)
  
  for (t in sidor) {
    if (!identical(t$targetId, egen_id)) {
      skrap$session$driver$Target$closeTarget(targetId = t$targetId)
    }
  }
  invisible(TRUE)
}

# --- 0b. Instabilitetsklassificerare för id:n/klasser ----------------------

#' Standardmönster för instabila (ramverksgenererade) id:n och klasser (internt)
#'
#' Många komponentbibliotek/ramverk genererar id:n och klasser som ÄR
#' unika på sidan vid ett givet tillfälle - och därför klarar sig förbi
#' paketets egna unikhetskontroller (`idAntal()` m.fl. i
#' `injicera_inspelning()`s JS) - men som INTE är stabila mellan
#' sidladdningar, eftersom de innehåller ett löpnummer/en hash som byts
#' ut varje gång sidan byggs om. Upptäckt i praktiken mot flera olika
#' sidor under den här konversationen: Qlik-baserade löpnummer-id:n
#' (`dvp_clickaction_links_14`, som blev `_15`/`_30` vid senare
#' laddningar), SiteVisions `svid<hash>_<hash>`, och Arbetsförmedlingens
#' Digi-designsystem (`digi-form-select-tsg38`, som blev `hk4hd`/`5byom`
#' vid senare laddningar). Ett id/en klass som matchar något av de här
#' mönstren används därför ALDRIG som egen kandidat (se
#' `ar_instabil_identifierare()`) - varken i `generera_rad()` (R) eller i
#' `sokvag()`s ankarklättring (den injicerade JS:en, som får EXAKT samma
#' mönsterlista genom att den serialiseras till JSON och klistras in i
#' mallen i `injicera_inspelning()` - JS- och R-sidan kan då aldrig hamna
#' i otakt med varandra).
#'
#' Listan är en "best effort" - den kan aldrig bli uttömmande, eftersom
#' nya ramverk/namngivningsmönster ständigt tillkommer. Lägg till fler
#' mönster via `extra_monster` i `ar_instabil_identifierare()` om en viss
#' sida behöver det, snarare än att anta att listan nedan täcker allt.
#'
#' @return En namngiven teckenvektor med reguljära uttryck (PCRE/ECMAScript-
#'   kompatibla - samma mönster används rakt av i JS, se ovan).
#' @keywords internal
instabila_monster <- function() {
  c(
    digi             = "^digi-[a-z-]+-[a-z0-9]{4,6}$",
    sitevision       = "^svid\\d+_",
    angular_kapsling  = "^ng-tns-c\\d+-\\d+$",
    angular_tillstand = "^ng-(star-inserted|untouched|touched|pristine|dirty|valid|invalid|pending)$",
    stencil          = "^sc-[a-z][a-z0-9-]*-[a-z0-9]{6,8}(-s)?$",
    react_useid      = "^:r[0-9a-z]+:$",
    material         = "^mat-[a-z-]+-\\d+$",
    ember            = "^ember\\d+$",
    uuid             = "^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}(-\\d+)?$",
    svelte           = "^svelte-[a-z0-9]+$"
  )
}

#' Avgör om ett id eller en CSS-klass sannolikt är genererad/instabil (internt)
#'
#' Se `instabila_monster()` för bakgrund och exempel. OBS: tar EN
#' identifierare i taget - ett `class="a b c"`-attributs flera klasser
#' måste delas upp (t.ex. `strsplit(klass, "\\s+")`) innan varje del
#' prövas för sig, annars matchar inget av de ankrade mönstren
#' (`^...$`) den sammansatta strängen.
#'
#' @param x En teckenvektor med id:n/klassnamn att pröva.
#' @param extra_monster Valfria ytterligare reguljära uttryck (teckenvektor,
#'   PCRE) utöver standardlistan i `instabila_monster()` - t.ex. för ett
#'   ramverk eller en namngivningskonvention som inte redan täcks.
#'   Läggs TILL standardlistan, ersätter den inte.
#' @return En logisk vektor, samma längd som `x`.
#' @keywords internal
ar_instabil_identifierare <- function(x, extra_monster = NULL) {
  monster <- c(instabila_monster(), extra_monster)
  vapply(x, function(v) {
    if (is.na(v) || !nzchar(v)) return(FALSE)
    any(vapply(monster, function(m) grepl(m, v, perl = TRUE), logical(1)))
  }, logical(1), USE.NAMES = FALSE)
}

# --- 1. Injicera inspelnings-JS --------------------------------------------

#' Starta inspelning av klick och formulärändringar på aktuell sida
#'
#' Sparar till `sessionStorage` (nyckel `__skrap_inspelning__`) - INTE en
#' vanlig JS-variabel, eftersom en sådan nollställs direkt av en riktig
#' sidnavigering (till skillnad från t.ex. en overlay som bara stängs).
#' `sessionStorage` bevaras av webbläsaren över navigeringar inom samma
#' origin, vilket är avgörande för att inte tappa just den händelse som
#' triggar sidladdningen (annars hinner R:s nästa avläsning nästan aldrig
#' före navigeringen). Lägger event-lyssnare (capture-fas, så vi fångar
#' händelsen innan sidans egen kod ev. stoppar den) för `click` (alla
#' element, inte bara a/button/input - se nedan) och `change` på
#' select/input - i BÅDE huvuddokumentet och alla same-origin-iframes på sidan (en nivå
#' djupt; nästlade iframes-i-iframes stöds inte i det här utkastet, precis
#' som bygg_dokument_js() i grunden). Cross-origin-iframes hoppas tyst
#' över (kan inte nås av säkerhetsskäl - samma begränsning som resten av
#' func_webbskrapning.R).
#'
#' Varje händelse taggas med `iframe`: NULL om den skedde i huvuddokumentet,
#' annars en CSS-selektor för iframen (id om den har ett, annars
#' `iframe:nth-of-type(n)`) - samma format som `iframe`-argumentet till
#' klicka_via_id()/klicka_via_text() m.fl.
#'
#' Idempotent - körs den om (t.ex. vid varje pollning) nollställs bara
#' lyssnarna, arrayen behålls. Bör köras om efter varje navigering/reload,
#' eftersom webbläsarens JS-kontext (och därmed lyssnarna) då nollställs.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @return Inget (osynligt TRUE).
#' @export
injicera_inspelning <- function(skrap) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")
  
  # Mallen används både i huvuddokumentet och (via eval i varje iframes
  # egna window) i same-origin-iframes. %IFRAME_SEL% ersätts vid körning
  # (i JS, inte via R:s sprintf) med antingen "null" eller en JSON-sträng
  # med iframens CSS-selektor.
  mall <- "
    (function() {
      var LAGERNYCKEL = '__skrap_inspelning__';
      var iframeSel = %IFRAME_SEL%;

      // Avgör om ett id eller en klass sannolikt ar genererat av ett
      // ramverk/komponentbibliotek (Angular/Digi, React, Stencil, Ember,
      // SiteVision m.fl.) och därför INTE pålitligt stabilt mellan
      // sidladdningar, även om det rakar vara UNIKT just nu (se
      // ar_instabil_identifierare()/instabila_monster() i R-koden - samma
      // monsterlista anvands har, injicerad som JSON, sa JS- och R-sidan
      // aldrig kan hamna i otakt med varandra).
      function arInstabilIdentifierare(v) {
        if (!v) return false;
        var monster = %INSTABIL_MONSTER%;
        for (var i = 0; i < monster.length; i++) {
          if (new RegExp(monster[i]).test(v)) return true;
        }
        return false;
      }

      // Skriver till sessionStorage istället för en vanlig JS-variabel -
      // en JS-variabel (t.ex. window.top.NAGOT) lever bara så länge sidans
      // JS-kontext gör, och en riktig navigering (klick på en meny/länk,
      // till skillnad från en overlay som bara stängs) nollställer den
      // OMEDELBART - ofta innan R:s nästa kor_js()-anrop hunnit läsa av
      // vad som hann sparas. sessionStorage är garanterat bevarad över
      // navigeringar inom samma origin (webbläsarspec), så det är enda
      // sättet att inte tappa just den händelse som triggar en sidladdning.
      function spara(handelse) {
        try {
          var data = JSON.parse(sessionStorage.getItem(LAGERNYCKEL) || '[]');
          data.push(handelse);
          sessionStorage.setItem(LAGERNYCKEL, JSON.stringify(data));
        } catch (e) { /* t.ex. sessionStorage otillgängligt i sandboxad iframe */ }
      }

      // Bygger en CSS-sökväg baserad på elementets position i DOM-trädet
      // (t.ex. '#innehall > div:nth-of-type(2) > button:nth-of-type(1)'),
      // som sista utväg för element utan id/klass/text att pålitligt matcha
      // på. Klättrar uppåt och samlar EN kandidat per FÖRÄLDER som har ett
      // id - istället för att stanna vid den FÖRSTA (narmast, kortast)
      // sådana föräldern, fortsätter klättringen hela vägen till <body>,
      // eftersom en förälders id kan vara unikt vid inspelningstillfället
      // (idAntal() <= 1) utan att för den skull vara STABILT - sett på en
      // Qlik-baserad sida där en rads id var ett löpnummer som bytte sig
      // vid varje omritning av tabellen, medan en högre upp liggande
      // behållare hade ett äkta, varaktigt UUID-baserat id. Kandidaterna
      // returneras newline-separerade, från närmast/kortast (men
      // eventuellt instabil) till längst bort/längst (men mer varaktig) -
      // generera_rad() provar dem i just den ordningen via klicka_robust(),
      // så en instabil närmaste kandidat INTE längre gör hela klicket
      // omöjligt att återskapa, bara mindre föredraget (det trimmas bort
      // av sig själv om det alltid är en senare kandidat som vinner, se
      // klicka_robust()). Hittas inget id alls blir det (precis som innan)
      // en ensam body-ankrad kandidat.
      // OBS: litar bara på en förälders id som ankare om idAntal() (se
      // nedan) bekräftar att det faktiskt är unikt på sidan - annars
      // klättras det förbi (precis som om elementet saknade id) och nästa
      // förälder prövas istället. Utan den kontrollen skulle DOM-sökvägen
      // - sista utvägen när inget annat går att lita på - kunna ärva
      // EXAKT samma falska trygghet som id-kandidaten redan sorterats bort
      // för (se generera_rad()), och bli lika missvisande. Samma sak för
      // arInstabilIdentifierare() - ett id kan mycket väl vara unikt vid
      // inspelningstillfället (t.ex. 'digi-form-select-tsg38') och ändå
      // bytas ut vid nästa sidladdning, så ett sådant ankare klättras
      // förbi precis som ett icke-unikt.
      function sokvag(el) {
        if (!el || el.nodeType !== 1) return '';
        var kandidater = [];
        var delar = [];
        var cur = el;
        while (cur && cur.nodeType === 1 && cur !== document.body) {
          if (cur.id && idAntal(cur.id) <= 1 && !arInstabilIdentifierare(cur.id)) {
            kandidater.push(
              '#' + CSS.escape(cur.id) + (delar.length ? ' > ' + delar.join(' > ') : '')
            );
          }
          var idx = 1, sib = cur;
          while ((sib = sib.previousElementSibling)) {
            if (sib.tagName === cur.tagName) idx++;
          }
          delar.unshift(cur.tagName.toLowerCase() + ':nth-of-type(' + idx + ')');
          cur = cur.parentElement;
        }
        if (kandidater.length === 0) {
          kandidater.push('body > ' + delar.join(' > '));
        }
        return kandidater.join('\\n');
      }

      // Räknar hur många element på sidan som skulle matcha varje möjlig
      // identifierare - avgör vid inspelningstillfället (då hela sidan
      // faktiskt finns i DOM:en) om text ensamt, eller klass+text, räcker
      // för att träffa EXAKT ett element. Görs bara vid själva klicket/
      // ändringen (inte i pollningsloopen), så kostnaden är försumbar.
      function textAntal(text) {
        if (!text) return -1;
        var n = 0;
        document.querySelectorAll(
          'a, button, input, select, textarea, label, div, span, li, td, th, [role]'
        ).forEach(function(e) {
          if ((e.textContent || '').trim() === text) n++;
        });
        return n;
      }
      function klassTextAntal(klass, text, tag) {
        if (!klass || !text || !tag) return -1;
        var forstaKlass = klass.split(/\\s+/)[0];
        var n = 0;
        try {
          document.querySelectorAll(tag + '.' + CSS.escape(forstaKlass)).forEach(function(e) {
            if ((e.textContent || '').trim() === text) n++;
          });
        } catch (err) { return -1; }
        return n;
      }
      // Som textAntal(), men för aria-label - avgörande för ikonknappar
      // (stäng-kryss, pilar, 'tre punkter'-menyer m.fl.) som saknar synlig
      // text helt, men nästan alltid har ett aria-label för skärmläsare.
      // Sådana attribut är i praktiken mycket stabilare än genererade
      // CSS-klasser (som t.ex. Material-UI ofta hashar om mellan builds).
      function ariaAntal(aria) {
        if (!aria) return -1;
        var n = 0;
        try {
          document.querySelectorAll('[aria-label]').forEach(function(e) {
            if (e.getAttribute('aria-label') === aria) n++;
          });
        } catch (err) { return -1; }
        return n;
      }
      // Som ariaAntal(), men för title-attributet - samma idé som
      // aria-label, men vissa ikonknappar (t.ex. ett exportplugin till ett
      // kartbibliotek) exponerar bara en tooltip via title, inte aria-label.
      function titleAntal(title) {
        if (!title) return -1;
        var n = 0;
        try {
          document.querySelectorAll('[title]').forEach(function(e) {
            if (e.getAttribute('title') === title) n++;
          });
        } catch (err) { return -1; }
        return n;
      }
      // HTML-spec kräver att id är unikt per sida, men vissa sidor (bl.a.
      // Försäkringskassans statistikdatabas) bryter mot det - två element
      // kan dela samma id. document.querySelector('#id') träffar då alltid
      // FÖRSTA förekomsten i DOM-ordning, vilket inte nödvändigtvis är det
      // element som faktiskt spelades in/klickades. Räknar därför antalet
      // träffar precis som för aria-label/title, så generera_rad() bara
      // litar på id som ensam, säker identifierare när det faktiskt är
      // unikt - annars faller den tillbaka på text/sökväg istället.
      function idAntal(id) {
        if (!id) return -1;
        var n = 0;
        try {
          document.querySelectorAll('[id]').forEach(function(e) {
            if (e.id === id) n++;
          });
        } catch (err) { return -1; }
        return n;
      }

      // Samma synlighetsdefinition som js_synlig_villkor()/js_hitta_element()
      // i skrapning.R (hallen i synk for hand): getClientRects().length > 0
      // (missar aven position:fixed-element, till skillnad fran offsetParent)
      // och inte explicit visibility: hidden.
      function synligt(e) {
        return e.getClientRects().length > 0 && getComputedStyle(e).visibility !== 'hidden';
      }

      // Som idAntal(), men raknar bara de traffarna som faktiskt ar SYNLIGA
      // just nu. Loser den vanligaste orsaken till att ett id som id_antal
      // visar som en dubblett andå gar att lita pa: en sida med en dold
      // mobil-/skrivbordskopia (eller en dold export-/dialogruta) som delar
      // id med sin synliga motsvarighet - id_antal blir da 2, men
      // id_antal_synligt blir 1, och generera_rad() kan generera en
      // synlig = TRUE-rad som sakert traffar ratt kopia istallet for att ge
      // upp och falla tillbaka pa etikett/sokvag helt i onodan.
      function idAntalSynligt(id) {
        if (!id) return -1;
        var n = 0;
        try {
          document.querySelectorAll('[id]').forEach(function(e) {
            if (e.id === id && synligt(e)) n++;
          });
        } catch (err) { return -1; }
        return n;
      }

      // Komponentbibliotek (Digi/Arbetsförmedlingens designsystem, men även
      // andra Angular-/Stencil-baserade bibliotek) bygger ofta en knapp som
      // ETT eget element (t.ex. <digi-button>) med en riktig <button> inuti,
      // där klick-hanteraren registreras pa den inre knappen och VARIANTEN
      // (primar/sekundar/osv.) kodas som en klass-token DAR, inte pa
      // omslags-elementet. Ett klick kan landa pa omslaget sjalvt (om det har
      // egen padding utanfor sjalva <button>-rektangeln) eller direkt pa
      // knappen - i bada fallen vill vi spela in den RIKTIGA <button>-
      // elementets klass/text, inte omslagets, eftersom det ar den som vid
      // uppspelning faktiskt mottar klicket och bar variant-klassen.
      function hittaInreKnapp(el) {
        if (!el) return el;
        var tag = el.tagName ? el.tagName.toLowerCase() : '';
        if (tag === 'button') return el;
        // Bara omslag med bindestreck i taggnamnet (webbkomponenter, t.ex.
        // digi-button/app-export) raknas som 'omslag att leta vidare i' -
        // en vanlig <div>/<span> som rakar INNEHALLA en knapp langre ner
        // (t.ex. en hel verktygsrad) ska INTE omdirigeras hit, det skulle
        // kunna traffa fel knapp.
        if (tag.indexOf('-') !== -1 && el.querySelector) {
          var inre = el.querySelector('button');
          if (inre) return inre;
        }
        return el;
      }

      // Extraherar variant-token:en (t.ex. 'variation-primary') ur ett
      // klassnamn, om nagon finns - se klicka_via_text()s klass_innehaller
      // i skrapning.R. Samma monster (medvetet hallet i synk for hand)
      // anvands har som dar.
      function variantKlass(klass) {
        if (!klass) return null;
        var m = /variation-[a-zA-Z0-9-]+/.exec(klass);
        return m ? m[0] : null;
      }

      // Som textAntal(), men kraver OCKSA att variant-klassen matchar - ratt
      // rakneverktyg for att avgora om text + variant tillsammans racker for
      // att peka ut ETT element, aven nar texten ensam (textAntal()) ar en
      // dubblett (t.ex. tva 'Ladda ner tabell'-knappar som bara skiljer sig
      // at i variant-klassen - se buggrapportens fall #3).
      function textVariantAntal(text, variantKlass) {
        if (!text || !variantKlass) return -1;
        var n = 0;
        document.querySelectorAll(
          'a, button, input, select, textarea, label, div, span, li, td, th, [role]'
        ).forEach(function(e) {
          var klass = e.className && typeof e.className === 'string' ? e.className : '';
          if ((e.textContent || '').trim() === text && klass.indexOf(variantKlass) !== -1) n++;
        });
        return n;
      }

      // Gissar om ett klick sannolikt triggar en nedladdning. Två vägar:
      // 1. Säkrast: en länk med ett uttryckligt download-attribut, eller en
      //    href som pekar på en vanlig filtyp.
      // 2. Osäkrare men fångar fler fall: den synliga texten (bara om KORT,
      //    högst 60 tecken - en stor behållare som klicket hamnat på, t.ex.
      //    en hel panel, kan annars ha ett sånt ord någonstans i sin
      //    sammanlagda text utan att vara en nedladdningsknapp), aria-label
      //    eller title innehåller ett ord som brukar användas på
      //    nedladdningsknappar ('Ladda ner', 'Exportera'/'Export',
      //    'Download') - oavsett elementtyp. Fångar t.ex. knappar som
      //    bygger filen med ren JS ('on the fly') utan någon href alls,
      //    men kan ge falska positiver om en knapp råkar ha ett sånt ord
      //    i texten utan att faktiskt ladda ner något - därför markeras
      //    dessa som OSÄKRA i det genererade skriptet (se generera_skript()).
      function troligNedladdning(el, tag, text, aria, title) {
        if (tag === 'a') {
          if (el.hasAttribute('download')) return true;
          var href = el.href || '';
          if (/\\.(xlsx|xls|csv|pdf|zip|docx|pptx|txt|json)(\\?|#|$)/i.test(href)) return true;
        }
        // Bara KORT text raknas - en stor behallare (t.ex. en hel
        // Qlik-panel som ar den enda identifierbara forfadern ett klick
        // hamnar pa, se brukbartNedtryckt ovan) kan ha 'Ladda ner'/
        // 'Export' nagonstans langt ner i sin sammanlagda textContent utan
        // att SJALV vara en nedladdningsknapp - en riktig
        // nedladdningsknapps EGEN text ar i praktiken alltid kort.
        var kortText = (text || '').replace(/\\s+/g, ' ').trim();
        if (kortText.length > 60) kortText = '';
        var etikett = (kortText + ' ' + (aria || '') + ' ' + (title || '')).toLowerCase();
        return /ladda ner|export|download/.test(etikett);
      }

      // Hittar elementets synliga 'etikett' - den text en användare själv
      // skulle läsa för att förstå vad fältet/kontrollen gäller. Används
      // som en fallback-identifierare när varken ett unikt OCH stabilt id
      // eller en DOM-sökväg är att lita på (se instabila_monster()) -
      // fältets etikett ändras i regel inte mellan sidladdningar även om
      // det underliggande id:t gör det. Samma logik (medvetet hållen i
      // synk för hand) används vid KÖRNING av det genererade skriptet, i
      // js_hitta_via_etikett() i skrapning.R. Prövar, i fallande
      // tillförlitlighetsordning:
      //   1. elementets eget aria-label (om satt).
      //   2. en <label for='...'> som pekar på elementets id.
      //   3. en omslutande <label> (elementet nästlat inuti etiketten).
      //   4. närmaste förälder som är ett webbkomponent-element (taggnamn
      //      med bindestreck, t.ex. digi-form-select/app-export) - dess
      //      sammanlagda synliga text används som en rimlig gissning när
      //      ingen riktig <label> finns, vanligt i komponentbibliotek som
      //      bygger 'etiketten' som vanlig text i en omslutande wrapper
      //      snarare än en semantisk <label>.
      function hittaEtikett(el) {
        if (!el) return '';
        var aria = el.getAttribute('aria-label');
        if (aria) return aria.trim();
        if (el.id) {
          try {
            var viaFor = document.querySelector('label[for=\"' + CSS.escape(el.id) + '\"]');
            if (viaFor) return (viaFor.textContent || '').trim();
          } catch (err) {}
        }
        var inslutande = el.closest ? el.closest('label') : null;
        if (inslutande) return (inslutande.textContent || '').trim();
        var komponent = el.parentElement;
        while (komponent && komponent.tagName &&
               komponent.tagName.toLowerCase().indexOf('-') === -1) {
          komponent = komponent.parentElement;
        }
        if (komponent) return (komponent.innerText || komponent.textContent || '').trim();
        return '';
      }

      // Som textAntal()/klassTextAntal() m.fl.: avgör vid inspelnings-
      // tillfället om etiketten ensam räcker för att träffa EXAKT ett
      // element av samma tagg-typ (bara relevant för select/input/
      // textarea - inte knappar, som redan har text/klass+text/sökväg att
      // falla tillbaka på via klicka_robust()).
      function etikettAntal(etikett, tag) {
        if (!etikett || !tag) return -1;
        var n = 0;
        try {
          document.querySelectorAll(tag).forEach(function(e) {
            if (hittaEtikett(e) === etikett) n++;
          });
        } catch (err) { return -1; }
        return n;
      }

      // Losenord ska aldrig lamna webblasaren. Kanner aven igen falt som en
      // 'visa losenord'-knapp gjort om till vanlig text.
      function arLosenord(el) {
        if (!el.tagName || el.tagName.toLowerCase() !== 'input') return false;
        if (el.type === 'password') return true;
        return el.type === 'text' &&
          /password|passwd|l.senord/i.test(
            [el.autocomplete, el.name, el.id].join(' ')
          );
      }

      function beskriv(el) {
        var tag = el.tagName ? el.tagName.toLowerCase() : '';
        var text = (el.textContent || '').trim().slice(0, 200);
        var klass = el.className && typeof el.className === 'string' ? el.className : null;
        var aria = el.getAttribute('aria-label') || null;
        var title = el.getAttribute('title') || null;
        // Bara formulärfält (select/input/textarea) får en etikett här -
        // för klick (knappar m.m.) finns redan text/klass+text/sökväg att
        // falla tillbaka på via klicka_robust(), och en knapps 'etikett'
        // (närmaste komponent-wrapper) skulle ofta bara bli samma sak som
        // dess egen text.
        var etikettFalt = (tag === 'select' || tag === 'input' || tag === 'textarea');
        var etikett = etikettFalt ? hittaEtikett(el) : '';
        var variant = variantKlass(klass);
        return {
          tag: tag,
          id: el.id || null,
          id_antal: idAntal(el.id),
          id_antal_synligt: el.id ? idAntalSynligt(el.id) : -1,
          klass: klass,
          text: text,
          namn: el.name || null,
          typ: arLosenord(el) ? 'password' : (el.type || null),
          varde: (tag === 'select' || tag === 'input' || tag === 'textarea') &&
                   !arLosenord(el) ? el.value : null,
          vald_text: (tag === 'select' && el.selectedIndex >= 0)
                   ? el.options[el.selectedIndex].text : null,
          // el.checked ar redan det NYA tillstandet har - webblasaren
          // vaxlar en kryssrutas/radioknapps .checked som en del av sina
          // aktiveringssteg INNAN click-handelsen overhuvudtaget avfyras,
          // sa aven denna fangstbara (capture-fas) handlerare ser det
          // redan vaxlade varde. null for allt annat an just
          // checkbox/radio-input, sa generera_rad() kan skilja 'okand'
          // fran ett faktiskt FALSE.
          markerad: (tag === 'input' && (el.type === 'checkbox' || el.type === 'radio'))
                   ? el.checked : null,
          iframe: iframeSel,
          sokvag: sokvag(el),
          text_antal: textAntal(text),
          klass_text_antal: klassTextAntal(klass, text, tag),
          variant_klass: variant,
          text_variant_antal: variant ? textVariantAntal(text, variant) : -1,
          aria_label: aria,
          aria_label_antal: ariaAntal(aria),
          etikett: etikett || null,
          etikett_antal: etikett ? etikettAntal(etikett, tag) : -1,
          title: title,
          title_antal: titleAntal(title),
          href: (tag === 'a') ? (el.href || null) : null,
          nedladdning: troligNedladdning(el, tag, text, aria, title)
        };
      }

      if (document.__skrapKlickHanterare) {
        document.removeEventListener('click', document.__skrapKlickHanterare, true);
        document.removeEventListener('change', document.__skrapAndringsHanterare, true);
      }
      if (document.__skrapNedHanterare) {
        document.removeEventListener('pointerdown', document.__skrapNedHanterare, true);
        document.removeEventListener('mousedown', document.__skrapNedHanterare, true);
      }

      // Sparar vilket element som faktiskt tog emot pointerdown/mousedown -
      // se document.__skrapKlickHanterare nedan for varfor. Bade pointerdown
      // OCH mousedown lyssnas pa (samma hanterare) - mousedown som reserv for
      // aldre/udda miljoer utan PointerEvent-stod.
      document.__skrapNedHanterare = function(e) {
        if (!e.isTrusted) return;
        document.__skrapSenasteNed = { el: e.target, tid: Date.now() };
      };
      document.addEventListener('pointerdown', document.__skrapNedHanterare, true);
      document.addEventListener('mousedown', document.__skrapNedHanterare, true);

      document.__skrapKlickHanterare = function(e) {
        // Hoppa over klick som sidans EGEN JavaScript utlost programmatiskt
        // (t.ex. document.createElement('a').click() for att trigga en
        // nedladdning fran en Blob-URL - ett vanligt monster, och exakt
        // vad t.ex. en dold '#invisible-export-download-link' anvands
        // till) - sadana ar ingen anvandaraktion alls, bara en sidoeffekt
        // av ett tidigare riktigt klick som redan fangas separat. Utan
        // den har sparas de anda in som ett eget, extra klick i inspel-
        // ningen. isTrusted ar webblasarens egen, inbyggda markering for
        // just detta: true bara for handelser som har sitt ursprung i en
        // verklig anvandarinteraktion (mus/tangentbord, och webblasarens
        // EGNA native-atgarder som label->kontroll-vidarebefordran),
        // false for allt som sidans kod skapat/avfyrat sjalv via JS.
        if (!e.isTrusted) return;

        // En kryssruta/radioknapp som har en kopplad <label> (oavsett om
        // den ligger nästlad inuti etiketten eller är kopplad via
        // etikettens for=-attribut - .labels täcker båda, inbyggt i
        // webbläsaren) får ALLTID ett eget click-event FRÅN WEBBLÄSAREN
        // SJÄLV när etiketten klickas (native label->kontroll-vidarebe-
        // fordran), helt utan ytterligare användaråtgärd. Det klicket
        // täcks redan av klicket på etiketten (eller något inuti den),
        // som fångas separat nedan - hoppa därför alltid över kontrollens
        // EGET klick-event här. Tre olika försök att istället filtrera
        // bort dubbletten i efterhand (jämföra elementets identitet,
        // dess förälder/ättling-relation, och en logisk nyckel av
        // id/sökväg/text - allihop inom ett kort tidsfönster) missade alla
        // mot den här sidans webkomponenter, sannolikt för att ett
        // internt omrender flyttar fram den vidarebefordrade händelsen
        // längre än de antog - att inte spela in den alls löser det
        // oavsett faktisk fördröjning.
        if (e.target && e.target.tagName === 'INPUT' &&
            (e.target.type === 'checkbox' || e.target.type === 'radio') &&
            e.target.labels && e.target.labels.length > 0) {
          return;
        }

        // Ingen tag-/attributfiltrering längre: SPA-ramverk (t.ex. Svelte)
        // bygger ofta 'knappar' av <div>/<span> med klick-hanterare satta
        // via addEventListener - de har varken en klickbar tagg (a/button/
        // input) eller ett onclick-attribut, och missades helt av den
        // tidigare selektorn. Klättra istället uppåt till närmaste
        // förälder med egen text om man träffat en ikon/span utan text
        // inuti 'knappen' (max 4 nivåer, för att inte hamna på en
        // container som råkar innehålla mycket annan text också).
        // Stannar ÄVEN på ett element med eget aria-label ELLER title
        // (vanligt på ikonknappar utan synlig text, t.ex. en stäng-kryss
        // eller en knapp från ett tredjepartsbibliotek som bara sätter en
        // tooltip via title) - annars klättrar loopen förbi just det
        // elementet (varken aria-label eller title räknas som
        // textContent) och tappar den enda pålitliga identifieraren
        // knappen faktiskt hade.
        // Vid en widget som öppnar en egen panel redan på mousedown (t.ex.
        // Qlik Sense:s 'quickview'-kontroller) hinner panelen öppnas INNAN
        // mouseup/click hinner avfyras - webbläsaren sätter då click-
        // eventets mål till närmaste GEMENSAMMA förfader mellan
        // nedtrycknings- och uppsläppningsmålet (ofta ett generiskt,
        // oanvändbart överliggande element, t.ex. '#dvp_page'), inte den
        // faktiska kontrollen användaren tryckte ner på. Elementet som
        // faktiskt tog emot pointerdown/mousedown sparas separat (se
        // document.__skrapNedHanterare ovan) - är click-målet en FÖRFADER
        // till det nedtryckta elementet (e.target.contains(nedtryckt)), och
        // de inte är samma element, och nedtryckningen hann för max 1500 ms
        // sedan och elementet fortfarande sitter kvar i DOM:en, används det
        // nedtryckta elementet istället - annars (den vanliga vägen)
        // e.target som förut.
        // Ett klick pa en <select> oppnar bara listan. Valet fangas av
        // change-handelsen och blir en valj_i_lista()-rad, som inte
        // behover att listan ar oppen.
        if (e.target && e.target.closest && e.target.closest('select')) return;

        var nedtryckt = document.__skrapSenasteNed;
        var brukbartNedtryckt = nedtryckt && nedtryckt.el &&
          nedtryckt.el !== e.target &&
          (Date.now() - nedtryckt.tid) <= 1500 &&
          nedtryckt.el.isConnected &&
          e.target.contains(nedtryckt.el);

        var el = brukbartNedtryckt ? nedtryckt.el : e.target;
        var niva = 0;
        while (el && el !== document.body &&
               !(el.textContent || '').trim() &&
               !el.getAttribute('aria-label') &&
               !el.getAttribute('title') &&
               niva < 4) {
          el = el.parentElement;
          niva++;
        }
        if (!el || el === document.body || el === document.documentElement) return;

        // Landar klicket pa ett komponentomslag (t.ex. <digi-button>,
        // <app-export> - bindestreck i taggnamnet) som sjalvt saknar en
        // meningsfull klass men har en riktig <button> inuti sig: sikta pa
        // den inre knappen istallet. Den ar bade den som faktiskt tar emot
        // klicket vid uppspelning OCH den som bar variant-klassen
        // (t.ex. digi-button--variation-primary) - se variantKlass()/
        // text_variant_antal i beskriv() och klicka_via_text()s
        // klass_innehaller i skrapning.R.
        el = hittaInreKnapp(el);

        spara(Object.assign(
          { hantelse: 'click', tid: Date.now() }, beskriv(el)
        ));
      };
      document.__skrapAndringsHanterare = function(e) {
        var el = e.target;
        var tag = el.tagName ? el.tagName.toLowerCase() : '';
        if (tag !== 'select' && tag !== 'input' && tag !== 'textarea') return;
        spara(Object.assign(
          { hantelse: 'change', tid: Date.now() }, beskriv(el)
        ));
      };

      document.addEventListener('click', document.__skrapKlickHanterare, true);
      document.addEventListener('change', document.__skrapAndringsHanterare, true);
      return true;
    })();
  "

  # Ersätter %INSTABIL_MONSTER% EN gång här (till skillnad från
  # %IFRAME_SEL%, som ersätts separat per dokument/iframe nedan) - samma
  # mönsterlista gäller oavsett vilket dokument lyssnaren injiceras i, så
  # den behöver bara räknas ut en gång innan mall_json fångar resten av
  # mallen (inklusive det ännu oersatta %IFRAME_SEL%) för iframe-fallet.
  mall <- sub(
    "%INSTABIL_MONSTER%",
    jsonlite::toJSON(unname(instabila_monster()), auto_unbox = FALSE),
    mall,
    fixed = TRUE
  )

  # 1. Injicera i huvuddokumentet (ingen iframe -> null)
  js_huvud <- sub("%IFRAME_SEL%", "null", mall, fixed = TRUE)
  kor_js(skrap, js_huvud)
  
  # 2. Hitta alla iframes på sidan och injicera samma lyssnare i varje
  #    som går att nå (same-origin). Görs i en enda JS-körning: mallen
  #    skickas med som en textkonstant och eval:as inuti varje iframes
  #    egna window, med dess selektor insatt.
  mall_json <- jsonlite::toJSON(mall, auto_unbox = TRUE)
  js_iframes <- sprintf("
    (function() {
      var mall = %s;
      var iframes = document.querySelectorAll('iframe');
      var resultat = [];
      iframes.forEach(function(fr, idx) {
        var sel = fr.id ? ('#' + fr.id) : ('iframe:nth-of-type(' + (idx + 1) + ')');
        try {
          if (!fr.contentDocument) { resultat.push({selector: sel, ok: false}); return; }
          var kod = mall.replace('%%IFRAME_SEL%%', JSON.stringify(sel));
          fr.contentWindow.eval(kod);
          resultat.push({selector: sel, ok: true});
        } catch (e) {
          resultat.push({selector: sel, ok: false, fel: String(e)});
        }
      });
      return JSON.stringify(resultat);
    })();
  ", mall_json)
  
  kor_js(skrap, js_iframes)
  invisible(TRUE)
}

# --- 2. Läs av (och töm) inspelningsarrayen --------------------------------

#' Läs av alla nya inspelade händelser och töm arrayen i webbläsaren
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @return En tibble, en rad per händelse (kan ha 0 rader).
#' @export
lasa_av_inspelning <- function(skrap) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed(c("tibble", "purrr"), reason = "for att lasa av inspelningen")
  
  js <- "
  (function() {
    var LAGERNYCKEL = '__skrap_inspelning__';
    var data = JSON.parse(sessionStorage.getItem(LAGERNYCKEL) || '[]');
    sessionStorage.removeItem(LAGERNYCKEL);
    return JSON.stringify(data);
  })();
  "
  raw <- kor_js(skrap, js)
  if (is.null(raw) || !nzchar(raw)) {
    return(tibble::tibble(
      hantelse = character(), tid = double(), tag = character(),
      id = character(), id_antal = double(), id_antal_synligt = double(), klass = character(), text = character(),
      namn = character(), typ = character(), varde = character(),
      vald_text = character(), iframe = character(), sokvag = character(),
      text_antal = double(), klass_text_antal = double(),
      variant_klass = character(), text_variant_antal = double(),
      aria_label = character(), aria_label_antal = double(),
      etikett = character(), etikett_antal = double(),
      title = character(), title_antal = double(),
      href = character(), nedladdning = logical(), markerad = logical()
    ))
  }

  handelser <- jsonlite::fromJSON(raw, simplifyDataFrame = FALSE)
  if (length(handelser) == 0) {
    return(tibble::tibble(
      hantelse = character(), tid = double(), tag = character(),
      id = character(), id_antal = double(), id_antal_synligt = double(), klass = character(), text = character(),
      namn = character(), typ = character(), varde = character(),
      vald_text = character(), iframe = character(), sokvag = character(),
      text_antal = double(), klass_text_antal = double(),
      variant_klass = character(), text_variant_antal = double(),
      aria_label = character(), aria_label_antal = double(),
      etikett = character(), etikett_antal = double(),
      title = character(), title_antal = double(),
      href = character(), nedladdning = logical(), markerad = logical()
    ))
  }

  purrr::map_dfr(handelser, function(h) {
    tibble::tibble(
      hantelse = h$hantelse %||% NA_character_,
      tid = h$tid %||% NA_real_,
      tag = h$tag %||% NA_character_,
      id = h$id %||% NA_character_,
      id_antal = h$id_antal %||% NA_real_,
      id_antal_synligt = h$id_antal_synligt %||% NA_real_,
      klass = h$klass %||% NA_character_,
      text = h$text %||% NA_character_,
      namn = h$namn %||% NA_character_,
      typ = h$typ %||% NA_character_,
      varde = h$varde %||% NA_character_,
      vald_text = h$vald_text %||% NA_character_,
      iframe = h$iframe %||% NA_character_,
      sokvag = h$sokvag %||% NA_character_,
      text_antal = h$text_antal %||% NA_real_,
      klass_text_antal = h$klass_text_antal %||% NA_real_,
      variant_klass = h$variant_klass %||% NA_character_,
      text_variant_antal = h$text_variant_antal %||% NA_real_,
      aria_label = h$aria_label %||% NA_character_,
      aria_label_antal = h$aria_label_antal %||% NA_real_,
      etikett = h$etikett %||% NA_character_,
      etikett_antal = h$etikett_antal %||% NA_real_,
      title = h$title %||% NA_character_,
      title_antal = h$title_antal %||% NA_real_,
      href = h$href %||% NA_character_,
      nedladdning = h$nedladdning %||% FALSE,
      markerad = h$markerad %||% NA
    )
  })
}

`%||%` <- function(x, y) if (is.null(x)) y else x

#' Kör en JS-sträng upprepade gånger tills den returnerar TRUE eller tiden
#' går ut
#'
#' Används av de kor_js()-baserade reservlägena i det genererade skriptet
#' (element utan id/klass/text, matchade via DOM-sökväg), så att element
#' som laddas in asynkront (efter en AJAX-driven ändring, en
#' SPA-omrendering osv.) hinner dyka upp innan vi ger upp - utan att du
#' manuellt behöver lägga in en väntan. Motsvarar det `vanta = TRUE` redan
#' gör inbyggt för klicka_via_id()/klicka_via_text() m.fl.
#'
#' Går INTE att lösa med en synkron väntloop inuti själva JS-strängen -
#' webbläsarens JS-tråd är enkeltrådad, så en spinnande loop där skulle
#' blockera sidan från att någonsin hinna rendera det vi väntar på. Därför
#' pollas det istället upprepade gånger från R-sidan, med en paus emellan
#' som låter webbläsaren faktiskt hinna jobba.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param js En JS-sträng vars sista uttryck ska vara ett booleskt värde -
#'   TRUE när det eftersökta elementet finns och åtgärden utförts.
#' @param timeout Max väntetid i sekunder.
#' @param intervall Paus mellan varje försök i sekunder.
#' @return TRUE om js någon gång returnerade TRUE inom timeout, annars FALSE.
#' @export
vanta_kor_js <- function(skrap, js, timeout = 10, intervall = 0.2) {
  deadline <- Sys.time() + timeout
  repeat {
    resultat <- kor_js(skrap, js)
    if (isTRUE(resultat)) return(TRUE)
    if (Sys.time() >= deadline) return(FALSE)
    Sys.sleep(intervall)
  }
}

# --- 3. Generera R-kod från inspelade händelser -----------------------------

# Den fasta kommentarraden som läggs in för en kryssrutas/radioknapps
# change-händelse (se generera_rad() nedan) - en konstant, egen funktion
# istället för en bokstavlig sträng på bada stallena, sa
# grupp_upprepade_klick() kan kanna igen den EXAKT (for att kunna hoppa
# over den mellan annars konsekutiva klicka_via_id()-rader utan att de
# tva stallena kan rakna isar.
kryssruta_kommentar <- function() {
  paste(
    "# (kryssruta/radioknapp-ändring - täcks redan av klicket på",
    "etiketten/kontrollen ovan och kräver ingen egen kod. Verifiera att",
    "kryssrutan faktiskt är (av)markerad som väntat efter klicket.)"
  )
}

#' Bygg ett R-uttryck (som text) för en enskild inspelad händelse
#'
#' För klick: samlar ALLA identifierare som faktiskt bekräftades vara
#' unika vid inspelningstillfället (inte bara den "bästa") i fallande
#' tillförlitlighetsordning - id (bekräftat unikt - HTML-specen kräver
#' det, men vissa sidor bryter mot det, så det kontrolleras precis som
#' övriga identifierare nedan), aria-label,
#' title (båda avgörande för ikonknappar utan synlig text, och ofta
#' stabilare än genererade CSS-klasser som t.ex. Material-UI kan hasha
#' om mellan driftsättningar), unik text, unik klass+text, och till sist
#' en eller flera inspelade DOM-sökvägar (garanterat unika, men känsliga
#' för att positionen kan skifta mellan inspelning och körning) - en per
#' förälder som hade ett unikt id vid inspelningstillfället, från närmast
#' (kortast) till längst bort (längst, men ankrad på en förälder högre
#' upp i DOM-trädet). Ett sådant närmaste id behöver inte vara STABILT
#' bara för att det var unikt just då (t.ex. ett löpnummer som byts ut
#' vid varje omritning på en del Qlik-baserade sidor) - de längre,
#' fjärmare kandidaterna finns med som en ärlig chans att ändå hitta
#' elementet vid en senare körning OM sökväg är den enda strategin.
#' Finns redan minst en kandidat av en pålitligare typ ovan (id/
#' aria-label/title/text/klass+text) behålls bara den NÄRMASTE
#' sökvägsnivån som ett sista skyddsnät - sökväg är redan den minst
#' tillförlitliga typen, så fler nivåer på toppen av en redan
#' bekräftat unik id/etikett/text-kandidat lägger bara på rader utan
#' att tillföra nämnvärd extra säkerhet. Finns bara EN
#' kandidat genereras en enkel, fristående rad
#' (klicka_via_id()/klicka_via_text()/klicka_via_klass_och_text()).
#' Finns FLERA genereras istället en klicka_robust()-rad som provar dem i
#' tur och ordning vid körning - se klicka_robust() för hur man senare
#' trimmar bort kandidater som visar sig onödiga. Svelte-typ
#' "scoped"-klasser (t.ex. "svelte-zhv9wr") filtreras bort eftersom de är
#' instabila mellan builds. Ett klick på en kryssruta/radioknapp utan
#' användbart id men med en unik synlig etikett genererar istället en
#' egen `kryssruta_via_etikett()`-rad (sätter `.checked` direkt mot
#' etiketten, precis som `valj_i_lista_via_etikett()`/
#' `textruta_via_etikett()` gör för select-/textfält).
#'
#' @param rad En rad (som lista) från lasa_av_inspelning().
#' @param losenord_namn Miljövariabeln som skrivs in i hamta_losenord() för
#'   lösenordsfält.
#' @return En textrad med R-kod, eller NA om händelsen ska hoppas över.
#' @export
generera_rad <- function(rad, losenord_namn = "SKRAPA_LOSENORD") {
  # Filtrerar bort INTE BARA Svelte-typ "scoped"-klasser (som förut), utan
  # alla klasstoken som matchar instabila_monster() - t.ex. Angulars
  # ng-tns-c<N>-<M>-kapsling eller Stencils sc-<komponent>-<hash>. En
  # sida kan mycket väl ha FLERA sådana instabila klasser på samma
  # element (t.ex. både en Angular-kapslingsklass och en egen,
  # meningsfull klass) - bara de instabila tas bort, så en kvarvarande
  # stabil klass fortfarande kan användas som kandidat.
  stad_klass <- function(klass) {
    if (is.na(klass) || !nzchar(klass)) return(NA_character_)
    delar <- strsplit(klass, "\\s+")[[1]]
    delar <- delar[!ar_instabil_identifierare(delar)]
    if (length(delar) == 0) return(NA_character_)
    paste(delar, collapse = " ")
  }
  
  # Städar ett värde för infogning i en genererad kodrad av formen
  # 'klicka_via_id(skrap, \'[aria-label="VÄRDE"]\')' eller en DOM-sökväg
  # som kan innehålla en CSS-escape som "\32 " (för ett id som börjar på
  # en siffra, t.ex. "2021") - koden runt om använder enkla citattecken
  # (R-strängen) med ibland dubbla citattecken inuti (CSS-attributvärdet),
  # så bakstreck, enkla och dubbla citattecken måste escapas (annars
  # tolkar R:s parser t.ex. "\32" som en OKTAL teckenescape när det
  # genererade skriptet körs, vilket tyst förstör selektorn).
  aria_stad <- function(x) {
    if (is.na(x)) return("")
    x <- gsub("\\\\", "\\\\\\\\", x)
    x <- gsub("'", "\\\\'", x)
    gsub('"', '\\\\"', x)
  }

  # Bygger ", iframe = \"...\"" om händelsen skedde i en iframe, annars "".
  iframe_arg <- function(iframe) {
    if (is.na(iframe) || !nzchar(iframe)) return("")
    sprintf(', iframe = "%s"', aria_stad(iframe))
  }

  # Avgör om ett id går att lita på för select-/input-ändringar, och om
  # det i så fall behöver kompletteras med synlig = TRUE. Tre lägen:
  #   1. Id:t är instabilt (ar_instabil_identifierare()) - gär aldrig att
  #      lita på, oavsett hur många/få träffar det gav vid inspelningen.
  #   2. Id:t är stabilt och UNIKT (id_antal <= 1, eller okänt för
  #      bakåtkompatibilitet med händelser som saknar kolumnen) -
  #      används rakt av, precis som innan (oförändrat beteende).
  #   3. Id:t är stabilt men DELAS av flera element (id_antal > 1) - t.ex.
  #      en dold mobil-/skrivbordskopia av samma formulär som händelsens
  #      verkliga element. Går ändå att lita på OM exakt en av träffarna
  #      var synlig vid inspelningstillfället (id_antal_synligt == 1):
  #      då genereras en synlig = TRUE-rad, som vid körning garanterat
  #      träffar samma (synliga) kopia istället för att tyst riskera den
  #      FÖRSTA i dokumentordning (som kan vara den dolda).
  # @return En lista: anvandbart (logisk), synlig_arg (sträng, ev. tom)
  #   och dubblett (logisk, bara för varningstexten i anroparen).
  id_status <- function(rad) {
    if (is.na(rad$id) || !nzchar(rad$id) || ar_instabil_identifierare(rad$id)) {
      return(list(anvandbart = FALSE, synlig_arg = "", dubblett = FALSE))
    }
    dubblett <- !is.null(rad$id_antal) && !is.na(rad$id_antal) && rad$id_antal > 1
    if (!dubblett) {
      return(list(anvandbart = TRUE, synlig_arg = "", dubblett = FALSE))
    }
    synligt_unikt <- !is.null(rad$id_antal_synligt) && !is.na(rad$id_antal_synligt) &&
      rad$id_antal_synligt == 1
    if (synligt_unikt) {
      return(list(anvandbart = TRUE, synlig_arg = ", synlig = TRUE", dubblett = TRUE))
    }
    list(anvandbart = FALSE, synlig_arg = "", dubblett = TRUE)
  }

  # sokvag() (injicera_inspelning()) kan innehålla FLERA newline-separerade
  # kandidater - en per förälder med ett (vid inspelningstillfället) unikt
  # id, från närmast (kortast, men kan råka vara ett instabilt löpnummer-
  # id som byts ut vid varje omritning - sett på en Qlik-baserad sida) till
  # längst bort (längre sökväg, men ankrad på en mer varaktig förälder,
  # t.ex. ett UUID-baserat id). alla_sokvagar() ger hela listan (till
  # klicka_robust() nedan, som en egen kandidat per nivå - misslyckas den
  # närmaste får en senare, stabilare nivå en ärlig chans att rädda
  # klicket). forsta_sokvag() ger bara den första (för de enklare
  # select/input-fallen nedan, som bara stödjer EN CSS-sökväg).
  alla_sokvagar <- function(s) {
    if (is.na(s) || !nzchar(s)) return(character(0))
    strsplit(s, "\n", fixed = TRUE)[[1]]
  }
  forsta_sokvag <- function(s) {
    v <- alla_sokvagar(s)
    if (length(v) == 0) NA_character_ else v[[1]]
  }

  # Oppnar bara listan - se change-grenen for select nedan.
  if (rad$hantelse == "click" && rad$tag %in% "select") return(NA_character_)

  if (rad$hantelse == "click") {
    klass_stadad <- stad_klass(rad$klass)
    ifr <- iframe_arg(rad$iframe)

    # Kryssrutor/radioknappar: ett klick utan ett anvandbart id (se
    # id_status() ovan) men med en unik synlig etikett genererar en
    # kryssruta_via_etikett()-rad istallet for att falla igenom till det
    # generiska klick-kandidat-flodet nedan - den satter .checked direkt
    # mot ETIKETTEN (precis som valj_i_lista_via_etikett()/
    # textruta_via_etikett() gor for select-/textfalt), och racker darfor
    # som en EGEN, fristaende rad; den vanliga klick-genereringen anvands
    # fortfarande om id:t gar att lita pa, eller om etiketten saknas/
    # delas av flera kontroller. rad$markerad (el.checked precis efter
    # klicket, se beskriv() i injicera_inspelning()) maste vara kant -
    # saknas kolumnen helt (en inspelning fran en aldre paketversion)
    # faller det tillbaka pa det generiska flodet, som innan.
    if (!is.na(rad$typ) && rad$typ %in% c("checkbox", "radio") &&
        !is.null(rad$markerad) && !is.na(rad$markerad)) {
      id <- id_status(rad)
      if (!id$anvandbart && !is.na(rad$etikett) && nzchar(rad$etikett) &&
          !is.na(rad$etikett_antal) && rad$etikett_antal == 1) {
        markerad_kod <- if (isTRUE(rad$markerad)) "TRUE" else "FALSE"
        return(sprintf(
          'kryssruta_via_etikett(skrap, "%s", %s%s)  # OBS: vald via etikett - id saknas/är instabilt/är en odetekterad dubblett, verifiera',
          aria_stad(rad$etikett), markerad_kod, ifr
        ))
      }
    }

    # Bygg textrepresentationen av EN kandidat for infogning i en
    # klicka_robust(skrap, list(...))-rad. Alla fria vardne (css/text/klass)
    # gar via aria_stad() - en inspelad DOM-sokvag kan sjalv innehalla en
    # CSS-escape som "\32 " (for ett id som borjar pa en siffra, t.ex.
    # "2021"), och utan att bakstrecket dar dubblas tolkar R:s parser om
    # det genererade skriptet kors "\32" som en OKTAL teckenescape istallet
    # for literalt bakstreck+siffror - selektorn blir da tyst trasig.
    kandidat_till_listrad <- function(kandidat) {
      if (identical(kandidat$typ, "css")) {
        return(sprintf("list(typ = \"css\", css = '%s')", aria_stad(kandidat$css)))
      }
      if (identical(kandidat$typ, "text")) {
        return(sprintf('list(typ = "text", text = "%s")', aria_stad(kandidat$text)))
      }
      if (identical(kandidat$typ, "text_variant")) {
        return(sprintf(
          'list(typ = "text_variant", text = "%s", klass_innehaller = "%s")',
          aria_stad(kandidat$text), aria_stad(kandidat$klass_innehaller)
        ))
      }
      sprintf(
        'list(typ = "klass_text", klass = "%s", text = "%s", tag = "%s")',
        aria_stad(kandidat$klass), aria_stad(kandidat$text), kandidat$tag
      )
    }

    # Samma kandidat, men som en fristaende rad (klicka_via_id()/
    # klicka_via_text()/klicka_via_klass_och_text()) - anvands nar det bara
    # finns EN kandidat, sa skriptet slipper dra in klicka_robust() for
    # inget (dodvikt) nar det anda inte finns nagot att falla tillbaka pa.
    kandidat_till_enkel_kod <- function(kandidat) {
      kod <- if (identical(kandidat$typ, "css")) {
        sprintf("klicka_via_id(skrap, '%s'%s)", aria_stad(kandidat$css), ifr)
      } else if (identical(kandidat$typ, "text")) {
        sprintf('klicka_via_text(skrap, "%s"%s)', aria_stad(kandidat$text), ifr)
      } else if (identical(kandidat$typ, "text_variant")) {
        sprintf(
          'klicka_via_text(skrap, "%s", synlig = TRUE, klass_innehaller = "%s"%s)',
          aria_stad(kandidat$text), aria_stad(kandidat$klass_innehaller), ifr
        )
      } else {
        sprintf(
          'klicka_via_klass_och_text(skrap, klass = "%s", text = "%s", tag = "%s"%s)',
          aria_stad(kandidat$klass), aria_stad(kandidat$text), kandidat$tag, ifr
        )
      }
      if (!is.null(kandidat$varning)) {
        kod <- paste0(kod, "  # OBS: ", kandidat$varning)
      }
      kod
    }

    # Samla ALLA identifierare som faktiskt bekraftades vara unika vid
    # inspelningstillfallet - inte bara den "basta" - i fallande
    # tillforlitlighetsordning: id -> aria-label -> title (bada avgorande
    # for ikonknappar utan synlig text, och ofta stabilare an genererade
    # CSS-klasser som t.ex. Material-UI kan hasha om mellan driftsattningar)
    # -> unik text -> unik klass+text -> den inspelade DOM-sokvagen som
    # sista utvag (garanterat unik, men kanslig for att positionen kan
    # skifta mellan inspelning och korning).
    #
    # HTML-specen kraver att id ar unikt, men vissa sidor (se id_antal i
    # beskriv()/idAntal() i injicera_inspelning()) bryter mot det - da
    # traffar querySelector('#id') alltid FORSTA forekomsten, vilket kan
    # vara fel element (upptackt mot Forsakringskassans statistikdatabas:
    # ett delat id dar forsta traffen redan var ikryssad, sa klicket
    # paverkade fel kryssruta). id anvands darfor bara som egen kandidat
    # nar id_antal faktiskt bekraftar att det ar unikt (eller ar okant,
    # for bakatkompatibilitet med handelser som saknar kolumnen helt) OCH
    # id:t inte matchar nagot av monstren i instabila_monster() - ett
    # ramverksgenererat id (t.ex. Digi-designsystemets
    # "digi-form-select-tsg38") kan mycket val vara UNIKT just vid
    # inspelningstillfallet, men andras anda vid nasta sidladdning, sa
    # den unikheten racker inte ensam for att lita pa det.
    #
    # Finns det BARA en kandidat genereras en enkel, fristaende rad som
    # innan. Finns det FLERA genereras istallet en klicka_robust()-rad som
    # provar dem i tur och ordning vid korning - se klicka_robust() for
    # hur man senare trimmar bort de kandidater som visar sig onodiga.
    kandidater <- list()
    if (!is.na(rad$id) && nzchar(rad$id) &&
        (is.null(rad$id_antal) || is.na(rad$id_antal) || rad$id_antal <= 1) &&
        !ar_instabil_identifierare(rad$id)) {
      kandidater[[length(kandidater) + 1]] <- list(typ = "css", css = paste0("#", rad$id))
    }
    if (!is.na(rad$aria_label) && nzchar(rad$aria_label) &&
        !is.na(rad$aria_label_antal) && rad$aria_label_antal == 1) {
      kandidater[[length(kandidater) + 1]] <- list(
        typ = "css", css = sprintf('[aria-label="%s"]', aria_stad(rad$aria_label))
      )
    }
    if (!is.na(rad$title) && nzchar(rad$title) &&
        !is.na(rad$title_antal) && rad$title_antal == 1) {
      kandidater[[length(kandidater) + 1]] <- list(
        typ = "css", css = sprintf('[title="%s"]', aria_stad(rad$title))
      )
    }
    if (!is.na(rad$text) && nzchar(rad$text) &&
        !is.na(rad$text_antal) && rad$text_antal == 1) {
      kandidater[[length(kandidater) + 1]] <- list(typ = "text", text = rad$text)
    }
    # Texten ensam racker INTE (flera element delar den, t.ex. en primar
    # och en sekundar knapp med samma text i en komponent som digi-button) -
    # men delar de INTE ocksa variant-klassen (hittaInreKnapp()/
    # variantKlass() i injicera_inspelning()) racker text + variant
    # tillsammans for att peka ut ETT element, bland de synliga (se
    # buggrapportens fall #3 och klicka_via_text()s klass_innehaller).
    if (!is.na(rad$text) && nzchar(rad$text) &&
        !is.na(rad$text_antal) && rad$text_antal > 1 &&
        !is.na(rad$variant_klass) && nzchar(rad$variant_klass) &&
        !is.na(rad$text_variant_antal) && rad$text_variant_antal == 1) {
      kandidater[[length(kandidater) + 1]] <- list(
        typ = "text_variant", text = rad$text, klass_innehaller = rad$variant_klass
      )
    }
    if (!is.na(klass_stadad) && !is.na(rad$text) && nzchar(rad$text) &&
        !is.na(rad$klass_text_antal) && rad$klass_text_antal == 1) {
      forsta_klass <- strsplit(klass_stadad, " ")[[1]][1]
      kandidater[[length(kandidater) + 1]] <- list(
        typ = "klass_text", klass = forsta_klass, text = rad$text, tag = rad$tag
      )
    }
    # Sökväg ar redan markt "brackligt" nedan - den minst tillforlitliga
    # kandidattypen (vilken DOM-forandring som helst kan forstora den,
    # till skillnad fran id/etikett/text som bara bryts av att just DEN
    # attributet andras). Finns det redan minst en kandidat av en
    # palitligare typ (id/aria-label/title/text/text_variant/klass_text)
    # racker det med NARMASTE sokvagsnivan som ett sista skyddsnat -
    # alla_sokvagar()s ovriga, langre bort liggande nivaer lagger bara
    # pa fler rader utan att i praktiken tillfora nagon extra sakerhet
    # (de rakar sallan vara mer stabila an en redan bekraftat unik
    # id/etikett/text-kandidat). Ar sokvag DAREMOT den ENDA strategin
    # (inga andra kandidater alls) behalls hela kedjan som forut - da ar
    # den langre bort liggande, mer varaktiga fororaldern den enda arliga
    # chansen att andra radda klicket om den narmaste sokvagen inte racker.
    sokvagar <- alla_sokvagar(rad$sokvag)
    if (length(kandidater) > 0 && length(sokvagar) > 1) {
      sokvagar <- sokvagar[1]
    }
    # Sokvagen till ett element med eget id ar bara "#id" - redan en kandidat.
    sokvagar <- setdiff(sokvagar, unlist(purrr::map(kandidater, "css")))
    for (sv in sokvagar) {
      kandidater[[length(kandidater) + 1]] <- list(
        typ = "css", css = sv,
        varning = sprintf("sökväg via DOM-position (tag=%s) - bräckligt, verifiera", rad$tag)
      )
    }

    if (length(kandidater) == 0) {
      return(sprintf(
        '# OBS: kunde inte generera klick automatiskt (tag=%s%s, ingen id/aria-label/title/text/klass/sökväg) - komplettera manuellt',
        rad$tag,
        if (!is.na(rad$iframe) && nzchar(rad$iframe)) sprintf(", iframe %s", rad$iframe) else ""
      ))
    }
    if (length(kandidater) == 1) {
      return(kandidat_till_enkel_kod(kandidater[[1]]))
    }

    rader_kod <- vapply(kandidater, kandidat_till_listrad, character(1))
    return(sprintf(
      'klicka_robust(skrap, list(\n    %s\n  )%s)',
      paste(rader_kod, collapse = ",\n    "), ifr
    ))
  }
  
  # select/input-ändringar: genereras som anrop till paketets egna
  # valj_i_lista()/textruta_inmatning() - kor_js()-baserade och
  # iframe-medvetna redan internt, så samma rad funkar med eller utan
  # iframe/id/DOM-sökväg. Genererades tidigare som en rå
  # selenider::s(skrap$session, css)-kedja när id fanns, men det mönstret
  # användes aldrig av paketet självt (bara i genererad kod) och visade
  # sig i praktiken kunna krascha med "Can't find an existing selenider
  # session" mot vissa sidor - valj_i_lista()/textruta_inmatning() är
  # redan vägen paketets egna funktioner går, och undviker problemet helt.
  if (rad$hantelse == "change" && rad$tag == "select") {
    # Ett id som matchar instabila_monster() (t.ex. Digi-designsystemets
    # "digi-form-select-tsg38") behandlas som om elementet saknade id
    # helt, och ett id som DELAS av flera element används bara om exakt
    # en av dem var synlig vid inspelningen (då med synlig = TRUE) - se
    # id_status() ovan.
    id <- id_status(rad)
    # Saknas ett användbart id - provas fältets ETIKETT näst (se
    # hittaEtikett()/etikettAntal() i beskriv() ovan): den är i regel
    # stabil mellan sidladdningar även när id:t inte är det, och räcker
    # för att generera en rad som inte beror på elementets DOM-position
    # alls (till skillnad från sökvägs-fallbacken nedan). Används bara
    # när etiketten faktiskt var UNIK bland select-listor vid
    # inspelningstillfället (etikett_antal == 1) - annars vet vi inte
    # vilken av flera listor med samma etikett som avsågs.
    if (!id$anvandbart && !is.na(rad$etikett) && nzchar(rad$etikett) &&
        !is.na(rad$etikett_antal) && rad$etikett_antal == 1) {
      return(sprintf(
        'valj_i_lista_via_etikett(skrap, "%s", "%s"%s)  # OBS: vald via etikett - id saknas/är instabilt/är en odetekterad dubblett, verifiera',
        aria_stad(rad$etikett), aria_stad(rad$vald_text), iframe_arg(rad$iframe)
      ))
    }
    css <- if (id$anvandbart) sprintf("#%s", rad$id) else forsta_sokvag(rad$sokvag)
    if (is.na(css) || !nzchar(css)) {
      return(sprintf(
        '# OBS: select utan id/sökväg - komplettera CSS-selektor manuellt. Valt: "%s"',
        rad$vald_text
      ))
    }
    varning <- if (!id$anvandbart) {
      "  # OBS: sökväg via DOM-position - bräckligt, verifiera"
    } else if (id$dubblett) {
      "  # OBS: id:t delas av flera element, men bara en kopia var synlig - verifiera"
    } else ""
    return(sprintf(
      'valj_i_lista(skrap, "%s", "%s"%s%s)%s',
      aria_stad(css), aria_stad(rad$vald_text), id$synlig_arg, iframe_arg(rad$iframe), varning
    ))
  }

  # Kryssrutor/radioknappar: webbläsaren rapporterar alltid .value som
  # "on" (eller det statiska value-attributet) oavsett om rutan faktiskt
  # ar ikryssad eller inte - det ar .checked som bar det verkliga
  # tillstandet, men det fangas inte av inspelningen (se beskriv() i
  # injicera_inspelning()). Att skriva textruta_inmatning(skrap, css,
  # "on") skulle darfor koras utan fel men inte faktiskt gora nagonting -
  # ett tystgaende no-op som later som det funkar. Klicket pa
  # kryssrutan/dess etikett genereras redan som en egen klicka_*-rad
  # (click-handelsen som alltid foregar/foljer change-handelsen for en
  # ikryssningsbar kontroll) och racker for att vaxla tillstandet, sa
  # ingen egen kod behovs har - bara en kommentar som en pavisning.
  if (rad$hantelse == "change" && !is.na(rad$typ) && rad$typ %in% c("checkbox", "radio")) {
    return(kryssruta_kommentar())
  }

  if (rad$hantelse == "change") {
    # Losenord skrivs aldrig ut, aven om handelsen skulle innehalla det.
    varde_kod <- if ("varde_kod" %in% names(rad) && !is.na(rad$varde_kod)) {
      # Uppgifter fran keyring, se erbjud_keyring().
      rad$varde_kod
    } else if (rad$typ %in% "password") {
      sprintf('hamta_losenord("%s")', losenord_namn)
    } else {
      sprintf('"%s"', aria_stad(rad$varde))
    }
    # Se motsvarande kommentarer i select-grenen ovan - ett instabilt
    # eller odetekterat dubblett-id behandlas som om det saknades helt
    # (om inte exakt en kopia var synlig, se id_status()), och etiketten
    # provas da innan sokvags-fallbacken.
    id <- id_status(rad)
    if (!id$anvandbart && !is.na(rad$etikett) && nzchar(rad$etikett) &&
        !is.na(rad$etikett_antal) && rad$etikett_antal == 1) {
      return(sprintf(
        'textruta_via_etikett(skrap, "%s", %s%s)  # OBS: vald via etikett - id saknas/är instabilt/är en odetekterad dubblett, verifiera',
        aria_stad(rad$etikett), varde_kod, iframe_arg(rad$iframe)
      ))
    }
    css <- if (id$anvandbart) sprintf("#%s", rad$id) else forsta_sokvag(rad$sokvag)
    if (is.na(css) || !nzchar(css)) {
      return(sprintf(
        '# OBS: inmatningsfält utan id/sökväg - komplettera CSS-selektor manuellt. Värde: %s',
        varde_kod
      ))
    }
    varning <- if (!id$anvandbart) {
      "  # OBS: sökväg via DOM-position - bräckligt, verifiera"
    } else if (id$dubblett) {
      "  # OBS: id:t delas av flera element, men bara en kopia var synlig - verifiera"
    } else ""
    return(sprintf(
      'textruta_inmatning(skrap, "%s", %s%s%s)%s',
      aria_stad(css), varde_kod, id$synlig_arg, iframe_arg(rad$iframe), varning
    ))
  }

  NA_character_
}

#' Hitta den längsta gemensamma prefix/suffix bland en teckenvektor (intern)
#'
#' Hjälpfunktioner åt grupp_upprepade_klick() - avgör hur mycket av en
#' grupp likadana selektorer som faktiskt är gemensamt, så bara den
#' verkligt varierande mellandelen (t.ex. en kommunkod) blir kvar.
#'
#' @param x En teckenvektor.
#' @param max_langd För gemensam_suffix(): övre gräns för hur lång
#'   suffixen får bli, så den inte överlappar en redan funnen prefix.
#' @return En textsträng.
#' @keywords internal
gemensam_prefix <- function(x) {
  kortast <- min(nchar(x))
  for (len in kortast:0) {
    if (len == 0) return("")
    kandidat <- substr(x[1], 1, len)
    if (all(substr(x, 1, len) == kandidat)) return(kandidat)
  }
  ""
}

#' @rdname gemensam_prefix
#' @keywords internal
gemensam_suffix <- function(x, max_langd) {
  for (len in max_langd:0) {
    if (len == 0) return("")
    kandidat <- substr(x[1], nchar(x[1]) - len + 1, nchar(x[1]))
    matchar <- vapply(x, function(s) {
      identical(substr(s, nchar(s) - len + 1, nchar(s)), kandidat)
    }, logical(1))
    if (all(matchar)) return(kandidat)
  }
  ""
}

#' Slå ihop körer av likadana klicka_via_id()-rader till en purrr::walk()-loop (intern)
#'
#' Letar efter minst tre KONSEKUTIVA rader av formen
#' `klicka_via_id(skrap, 'NAGOT')` (exakt samma kod runt om - samma
#' ev. iframe-argument, samma ev. "# OBS:"-kommentar) som bara skiljer sig
#' åt i en sammanhängande del av CSS-selektorn (t.ex. en kommunkod eller
#' ett årtal) - vanligt när en lista med kryssrutor/alternativ spelas in
#' en i taget, eftersom varje rad annars blir sitt eget, identiskt
#' uppbyggda klick. Sådana körer blir istället en liten `purrr::walk()`
#' över en vektor du enkelt kan redigera i efterhand (lägga till/ta bort
#' värden, byta ut mot kommunnamn du själv tar fram, etc.) istället för
#' lika många nästan identiska rader.
#'
#' Varje klick på en kryssruta/radioknapp följs i praktiken alltid av en
#' egen `kryssruta_kommentar()`-rad (den fristående change-händelsen för
#' samma kontroll) - utan särskild hantering skulle den ensam bryta kedjan
#' av annars identiska klick efter bara ETT klick, vilket gjorde att just
#' detta (det vanligaste) fallet aldrig slogs ihop. En sådan kommentarrad
#' hoppas därför tyst över när kedjan letas fram, men lämnas OBERÖRD (den
#' konsumeras bara om den följs av ännu ett matchande klick) - en sista
#' kommentar efter den sammanslagna loopens sista klick hamnar alltså
#' kvar som den redan gjorde för enskilda rader.
#'
#' Som ett extra skydd mot att slå ihop rader som bara råkar DELA samma
#' "svans" (t.ex. flera olika kryssrutegrupper på samma sida ger alla
#' samma "tag=label"-kommentar) men annars är helt olika kontroller krävs
#' även att hela CSS-selektorn är exakt lika LÅNG för varje rad i kedjan -
#' en äkta upprepning (samma DOM-struktur, bara en siffra/kod som byts ut)
#' har i praktiken alltid samma totala längd, medan en selektor från en
#' annan, orelaterad kontrollgrupp nästan alltid har en annan längd.
#'
#' Rör inte klicka_robust()-rader, select/input-rader eller rader som
#' redan har # OBS:-kommentarer av annat slag (t.ex. nedladdningsrelaterade)
#' - bara det enklaste, vanligaste fallet hanteras, så risken att slå
#' ihop fel saker hålls låg.
#'
#' @param rader En teckenvektor med redan genererad kod, en rad (som kan
#'   själv innehålla inbäddade radbrytningar) per inspelad händelse.
#' @return En teckenvektor, kortare om någon kör slogs ihop.
#' @keywords internal
grupp_upprepade_klick <- function(rader) {
  monster <- "^klicka_via_id\\(skrap, '(.+)'(.*)$"
  delar <- regmatches(rader, regexec(monster, rader))
  loop_raknare <- 0
  resultat <- character(0)
  i <- 1
  n <- length(rader)

  while (i <= n) {
    m <- delar[[i]]
    if (length(m) == 0) {
      resultat <- c(resultat, rader[i])
      i <- i + 1
      next
    }

    # Hitta hur langt koren av rader med EXAKT samma "svans" (allt efter
    # CSS-selektorns avslutande citattecken - ev. iframe-argument och/eller
    # kommentar) OCH samma totala selektorlangd stracker sig, med start i
    # rad i. En ensam kryssruta_kommentar()-rad mellan tva matchande klick
    # hoppas over utan att konsumeras - den ligger kvar OROD om kedjan tar
    # slut direkt efter.
    svans <- m[3]
    j <- i
    css_varden <- m[2]
    langd <- nchar(m[2])
    while (j < n) {
      kandidat_idx <- j + 1
      if (kandidat_idx <= n && identical(rader[kandidat_idx], kryssruta_kommentar())) {
        kandidat_idx <- kandidat_idx + 1
      }
      if (kandidat_idx > n) break
      m2 <- delar[[kandidat_idx]]
      if (length(m2) == 0 || !identical(m2[3], svans) || nchar(m2[2]) != langd) break
      j <- kandidat_idx
      css_varden <- c(css_varden, m2[2])
    }

    if (length(css_varden) >= 3) {
      prefix <- gemensam_prefix(css_varden)
      suffix <- gemensam_suffix(css_varden, max_langd = min(nchar(css_varden)) - nchar(prefix))
      varden <- substr(css_varden, nchar(prefix) + 1, nchar(css_varden) - nchar(suffix))
      # Bara en genuin mall om mellandelen faktiskt finns (inte tom) och
      # ar unik for varje rad - annars ar det nog bara en slump att de
      # rakar likna varandra, och radernas ordning/identitet kan sakna
      # betydelse for att dedras ur en ihopslagen loop pa ett sakert satt.
      if (all(nzchar(varden)) && !anyDuplicated(varden)) {
        # prefix/suffix/varden ar utklippta ur en strang som redan gatt
        # genom aria_stad() (i generera_rad()) - DEN escapar redan bade
        # bakstreck (fordubblade) OCH BADA citattecken (aven ett candidat
        # av typen aria-label/title som bygger sin css som
        # '[aria-label="VARDE"]' far sina literala dubbla citattecken
        # escapade till \" av aria_stad(), eftersom den kors pa HELA
        # css-strangen i kandidat_till_enkel_kod()/kandidat_till_listrad(),
        # inte bara pa det inre VARDE-et). Resultatet ar darfor redan
        # sakert att klistra in oförändrat i EN NY strang oavsett om den
        # omges av enkla eller dubbla citattecken - bakstreck-escaperingen
        # ar identisk for bada citattecken-stilarna i R, och citattecknen
        # sjalva ar redan escapade pa bada hall. Ytterligare en omgang
        # escapering (som tidigare gjordes har) skulle istallet FELAKTIGT
        # fordubbla redan fordubblade bakstreck och ge trasiga CSS-escapes
        # (t.ex. "\\32" bli "\\\\32" i stallet for att forbli "\\32").
        loop_raknare <- loop_raknare + 1
        loop_namn <- paste0("klickvarden_", loop_raknare)
        kommentar <- regmatches(svans, regexpr("  # OBS:.*$", svans))
        kod_svans <- if (length(kommentar) > 0 && nzchar(kommentar)) {
          sub("  # OBS:.*$", "", svans)
        } else {
          svans
        }
        resultat <- c(
          resultat,
          paste0(
            "# ", length(varden), " likadana klick i rad ersattes med en loop - ",
            "redigera vektorn nedan for att styra vilka varden som klickas."
          ),
          paste0(
            "# OBS: varje varde ar bara den DEL av originalselektorn som ",
            "skilde sig mellan klicken - inte nodvandigtvis t.ex. en hel ",
            "kommunkod. Jamfor mot en ursprunglig rad om du vill lagga till ",
            "fler varden."
          ),
          if (length(kommentar) > 0 && nzchar(kommentar)) {
            paste0("# ", sub("^  # OBS: ", "", kommentar))
          },
          paste0(
            loop_namn, " <- c(",
            paste0('"', varden, '"', collapse = ", "),
            ")"
          ),
          paste0("purrr::walk(", loop_namn, ", function(varde) {"),
          paste0(
            "  klicka_via_id(skrap, paste0(\"", prefix, "\", varde, \"", suffix, "\")", kod_svans
          ),
          "})"
        )
        i <- j + 1
        next
      }
    }

    resultat <- c(resultat, rader[i:j])
    i <- j + 1
  }

  resultat
}

#' Generera ett komplett R-skript från en logg av inspelade händelser
#'
#' Klick som faktiskt bekräftades ge en nedladdning under inspelningen
#' (kör via `inspelningsgadget_starta()`: en ny fil sågs dyka upp i
#' nedladdningsmappen - se observe-blocket i `inspelningsgadget_starta()`,
#' kolumnen `nedladdning_bekraftad`) wrappas automatiskt i
#' `hamta_nedladdning()` (i sin tur wrappad i `tryCatch()`) istället för
#' ett bart klick, och numreras (`fil_1`, `fil_2`, ...) om flera
#' förekommer. Misslyckas ett sådant klick vid en senare körning (ingen
#' fil dyker upp) skriver skriptet ut ett tydligt meddelande om VILKET
#' klick det gällde och fortsätter till nästa rad, istället för att hela
#' skriptet stannar.
#'
#' Klick som bara *misstänks* vara en nedladdning (identifierat via
#' `troligNedladdning()` i `injicera_inspelning()`: ord som "Ladda
#' ner"/"Exportera"/"Download" i elementets text/aria-label/title, men
#' ingen fil observerades faktiskt dyka upp under inspelningen) wrappas
#' INTE automatiskt - bara en `# OBS:`-kommentar läggs till, eftersom
#' detta oftast är ett menyöppnande mellansteg snarare än själva
#' nedladdningen. Detsamma gäller klick vars nedladdning påbörjades men
#' avbröts innan någon fil blev klar. Saknas `nedladdning_bekraftad`-kolumnen helt (t.ex.
#' handredigerade/ihopklistrade omgångar, inte från gadgeten) faller
#' funktionen tillbaka på den osäkrare textgissningen rakt av.
#'
#' Innehåller skriptet minst en nedladdning läggs en
#' `vanta_pa_nedladdningar_klara(nedladdningsmapp)`-rad in precis innan
#' `stang_skrapsession(skrap)` längst ner - annars riskerar en nedladdning
#' som fortfarande pågår (t.ex. triggad av ett sista, icke-wrappat klick
#' som ändå råkar ge en fil vid en senare körning) att avbrytas mitt i.
#'
#' Minst tre konsekutiva `klicka_via_id()`-rader som bara skiljer sig åt i
#' en sammanhängande del av CSS-selektorn (vanligt när en lista med
#' kryssrutor/alternativ spelas in en i taget, t.ex. samtliga kommuner i
#' ett län) slås ihop till en `purrr::walk()`-loop över en namngiven
#' vektor (`klickvarden_1`, `klickvarden_2`, ... om flera körer
#' förekommer) - se `grupp_upprepade_klick()`. Vektorn går att redigera
#' direkt i det genererade skriptet för att styra exakt vilka värden som
#' klickas vid en senare körning, istället för att behöva ändra själva
#' koden.
#'
#' @param handelser Tibble från lasa_av_inspelning() (kan vara flera
#'   sammanslagna omgångar).
#' @param url Valfri startadress att lägga in en open_url()-rad för (följt
#'   av en `vanta_pa_stabil_dom(skrap, stabil_tid = 1)`-rad, så tunga
#'   ensidesappar hinner bli JavaScript-klara innan första klicket, även
#'   när skriptet körs i ett svep utan de pauser en manuell körning
#'   rad-för-rad annars ger "gratis").
#' @param nedladdningsmapp Mapp som läggs in som en `nedladdningsmapp <- ...`
#'   -rad i skriptets huvud, bara om minst en nedladdning spelades in.
#'   Default NULL: lägger in en `hitta_nedladdningsmapp()`-rad istället för
#'   en bokstavlig sökväg, så skriptet själv hittar en rimlig mapp (den
#'   inloggade användarens Downloads-mapp, se `hitta_nedladdningsmapp()`)
#'   även på en annan dator - och du slipper byta ut en platshållarsökväg
#'   för hand varje gång. Ange en egen sökväg här för att istället lägga in
#'   den bokstavligt i skriptet.
#' @return En sammanhängande textsträng med R-kod.
#' @export
generera_skript <- function(handelser, url = NULL,
                            nedladdningsmapp = NULL) {
  if (nrow(handelser) == 0) {
    return("# Inga händelser inspelade ännu.")
  }
  rlang::check_installed("purrr", reason = "for att generera skriptet")

  # Avgor VILKA klick som ska wrappas i hamta_nedladdning(). Kommer
  # handelser fran inspelningsgadget_starta() finns kolumnen
  # nedladdning_bekraftad - satt TRUE bara om en fil faktiskt sags dyka upp
  # i nedladdningsmappen under inspelningen (se observe-blocket i
  # inspelningsgadget_starta()). Den är ett mycket starkare facit än
  # troligNedladdning()s textgissning (kolumnen nedladdning) och används då
  # istället, så t.ex. en meny-öppnande knapp som råkar ha ordet "download"
  # i sin aria-label men aldrig själv ger en fil slipper wrappas i onödan.
  # Saknas kolumnen helt (handelser kommer inte från gadgeten, t.ex.
  # handredigerade/ihopklistrade omgångar) faller vi tillbaka på den gamla
  # textgissningen rakt av, som förut.
  har_facit <- "nedladdning_bekraftad" %in% names(handelser)
  handelser$ska_wrappas <- if (har_facit) {
    !is.na(handelser$nedladdning_bekraftad) & handelser$nedladdning_bekraftad
  } else {
    handelser$nedladdning
  }

  # Numrerar nedladdningarna i den ordning de spelades in (1, 2, 3, ...),
  # så flera nedladdningar i samma inspelning får unika variabelnamn
  # (fil_1, fil_2, ...) i det genererade skriptet.
  handelser$nedladdning_nr <- cumsum(
    handelser$hantelse == "click" & handelser$ska_wrappas
  )

  losenord_namn <- losenord_namn_for(url)
  rad_till_kod <- function(rad) {
    uttryck <- generera_rad(rad, losenord_namn)
    if (is.na(uttryck)) return(NA_character_)
    # Bara wrappa faktisk kod - inte # OBS:-kommentarer där inget kunde
    # genereras (då finns ju inget klick att trigga nedladdningen med).
    if (!identical(rad$hantelse, "click") || grepl("^\\s*#", uttryck)) {
      return(uttryck)
    }
    if (!isTRUE(rad$ska_wrappas)) {
      if (har_facit && !is.na(rad$nedladdning_guid %||% NA)) {
        return(paste0(
          uttryck,
          "\n# OBS: klicket startade en nedladdning under inspelningen, men den",
          "\n# avbröts innan någon fil blev klar. Wrappa klicket manuellt i",
          "\n# hamta_nedladdning() om det ska ge en fil - se ?hamta_nedladdning."
        ))
      }
      # Flaggades av troligNedladdning() men ingen fil observerades under
      # inspelningen (bara relevant när har_facit - annars hade raden
      # redan wrappats ovan) - sannolikt ett menyöppnande mellansteg.
      if (isTRUE(rad$nedladdning)) {
        return(sprintf(
          '%s\n# OBS: klickets text/aria-label/title innehöll ett\n# nedladdningsrelaterat ord ("ladda ner"/"export"/"download"), men ingen\n# fil observerades faktiskt laddas ner under inspelningen - sannolikt\n# bara ett menyöppnande mellansteg (t.ex. en meny som öppnas innan det\n# riktiga formatvalet). Wrappa klicket manuellt i hamta_nedladdning()\n# om det ÄR tänkt att ladda ner en fil själv - se ?hamta_nedladdning.',
          uttryck
        ))
      }
      return(uttryck)
    }
    lank <- if (is.na(rad$href)) "okänd" else rad$href
    sprintf(
      '# OBS: detta klick %s - kontrollera att det faktiskt laddar ner en\n# fil. Flera sådana klick i rad betyder ofta ett tvåstegsflöde (t.ex.\n# en meny som öppnas följt av det riktiga formatvalet) snarare än\n# ALTERNATIVA metoder för samma fil - ta i så fall bort\n# hamta_nedladdning()-inslagningen kring de steg som bara öppnar något\n# (ett rent klick räcker där) och behåll den bara kring steget som\n# faktiskt producerar en fil. tryCatch() nedan gör att skriptet\n# fortsätter även om just det här klicket inte gav någon fil, istället\n# för att hela skriptet stannar.\n%s  # OBS: satt monster (t.ex. "\\\\.xlsx$") om flera filtyper kan laddas ner. Länk: %s',
      if (har_facit) "sags faktiskt ge en fil under inspelningen" else "har identifierats som en TROLIG nedladdning (inte helt säker)",
      wrappa_nedladdning(uttryck, paste0("fil_", rad$nedladdning_nr)), lank
    )
  }

  rader <- purrr::map_chr(purrr::transpose(handelser), rad_till_kod)
  rader <- rader[!is.na(rader)]
  rader <- grupp_upprepade_klick(rader)

  har_nedladdningar <- any(handelser$ska_wrappas, na.rm = TRUE)
  keyring_kod <- if ("varde_kod" %in% names(handelser)) handelser$varde_kod else NA_character_
  har_losenord <- any(
    handelser$hantelse == "change" & handelser$typ %in% "password" & is.na(keyring_kod)
  )
  
  huvud <- c(
    "# Automatiskt genererat utkast. klicka_via_*()-anropen väntar redan in",
    "# element internt (vanta = TRUE): både en eventuell sidnavigering och,",
    "# därefter, att sidans DOM slutat ändra sig (vanta_pa_stabil_dom() - även",
    "# SPA:er/inbäddade lösningar som Qlik fångas upp, inte bara klassiska",
    "# postbacks). kor_js()-reservlägena pollar på samma sätt via",
    "# vanta_kor_js() - så väntan sköts i regel automatiskt. Kontrollera",
    "# ändå # OBS:-raderna nedan. Har sidan kontinuerligt uppdaterande",
    "# innehåll (en klocka, en auto-uppdaterande widget) som gör att",
    "# DOM-väntan aldrig blir 'stabil', sätt dom_stabil_tid = NULL på",
    "# klick i den delen av skriptet.",
    "#",
    "# Klick där flera identifierare (id/aria-label/title/text/klass) visade",
    "# sig unika vid inspelningen blir klicka_robust(skrap, list(...)) -",
    "# den provar kandidaterna i tur och ordning och skriver ut (message())",
    "# vilken som faktiskt träffade. testa_skript() provkör skriptet, tar bort",
    "# kandidater som inte fungerar och rättar till nedladdningarna nedan.",
    "#",
    "# fil_N <- tryCatch(hamta_nedladdning(...), error = ...) läggs bara in",
    "# runt klick där en fil faktiskt sågs dyka upp i nedladdningsmappen",
    "# under inspelningen (spelades den in via inspelningsgadget_starta()) -",
    "# ett rent menyöppnande klick som råkar ha ett nedladdningsrelaterat",
    "# ord i sin text/aria-label wrappas numera INTE i onödan. tryCatch()",
    "# gör ändå att skriptet fortsätter (med ett tydligt meddelande) om",
    "# ett sådant klick oväntat inte ger någon fil vid en senare körning.",
    "#",
    "# vanta_pa_stabil_dom() direkt efter open_url() nedan ger tunga",
    "# SPA:er/Qlik-baserade sidor tid att initiera KLART (inte bara ladda",
    "# in HTML/JS) innan första klicket - körs skriptet manuellt rad för",
    "# rad hinner sidan ofta bli klar \"gratis\" (tiden det tar att läsa och",
    "# köra nästa rad), men körs hela skriptet i ett svep kan annars det",
    "# FÖRSTA klicket (särskilt ett som inte är wrappat i",
    "# hamta_nedladdning() och därför saknar egen väntan/bekräftelse) ske",
    "# innan sidans egna klick-hanterare hunnit kopplas in, och resultera",
    "# i att en nedladdning tyst uteblir trots att klicket \"lyckades\".",
    if (any(grepl("keyring", keyring_kod, fixed = TRUE))) c(
      "#",
      "# Inloggningsuppgifterna hämtas från keyring. Saknas posten eller",
      "# paketet frågar skriptet efter dem - se ?hamta_keyring."
    ),
    if (har_losenord) c(
      "#",
      "# Lösenordet sparas aldrig i skriptet. hamta_losenord() läser det från",
      paste0("# miljövariabeln ", losenord_namn, ", eller frågar efter det om den"),
      "# saknas. Slipp frågan: lägg till raden nedan i .Renviron (öppna med",
      "# usethis::edit_r_environ()) och starta om R.",
      paste0("#   ", losenord_namn, "=ditt_lösenord"),
      if (any(grepl("hamta_anvandare", keyring_kod, fixed = TRUE))) {
        paste0("#   ", sub("LOSENORD$", "ANVANDARE", losenord_namn), "=ditt_användarnamn")
      }
    ),
    "",
    "library(skrapa)",
    "",
    "skrap <- starta_skrapsession(headless = FALSE)",
    if (!is.null(url)) sprintf('selenider::open_url("%s", session = skrap$session)', url),
    if (!is.null(url)) "vanta_pa_stabil_dom(skrap, stabil_tid = 1)",
    if (har_nedladdningar) {
      if (is.null(nedladdningsmapp)) {
        # En LIVE-anropad rad istallet for en bokstavlig sokvag - skriptet
        # hittar da sjalv en rimlig mapp (anvandarens Downloads om den
        # finns) aven pa en annan dator, och du slipper byta ut en
        # platshallarsokvag for hand varje gang.
        "nedladdningsmapp <- hitta_nedladdningsmapp()"
      } else {
        sprintf(
          'nedladdningsmapp <- "%s"  # OBS: byt till önskad mapp',
          # Bakstreck (t.ex. fran Sys.getenv("USERPROFILE"), som pa Windows
          # alltid innehaller bakstreck: "C:\Users\namn") maste bytas ut innan
          # varden skrivs in som en R-strangliteral har - annars tolkar R:s
          # egen parser t.ex. "\U" i den genererade raden som en (trasig)
          # Unicode-escape nar skriptet senare kors, istallet for ett
          # bokstavligt bakstreck. Framatstreck fungerar lika bra i sokvagar
          # pa Windows och behover ingen sadan escaping.
          gsub("\\\\", "/", nedladdningsmapp)
        )
      }
    },
    ""
  )
  
  avslut <- if (har_nedladdningar) {
    # Sista sakerhetsnat: stangs sessionen medan en nedladdning fortfarande
    # pagar avbryts den (filen blir kvar som en ofullstandig
    # .crdownload-fil for alltid) - kan handa om SISTA klicket i skriptet
    # inte ar wrappat i hamta_nedladdning() (t.ex. ett klick som inte
    # bekraftades ge en fil under inspelningen, se OBS-kommentarerna ovan)
    # och det anda rakar producera en fil anda vid en senare korning.
    c("vanta_pa_nedladdningar_klara(nedladdningsmapp)", "stang_skrapsession(skrap)")
  } else {
    "stang_skrapsession(skrap)"
  }

  paste(c(huvud, rader, "", avslut), collapse = "\n")
}

# --- 4. Shiny-gadget (lokal kontrollpanel) ---------------------------------

#' Är sökvägen en tillfällig/ofullständig nedladdningsfil? (internt)
#'
#' Webbläsare skriver en nedladdning till en TILLFÄLLIG fil medan den
#' pågår (t.ex. `namn.xlsx.crdownload` i Chrome/Edge, `.part`/`.tmp` i
#' andra webbläsare) och döper om den till det riktiga filnamnet först
#' när den är klar. Används av `vanta_pa_nedladdningar_klara()` (se
#' `R/skrapning.R`) för att veta när en nedladdning fortfarande pågår.
#'
#' @param sokvag En eller flera sökvägar.
#' @return En logisk vektor, samma längd som `sokvag`.
#' @keywords internal
ar_tempfil <- function(sokvag) {
  namn <- basename(sokvag)
  grepl("\\.(crdownload|tmp|partial|download)$", namn, ignore.case = TRUE) |
    grepl("^(~\\$|\\.~lock)", namn)
}

#' Slå in ett klick i hamta_nedladdning() och tryCatch() (intern)
#'
#' @param klick Koden för klicket.
#' @param namn Variabelnamnet filens sökväg sparas i.
#' @param mapp Koden för nedladdningsmappen.
#' @return Kod som en textsträng.
wrappa_nedladdning <- function(klick, namn, mapp = "nedladdningsmapp") {
  paste0(
    namn, " <- tryCatch(\n  hamta_nedladdning(\n    skrap,\n    trigger = function() {\n      ",
    gsub("\n", "\n      ", klick, fixed = TRUE),
    "\n    },\n    nedladdningsmapp = ", mapp, "\n  ),\n  error = function(e) {\n    message(\"[", namn,
    "] Det har klicket gav INGEN nedladdning (\", conditionMessage(e), \") - fortsatter till nasta del av skriptet.\")\n    NULL\n  }\n)"
  )
}

#' Namn på miljövariabeln för en webbplats lösenord (intern)
#'
#' @param url Webbplatsens adress, eller NULL.
#' @return T.ex. `"SCB_LOSENORD"` för `https://www.scb.se/`.
losenord_namn_for <- function(url) variabelnamn(webbplats_namn(url), "LOSENORD")

#' Bygg namnet på en miljövariabel för en inloggning (intern)
#'
#' @param delar Webbplatsens eller tjänstens namn, ev. även användaren.
#' @param typ `"ANVANDARE"` eller `"LOSENORD"`.
#' @return T.ex. `"SVENSKA_LAG_LOSENORD"`.
variabelnamn <- function(delar, typ) {
  namn <- toupper(gsub("[^A-Za-z0-9]+", "_", paste(delar, collapse = "_")))
  paste0(if (grepl("^[A-Z]", namn)) namn else "SKRAPA", "_", typ)
}

#' Webbplatsens namn utan www och toppdomän (intern)
#'
#' @param url Webbplatsens adress, eller NULL.
#' @return T.ex. `"scb"` för `https://www.scb.se/`, `""` utan adress.
webbplats_namn <- function(url) {
  vard <- sub("^[a-z]+://([^/:?#]*).*$", "\\1", tolower(url %||% ""))
  if (grepl("^[0-9.]*$", vard)) return(vard)
  delar <- strsplit(vard, ".", fixed = TRUE)[[1]]
  utils::tail(utils::head(delar, max(1, length(delar) - 1)), 1)
}

losenord_minne <- new.env(parent = emptyenv())

#' Hämta användarnamn eller lösenord utan att skriva det i skriptet
#'
#' Läser uppgiften från en miljövariabel. Saknas den visas en ruta där du
#' skriver in den (lösenordet döljs), och svaret kommer ihåg tills R startas
#' om. Inspelade skript använder `hamta_losenord()` för alla lösenordsfält.
#'
#' Slipp frågan genom att lägga rader i filen `.Renviron` (öppna den med
#' `usethis::edit_r_environ()`) och starta om R, t.ex.
#' `SCB_LOSENORD=ditt_lösenord`.
#'
#' @param namn Miljövariabelns namn, t.ex. `"SCB_LOSENORD"`.
#' @param fraga_igen Om TRUE, glöm ett tidigare svar och fråga på nytt
#'   (t.ex. om du skrev fel). Påverkar inte miljövariabeln.
#'
#' @return Uppgiften (osynligt). Fel om den saknas och inte går att fråga
#'   efter.
#'
#' @examples
#' \dontrun{
#' textruta_inmatning(skrap, "#namn", hamta_anvandare("SCB_ANVANDARE"))
#' textruta_inmatning(skrap, "#losenord", hamta_losenord("SCB_LOSENORD"))
#' }
#' @export
hamta_losenord <- function(namn, fraga_igen = FALSE) {
  hamta_uppgift(namn, fraga_igen, function() fraga_losenord(paste0("Lösenord (", namn, "): ")))
}

#' @rdname hamta_losenord
#' @export
hamta_anvandare <- function(namn, fraga_igen = FALSE) {
  hamta_uppgift(namn, fraga_igen, function() fraga_anvandare(paste0("Användarnamn (", namn, "): ")))
}

#' Läs en uppgift från miljövariabel, minne eller användaren (intern)
#'
#' @param namn,fraga_igen Se hamta_losenord().
#' @param fraga En funktion som frågar användaren, och ger NULL om det inte
#'   går.
#' @return Uppgiften (osynligt).
hamta_uppgift <- function(namn, fraga_igen, fraga) {
  varde <- Sys.getenv(namn)
  if (nzchar(varde)) return(invisible(varde))

  if (isTRUE(fraga_igen) || is.null(losenord_minne[[namn]])) {
    svar <- fraga()
    if (is.null(svar) || !nzchar(svar)) {
      stop(
        "Inloggningsuppgift saknas. Lagg till raden ", namn, "=... i .Renviron ",
        "(usethis::edit_r_environ()) och starta om R."
      )
    }
    losenord_minne[[namn]] <- svar
  }
  invisible(losenord_minne[[namn]])
}

#' Fråga efter ett användarnamn (intern)
#'
#' I RStudio används en ruta: readline() skulle läsa nästa rad i skriptet som
#' svar när flera rader körs på en gång.
#'
#' @param fraga Texten i rutan.
#' @return Svaret, eller NULL om det avbröts eller sessionen inte är
#'   interaktiv.
fraga_anvandare <- function(fraga) {
  if (!interaktiv()) return(NULL)
  if (rlang::is_installed("rstudioapi") && rstudioapi::isAvailable()) {
    return(rstudioapi::showPrompt("Inloggning", fraga))
  }
  trimws(fraga_text(fraga))
}

#' Fråga efter ett lösenord i en dold ruta (intern)
#'
#' @param fraga Texten i rutan.
#' @return Svaret, eller NULL om det avbröts eller sessionen inte är
#'   interaktiv.
fraga_losenord <- function(fraga) {
  if (interaktiv()) askpass::askpass(fraga) else NULL
}

#' Kopiera ett skript till urklipp och berätta hur det gick (intern)
#'
#' @param skript Skriptet som en textsträng.
#' @return Inget (osynligt TRUE/FALSE: om kopieringen lyckades).
kopiera_till_urklipp <- function(skript) {
  # clipr::write_clip() ger (pa Windows, via utils::writeClipboard())
  # ibland en VARNING istallet for ett fel om urklipp tillfalligt ar
  # upptaget av ett annat program (t.ex. en urklippshanterare, RStudios
  # egen viewer, eller en antivirusprodukt som haller det kort) - koden
  # fortsatte da och pastod felaktigt att kopieringen lyckats. Fangar nu
  # upp varningen, gor ett andra forsok efter en kort paus, och rapporterar
  # arligt om det fortfarande inte gick.
  forsok_kopiera <- function() {
    lyckades <- TRUE
    withCallingHandlers(
      clipr::write_clip(skript),
      warning = function(w) {
        lyckades <<- FALSE
        invokeRestart("muffleWarning")
      }
    )
    lyckades
  }

  kopierat <- FALSE
  if (rlang::is_installed("clipr") && clipr::clipr_available()) {
    kopierat <- tryCatch(forsok_kopiera(), error = function(e) FALSE)
    if (!kopierat) {
      Sys.sleep(0.3)
      kopierat <- tryCatch(forsok_kopiera(), error = function(e) FALSE)
    }
  }

  if (kopierat) {
    message("Skriptet ovan är kopierat till urklipp.")
  } else if (rlang::is_installed("clipr") && clipr::clipr_available()) {
    message(
      "Skriptet ovan kunde INTE kopieras till urklipp - urklipp var ",
      "(aven efter ett andra forsok) upptaget av ett annat program ",
      "(t.ex. en urklippshanterare eller antivirusprodukt). Kopiera ",
      "manuellt fran konsolen ovan."
    )
  } else {
    message(
      "Skriptet ovan kunde INTE kopieras till urklipp (paketet 'clipr' ",
      "saknas eller urklipp är otillgängligt i den här miljön) - kopiera ",
      "manuellt från konsolen ovan."
    )
  }
  invisible(kopierat)
}

#' Koppla ihop nyupptäckta färdiga filer med de klick som orsakade dem (internt)
#'
#' Används av `inspelningsgadget_starta()`s pollningsloop (och en sista gång
#' i `avsluta_med_skript()`) för att avgöra VILKA klick som faktiskt gav en
#' nedladdning. Till skillnad från att bara kreditera det äldsta obekräftade
#' klicket (som gör att ett klick som ALDRIG ger en fil - t.ex. att öppna en
#' meny eller välja en rad i en lista - fastnar som obekräftat i evighet och
#' felaktigt kapar åt sig krediten för en SENARE, orelaterad nedladdning):
#' varje nyupptäckt fil kopplas till det SENASTE obekräftade klicket som
#' hann ske innan filen upptäcktes, inom ett tidsfönster (`fonster_sek`) -
#' och om något av de klicken redan flaggats av `troligNedladdning()` (i
#' injicera_inspelning()s JS, kolumnen `nedladdning`) OCH flaggades för
#' högst `trolig_fonster_sek` sekunder sedan föredras det framför ett
#' nyare, oflaggat klick i samma fönster. Den extra tidsgränsen på
#' flaggan (kortare än `fonster_sek`) hindrar ett GAMMALT felflaggat
#' klick (t.ex. ett klick vars click-event av misstag landade på en stor
#' behållare med nedladdningsrelaterad text någonstans i sig, se
#' `troligNedladdning()`) från att vinna över ett FÄRSKT, oflaggat men
#' faktiskt korrekt klick.
#'
#' @param handelser Tibblen från `inspelningsgadget_starta()`s
#'   `handelser()` - måste ha kolumnerna `hantelse`, `tid` (ms sedan epoch,
#'   samma klocka som JS:ens `Date.now()`), `nedladdning` och
#'   `nedladdning_bekraftad`.
#' @param antal_nya Antal nyupptäckta färdiga filer sedan förra pollningen.
#' @param observerad_ms Tidpunkten (ms sedan epoch, `as.numeric(Sys.time()) * 1000`)
#'   då filerna upptäcktes.
#' @param fonster_sek Hur långt tillbaka i tiden (sekunder) ett obekräftat
#'   klick får ligga för att fortfarande vara en kandidat. Default 120 -
#'   ett klick äldre än det är orimligt långt ifrån att vara orsaken.
#' @param trolig_fonster_sek Hur långt tillbaka i tiden (sekunder) ett
#'   `troligNedladdning()`-flaggat klick får ligga för att få förtur
#'   framför ett nyare, oflaggat klick. Default 15 - betydligt kortare än
#'   `fonster_sek`, eftersom en flagga bara är en rimlig förtursregel när
#'   den är färsk; är den gammal är det senaste klicket oavsett flagga en
#'   säkrare gissning.
#' @param guid Webbläsarens guid för nedladdningen. Sparas i kolumnen
#'   `nedladdning_guid` på det krediterade klicket, så att krediten kan
#'   återkallas om nedladdningen avbryts (se
#'   `bearbeta_nedladdningshandelser()`). Default NA: kolumnen rörs inte.
#' @return `handelser`, med `nedladdning_bekraftad` (och `nedladdning_guid`)
#'   uppdaterad för de klick som krediterades.
#' @keywords internal
bekrafta_nedladdningar <- function(handelser, antal_nya, observerad_ms,
                                    fonster_sek = 120, trolig_fonster_sek = 15,
                                    guid = NA_character_) {
  if (antal_nya == 0 || nrow(handelser) == 0) return(handelser)
  if (!is.na(guid) && !"nedladdning_guid" %in% names(handelser)) {
    handelser$nedladdning_guid <- NA_character_
  }
  purrr::reduce(seq_len(antal_nya), .init = handelser, function(df, i) {
    pool <- which(
      df$hantelse == "click" & is.na(df$nedladdning_bekraftad) &
        df$tid <= observerad_ms & df$tid >= observerad_ms - fonster_sek * 1000
    )
    if (length(pool) == 0) return(df)
    troliga <- pool[df$nedladdning[pool] %in% TRUE &
                       df$tid[pool] >= observerad_ms - trolig_fonster_sek * 1000]
    if (length(troliga) > 0) pool <- troliga
    vald <- pool[which.max(df$tid[pool])]
    df$nedladdning_bekraftad[vald] <- TRUE
    if (!is.na(guid)) df$nedladdning_guid[vald] <- guid
    df
  })
}

#' Bearbeta köade CDP-nedladdningshändelser och uppdatera krediter (internt)
#'
#' Tar en lista med nedladdningshändelser (byggd av
#' `inspelningsgadget_starta()`s `Browser.downloadWillBegin`/
#' `downloadProgress`-callbacks, se dess dokumentation för varför CDP:s
#' egna händelser används istället för att gissa från filsystemet) och
#' applicerar dem i ordning: varje NY `start`-händelse (ett guid som inte
#' redan finns i `nedladdningar`) registreras och krediterar exakt ETT
#' klick via `bekrafta_nedladdningar()`, med den händelsens EGEN tidpunkt
#' - inte en delad "nu"-tidpunkt för hela kön - så flera nedladdningar i
#' samma pollning fortfarande krediteras var för sig i rätt ordning. En
#' `progress`-händelse (bara `completed`/`canceled` köas - se
#' `downloadProgress`-callbacken) uppdaterar bara statusen för ett redan
#' känt guid; saknas guidet (progress utan föregående start, borde
#' normalt inte inträffa) görs ingenting.
#'
#' En `canceled`-nedladdning gav aldrig någon fil, så klickets kredit
#' återkallas - annars får det genererade skriptet fler `fil_N`-block än
#' det finns filer. `nedladdning_bekraftad` återställs till NA (inte
#' FALSE), så att klicket kan krediteras på nytt om webbläsaren startar om
#' samma nedladdning under ett nytt guid. `nedladdning_guid` behålls som
#' spår av att en nedladdning påbörjades - `generera_skript()` använder det
#' för att lägga till en `# OBS:`-kommentar.
#'
#' @param ko En lista händelser, var och en en lista med `typ` ("start"
#'   eller "progress"), `guid`, `filnamn`, `status`, `ms` (ms sedan
#'   epoch, samma klocka som `Date.now()`/`as.numeric(Sys.time()) * 1000`).
#' @param handelser Tibblen från `inspelningsgadget_starta()`s
#'   `handelser()` - se `bekrafta_nedladdningar()`.
#' @param nedladdningar En tibble (`guid`, `start_ms`, `filnamn`,
#'   `status`) över kända nedladdningar så här långt.
#' @return En lista med `handelser` och `nedladdningar`, båda uppdaterade.
#' @keywords internal
bearbeta_nedladdningshandelser <- function(ko, handelser, nedladdningar) {
  for (h in ko) {
    if (identical(h$typ, "start")) {
      if (h$guid %in% nedladdningar$guid) next
      nedladdningar <- dplyr::bind_rows(nedladdningar, tibble::tibble(
        guid = h$guid, start_ms = h$ms,
        filnamn = if (is.null(h$filnamn)) NA_character_ else h$filnamn,
        status = NA_character_
      ))
      handelser <- bekrafta_nedladdningar(handelser, 1, h$ms, guid = h$guid)
    } else if (identical(h$typ, "progress")) {
      idx <- which(nedladdningar$guid == h$guid)
      if (length(idx) == 0) next
      nedladdningar$status[idx] <- h$status
      if (identical(h$status, "canceled")) {
        message("[inspelning] en nedladdning avbröts (guid ", h$guid, ")")
        if ("nedladdning_guid" %in% names(handelser)) {
          handelser$nedladdning_bekraftad[handelser$nedladdning_guid %in% h$guid] <- NA
        }
      }
    }
  }
  list(handelser = handelser, nedladdningar = nedladdningar)
}

#' Kör inspelningsgadgeten
#'
#' Startar en synlig skrapsession, injicerar inspelnings-JS:en, och visar
#' en liten kontrollpanel (miniUI-gadget) med en pollningstimer som var
#' 500:e ms läser av nya händelser och uppdaterar en live-logg samt det
#' genererade skriptet.
#'
#' När du trycker **Done** skrivs det genererade skriptet ut i konsolen med
#' `cat()`, och kopieras till urklipp (kräver paketet `clipr` - saknas det,
#' eller är urklipp otillgängligt i miljön, skrivs bara ett meddelande om
#' det istället, skriptet skrivs ut ändå).
#'
#' Loggar du in under inspelningen får du först välja en post i keyring
#' (eller spara en ny) som skriptet ska hämta användarnamn och lösenord från.
#' Bara tjänster och användarnamn visas. Utan paketet keyring kan skriptet
#' istället fråga efter uppgifterna när det körs. Svarar du nej skrivs
#' användarnamnet ut i klartext och lösenordet ersätts med
#' [hamta_losenord()].
#'
#' Stängs det synliga webbläsarfönstret manuellt (istället för att trycka
#' Done/Cancel i gadgeten) upptäcks det automatiskt inom en halv sekund -
#' gadgeten avslutas då på samma sätt som Done (skriptet för det som redan
#' hanns spelas in skrivs ut/kopieras), istället för att fastna i en
#' oändlig loop av "Session and underlying target have been closed"-fel.
#'
#' Sätt `options(skrapa.debug = TRUE)` innan start för att i R-konsolen
#' (via `message()`) se exakt vilka nedladdningshändelser webbläsaren
#' rapporterar och vilket klick som krediteras för varje - användbart om
#' ett genererat skript wrappar fel klick i `hamta_nedladdning()` och du
#' vill förstå varför.
#'
#' @param url Valfri adress att öppna direkt vid start.
#' @param nedladdningsmapp Mapp som nedladdningar sparas i REDAN UNDER
#'   inspelningen (för att kunna bekräfta riktiga nedladdningar, se
#'   `generera_skript()`), och som läggs in i det genererade skriptets
#'   huvud. Default NULL: `hitta_nedladdningsmapp()` används - dels för
#'   själva inspelningen, dels som en `hitta_nedladdningsmapp()`-rad
#'   (inte en bokstavlig sökväg) i det genererade skriptet, så det även
#'   fungerar på en annan dator. Ange en egen sökväg för att istället
#'   använda (och lägga in bokstavligt) just den mappen.
#' @param testa_fardigt_skript Om TRUE (default), fråga när inspelningen är klar om
#'   skriptet ska testas direkt med [testa_skript()]. Svarar du ja returneras
#'   (och kopieras till urklipp) den städade versionen istället. Går testet
#'   inte att genomföra behålls det inspelade skriptet. FALSE hoppar över
#'   frågan och testet.
#' @param ... Vidarebefordras till starta_skrapsession() (t.ex. browser_path),
#'   både vid inspelningen och testet.
#'
#' @return Skriptet som en textsträng (osynligt), eller NULL om du tryckte
#'   Cancel.
#'
#' @examples
#' \dontrun{
#' skript <- inspelningsgadget_starta(url = "https://exempel.se/formular")
#' cat(skript)
#' }
#' @export
inspelningsgadget_starta <- function(url = NULL, nedladdningsmapp = NULL,
                                     testa_fardigt_skript = TRUE, ...) {
  rlang::check_installed(
    c("shiny", "miniUI", "dplyr", "tibble", "purrr"),
    reason = "for att kora inspelningsgadgeten (inspelningsgadget_starta())"
  )

  # Sparar undan om anvandaren sjalv angav en mapp, eftersom
  # generera_skript() nedan ska fa NULL (inte den har upplosta mappen) om
  # ingen gjorde det - annars skulle det genererade skriptet fa en
  # bokstavlig sokvag fran DEN HAR datorn inbakad, istallet for den
  # portabla hitta_nedladdningsmapp()-raden.
  nedladdningsmapp_angiven <- !is.null(nedladdningsmapp)
  if (is.null(nedladdningsmapp)) {
    nedladdningsmapp <- hitta_nedladdningsmapp()
  }
  # Till generera_skript(): NULL om anvandaren inte sjalv angav en mapp (se
  # ovan), sa det genererade skriptet far den portabla
  # hitta_nedladdningsmapp()-raden istallet for en sokvag fran DEN HAR
  # datorn inbakad.
  nedladdningsmapp_skript <- if (nedladdningsmapp_angiven) nedladdningsmapp else NULL

  ui <- miniUI::miniPage(
    miniUI::gadgetTitleBar("Skrapinspelning"),
    miniUI::miniTabstripPanel(
      miniUI::miniTabPanel(
        "Logg", icon = shiny::icon("list"),
        miniUI::miniContentPanel(
          shiny::actionButton("stoppa_inspelning", "Pausa/återuppta inspelning"),
          shiny::textOutput("status_rad"),
          shiny::uiOutput("logg_tabell")
        )
      ),
      miniUI::miniTabPanel(
        "Genererad kod", icon = shiny::icon("code"),
        miniUI::miniContentPanel(
          shiny::verbatimTextOutput("kod_output")
        )
      )
    )
  )
  
  server <- function(input, output, session) {
    
    skrap <- starta_skrapsession(headless = FALSE, view = FALSE, ...)
    tryCatch(stang_extra_flikar(skrap), error = function(e) {
      message("[inspelning] kunde inte stänga extra-flik: ", conditionMessage(e))
    })
    if (!is.null(url)) {
      selenider::open_url(url, session = skrap$session)
    }
    injicera_inspelning(skrap)

    # Slar pa riktiga nedladdningar till nedladdningsmapp redan under
    # inspelningen (annars har Edge ingen installning alls och nedladdningar
    # kan hamna i webblasarens vanliga nedladdningsmapp, eller blockeras).
    # Detta ar ocksa vad som gor det mojligt att nedan bekrafta VERKLIGA
    # nedladdningar - se kor_nedladdningskontroll()/bekrafta_nedladdningar() -
    # istallet for att bara gissa pa klickets text/aria-label som
    # troligNedladdning() gor.
    tryCatch(stall_in_nedladdningsmapp(skrap, nedladdningsmapp), error = function(e) {
      message("[inspelning] kunde inte stalla in nedladdningsmapp: ", conditionMessage(e))
    })

    # Bekraftar VERKLIGA nedladdningar via webblasarens EGNA CDP-handelser
    # (Browser.downloadWillBegin/downloadProgress, pa-slagna av
    # eventsEnabled = TRUE i stall_in_nedladdningsmapp()) istallet for att
    # gissa fran filsystemet. Provade bade filnamnsjamforelse och
    # mtime-jamforelse i tidigare forsok - ingen av dem racker: sidan
    # anvander FASTA filnamn som skrivs over mellan geografinivaer, och
    # tva nedladdningar som blir klara inom samma 500ms-pollning (vanligt
    # vid tva snabba klick i rad, t.ex. Konsumtion direkt foljt av
    # Produktion) rankas da som EN enda andring - och Windows/antivirus
    # kan i efterhand rora en redan fardig fils mtime (markering om att
    # filen kommer fran internet, skanning), vilket ger en FALSK extra
    # andring. En mapp kan inte skilja de har fallen at - men webblasaren
    # vet exakt: varje nedladdning far ett eget, unikt guid fran
    # downloadWillBegin (en gang per nedladdning, oavsett filnamn), och
    # downloadProgress rapporterar nar den blir completed/canceled.
    #
    # Callbacken kors utanfor Shinys reaktiva kontext (chromote hanterar
    # dem via sin egen event-loop) - skriver darfor INTE till en
    # reactiveVal direkt i dem, utan bara till en vanlig (icke-reaktiv)
    # miljo (dl_ko). kor_nedladdningskontroll() (i pollningsloopen nedan)
    # tommer sedan kon och uppdaterar handelser() dar det ar sakert.
    # Registreras bara pa webblasarniva (skrap$chrom) - den fangar aven
    # nedladdningar fran nya flikar/popup-fonster, och skickar SAMMA guid
    # som flikniva skulle ge (ingen anledning att lyssna pa bada).
    dl_ko <- new.env()
    dl_ko$h <- list()
    nedladdningar_store <- new.env()
    nedladdningar_store$tbl <- tibble::tibble(
      guid = character(), start_ms = double(), filnamn = character(), status = character()
    )
    avreg_start <- NULL
    avreg_progress <- NULL
    tryCatch({
      avreg_start <- skrap$chrom$Browser$downloadWillBegin(callback_ = function(e) {
        dl_ko$h[[length(dl_ko$h) + 1]] <- list(
          typ = "start", guid = e$guid, filnamn = e$suggestedFilename %||% NA_character_,
          status = NA_character_, ms = as.numeric(Sys.time()) * 1000
        )
      })
      avreg_progress <- skrap$chrom$Browser$downloadProgress(callback_ = function(e) {
        if (!identical(e$state, "inProgress")) {
          dl_ko$h[[length(dl_ko$h) + 1]] <- list(
            typ = "progress", guid = e$guid, filnamn = NA_character_,
            status = e$state, ms = as.numeric(Sys.time()) * 1000
          )
        }
      })
    }, error = function(e) {
      message("[inspelning] kunde inte lyssna pa nedladdningshandelser: ", conditionMessage(e))
    })

    pausad <- shiny::reactiveVal(FALSE)
    senaste_fel <- shiny::reactiveVal(NULL)
    handelser <- shiny::reactiveVal(
      tibble::tibble(
        hantelse = character(), tid = double(), tag = character(),
        id = character(), id_antal = double(), id_antal_synligt = double(), klass = character(), text = character(),
        namn = character(), typ = character(), varde = character(),
        vald_text = character(), iframe = character(), sokvag = character(),
        text_antal = double(), klass_text_antal = double(),
        variant_klass = character(), text_variant_antal = double(),
        aria_label = character(), aria_label_antal = double(),
        etikett = character(), etikett_antal = double(),
        title = character(), title_antal = double(),
        href = character(), nedladdning = logical(), markerad = logical(),
        nedladdning_bekraftad = logical(), nedladdning_guid = character()
      )
    )
    
    shiny::observeEvent(input$stoppa_inspelning, {
      pausad(!pausad())
    })

    # Tommer dl_ko (fylld av CDP-callbackerna ovan) och applicerar
    # handelserna via bearbeta_nedladdningshandelser() - se dess
    # dokumentation for sjalva krediteringslogiken. generera_skript()
    # anvander nedladdning_bekraftad istallet for troligNedladdning()s
    # textgissning for att avgora vilka klick som ska wrappas i
    # hamta_nedladdning() - sa en meny-oppnande knapp som rakar ha ett ord
    # som "download" i sin aria-label (men aldrig sjalv producerar en fil)
    # slipper felaktigt wrappas och ge ett oskyldigt men forvirrande
    # "ingen nedladdning"-fel i det genererade skriptet.
    # Anropas bade fran pollningsloopen nedan OCH en sista gang fran
    # avsluta_med_skript() innan sessionen stangs - annars skulle en
    # nedladdning som precis startat kunna missa bade sista 500ms-tick:en
    # och sjalva avregistreringen av callbackerna.
    kor_nedladdningskontroll <- function() {
      if (length(dl_ko$h) == 0) return(invisible(NULL))
      ko <- dl_ko$h
      dl_ko$h <- list()

      felsok <- isTRUE(getOption("skrapa.debug", FALSE))
      if (felsok) {
        for (h in ko) {
          message(sprintf(
            "[skrapa.debug] handelse: typ=%s guid=%s fil=%s status=%s (%s)",
            h$typ, h$guid,
            if (is.na(h$filnamn)) "" else h$filnamn,
            if (is.na(h$status)) "" else h$status,
            format(Sys.time(), "%H:%M:%OS3")
          ))
        }
      }

      fore <- handelser()
      resultat <- bearbeta_nedladdningshandelser(ko, fore, nedladdningar_store$tbl)
      nedladdningar_store$tbl <- resultat$nedladdningar

      if (felsok) {
        for (i in which(is.na(fore$nedladdning_bekraftad) & !is.na(resultat$handelser$nedladdning_bekraftad))) {
          text_kort <- if (is.na(resultat$handelser$text[i])) "" else substr(resultat$handelser$text[i], 1, 40)
          message(sprintf(
            "[skrapa.debug] kredit: rad %d, text '%s', nedladdning=%s",
            i, text_kort, resultat$handelser$nedladdning[i]
          ))
        }
      }

      handelser(resultat$handelser)
    }

    timer <- shiny::reactiveTimer(500)
    shiny::observe({
      timer()
      if (isTRUE(pausad())) return()

      # Stangs webblasarfonstret av anvandaren (istallet for Done/Cancel i
      # gadgeten) dor Edge-processen, och varje efterfoljande pollning skulle
      # annars bara stapla pa sig samma "Session and underlying target have
      # been closed"-fel 2 ganger/sekund i all evighet tills anvandaren sjalv
      # trycker Cancel. Kollar darfor om processen fortfarande lever INNAN
      # den forsoker prata med den, och avslutar da gadgeten automatiskt -
      # pa samma satt som Done (det som redan spelats in ska inte ga forlorat
      # bara for att webblasaren stangdes för tidigt).
      if (!skrap$process$is_alive()) {
        message("[inspelning] Webblasaren verkar ha stangts - avslutar inspelningen automatiskt.")
        avsluta_med_skript()
        return()
      }

      # Återinjicera vid varje tick - idempotent, och avgörande efter en
      # sidladdning (t.ex. cookiebanner-val som gör en full reload), då
      # webbläsarens JS-kontext nollställs och lyssnaren från förra sidan
      # inte längre finns kvar. Fel loggas (istället för att tystas) så att
      # ihållande problem (t.ex. trasig exekveringskontext eller att sidan
      # bytt CDP-target) syns i R-konsolen istället för att bara se ut som
      # "inget registreras".
      tryCatch(
        injicera_inspelning(skrap),
        error = function(e) {
          senaste_fel(paste("injicera_inspelning:", conditionMessage(e)))
          message("[inspelning] injicera_inspelning fel: ", conditionMessage(e))
        }
      )

      nya <- tryCatch(
        lasa_av_inspelning(skrap),
        error = function(e) {
          senaste_fel(paste("lasa_av_inspelning:", conditionMessage(e)))
          message("[inspelning] lasa_av_inspelning fel: ", conditionMessage(e))
          NULL
        }
      )
      if (!is.null(nya) && nrow(nya) > 0) {
        handelser(dplyr::bind_rows(handelser(), nya))
      }

      kor_nedladdningskontroll()
    })

    output$status_rad <- shiny::renderText({
      fel <- senaste_fel()
      if (is.null(fel)) "Status: OK" else paste("Status: senaste fel -", fel)
    })
    
    output$logg_tabell <- shiny::renderUI({
      df <- handelser() |>
        dplyr::select(hantelse, tag, id, klass, text, aria_label, etikett, title, vald_text, varde, markerad, iframe, sokvag)
      if (nrow(df) == 0) return(shiny::tags$em("Inga händelser inspelade ännu."))
      
      kolumner <- names(df)
      cell_stil <- paste(
        "white-space: nowrap; overflow: hidden; text-overflow: ellipsis;",
        "max-width: 220px; display: block;"
      )
      
      rubrikrad <- shiny::tags$tr(
        lapply(kolumner, function(k) {
          shiny::tags$th(
            k,
            style = "text-align: left; padding: 4px 8px; border-bottom: 2px solid #ccc; white-space: nowrap;"
          )
        })
      )
      datarader <- lapply(seq_len(nrow(df)), function(i) {
        shiny::tags$tr(
          lapply(kolumner, function(k) {
            varde_i <- df[[k]][i]
            varde_txt <- if (is.na(varde_i)) "" else as.character(varde_i)
            shiny::tags$td(
              style = "padding: 4px 8px; border-bottom: 1px solid #eee; max-width: 220px;",
              shiny::tags$div(varde_txt, title = varde_txt, style = cell_stil)
            )
          })
        )
      })
      
      shiny::tags$table(
        style = "width: 100%; border-collapse: collapse; table-layout: fixed; font-size: 12px;",
        shiny::tags$thead(rubrikrad),
        shiny::tags$tbody(datarader)
      )
    })
    
    output$kod_output <- shiny::renderText({
      generera_skript(handelser(), url = url, nedladdningsmapp = nedladdningsmapp_skript)
    })
    
    # Delad av input$done och auto-avslut nar webblasaren stangs av
    # anvandaren (se pollningsloopen ovan) - bygger och skriver ut det
    # genererade skriptet, forsoker kopiera det till urklipp, och avslutar
    # gadgeten. stang_skrapsession() tal om en redan dod process/session
    # fint (try()/tyst() internt), sa den ar sakstalld aven i auto-fallet.
    #
    # Innan sessionen stangs: lasa in de sista handelserna och vanta in en
    # eventuell PAGAENDE nedladdning (via samma CDP-handelser som
    # kor_nedladdningskontroll() - en nedladdning kan starta flera
    # sekunder EFTER klicket medan servern bygger filen, sa det racker
    # inte att bara vanta en kort, fast paus), och kor sedan
    # nedladdningskontrollen EN sista gang innan callbackerna
    # avregistreras - annars skulle en nedladdning som startades strax
    # innan Done trycktes (eller strax innan webblasarfonstret stangdes)
    # kunna missa bade sista 500ms-tick:en i pollningsloopen OCH hinna bli
    # avbruten av att stang_skrapsession() dodar webblasarprocessen mitt i.
    avsluta_med_skript <- function() {
      if (skrap$process$is_alive()) {
        nya <- tryCatch(
          lasa_av_inspelning(skrap),
          error = function(e) {
            message("[inspelning] lasa_av_inspelning (vid avslut) fel: ", conditionMessage(e))
            NULL
          }
        )
        if (!is.null(nya) && nrow(nya) > 0) {
          handelser(dplyr::bind_rows(handelser(), nya))
        }

        Sys.sleep(0.5)
        vantat <- 0.5
        meddelat <- FALSE
        repeat {
          kor_nedladdningskontroll()
          # chromotes CDP-meddelanden hanteras via paketet later - under
          # Shinys egen reaktiva loop pumpas den automatiskt, men den har
          # (synkrona) repeat/Sys.sleep()-loopen kor UTANFOR den loopen,
          # sa den maste pumpas for hand har for att en nyss anlanen
          # nedladdningshandelse overhuvudtaget ska hinna triggas.
          if (rlang::is_installed("later")) later::run_now()

          nt <- nedladdningar_store$tbl
          alla_klara <- all(nt$status %in% c("completed", "canceled"))
          klick_tider <- handelser()$tid[handelser()$hantelse == "click"]
          sista_klick_ms <- suppressWarnings(max(klick_tider, na.rm = TRUE))
          tid_sedan_klick <- (as.numeric(Sys.time()) * 1000 - sista_klick_ms) / 1000
          if (alla_klara && (!is.finite(tid_sedan_klick) || tid_sedan_klick >= 1)) break
          if (vantat >= 15) break
          if (!meddelat && vantat > 1) {
            message("[inspelning] vantar pa pagaende nedladdning...")
            meddelat <- TRUE
          }
          Sys.sleep(0.25)
          vantat <- vantat + 0.25
        }
      }

      kor_nedladdningskontroll()
      if (is.function(avreg_start)) avreg_start()
      if (is.function(avreg_progress)) avreg_progress()

      tryCatch(stang_skrapsession(skrap), error = function(e) NULL)
      # Resten gors efter runGadget() nedan, dar det gar att stalla fragor
      # i konsolen.
      shiny::stopApp(handelser())
    }

    shiny::observeEvent(input$done, avsluta_med_skript())
    shiny::observeEvent(input$cancel, {
      stang_skrapsession(skrap)
      shiny::stopApp(invisible(NULL))
    })
    session$onSessionEnded(function() {
      tryCatch(stang_skrapsession(skrap), error = function(e) NULL)
    })
  }
  
  inspelat <- shiny::runGadget(ui, server, viewer = shiny::paneViewer())
  if (is.null(inspelat)) return(invisible(NULL))

  inspelat <- erbjud_keyring(inspelat, url)
  skript <- generera_skript(inspelat, url = url, nedladdningsmapp = nedladdningsmapp_skript)
  cat(skript, "\n")
  kopiera_till_urklipp(skript)

  if (isTRUE(testa_fardigt_skript)) {
    skript <- erbjud_test(skript, ...)
  }
  invisible(skript)
}