# skrapa

Ett R-paket för att styra en webbläsare automatiskt: öppna sidor, klicka på
knappar, fylla i formulär, välja i listor och ladda ner filer - utan att
sitta och klicka manuellt varje gång. Byggt för sidor som kräver inloggning
eller är för komplexa för enkel `httr`/`rvest`-skrapning (t.ex.
JavaScript-tunga sidor, Qlik-rapporter, ASP.NET-formulär).

Du behöver **inte kunna JavaScript eller webbutveckling** för att använda
paketet - se avsnittet "Kom igång utan att skriva kod själv" nedan.

## Installation

```r
# Installera pak om du inte redan har det:
install.packages("pak")

# Installera skrapa direkt från GitHub:
pak::pak("FaluPeppe/skrapa")
```

Du behöver också Microsoft Edge eller Google Chrome installerat (de flesta
jobbdatorer har redan Edge). Kör sedan alltid detta en gång efter
installation, för att kontrollera att allt fungerar på just din dator:

```r
library(skrapa)
testa_skrapmiljo()
```

Den går igenom internetanslutning, installerade paket, webbläsare och
brandvägg i tur och ordning och talar om exakt var det brister om något
inte fungerar, istället för ett kryptiskt felmeddelande längre fram.

## Kom igång utan att skriva kod själv

Det snabbaste sättet att komma igång är att **spela in** vad du gör i
webbläsaren, och låta paketet skriva R-koden åt dig:

```r
library(skrapa)
inspelningsgadget_starta(url = "https://exempel.se/statistik")
```

Detta öppnar ett synligt webbläsarfönster tillsammans med en liten
kontrollpanel i RStudio. Klicka och fyll i formulär i webbläsarfönstret
precis som du annars skulle göra manuellt - varje klick och val loggas i
kontrollpanelens flik "Logg". Fliken "Genererad kod" visar samtidigt,
live, det R-skript som motsvarar det du gjort hittills.

När du är klar, tryck **Done**. Skriptet skrivs då ut i konsolen och
kopieras automatiskt till urklipp - klistra in det i ett nytt R-skript.
Skriptet är ett **utkast**: leta efter rader som börjar med `# OBS:` -
de markerar ställen där inspelningen var osäker och du bör dubbelkolla
eller komplettera för hand. Annars går det oftast att köra rakt av.
Inspelningen identifierar varje klick i turordning id → `aria-label`/
`title` (vanligt på ikonknappar utan synlig text) → unik text → unik
klass+text → DOM-position som sista utväg - ju tidigare i den listan,
desto stabilare blir raden mellan olika körningar. Hittades fler än en
av dessa blir raden `klicka_robust(skrap, list(...))` istället för en
enkel `klicka_via_*()`-rad - den provar kandidaterna i tur och ordning
och skriver ut vilken som faktiskt träffade.

Detta är det rekommenderade sättet att börja - även om du tänker skriva
om eller finslipa skriptet för hand efteråt, sparar det mycket tid att
utgå från ett inspelat utkast istället för att börja från noll.

### Testa och städa det inspelade skriptet

När du tryckt **Done** får du frågan om skriptet ska testas direkt (stäng
av med `testa_fardigt_skript = FALSE`). Du kan också göra det senare, med
skriptet i urklipp:

```r
testa_skript()                       # eller testa_skript("mitt_skript.R")
```

Skriptet körs då två gånger i nya webbläsare. Kandidater som inte
fungerar tas bort, och `fil_N`-block som inte gav någon fil packas upp
eller flyttas till klicket som gjorde det. Den städade versionen skrivs ut
i konsolen och kopieras till urklipp. En fil ändras aldrig.

**Klicken utförs på riktigt.** Att välja, söka och ladda ner går bra att
upprepa, men ett skript som skickar in eller ändrar något gör det en gång
per körning. `testa_skript()` ber om bekräftelse när ett klick ser ut att
göra det, men kan inte upptäcka alla sådana fall. Använd
`testa_skript(antal = 1)` om inget får göras två gånger.

### Inloggning och lösenord

Lösenord sparas aldrig i inspelningen. Loggar du in, och har paketet
keyring installerat, får du efter **Done** välja en post i keyring (eller
spara en ny). Skriptet hämtar då uppgifterna därifrån:

```r
textruta_inmatning(skrap, "#namn", hamta_keyring_anvandare("exempel"))
textruta_inmatning(skrap, "#losenord", hamta_keyring_losenord("exempel"))
```

Samma post måste finnas på varje dator som kör skriptet. Skapa den med
`keyring::key_set("exempel", "ditt_användarnamn")`.

Använder du inte keyring får skriptet istället raden
`hamta_losenord("EXEMPEL_LOSENORD")`, som frågar efter lösenordet när
skriptet körs. Slipp frågan genom att lägga `EXEMPEL_LOSENORD=...` i
`.Renviron` (öppna med `usethis::edit_r_environ()`) och starta om R.

## Att skriva ett skript för hand

Ett skrapskript har alltid samma grundform: starta en session, gör saker
på sidan, stäng sessionen.

```r
library(skrapa)

skrap <- starta_skrapsession()          # startar webbläsaren i bakgrunden
on.exit(stang_skrapsession(skrap))      # sett så den alltid städas bort

selenider::open_url("https://exempel.se/statistik", session = skrap$session)

# Klicka på en knapp/länk via dess synliga text:
klicka_via_text(skrap, "Visa statistik")

# ... eller via ett id (snabbare, om du vet id:t):
klicka_via_id(skrap, "#visa-knapp")

# Välj ett alternativ i en dropdown-lista:
valj_i_lista(skrap, "select#ar", "2024")

# Skriv text i ett textfält:
textruta_inmatning(skrap, "#sokruta", "Dalarna")

stang_skrapsession(skrap)
```

Vill du se **vilka knappar/listor/fält en sida faktiskt har** (deras id,
text och värden) innan du skriver klicken, kör:

```r
skrap <- starta_skrapsession(headless = FALSE)   # FALSE = se webbläsaren
selenider::open_url("https://exempel.se/statistik", session = skrap$session)
visa_kontroller(skrap)
```

Den skriver ut en lättläst lista över alla dropdown-listor, klickbara
element och inmatningsfält på sidan, inklusive färdiga exempelanrop att
kopiera in i ditt skript.

### Klicka robust på ostabila sidor

Byter en sida ibland identifierare mellan körningar (t.ex. en hashad
CSS-klass som genereras om vid varje driftsättning, eller text som
inte alltid är unik), kan du ge flera kandidat-identifierare istället
för en - `klicka_robust()` provar dem i tur och ordning och klickar på
den första som hittas:

```r
klicka_robust(skrap, list(
  list(typ = "css", css = "#visa-knapp"),              # provas forst
  list(typ = "css", css = '[aria-label="Visa"]'),      # sedan denna
  list(typ = "text", text = "Visa")                    # sist denna
))
```

Den skriver ut (`message()`) vilken kandidat som faktiskt träffade.
Kör skriptet några gånger och ser att samma kandidat alltid vinner?
Trimma då bort resten och ersätt raden med en enkel
`klicka_via_id()`/`klicka_via_text()`-rad istället - ingen anledning
att släpa med kandidater som ändå aldrig används.

### Upprepade klick blir en loop

Spelar du in flera likadana klick i rad (t.ex. att kryssa i varje
kommun i en lång lista en i taget) upptäcker inspelningen det
automatiskt och skriver istället en `purrr::walk()`-loop över en
redigerbar vektor, i stället för lika många nästan identiska rader:

```r
# 15 likadana klick i rad ersattes med en loop - redigera vektorn
# nedan for att styra vilka varden som klickas.
klickvarden_1 <- c("21", "23", "26", "29", "31", "34", "39", "61", "62",
                    "80", "81", "82", "83", "84", "85")
purrr::walk(klickvarden_1, function(varde) {
  klicka_via_id(skrap, paste0("#\\32 0", varde, " > div:nth-of-type(1) > label:nth-of-type(1)"))
})
```

Lägg till eller ta bort värden i vektorn för att styra exakt vilka
alternativ som klickas nästa gång du kör skriptet - utan att röra
själva loop-koden. Observera att varje värde bara är den **del** av
den ursprungliga selektorn som skilde sig mellan klicken (här: de sista
två siffrorna i en kommunkod) - inte nödvändigtvis hela t.ex.
kommunkoden eller -namnet. Jämför mot ett ursprungligt klick (eller
`inspektera_kontroller()`/`visa_kontroller()`) om du vill räkna ut
vilket värde som hör ihop med vilket alternativ.


### Ladda ner filer

```r
fil <- hamta_nedladdning(
  skrap,
  trigger = function() klicka_via_text(skrap, "Ladda ner Excel"),
  nedladdningsmapp = hitta_nedladdningsmapp()
)
# fil innehåller nu sökvägen till den nedladdade (ev. omdöpta) filen
```

`hitta_nedladdningsmapp()` använder din riktiga Downloads-mapp om den
finns (annars en temp-mapp) - se avsnittet under "Vanliga problem" nedan
om filer verkar laddas ner men ändå inte hittas, t.ex. på en IT-styrd
jobbdator.

Ger sidan samma filnamn vid varje export (vanligt - namnet bestäms av
sidan, inte av dig) skulle flera nedladdningar i rad annars skriva över
varandra. `hamta_nedladdning()`/`hamta_flera_nedladdningar()` döper
därför om filen till ett eget, unikt namn (`_1`, `_2`, ...) som default
- sätt `unikt_namn = FALSE` om du vill behålla sidans eget filnamn och
hellre hantera det själv.

### Flera filer på en gång

Om en sida listar flera nedladdningsbara filer (t.ex. en rapport per år):

```r
filer <- hamta_flera_nedladdningar(
  skrap,
  matchning = "Kvartalsrapport",
  nedladdningsmapp = "C:/temp/rapporter"
)
```

## Vanliga problem

**Ett klick verkar ske "för tidigt", innan sidan hunnit ladda klart**
(vanligt på sidor byggda med Qlik, React, Vue eller liknande, där
innehållet uppdateras i bakgrunden efter att sidan redan "ser klar ut").
Klick-funktionerna (`klicka_via_id()`, `klicka_via_text()` m.fl.) väntar
redan automatiskt in detta - du behöver oftast inte göra något extra. Om
en sida ändå har problem, prova att höja väntetiden:

```r
klicka_via_id(skrap, "#knapp", dom_stabil_tid = 1)   # vänta 1 sekund i stället för 0.3
```

Har sidan istället innehåll som *aldrig* slutar uppdateras (t.ex. en
klocka eller en auto-uppdaterande widget), stäng av väntan helt för just
det klicket:

```r
klicka_via_id(skrap, "#knapp", dom_stabil_tid = NULL)
```

**"Hittade inget element..." direkt efter open_url() eller ett tidigare
klick** - det du klickar på finns ofta inte i DOM:en ännu i just det
ögonblicket (t.ex. första klicket på en sida byggd med React/Vue/MUI, som
behöver en liten stund att rendera klart efter att sidan öppnats).
Klick-funktionerna väntar redan i upp till 10 sekunder på att elementet
dyker upp innan de ger upp - räcker inte det på en särskilt trög sida,
höj det med `timeout_finns`:

```r
klicka_via_id(skrap, "#knapp", timeout_finns = 20)
```

**Ett genererat skript funkar perfekt när du kör det rad för rad, men
missar en nedladdning när du kör HELA skriptet i ett svep** - särskilt
det ALLRA FÖRSTA klicket efter `open_url()`. Tunga ensidesappar (Qlik,
React, m.fl.) kan ha hunnit rendera klart visuellt (elementet du klickar
på finns redan i DOM:en och ser klickbart ut) INNAN sidans egna
JavaScript-baserade klick-hanterare är färdiga att kopplas in. Körs
skriptet rad för rad hinner sidan ofta bli klar "gratis" (tiden det tar
att läsa och köra nästa rad) - körs hela skriptet i ett svep kan det
första klicket då ske för tidigt, och en nedladdning uteblir TYST (inget
R-fel, särskilt om just det klicket inte är wrappat i
`hamta_nedladdning()` och därför saknar egen väntan/bekräftelse).
Generererade skript lägger numera in `vanta_pa_stabil_dom(skrap, stabil_tid
= 1)` direkt efter `open_url()` för att ge sidan en chans att bli
JavaScript-klar - skriver du ett skript för hand, lägg in samma rad
själv direkt efter din egen `open_url()`-rad. Händer det ändå, höj
`stabil_tid`:

```r
selenider::open_url("https://exempel.se/statistik", session = skrap$session)
vanta_pa_stabil_dom(skrap, stabil_tid = 2)
```

**Klicket hittar elementet och "lyckas", men ingenting händer synligt**
(vanligt på anpassade dropdown-/combobox-widgets, t.ex. Qlik Sense:s
"quickview"-kontroller) - klick-funktionerna simulerar sedan version
0.16.5 ett realistiskt musklick: pointerdown/mousedown/pointerup/mouseup/
click med elementets faktiska skärmkoordinater, `button`/`detail`/
`pointerId` ifyllda precis som en äkta musklick (och rullar fram
elementet i vy om det ligger utanför synfältet). En del widgets har en
delegerad lyssnare (ofta på `document`) som avgör om klicket landade
INNANFÖR elementet just via dessa koordinater - ett klick utan dem (det
enda ett vanligt `element.click()` i JavaScript ger: koordinaterna
(0, 0) och `detail = 0`) tolkas då som ett klick utanför, och uträttar
ingenting trots att elementet hittades och hela händelsesekvensen
skickades. Uppstår problemet ändå, kontrollera i webbläsarens konsol
(F12 → Elements → välj-element-verktyget) vilket element som FAKTISKT
ligger överst där du klickar - på en del sidor är det en osynlig/dold
`<select>` med bara EN `<option>` (en renodlad tillgänglighetsspegel,
inte en riktig flervalslista) som är det riktiga klickmålet, inte den
synliga rutan ovanpå.

**Går inte att scrolla ner till botten av sidan i ett synligt fönster**
(vanligt under `inspelningsgadget_starta()` eller `headless = FALSE`). chromote
kan tvinga fram en fast virtuell skärmstorlek (`bredd`/`hojd`) via Chrome
DevTools-protokollet - helt oberoende av hur stort det riktiga
webbläsarfönstret är på din skärm. Är den virtuella storleken mindre än
sidans faktiska innehåll klipps sidan av: det innehållet renderas aldrig
alls, oavsett hur mycket man scrollar - vanligt symptom: en för SMAL
virtuell bredd gör att sidan går in i ett "mobilt" utseende (staplade
element) och blir mycket högre än den annars hade behövt vara.

I ett synligt fönster (`headless = FALSE`), utan att ange `bredd`/`hojd`
alls, stängs den här emuleringen numera av helt - sidan följer då bara
det riktiga fönstrets faktiska storlek, precis som i en vanlig
webbläsare, och det här problemet ska i normalfallet inte uppstå.
Anger du `bredd`/`hojd` explicit (en egen, fast virtuell storlek) gäller
fortfarande att en för liten storlek klipper av sidan - kontrollera i
så fall i webbläsarens konsol (F12) om `window.innerHeight` matchar det
du angav, och om `document.documentElement.scrollHeight` är större än
det (då finns det mer sida att visa, men den virtuella storleken är för
liten för innehållet):

```r
inspelningsgadget_starta(url = "...", hojd = 1800, bredd = 2200)
# eller, om du skriver skriptet för hand:
skrap <- starta_skrapsession(headless = FALSE, hojd = 1800, bredd = 2200)
```

**Hjälper det inte ens att ta bort `bredd`/`hojd` helt** (sidan verkar ta
slut fast du vet att det finns mer under, och `window.innerHeight` följer
redan det riktiga fönstret) - då är det troligen inte en
viewport-storlek det är fel på, utan att sidan är en ensidesapp (SPA) där
`<html>`/`<body>` har en EGEN fast höjd (oberoende av viewporten) och en
INRE `<div>` någon helt annanstans i DOM-trädet är den som faktiskt
scrollar. Använd `scrolla()` då istället - den hittar automatiskt den
verkliga scrollbara behållaren och scrollar den:

```r
scrolla(skrap, steg = 800)      # scrolla ett steg nedåt
scrolla(skrap, till_botten = TRUE)  # scrolla hela vägen ner
```

**En uppdatering av paketet verkar inte slå igenom** (t.ex. en ny funktion
ger `could not find function`, eller `exists("klicka_robust")` ger FALSE
trots att du precis kört `pak::pak("FaluPeppe/skrapa")`). `pak` cachar
byggda paket och jämför ibland bara versionsnumret i `DESCRIPTION` - har
det inte höjts kan `pak` tro att en gammal, cachad version redan är
"den senaste" och strunta i att hämta den faktiska nya koden, även om
rätt commit anges i loggen. Tvinga fram en ren installation:

```r
pak::cache_clean()
pak::pak("FaluPeppe/skrapa")
```

och starta om R innan du kör `library(skrapa)` igen - ett redan inläst
paket uppdateras inte av en ominstallation i samma R-session.

**`hamta_nedladdning()` ger "Ingen nedladdning blev klar..." trots att
filen faktiskt laddades ner** (eller: `inspelningsgadget_starta()` bekräftar
aldrig en nedladdning som "TROLIG", trots att du väntat in den innan du
tryckte Done) - kontrollera var filen FAKTISKT hamnade (högerklicka på
nedladdningen i webbläsarens nedladdningsfält och välj "Visa i mapp").
Är det en annan mapp än den du angav i `nedladdningsmapp`, har din dators
IT-policy (vanligt på styrda jobbdatorer) låst nedladdningar till en fast
plats - webbläsaren accepterar då tyst inte vår begäran om att spara
någon annanstans, och väntar man på filen i fel mapp dyker den förstås
aldrig upp där. Lösningen är att alltid peka `nedladdningsmapp` mot den
mapp nedladdningar faktiskt hamnar i på din dator, t.ex.:

```r
nedladdningsmapp <- hitta_nedladdningsmapp()
```

`hitta_nedladdningsmapp()` är att föredra framför att skriva sökvägen
för hand (t.ex. `"C:/Users/ditt.namn/Downloads"`) - den fungerar på
vilken dator/användare som helst (Windows, macOS och Linux), så du
slipper hårdkoda ditt eget användarnamn i skript du delar med kollegor,
och den faller tillbaka på en temp-mapp istället för att ge en sökväg
som inte finns, ifall Downloads-mappen av någon anledning saknas.

**Edge/Chrome startar inte, eller AppLocker/gruppolicy blockerar**
Kör `testa_skrapmiljo()` - den talar om exakt vilket steg som failar och
vad du (eller din IT-avdelning) behöver göra åt det.

**Jag vet inte vilket id/vilken text jag ska använda**
Kör `visa_kontroller(skrap)` på sidan du vill skrapa (se ovan), eller
spela in ditt agerande med `inspelningsgadget_starta()` istället för att
leta upp selektorer för hand.

**Tidigare val/filter sitter kvar när jag testar om ett skript**
(vanligt om du kör om samma skript flera gånger i samma R-session, utan
att starta en ny `starta_skrapsession()`). Kör `rensa_webblasardata(skrap)`
i början av testskriptet - den rensar cookies/localStorage/sessionStorage
och laddar om sidan, ungefär som ett första besök. Tänk på att du då
troligen loggas ut om sidan kräver inloggning, och att en eventuell
cookie-banner kan dyka upp igen - använd den därför bara när du faktiskt
behöver den, inte som standard i ett färdigt produktionsskript (som ändå
normalt körs i en helt ny, redan tom session varje gång).

**En inspelad kryssruta/radioknapp genererar bara en kommentar, ingen kod**
Det är avsiktligt. En kryssrutas `value` i webbläsaren är nästan alltid
`"on"` oavsett om den faktiskt är ikryssad - det verkliga tillståndet
styrs av en annan egenskap (`checked`) som inspelningen inte fångar, så
att försöka återskapa ändringen via den vägen skulle ge en rad som körs
utan fel men inte gör något alls. Klicket på kryssrutan/dess etikett
spelas redan in som en egen rad strax innan/efter och räcker i sig för
att växla tillståndet vid uppspelning - kontrollera bara att det stämmer.

## Paketets innehåll, kort

- `R/skrapning.R` - kärnfunktionerna: starta/stäng session, klicka, fylla
  i formulär, vänta in sidladdningar, ladda ner filer.
- `R/inspelning.R` - `inspelningsgadget_starta()` och stödfunktioner för att
  spela in och generera R-kod, se ovan.

Kör `help(package = "skrapa")` för en fullständig lista över alla
funktioner, eller t.ex. `?klicka_via_id` för hjälp om en specifik funktion.
