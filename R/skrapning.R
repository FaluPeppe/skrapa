#' Hitta en installerad Chromium-baserad webbläsare (Edge eller Chrome)
#'
#' Letar igenom kända installationsplatser för Microsoft Edge och Google
#' Chrome på Windows, och faller tillbaka på Windows-registret. Gör att
#' lösningen fungerar utan konfiguration på fler maskiner - oavsett om
#' webbläsaren ligger under "Program Files" eller "Program Files (x86)",
#' och oavsett om det är Edge eller Chrome som finns.
#'
#' Ordning: miljövariabeln SKRAP_EDGE_PATH (om satt) har alltid företräde,
#' därefter Edge före Chrome, 64-bit före 32-bit.
#'
#' @return Sökvägen till första funna webbläsaren, eller NULL om ingen hittas.
#' @export
hitta_webblasare <- function() {
  # 1. Uttrycklig miljövariabel vinner alltid
  fran_env <- Sys.getenv("SKRAP_EDGE_PATH", "")
  if (nzchar(fran_env) && file.exists(fran_env)) {
    return(fran_env)
  }
  
  # 2. Kända sökvägar, Edge fore Chrome
  pf    <- Sys.getenv("PROGRAMFILES", "C:/Program Files")
  pf86  <- Sys.getenv("PROGRAMFILES(X86)", "C:/Program Files (x86)")
  lokal <- Sys.getenv("LOCALAPPDATA", "")
  
  kandidater <- c(
    file.path(pf86, "Microsoft/Edge/Application/msedge.exe"),
    file.path(pf,   "Microsoft/Edge/Application/msedge.exe"),
    file.path(pf,   "Google/Chrome/Application/chrome.exe"),
    file.path(pf86, "Google/Chrome/Application/chrome.exe"),
    if (nzchar(lokal)) file.path(lokal, "Google/Chrome/Application/chrome.exe")
  )
  kandidater <- gsub("\\\\", "/", kandidater)
  
  for (k in kandidater) {
    if (file.exists(k)) return(k)
  }
  
  # 3. Windows-registret som sista utväg (App Paths)
  reg_sok <- function(exe) {
    nyckel <- paste0(
      "SOFTWARE\\Microsoft\\Windows\\CurrentVersion\\App Paths\\", exe
    )
    varde <- tryCatch(
      utils::readRegistry(nyckel, hive = "HLM", maxdepth = 1)[["(Default)"]],
      error = function(e) NULL
    )
    if (!is.null(varde) && file.exists(varde)) gsub("\\\\", "/", varde) else NULL
  }
  for (exe in c("msedge.exe", "chrome.exe")) {
    traff <- reg_sok(exe)
    if (!is.null(traff)) return(traff)
  }
  
  NULL
}

#' Testa om miljön klarar av att köra en skrapsession
#'
#' Kör igenom förutsättningarna i tur och ordning och skriver ut ett
#' begripligt besked om exakt var det eventuellt brister - tänkt att köras
#' först av en ny användare, så att man ser om det är paketinstallation,
#' webbläsarsökväg, AppLocker eller nätverk som stoppar, istället för att
#' fastna i kryptiska felmeddelanden.
#'
#' Testerna, i ordning:
#' 1. Att det finns internetanslutning (raw.githubusercontent.com nås).
#' 2. Att de nödvändiga R-paketen är installerade.
#' 3. Att Edge hittas på förväntad (eller angiven) sökväg.
#' 4. Att processx kan starta Edge med en debug-port (fångar AppLocker-
#'    blockering av själva webbläsarstarten).
#' 5. Att debug-porten svarar på 127.0.0.1 (fångar loopback-/brandvägg).
#' 6. Att chromote kan ansluta hela vägen och skapa en session.
#'
#' @param browser_path Sökväg till msedge.exe. Default som i
#'   starta_skrapsession() (miljövariabeln SKRAP_EDGE_PATH eller
#'   standardsökvägen).
#'
#' @return Osynligt TRUE om alla tester gick igenom, annars FALSE. Skriver
#'   löpande ut resultatet av varje steg.
#'
#' @examples
#' \dontrun{
#' testa_skrapmiljo()
#' }
#' @export
testa_skrapmiljo <- function(browser_path = NULL) {
  
  ok_rad  <- function(txt) message("  [OK]    ", txt)
  fel_rad <- function(txt) message("  [FEL]   ", txt)
  info_rad <- function(txt) message("          ", txt)
  
  message("Testar forutsattningar for skrapsession ...\n")
  
  # --- 1. Internetanslutning -------------------------------------------------
  if (!test_internetanslutning()) {
    fel_rad("Ingen internetanslutning kunde upptackas.")
    info_rad("Nadde inte raw.githubusercontent.com. Kontrollera natverkskabel/")
    info_rad("wifi, VPN och brandvagg/proxy, och forsok igen.")
    return(invisible(FALSE))
  }
  ok_rad("Internetuppkoppling fungerar.")
  
  # --- 2. R-paket -----------------------------------------------------------
  noodvandiga <- c("chromote", "selenider", "processx", "httr", "jsonlite", "httpuv")
  saknade <- noodvandiga[!vapply(noodvandiga, requireNamespace, logical(1), quietly = TRUE)]
  if (length(saknade)) {
    fel_rad(paste0("Foljande R-paket saknas: ", paste(saknade, collapse = ", ")))
    info_rad(paste0("Installera med: install.packages(c(",
                    paste0('\"', saknade, '\"', collapse = ", "), "))"))
    info_rad("Gar inte det: kontrollera atkomst till CRAN (proxy?) och att")
    info_rad("kompilering tillats (Rtools). Avbryter har.")
    return(invisible(FALSE))
  }
  ok_rad("Alla nodvandiga R-paket ar installerade.")
  
  # --- 3. Webblasare hittas -------------------------------------------------
  if (is.null(browser_path)) {
    browser_path <- hitta_webblasare()
  }
  if (is.null(browser_path) || !file.exists(browser_path)) {
    fel_rad("Hittar ingen Chromium-baserad webblasare (Edge eller Chrome).")
    info_rad("Ange ratt sokvag via SKRAP_EDGE_PATH i .Renviron, t.ex.:")
    info_rad('  SKRAP_EDGE_PATH=C:/Program Files/Microsoft/Edge/Application/msedge.exe')
    return(invisible(FALSE))
  }
  ok_rad(paste0("Webblasare hittad: ", browser_path))
  
  # --- 4. Starta Edge med debug-port (fangar AppLocker) --------------------
  port <- httpuv::randomPort(min = 9222, max = 9999, host = "127.0.0.1")
  profil_dir <- tempfile("edge-testprofil-")
  dir.create(profil_dir, showWarnings = FALSE, recursive = TRUE)
  
  proc <- tryCatch(
    processx::process$new(
      command = browser_path,
      args = c("--headless", paste0("--remote-debugging-port=", port),
               paste0("--user-data-dir=", profil_dir),
               "--no-first-run", "--no-default-browser-check"),
      supervise = FALSE
    ),
    error = function(e) e
  )
  if (inherits(proc, "error")) {
    fel_rad("Kunde inte starta Edge-processen.")
    if (grepl("1260|grupprincip|blocked", conditionMessage(proc), ignore.case = TRUE)) {
      info_rad("Felet tyder pa AppLocker/gruppolicy (felkod 1260) - starten av")
      info_rad("webblasaren blockeras. Kontakta IT om vitlistning, eller testa")
      info_rad("om en annan Edge-sokvag under Program Files ar tillaten.")
    } else {
      info_rad(paste0("Felmeddelande: ", conditionMessage(proc)))
    }
    unlink(profil_dir, recursive = TRUE, force = TRUE)
    return(invisible(FALSE))
  }
  ok_rad("Edge-processen startade.")
  
  # Stad upp oavsett hur resten gar
  on.exit({
    if (proc$is_alive()) proc$kill()
    unlink(profil_dir, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  
  # --- 5. Debug-porten svarar pa 127.0.0.1 (fangar loopback/brandvagg) -----
  url <- sprintf("http://127.0.0.1:%d/json/version", port)
  svarat <- FALSE
  for (i in 1:20) {
    if (!proc$is_alive()) {
      fel_rad("Edge avslutades ovantat direkt efter start.")
      info_rad("Kan tyda pa att en policy stanger webblasaren, eller att")
      info_rad("debug-porten ar sparrad. Kontakta IT.")
      return(invisible(FALSE))
    }
    svarat <- tryCatch({ httr::GET(url, httr::timeout(1)); TRUE },
                       error = function(e) FALSE)
    if (svarat) break
    Sys.sleep(0.5)
  }
  if (!svarat) {
    fel_rad(paste0("Debug-porten ", port, " svarade inte pa 127.0.0.1."))
    info_rad("Edge kor, men gar inte att na via loopback. Kan bero pa en")
    info_rad("brandvagg eller EDR-produkt som blockerar lokal trafik. Kontakta IT.")
    return(invisible(FALSE))
  }
  ok_rad("Debug-porten svarar pa 127.0.0.1.")
  
  # --- 6. chromote ansluter hela vagen -------------------------------------
  anslutning <- tryCatch({
    b <- chromote::ChromeRemote$new(host = "127.0.0.1", port = port)
    chrom <- chromote::Chromote$new(browser = b)
    sess <- chrom$new_session()
    sess$close()
    chrom$close()
    TRUE
  }, error = function(e) e)
  
  if (inherits(anslutning, "error")) {
    fel_rad("chromote kunde inte ansluta hela vagen.")
    info_rad(paste0("Felmeddelande: ", conditionMessage(anslutning)))
    return(invisible(FALSE))
  }
  ok_rad("chromote anslot och kunde skapa en session.")
  
  message("\nAlla tester gick igenom - miljon klarar av att kora en skrapsession.")
  invisible(TRUE)
}

#' Testa internetanslutning via en riktig HTTP-förfrågan
#'
#' Testar med httr (som respekterar systemets/proxyns inställningar),
#' INTE curl::has_internet() - den gör en DNS-uppslagning mot en extern
#' publik DNS-server (t.ex. 8.8.8.8), vilket ofta är blockerat på
#' företagsnät även när vanlig webbtrafik via proxy fungerar fint. Det ger
#' falska "ingen anslutning"-larm. Default-URL:en (raw.githubusercontent.com)
#' är samma domän som func_webbskrapning.R själv laddas från, så om den
#' inte går att nå hade ändå ingenting fungerat.
#'
#' @param url URL att testa mot.
#' @param timeout_sek Max antal sekunder att vänta på svar.
#'
#' @return TRUE/FALSE.
#' @export
test_internetanslutning <- function(url = "https://raw.githubusercontent.com", timeout_sek = 5) {
  tryCatch({
    svar <- httr::GET(url, httr::timeout(timeout_sek))
    httr::status_code(svar) < 500
  }, error = function(e) FALSE)
}

#' Starta en skrapsession (Edge + chromote + selenider)
#'
#' Startar Microsoft Edge headless med en fjärrfelsökningsport, ansluter
#' chromote till den via 127.0.0.1 (INTE localhost, som kan lösas till ::1
#' och göra att chromote timar ut trots att Edge svarar), och kopplar
#' selenider till samma session.
#'
#' Edge startas med processx::process$new(..., supervise = FALSE) istället
#' för chromotes/shell()s egna processtart, eftersom processx annars
#' spawnar en hjälpprocess (supervisor.exe) som ofta blockeras av
#' AppLocker/gruppolicy på företagsdatorer. supervise = FALSE undviker det
#' helt, samtidigt som vi får ett processobjekt med $get_pid()/$kill() att
#' städa bort sessionen med senare.
#'
#' @param port Fjärrfelsökningsport för Edge. Default NULL, vilket väljer en
#'   ledig port automatiskt (kräver paketet httpuv). Ange ett fast
#'   portnummer bara om du har ett särskilt behov av det.
#' @param headless Kör Edge utan synligt fönster. Default TRUE.
#' @param browser_path Sökväg till msedge.exe eller chrome.exe. Default
#'   NULL, vilket söker upp Edge eller Chrome automatiskt via
#'   hitta_webblasare() (kända sökvägar + Windows-registret).
#'   Miljövariabeln SKRAP_EDGE_PATH har företräde om den är satt.
#' @param profil_dir Mapp för Edges temporära användarprofil. Default en
#'   unik temp-mapp per session (så flera sessioner kan köras parallellt).
#' @param timeout Antal sekunder att vänta på att debug-porten svarar.
#' @param view Om chromote ska visa webbläsarfönstret (kräver headless = FALSE
#'   för att synas). Default FALSE.
#' @param bredd Viewportens bredd i pixlar. chromote kan tvinga fram en fast
#'   virtuell skärmstorlek via Chrome DevTools-protokollet, oberoende av det
#'   faktiska OS-fönstrets storlek. Default NULL: i ett synligt fönster
#'   (`headless = FALSE`) stängs emuleringen av helt istället - sidan följer
#'   då det riktiga fönstrets faktiska storlek (även om du ändrar den under
#'   sessionens gång), precis som i en vanlig webbläsare. I headless-läge
#'   (inget riktigt fönster att följa) används istället en fast storlek,
#'   `1920`. Ange ett eget värde för en fast virtuell storlek även i ett
#'   synligt fönster - tänk då på att en virtuell storlek som är STÖRRE än
#'   det riktiga fönstret gör att delar av sidan hamnar utanför det synliga
#'   området och inte går att nå/scrolla fram.
#' @param hojd Viewportens höjd i pixlar. Samma resonemang som `bredd`
#'   (default NULL, `1400` i headless-läge).
#' @param user_agent Valfri user agent-sträng. I headless-läge innehåller
#'   standard-UA:n "HeadlessChrome", vilket enkla botskydd känner igen -
#'   ange en vanlig webbläsar-UA här för att undvika det.
#'
#' @return Ett objekt av klass "skrapsession" med fälten session (selenider-
#'   session), chrom (Chromote-objekt), process (processx-processobjekt),
#'   profil_dir och port. Skicka objektet till stang_skrapsession() när du
#'   är klar.
#'
#' @examples
#' \dontrun{
#' skrap <- starta_skrapsession()
#' on.exit(stang_skrapsession(skrap), add = TRUE)
#'
#' selenider::open_url("https://www.regiondalarna.se", session = skrap$session)
#' }
#' @export
starta_skrapsession <- function(port = NULL,
                                headless = TRUE,
                                browser_path = NULL,
                                profil_dir = tempfile("edge-profil-"),
                                timeout = 15,
                                view = FALSE,
                                bredd = NULL,
                                hojd = NULL,
                                user_agent = NULL) {
  
  # Kolla internetanslutning forst - ger ett tydligt fel direkt istallet for
  # att spendera flera sekunder pa att starta Edge/chromote i onodan, for
  # att sedan fastna med ett kryptiskt timeout-fel langre in i skrapningen.
  if (!test_internetanslutning()) {
    stop(
      "Ingen internetanslutning kunde upptäckas (nådde inte ",
      "raw.githubusercontent.com).\n",
      "Kontrollera nätverkskabel/wifi, VPN och brandvägg/proxy, och försök igen.\n",
      "Kor testa_skrapmiljo() for en steg-for-steg-diagnos av övriga ",
      "förutsättningar (webbläsare, portar, chromote)."
    )
  }
  
  # Leta upp Edge/Chrome automatiskt om ingen sokvag angetts uttryckligen
  if (is.null(browser_path)) {
    browser_path <- hitta_webblasare()
  }
  if (is.null(browser_path) || !file.exists(browser_path)) {
    stop(
      "Hittar ingen Chromium-baserad webblasare (Edge eller Chrome).\n",
      "Ange sokvagen via argumentet browser_path, eller satt miljovariabeln ",
      "SKRAP_EDGE_PATH i .Renviron.\n",
      "Kor testa_skrapmiljo() for en steg-for-steg-diagnos."
    )
  }
  
  # Valj en ledig port automatiskt om ingen port angetts. Detta undviker att
  # av misstag ansluta till en gammal, kvarglomd Edge-process pa samma port
  # (vilket ger kryptiska fel som "Session and underlying target have been
  # closed"), och gor det ocksa mojligt att kora flera sessioner parallellt.
  if (is.null(port)) {
    rlang::check_installed("httpuv", reason = "for att valja en ledig port automatiskt")
    port <- httpuv::randomPort(min = 9222, max = 9999, host = "127.0.0.1")
  }
  
  dir.create(profil_dir, showWarnings = FALSE, recursive = TRUE)
  
  args <- c(
    if (isTRUE(headless)) "--headless" else "--start-maximized",
    paste0("--remote-debugging-port=", port),
    paste0("--user-data-dir=", profil_dir),
    "--no-first-run",
    "--no-default-browser-check",
    # Headless-laget avslojar sig sjalvt via "HeadlessChrome" i user
    # agent-strangen - den vanligaste signalen enkla botskydd tittar pa.
    # Med user_agent kan en vanlig UA-strang sattas aven i headless-lage.
    if (!is.null(user_agent)) paste0("--user-agent=", user_agent)
  )
  
  # supervise = FALSE ar avgorande: undviker processx supervisor.exe
  proc <- processx::process$new(
    command = browser_path,
    args = args,
    supervise = FALSE
  )
  
  # Vanta tills Edges debug-port svarar (eller processen dor)
  url <- sprintf("http://127.0.0.1:%d/json/version", port)
  ok <- FALSE
  start <- Sys.time()
  repeat {
    if (!proc$is_alive()) {
      stop(
        "Edge avslutades ovantat vid start. Kontrollera sokvag, ",
        "rattigheter och att porten ", port, " inte redan ar upptagen."
      )
    }
    ok <- tryCatch(
      {
        httr::GET(url, httr::timeout(1))
        TRUE
      },
      error = function(e) FALSE
    )
    if (ok || as.numeric(difftime(Sys.time(), start, units = "secs")) > timeout) break
    Sys.sleep(0.1)
  }
  
  if (!ok) {
    proc$kill()
    unlink(profil_dir, recursive = TRUE, force = TRUE)
    stop("Edge svarade inte pa debug-porten inom ", timeout, " sekunder.")
  }
  
  b <- chromote::ChromeRemote$new(host = "127.0.0.1", port = port)
  chrom <- chromote::Chromote$new(browser = b)

  # bredd/hojd = NULL betyder "inget eget krav" - men chromote_options()
  # kraver anda nagra siffror att starta med, sa fyller i samma fasta
  # varden som headless-laget anvander. I ett synligt fonster stangs
  # emuleringen sedan av helt direkt nedan (se auto_storlek) istallet for
  # att forsoka GISSA ratt storlek i forvag, vilket tidigare (via den nu
  # borttagna matcha_viewport_mot_fonster()) alltid raknade fel - den matte
  # en NY, egen CDP-flik som chromote sjalv redan satt till sin egen
  # standardstorlek (992x1323), aldrig det riktiga fonstret.
  auto_storlek <- is.null(bredd) && is.null(hojd)
  if (is.null(bredd)) bredd <- 1920
  if (is.null(hojd))  hojd  <- 1400

  session <- selenider::selenider_session(
    options = selenider::chromote_options(parent = chrom, width = bredd, height = hojd),
    view = view,
    local = FALSE
  )

  if (auto_storlek && !isTRUE(headless)) {
    tryCatch(
      session$driver$Emulation$clearDeviceMetricsOverride(),
      error = function(e) warning(
        "Kunde inte stanga av viewport-emuleringen: ", conditionMessage(e),
        "\nSidan renderas da med en fast virtuell storlek (", bredd, "x",
        hojd, ") istallet for att folja det riktiga fonstret. Ange ",
        "bredd/hojd explicit om innehall klipps av.",
        call. = FALSE
      )
    )
  }

  structure(
    list(
      session = session,
      chrom = chrom,
      process = proc,
      profil_dir = profil_dir,
      port = port
    ),
    class = "skrapsession"
  )
}

#' Stäng en skrapsession och städa bort allt den skapade
#'
#' Stänger selenider-sessionen och chromote-anslutningen, avslutar
#' Edge-processen (bara den specifika process som starta_skrapsession()
#' startade, inte andra Edge-fönster som redan kör på datorn), och tar
#' bort den temporära profilmappen.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#'
#' @export
stang_skrapsession <- function(skrap) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  
  message("Stänger skrapsessionen. En rad i stil med ",
          "'handle_read_frame error ... anslutningen tvingades stänga' ",
          "kan visas här - det är ofarligt och betyder bara att ",
          "webbläsarprocessen stängdes innan anslutningen hann kopplas ner snyggt.")

  # Dodar webblasarprocessen DIREKT, istallet for att forst be den stanga
  # sig snyggt via CDP (selenider::close_session()/chrom$close(), dvs
  # Browser.close) och vanta in hela avstangningssekvensen - Edge/Chrome
  # flushar profil, stanger tillagg/GPU-process m.m. innan den faktiskt
  # avslutas, vilket pa Windows ofta tar flera sekunder. Helt onodig vantan
  # har: profil_dir tas anda bort direkt efter, sa det finns ingenting att
  # flusha som vi bryr oss om. process$kill() dodar hela processtradet
  # (Chrome/Edge koras i en Windows job object pa sina underprocesser), sa
  # inga kvarlevande GPU-/renderarprocesser blir over av den snabbare vagen.
  if (!is.null(skrap$process) && skrap$process$is_alive()) {
    skrap$process$kill()
  }

  # Stadar R-sidans anslutningsobjekt i efterhand - processen ar redan
  # dod, sa detta ar bara stadning, inte en vantan pa webblasaren.
  # Websocket-lagret under chromote loggar annars en ofarlig
  # "handle_read_frame error ... 10054"-rad nar anslutningen upptacker att
  # processen forsvann. Vi fangar stderr under tiden for att halla
  # utskriften borta (den kommer fran ett C++-bibliotek, inte som ett
  # R-warning, sa suppressWarnings() biter inte - darfor sink() pa stderr).
  tyst <- function(expr) {
    tmp <- tempfile()
    con <- file(tmp, open = "wt")
    sink(con, type = "message")
    on.exit({
      sink(type = "message")
      close(con)
      unlink(tmp)
    }, add = TRUE)
    try(expr, silent = TRUE)
  }

  tyst({
    selenider::close_session(skrap$session)
    skrap$chrom$close()
  })

  if (dir.exists(skrap$profil_dir)) {
    unlink(skrap$profil_dir, recursive = TRUE, force = TRUE)
  }
  
  invisible(TRUE)
}

#' Bygg JS-kod som simulerar ett realistiskt musklick (internt)
#'
#' Ett rent `el.click()` utlöser bara click-eventet med koordinaterna
#' (0, 0) och `detail = 0` - och många anpassade widgets (t.ex. Qlik
#' Sense:s "quickview"-kontroller) har en delegerad mousedown-lyssnare
#' (ofta på `document`) som avgör om klicket landade INNANFÖR elementet
#' just via dessa koordinater. Ett klick utan riktiga koordinater (eller
#' utan `button`/`detail`/`pointerId` ifyllda som en äkta musklick har)
#' tolkas då som ett klick UTANFÖR, och widgeten uträttar ingenting -
#' trots att både pointerdown/mousedown/pointerup/mouseup/click redan
#' skickas i rätt ordning. Den här bygger JS-kod som räknar ut
#' elementets faktiska skärmläge (rullar fram det i vy om det ligger
#' utanför) och fyller i koordinater och övriga fält precis som en äkta
#' användares klick gör, på ett element som redan finns i en
#' JS-variabel.
#'
#' @param el_uttryck JS-uttryck (sträng) som pekar på elementet, t.ex. "el"
#'   eller "els[i]". Utvärderas bara en gång.
#' @return En textsträng med ett självanropande JS-uttryck (inget
#'   avslutande semikolon).
#' @keywords internal
js_klicka_el <- function(el_uttryck) {
  sprintf(
    "(function(e){
       var w = e.ownerDocument.defaultView;
       var r = e.getBoundingClientRect();
       if (r.bottom < 0 || r.top > w.innerHeight || r.right < 0 || r.left > w.innerWidth) {
         e.scrollIntoView({block: 'center', inline: 'nearest'});
         r = e.getBoundingClientRect();
       }
       var x = r.left + r.width / 2, y = r.top + r.height / 2;
       var bas = {bubbles: true, cancelable: true, composed: true, view: w,
                  clientX: x, clientY: y, screenX: x, screenY: y,
                  button: 0, detail: 1, pointerId: 1, pointerType: 'mouse', isPrimary: true};
       var med = function (o) { return Object.assign({}, bas, o); };
       try { e.dispatchEvent(new w.PointerEvent('pointerdown', med({buttons: 1}))); } catch (fel) {}
       var ejStoppad = e.dispatchEvent(new w.MouseEvent('mousedown', med({buttons: 1})));
       if (ejStoppad && typeof e.focus === 'function') e.focus({preventScroll: true});
       try { e.dispatchEvent(new w.PointerEvent('pointerup', med({buttons: 0}))); } catch (fel) {}
       e.dispatchEvent(new w.MouseEvent('mouseup', med({buttons: 0})));
       e.dispatchEvent(new w.MouseEvent('click', med({buttons: 0})));
     })(%s)",
    el_uttryck
  )
}

#' Bygg ett extra JS-villkor som kräver att ett element är synligt (internt)
#'
#' Används för att utöka en redan befintlig matchningskontroll (t.ex. en
#' textjämförelse i en `querySelectorAll()`-loop) med ett krav på
#' synlighet, utan att ändra strukturen i JS-koden runt omkring - bara
#' klistra in returvärdet direkt efter det befintliga villkoret.
#'
#' "Synlig" definieras enkelt (inte perfekt) som `getClientRects().length
#' > 0` (utesluter `display: none` och element som av andra skäl inte
#' renderas alls) OCH att `getComputedStyle().visibility` inte är
#' `'hidden'` (`visibility: hidden` ger annars fortfarande icke-tomma
#' client rects, till skillnad från `display: none`). Medvetet INTE
#' `offsetParent !== null` - det blir `null` även för `position: fixed`-
#' element som FAKTISKT syns, vilket skulle göra testet opålitligt just
#' för den sortens element. Testet är ändå inte heltäckande (t.ex.
#' `opacity: 0`, eller en förälder med `overflow: hidden` som klipper
#' bort elementet helt, räknas fortfarande som "synligt") - men räcker i
#' praktiken för det vanligaste fallet: en sida som har en DOLD mobil-
#' eller skrivbordskopia av samma innehåll i DOM:en samtidigt, och
#' växlar vilken som visas med CSS.
#'
#' @param el_uttryck JS-uttryck som pekar på elementet, t.ex. `"el"` eller
#'   `"els[i]"`. Utvärderas två gånger - ska vara billigt och
#'   sidoeffektfritt.
#' @param synlig Om FALSE (default) returneras en tom sträng (inget
#'   extra villkor alls - oförändrat beteende för anropare som inte
#'   bett om synlighetsfiltrering).
#' @return En textsträng att klistra in direkt efter ett befintligt
#'   JS-booleskt uttryck - antingen tom, eller på formen
#'   `" && (...)"`.
#' @keywords internal
js_synlig_villkor <- function(el_uttryck, synlig = FALSE) {
  if (!isTRUE(synlig)) return("")
  sprintf(
    " && %s.getClientRects().length > 0 && getComputedStyle(%s).visibility !== 'hidden'",
    el_uttryck, el_uttryck
  )
}

#' Bygg ett extra JS-villkor som kräver att className innehåller en delsträng (internt)
#'
#' Som `js_synlig_villkor()`, men för att filtrera på att ett elements
#' `className` INNEHÅLLER en given delsträng (skiftlägeskänsligt) - t.ex.
#' en variant-token som bara är en DEL av ett sammansatt klassnamn
#' (`digi-button--variation-primary`), där `classList.contains()` (en
#' exakt token-matchning) inte räcker. Se `klicka_via_text()`s
#' `klass_innehaller`-parameter.
#'
#' @param el_uttryck JS-uttryck som pekar på elementet, t.ex. `"els[i]"`.
#'   Utvärderas två gånger - ska vara billigt och sidoeffektfritt.
#' @param klass_innehaller Delsträngen att leta efter, eller NULL (default)
#'   för inget extra villkor alls (tom sträng - oförändrat beteende).
#' @return En textsträng att klistra in direkt efter ett befintligt
#'   JS-booleskt uttryck - antingen tom, eller på formen `" && (...)"`.
#' @keywords internal
js_klass_innehaller_villkor <- function(el_uttryck, klass_innehaller = NULL) {
  if (is.null(klass_innehaller)) return("")
  sprintf(
    " && (typeof %s.className === 'string' ? %s.className : '').indexOf(%s) !== -1",
    el_uttryck, el_uttryck, jsonlite::toJSON(klass_innehaller, auto_unbox = TRUE)
  )
}

#' Bygg ett JS-uttryck som hittar ETT element, ev. bara bland synliga träffar (internt)
#'
#' Default (`synlig = FALSE`) ger exakt samma uttryck som ett bart
#' `dok_uttryck.querySelector(css_json)` - oförändrat beteende. Med
#' `synlig = TRUE` sökes istället bland ALLA träffar efter den FÖRSTA (i
#' dokumentordning) som är synlig enligt samma definition som
#' `js_synlig_villkor()`. Löser t.ex. att en sida har TVÅ kopior av
#' samma dialog/kontroll i DOM:en (en dold mobil-/skrivbordsvariant) där
#' ett bart `querySelector()` kan träffa den DOLDA kopian helt tyst -
#' anropet "lyckas" (inget fel kastas), men gör ingenting på riktigt.
#'
#' @param dok_uttryck JS-uttryck för dokumentet att söka i, t.ex. `"dok"`
#'   (se `bygg_dokument_js()`).
#' @param css_json En redan JSON-kodad CSS-selektor
#'   (`jsonlite::toJSON(css, auto_unbox = TRUE)`).
#' @param synlig Se ovan. Default FALSE.
#' @return Ett JS-UTTRYCK (inte en fristående sats, och utan avslutande
#'   semikolon) som evalueras till elementet, eller `null`/`undefined` om
#'   inget (synligt) hittades.
#' @keywords internal
js_hitta_element <- function(dok_uttryck, css_json, synlig = FALSE) {
  if (!isTRUE(synlig)) {
    return(sprintf("%s.querySelector(%s)", dok_uttryck, css_json))
  }
  sprintf(
    "[...%s.querySelectorAll(%s)].find(function(e) {
       return e.getClientRects().length > 0 && getComputedStyle(e).visibility !== 'hidden';
     })",
    dok_uttryck, css_json
  )
}

#' Bygg ett JS-uttryck som hittar element via sin synliga etikett (internt)
#'
#' Löser samma problem som ramverksgenererade/instabila id:n (se
#' `ar_instabil_identifierare()` i `inspelning.R`): när inget id går att
#' lita på är fältets etikett - den text en användare själv skulle läsa
#' för att förstå vad fältet gäller - oftast stabilare mellan
#' sidladdningar. Samma "hitta etikett"-logik (medvetet hållen i synk för
#' hand) används vid INSPELNING i `hittaEtikett()` i `inspelning.R`'s
#' injicerade JS.
#'
#' Returnerar ett JS-UTTRYCK (ingen avslutande semikolon) som evalueras
#' till en ARRAY av matchande element - anroparen avgör själv om 0 eller
#' fler än 1 träff ska ge fel (se t.ex. `valj_i_lista_via_etikett()`).
#' Etiketten matchas som en delsträng, skiftlägesokänsligt, i enlighet
#' med hur paketets `*_via_etikett()`-funktioner är dokumenterade.
#'
#' @param dok_uttryck JS-uttryck för dokumentet att söka i, t.ex. `"dok"`.
#' @param etikett_json En redan JSON-kodad etikett-delsträng att leta efter
#'   (`jsonlite::toJSON(etikett, auto_unbox = TRUE)`).
#' @param tag_selector_json En redan JSON-kodad CSS-selektor som avgränsar
#'   VILKA element som räknas som kandidater (t.ex. `"select"` eller en
#'   kommaseparerad lista för kryssrutor/radioknappar).
#' @param synlig Om TRUE (default): behåll bara kandidater som är synliga
#'   (se `js_synlig_villkor()`). FALSE söker bland alla träffar oavsett
#'   synlighet.
#' @return Ett JS-uttryck som evalueras till en array av element.
#' @keywords internal
js_hitta_via_etikett <- function(dok_uttryck, etikett_json, tag_selector_json, synlig = TRUE) {
  synlig_villkor <- if (isTRUE(synlig)) {
    " && k.el.getClientRects().length > 0 && getComputedStyle(k.el).visibility !== 'hidden'"
  } else {
    ""
  }
  sprintf(
    "[...%s.querySelectorAll(%s)].map(function(el) {
       var etikettText = '';
       if (el.getAttribute('aria-label')) {
         etikettText = el.getAttribute('aria-label');
       } else if (el.id && %s.querySelector('label[for=\"' + CSS.escape(el.id) + '\"]')) {
         etikettText = %s.querySelector('label[for=\"' + CSS.escape(el.id) + '\"]').textContent;
       } else if (el.closest('label')) {
         etikettText = el.closest('label').textContent;
       } else {
         var komponent = el.parentElement;
         while (komponent && komponent.tagName &&
                komponent.tagName.toLowerCase().indexOf('-') === -1) {
           komponent = komponent.parentElement;
         }
         if (komponent) etikettText = komponent.innerText || komponent.textContent || '';
       }
       return { el: el, etikett: (etikettText || '').trim() };
     }).filter(function(k) {
       return k.etikett.toLowerCase().indexOf(%s.toLowerCase()) !== -1%s;
     }).map(function(k) { return k.el; })",
    dok_uttryck, tag_selector_json,
    dok_uttryck, dok_uttryck,
    etikett_json, synlig_villkor
  )
}

#' Bygg JavaScript som pekar in i en (eventuellt nästlad) iframe
#'
#' Genererar en JS-kodsnutt som sätter variabeln `dok` till huvudsidans
#' `document` (om `iframe` är NULL), eller dokumentet inuti angiven iframe
#' (eller nästlade iframes, om en vektor av selektorer anges). Fungerar
#' bara för same-origin-iframes - cross-origin blockeras av webbläsarens
#' säkerhetsmodell och signaleras med en sträng som `kontrollera_iframe_svar()`
#' tolkar till ett begripligt R-fel.
#'
#' @param iframe NULL (default, huvuddokumentet), en CSS-selektor till en
#'   iframe, eller en character-vektor av selektorer för nästlade iframes.
#' @return En textsträng med JavaScript-kod som deklarerar variabeln `dok`.
#' @export
bygg_dokument_js <- function(iframe = NULL) {
  if (is.null(iframe)) {
    return("var dok = document;")
  }
  rlang::check_installed("jsonlite")
  sprintf(
    "var dok = document;
     var framar = %s;
     for (var fi = 0; fi < framar.length; fi++) {
       var fr = dok.querySelector(framar[fi]);
       if (!fr) return 'IFRAME_SAKNAS:' + framar[fi];
       try { dok = fr.contentDocument || fr.contentWindow.document; }
       catch (e) { return 'IFRAME_KORSDOMAN:' + framar[fi]; }
       if (!dok) return 'IFRAME_KORSDOMAN:' + framar[fi];
     }",
    jsonlite::toJSON(as.character(iframe))
  )
}

#' Tolka ett JS-svar från bygg_dokument_js() och kasta ett begripligt fel
#'
#' Interna hjälpfunktioner som använder `bygg_dokument_js()` returnerar en
#' textsträng som börjar med `IFRAME_SAKNAS:` eller `IFRAME_KORSDOMAN:` när
#' iframen inte gick att nå. Den här tolkar det och kastar ett läsbart
#' R-fel istället för att låta den kryptiska strängen sippra vidare.
#'
#' @param resultat Returvärdet från ett kor_js()-anrop som kan innehålla en
#'   `IFRAME_SAKNAS:`/`IFRAME_KORSDOMAN:`-prefixad felsträng.
#' @return Inget (osynligt NULL) om `resultat` inte signalerar ett
#'   iframe-fel - annars kastas ett fel och funktionen returnerar aldrig.
#' @export
kontrollera_iframe_svar <- function(resultat) {
  if (is.character(resultat) && length(resultat) == 1) {
    if (startsWith(resultat, "IFRAME_SAKNAS:")) {
      stop("Hittade ingen iframe som matchar: ",
           sub("^IFRAME_SAKNAS:", "", resultat))
    }
    if (startsWith(resultat, "IFRAME_KORSDOMAN:")) {
      stop(
        "Iframen '", sub("^IFRAME_KORSDOMAN:", "", resultat),
        "' laddar innehall fran en annan doman (cross-origin) - da blockerar ",
        "webblasarens sakerhetsmodell atkomst via JavaScript. Enklaste ",
        "losningen ar oftast att navigera direkt till iframens src-URL med ",
        "open_url() istallet."
      )
    }
  }
  invisible(NULL)
}

#' Kör JavaScript på sidan och returnera resultatet
#'
#' Liten hjälpfunktion för felsökning och inspektion.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param js JavaScript-kod (ett uttryck vars värde returneras).
#'
#' @return Uttryckets värde, konverterat till R.
#' @export
kor_js <- function(skrap, js) {
  # awaitPromise paverkar inte uttryck som inte returnerar en Promise, men
  # behovs for att t.ex. hamta_qlik_hyperkub()s Engine API-anrop ska ge
  # tillbaka det upplosta vardet istallet for en Promise-objektreferens.
  skrap$session$driver$Runtime$evaluate(js, awaitPromise = TRUE)$result$value
}

#' Scrolla sidan (eller ett visst element) i en skrapsession
#'
#' Hjälp mot ensidesappar (SPA:er) där `<html>`/`<body>` har en FAST höjd
#' (ofta `height: 100vh; overflow: hidden`) och en INRE `<div>` är den som
#' faktiskt scrollar. Då hjälper inte mushjulet i ett synligt fönster
#' (`inspelningsgadget_starta()`/`headless = FALSE`), eftersom `<html>`
#' aldrig var elementet som skulle scrolla i första läget - sidan ser då ut
#' att "ta slut" trots att det finns mer innehåll längre ner, och
#' länkar/kontroller du vet finns går varken att se eller klicka på.
#'
#' OBS: kontrollera FÖRST om `document.documentElement.scrollHeight` och
#' `window.innerHeight` är exakt lika i webbläsarens konsol (F12) - stämmer
#' det, prova FÖRST att ange `bredd`/`hojd` i `starta_skrapsession()`
#' explicit (en för liten/stor fast virtuell viewport-storlek är en
#' betydligt vanligare orsak till precis det symptomet än en genuin inre
#' scroll-container). `scrolla()` löser det andra, mer ovanliga fallet: en
#' sida som verkligen HAR en egen, fristående scrollbar container någon
#' annanstans i DOM-trädet.
#'
#' Auto-upptäcker den verkliga scrollbara behållaren om `element` inte
#' anges: letar bland ALLA element efter det med störst
#' `scrollHeight - clientHeight` bland de vars beräknade `overflow-y` är
#' `auto`/`scroll` - annars `document.scrollingElement` (normalfallet, en
#' vanlig sida utan den här typen av inre scroll-wrapper).
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param steg Antal pixlar att scrolla (positivt nedåt, negativt uppåt).
#'   Ignoreras om `till_botten = TRUE`. Default 800.
#' @param element Valfri CSS-selektor till den behållare som ska scrollas,
#'   om auto-upptäckten väljer fel behållare (ovanligt, men kan hända på
#'   sidor med flera nästlade scrollbara ytor).
#' @param till_botten Om TRUE, scrolla hela vägen till botten av den
#'   (upptäckta eller angivna) behållaren istället för `steg` pixlar.
#' @param iframe Valfri CSS-selektor (eller vektor för nästlade iframes)
#'   till en iframe vars INNEHÅLL ska scrollas, om det är där den
#'   scrollbara ytan ligger.
#' @return Inget (osynligt TRUE).
#' @examples
#' \dontrun{
#' skrap <- starta_skrapsession(headless = FALSE)
#' selenider::open_url("https://exempel.se", session = skrap$session)
#' scrolla(skrap, steg = 800)
#' scrolla(skrap, till_botten = TRUE)
#' }
#' @export
scrolla <- function(skrap, steg = 800, element = NULL, till_botten = FALSE, iframe = NULL) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  hitta_element_js <- if (!is.null(element)) {
    sprintf("dok.querySelector(%s)", jsonlite::toJSON(element, auto_unbox = TRUE))
  } else {
    "(function() {
       var basta = dok.scrollingElement || dok.documentElement;
       var bastaDiff = basta.scrollHeight - basta.clientHeight;
       var alla = dok.querySelectorAll('*');
       for (var i = 0; i < alla.length; i++) {
         var e = alla[i];
         var vy = (e.ownerDocument && e.ownerDocument.defaultView) || window;
         var stil = vy.getComputedStyle(e);
         if (!/(auto|scroll)/.test(stil.overflowY)) continue;
         var diff = e.scrollHeight - e.clientHeight;
         if (diff > bastaDiff) { bastaDiff = diff; basta = e; }
       }
       return basta;
     })()"
  }

  js <- sprintf(
    "(function(){
       %s
       var el = %s;
       if (!el) return 'HITTADE_INGET_ELEMENT';
       if (%s) { el.scrollTop = el.scrollHeight; }
       else { el.scrollTop = el.scrollTop + (%s); }
       return true;
     })()",
    bygg_dokument_js(iframe),
    hitta_element_js,
    if (isTRUE(till_botten)) "true" else "false",
    jsonlite::toJSON(steg, auto_unbox = TRUE)
  )

  resultat <- kor_js(skrap, js)
  kontrollera_iframe_svar(resultat)
  if (identical(resultat, "HITTADE_INGET_ELEMENT")) {
    stop(
      "Hittade ingen behallare att scrolla",
      if (!is.null(element)) paste0(" som matchar: ", element) else "",
      "."
    )
  }
  invisible(TRUE)
}

#' Kartlägg alla kontroller på den aktuella sidan
#'
#' Läser av sidans select-listor (med alla options), klickbara element
#' (länkar och knappar) samt inmatningsfält (text, checkbox, radio).
#' Ovärderlig när man bygger ett nytt skrapskript: öppna sidan, kör denna,
#' och du ser exakt vilka id:n, values och texter du ska styra mot.
#'
#' Upptäcker också, direkt i kartläggningen istället för som tysta fel
#' längre fram, de tre vanligaste fallgroparna på sidor med
#' komponentbibliotek (Angular/Digi, Stencil, SiteVision m.fl.):
#' - **`synlig`**: om elementet (eller för en option, dess `<select>`) är
#'   synligt (`getClientRects().length > 0` och inte `visibility: hidden`).
#'   En dold kopia (se `dubblett` nedan) går annars igenom tyst utan effekt.
#' - **`instabilt_id`**: om `id` matchar ett känt ramverksgenererat mönster
#'   (se `ar_instabil_identifierare()` i `inspelning.R`) och alltså byts
#'   mellan sidladdningar - ett sådant id ska man inte bygga ett skript
#'   kring, även om det råkar vara unikt just nu.
#' - **`dubblett`**: om flera element (select/klickbart element/
#'   inmatningsfält) delar exakt samma synliga etikett/text - typiskt en
#'   dold mobil-/skrivbordskopia av samma formulär, eller två knappar med
#'   samma text (t.ex. en primär och en sekundär "Ladda ner"-knapp).
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#'
#' @return En lista med tre data.frames: selects (en rad per option, med
#'   select_id, synlig, etikett, dubblett, instabilt_id, multiple, value,
#'   text, selected), klickbara (id, tag, class, href, text, synlig,
#'   dubblett, instabilt_id) och inmatning (id, typ, name, value, checked,
#'   synlig, etikett, dubblett, instabilt_id).
#'
#' @examples
#' \dontrun{
#' skrap <- starta_skrapsession(headless = FALSE)
#' selenider::open_url("https://exempel.se", session = skrap$session)
#' kontroller <- inspektera_kontroller(skrap)
#' kontroller$selects     # alla dropdowns och deras alternativ
#' kontroller$klickbara   # alla länkar och knappar
#' kontroller$selects[kontroller$selects$dubblett, ]  # dolda kopior?
#' }
#' @export
inspektera_kontroller <- function(skrap) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  js <- "(function() {
    function synligt(e) {
      return e.getClientRects().length > 0 && getComputedStyle(e).visibility !== 'hidden';
    }

    // Samma 'hitta etikett'-logik som hittaEtikett() i inspelning.R's
    // injicerade JS och js_hitta_via_etikett() har i skrapning.R - halls
    // i synk for hand (se dessas dokumentation for bakgrund/varfor).
    function hittaEtikett(el) {
      if (!el) return '';
      var aria = el.getAttribute('aria-label');
      if (aria) return aria.trim();
      if (el.id) {
        var viaFor = document.querySelector('label[for=\"' + CSS.escape(el.id) + '\"]');
        if (viaFor) return (viaFor.textContent || '').trim();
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

    function antalForekomster(lista, falt) {
      var antal = {};
      lista.forEach(function(rad) {
        var nyckel = rad[falt];
        if (!nyckel) return;
        antal[nyckel] = (antal[nyckel] || 0) + 1;
      });
      return antal;
    }

    var selectInfo = [...document.querySelectorAll('select')].map(function(s) {
      return { el: s, id: s.id || s.name || '(utan id)', synlig: synligt(s), etikett: hittaEtikett(s) };
    });
    var selectEtikettAntal = antalForekomster(selectInfo, 'etikett');
    var selects = selectInfo.flatMap(function(info) {
      var dubblett = !!info.etikett && selectEtikettAntal[info.etikett] > 1;
      return [...info.el.options].map(function(o) {
        return {
          select_id: info.id,
          synlig: info.synlig,
          etikett: info.etikett,
          dubblett: dubblett,
          multiple: info.el.multiple,
          value: o.value,
          text: o.text.trim(),
          selected: o.selected
        };
      });
    });

    var klickbara = [...document.querySelectorAll(
      'a, button, input[type=button], input[type=submit], [onclick], div, span'
    )].filter(function(e) {
      if (['A','BUTTON','INPUT'].includes(e.tagName)) return true;
      // för div/span/generiska element: bara ta med om de verkar klickbara
      // (cursor: pointer är den vanligaste signalen på en icke-semantisk knapp)
      return e.hasAttribute('onclick') || getComputedStyle(e).cursor === 'pointer';
    }).map(function(e) {
      return {
        id: e.id || '',
        tag: e.tagName.toLowerCase(),
        class: e.className || '',
        href: e.getAttribute('href') || '',
        text: (e.innerText || e.value || '').trim().slice(0, 60),
        synlig: synligt(e)
      };
    }).filter(function(e) {
      return (e.id !== '' || e.href !== '' || e.class !== '') && e.text !== '';
    });
    var klickbaraTextAntal = antalForekomster(klickbara, 'text');
    klickbara.forEach(function(e) {
      e.dubblett = !!e.text && klickbaraTextAntal[e.text] > 1;
    });

    var inmatning = [...document.querySelectorAll(
      'input[type=text], input[type=checkbox], input[type=radio], textarea'
    )].map(function(e) {
      return {
        id: e.id || '',
        typ: e.type,
        name: e.name || '',
        value: e.value,
        checked: e.checked,
        synlig: synligt(e),
        etikett: hittaEtikett(e)
      };
    });
    var inmatningEtikettAntal = antalForekomster(inmatning, 'etikett');
    inmatning.forEach(function(e) {
      e.dubblett = !!e.etikett && inmatningEtikettAntal[e.etikett] > 1;
    });

    return JSON.stringify({ selects: selects, klickbara: klickbara, inmatning: inmatning });
  })()"

  k <- jsonlite::fromJSON(kor_js(skrap, js))
  if (length(k$selects) && nrow(k$selects)) {
    k$selects$instabilt_id <- ar_instabil_identifierare(k$selects$select_id)
  }
  if (length(k$klickbara) && nrow(k$klickbara)) {
    k$klickbara$instabilt_id <- ar_instabil_identifierare(k$klickbara$id)
  }
  if (length(k$inmatning) && nrow(k$inmatning)) {
    k$inmatning$instabilt_id <- ar_instabil_identifierare(k$inmatning$id)
  }
  k
}

#' Skriv ut en kompakt översikt av sidans kontroller
#'
#' Som inspektera_kontroller(), men skriver en lättläst sammanfattning till
#' konsolen istället för att returnera data - inklusive varningar om
#' synlighets-/id-/dubblettfallgroparna den upptäcker (se där).
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param max_options Max antal options att visa per select-lista.
#' @export
visa_kontroller <- function(skrap, max_options = 10) {
  k <- inspektera_kontroller(skrap)

  cat("=== SELECT-LISTOR ===\n")
  if (length(k$selects) && nrow(k$selects)) {
    for (id in unique(k$selects$select_id)) {
      opts <- k$selects[k$selects$select_id == id, ]
      taggar <- paste0(
        if (!isTRUE(opts$synlig[1])) " [DOLD]" else "",
        if (isTRUE(opts$dubblett[1])) " [DUBBLETT - delar etikett med en annan select]" else "",
        if (isTRUE(opts$instabilt_id[1])) " [INSTABILT ID]" else ""
      )
      cat(sprintf(
        "#%s (%s, %d alternativ)%s\n",
        id, if (opts$multiple[1]) "flerval" else "enval", nrow(opts), taggar
      ))
      visa <- utils::head(opts, max_options)
      cat(sprintf("   value=%-12s %s\n", visa$value, visa$text), sep = "")
      if (nrow(opts) > max_options) {
        cat("   ... och", nrow(opts) - max_options, "till\n")
      }
    }
    if (any(k$selects$instabilt_id)) {
      cat(
        "\nOBS: minst ett select-id ser ramverksgenererat/instabilt ut ",
        "(markerat [INSTABILT ID]) - lita inte på det mellan sidladdningar, ",
        "använd valj_i_lista_via_etikett() istället.\n",
        sep = ""
      )
    }
    if (any(k$selects$dubblett)) {
      cat(
        "\nVARNING: flera select-listor delar samma etikett (markerade ",
        "[DUBBLETT], troligen en dold mobil-/skrivbordskopia) - valj_i_lista() ",
        "träffar annars tyst den FÖRSTA i dokumentordning, som kan vara den ",
        "dolda. Använd synlig = TRUE.\n",
        sep = ""
      )
    }
  }

  cat("\n=== KLICKBARA ELEMENT (med id, href eller klass) ===\n")
  if (length(k$klickbara) && nrow(k$klickbara)) {
    med_ankare <- k$klickbara[k$klickbara$id != "" | k$klickbara$href != "" | k$klickbara$class != "", ]
    taggar <- paste0(
      ifelse(med_ankare$synlig, "", " [DOLD]"),
      ifelse(med_ankare$dubblett, " [DUBBLETT]", ""),
      ifelse(med_ankare$instabilt_id, " [INSTABILT ID]", "")
    )
    cat(sprintf("<%s> #%-15s href=%-25s class=%-25s %s%s\n",
                med_ankare$tag, med_ankare$id, med_ankare$href, med_ankare$class, med_ankare$text,
                taggar), sep = "")

    saknar_id <- sum(med_ankare$id == "" & med_ankare$href != "")
    if (saknar_id > 0) {
      cat(sprintf(
        "\nTips: %d element saknar id men har href. Klicka via CSS-attributselektor, t.ex.\n     klicka_via_id(skrap, \"a[href='%s']\")\n",
        saknar_id, med_ankare$href[med_ankare$id == "" & med_ankare$href != ""][1]
      ))
    }

    saknar_id_och_href <- med_ankare[med_ankare$id == "" & med_ankare$href == "" & med_ankare$class != "", ]
    if (nrow(saknar_id_och_href) > 0) {
      cat(sprintf(
        "\nTips: %d element saknar både id och href, men har en klass (typiskt en div/span-\"knapp\" i en SPA). Klicka via klass + exakt text, t.ex.\n     klicka_via_klass_och_text(skrap, \"%s\", \"%s\", tag = \"%s\")\n",
        nrow(saknar_id_och_href), saknar_id_och_href$class[1], saknar_id_och_href$text[1], saknar_id_och_href$tag[1]
      ))
    }

    if (any(med_ankare$instabilt_id)) {
      cat(
        "\nOBS: minst ett id bland de klickbara elementen (markerat ",
        "[INSTABILT ID]) ser ramverksgenererat/instabilt ut - använd ",
        "klicka_via_text() istället för klicka_via_id().\n",
        sep = ""
      )
    }
    if (any(med_ankare$dubblett)) {
      cat(
        "\nVARNING: minst två klickbara element (markerade [DUBBLETT]) har ",
        "exakt samma synliga text - klicka_via_text() träffar annars tyst ",
        "den FÖRSTA i dokumentordning. Skilj dem åt med klass_innehaller/nr.\n",
        sep = ""
      )
    }
  }

  if (length(k$inmatning) && nrow(k$inmatning) && any(k$inmatning$dubblett)) {
    cat(
      "\nVARNING: minst två inmatningsfält delar samma etikett (troligen en ",
      "dold mobil-/skrivbordskopia) - se kontroller$inmatning[kontroller$inmatning$dubblett, ].\n",
      sep = ""
    )
  }

  invisible(k)
}

#' Vänta tills ett klick-JS-anrop lyckas hitta och klicka på elementet (intern)
#'
#' Delad hjälpfunktion för klicka_via_id()/klicka_via_text()/
#' klicka_via_klass_och_text(): elementet finns ofta inte i DOM:en ÄN vid
#' anropstillfället - särskilt precis efter open_url() eller ett tidigare
#' klick i en SPA (React/Vue/MUI m.fl.), där sidan hinner rendera klart
#' EFTER att R-koden redan når fram till nästa rad. Pollar därför
#' klick-JS:en (som redan bygger in både matchning och själva klicket i
#' ett enda uttryck) upprepade gånger, tills den lyckas eller tiden går ut
#' - istället för att ge upp direkt bara för att elementet råkade saknas i
#' just den millisekunden anropet gjordes.
#'
#' Ett IFRAME_SAKNAS:/IFRAME_KORSDOMAN:-svar är ett strukturellt fel (fel
#' iframe-selektor, eller en iframe som aldrig blir same-origin) och
#' väntas INTE ut - det kastas direkt, precis som i övriga funktioner.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param js JS-uttryck som returnerar TRUE om det hittade och klickade
#'   elementet, annars FALSE.
#' @param timeout_finns Max antal sekunder att vänta på att elementet dyker
#'   upp och går att klicka.
#' @param intervall Sekunder mellan varje försök.
#' @return TRUE om klicket lyckades inom timeout_finns, annars FALSE.
vanta_pa_klicktraff <- function(skrap, js, timeout_finns, intervall = 0.2) {
  start <- Sys.time()
  repeat {
    hittad <- kor_js(skrap, js)
    kontrollera_iframe_svar(hittad)
    if (isTRUE(hittad)) {
      return(TRUE)
    }
    if (as.numeric(difftime(Sys.time(), start, units = "secs")) > timeout_finns) {
      return(FALSE)
    }
    Sys.sleep(intervall)
  }
}

#' Klicka på ett element via dess synliga text, direkt via JavaScript
#'
#' Motsvarar i praktiken Playwrights `text=`-selektor, men körs som EN
#' JavaScript-körning via Chrome DevTools-protokollet istället för att låta
#' selenider polla en xpath-fråga upprepade gånger. Använd den här hellre än
#' ett xpath-baserat elem_click() när sidan har många element med liknande
#' text (t.ex. en lång lista med "Alla kommuner" - en per län) - då kan
#' seleniders upprepade väntekontroller bli mycket långsamma (uppemot en
#' minut har setts i praktiken), eftersom varje kontroll måste läsa ihop
#' all text i hela DOM-trädet för att hitta rätt matchning.
#'
#' Klickar på det FÖRSTA elementet (i dokumentordning) vars normaliserade
#' text är exakt lika med `text`. Default-selektorn omfattar bara riktiga
#' klickbara elementtyper (`a`, `button`, `input`, `label`) - INTE generiska
#' omslagstaggar som `div`/`span`/`li`. Det är medvetet: en förälder-`<div>`
#' vars enda innehåll är en `<a>`-länk har samma trimmade text som länken
#' själv, och skulle då hittas FÖRE länken i dokumentordning (föräldrar
#' kommer alltid före sina barn) - men klick på en sådan `<div>` gör oftast
#' ingenting, eftersom klickhanteraren sitter på själva länken. Ange
#' `selector` explicit bara om du vet att målelementet är av annan typ
#' (t.ex. `"td"` för en klickbar tabellcell).
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param text Den synliga text som ska matchas exakt (efter trimning).
#' @param selector CSS-selektor som avgränsar vilka element som
#'   kontrolleras. Default täcker riktiga klickbara elementtyper.
#' @param vanta Om TRUE (default), vänta in att elementet blir klickbart
#'   (synligt) innan klicket görs, istället för att kräva att det redan
#'   finns i DOM:en vid anropstillfället.
#' @param grace Extra paus i sekunder efter att elementet blivit klickbart,
#'   innan klicket görs - ger sidan en chans att bli helt klar med ev.
#'   animationer/omritningar.
#' @param timeout Max antal sekunder att vänta på att elementet blir
#'   klickbart innan funktionen ger upp och kastar fel.
#' @param timeout_finns Max antal sekunder att vänta på att elementet
#'   DYKER UPP i DOM:en och matchar (skilt från `timeout`, som gäller
#'   EFTER att klicket redan skett). Avgörande på SPA:er där ett element
#'   inte finns förrän sidan hunnit rendera klart, t.ex. precis efter
#'   open_url() eller ett föregående klick.
#' @param dom_stabil_tid Vidarebefordras till vanta_pa_sidladdning() - se
#'   dokumentationen där. Sätt till NULL/0 om sidan har kontinuerligt
#'   uppdaterande innehåll som annars aldrig blir "stabilt".
#' @param iframe Valfri CSS-selektor (eller vektor för nästlade iframes)
#'   till en iframe elementet ligger i. NULL (default) söker i
#'   huvuddokumentet.
#' @param synlig Om TRUE: hoppa över en träff som INTE är synlig (se
#'   `js_synlig_villkor()`) och fortsätt till nästa - annars klickas den
#'   första textmatchen oavsett synlighet. Löser t.ex. att en sida har
#'   TVÅ knappar/element med exakt samma text, där den första i
#'   dokumentordning råkar vara dold. Default FALSE (oförändrat
#'   beteende).
#' @param klass_innehaller Valfri delsträng (skiftlägeskänslig) som
#'   elementets `className` måste INNEHÅLLA för att räknas som en träff.
#'   Löser t.ex. att en sida har två knappar med EXAKT samma text men
#'   olika variant (en primär och en sekundär "Ladda ner tabell"-knapp),
#'   där bara klassen skiljer (`digi-button--variation-primary` vs.
#'   `-secondary`): `klass_innehaller = "variation-primary"`. OBS: det
#'   är en delsträngsmatchning mot HELA `className`-strängen, inte en
#'   exakt klasstoken (jämför `klicka_via_klass_och_text()`, som kräver
#'   en exakt klass) - nödvändigt eftersom variant-token ofta bara är en
#'   DEL av ett sammansatt klassnamn. Default NULL: ingen klassfiltrering
#'   (oförändrat beteende).
#' @param nr Vilken träff (1-indexerad, efter ev. `synlig`-/
#'   `klass_innehaller`-filtrering) som ska klickas, om flera matchar.
#'   Default 1 (den första, oförändrat beteende).
#'
#' @return Inget (osynligt TRUE). Kastar fel om ingen match hittas.
#'
#' @examples
#' \dontrun{
#' klicka_via_text(skrap, "Alla kommuner")
#' klicka_via_text(skrap, "Ladda ner tabell", synlig = TRUE, klass_innehaller = "variation-primary")
#' }
#' @export
klicka_via_text <- function(skrap, text, selector = "a, button, input[type=button], input[type=submit], label",
                            vanta = TRUE, grace = 0.3, timeout = 30,
                            timeout_finns = 10, dom_stabil_tid = 0.3, iframe = NULL,
                            synlig = FALSE, klass_innehaller = NULL, nr = 1) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  klass_villkor <- js_klass_innehaller_villkor("els[i]", klass_innehaller)

  js <- sprintf(
    "(function(){
       %s
       var els = dok.querySelectorAll(%s);
       var traff = 0;
       for (var i = 0; i < els.length; i++) {
         if (els[i].textContent.trim() === %s%s%s) {
           traff++;
           if (traff === %d) {
             window.__skrapKlickMarkering = true;
             %s;
             return true;
           }
         }
       }
       return false;
     })()",
    bygg_dokument_js(iframe),
    jsonlite::toJSON(selector, auto_unbox = TRUE),
    jsonlite::toJSON(text, auto_unbox = TRUE),
    js_synlig_villkor("els[i]", synlig),
    klass_villkor,
    as.integer(nr),
    js_klicka_el("els[i]")
  )

  hittad <- vanta_pa_klicktraff(skrap, js, timeout_finns = timeout_finns)
  if (!isTRUE(hittad)) {
    stop(
      "Hittade inget klickbart element med texten: '", text, "' (vantade i ",
      timeout_finns, " sekunder pa att det skulle dyka upp)"
    )
  }

  if (isTRUE(vanta)) {
    vanta_pa_sidladdning(skrap, grace = grace, timeout = timeout, dom_stabil_tid = dom_stabil_tid)
  }
  invisible(TRUE)
}

#' Klicka på ett element via CSS-klass OCH exakt text, direkt via JavaScript
#'
#' Som klicka_via_text(), men matchar bara element som HAR en given CSS-klass
#' och vars trimmade text är exakt lika med `text`. Användbart på sidor där
#' flera element delar samma klass (t.ex. flera "kort" i ett kortgränssnitt)
#' och en ren klass- eller textmatchning därför skulle vara tvetydig eller
#' matcha fel element.
#'
#' Kringgår, precis som klicka_via_text()/klicka_via_id(), seleniders
#' elem_expect(is_visible) helt - användbart på sidor/element där den
#' kontrollen av någon anledning ger falska negativ trots att elementet
#' faktiskt syns och går att klicka (setts i praktiken på div-baserade
#' "knappar" i vissa SPA:er).
#'
#' Hur man vet att den här funktionen behövs: `inspektera_kontroller()`/
#' `visa_kontroller()` listar bara riktiga `a`/`button`/`input`-element samt
#' element som har `onclick` eller `cursor: pointer` i sin beräknade stil.
#' Om `visa_kontroller()` visar ett element utan `id` och utan `href`, men
#' med en `class`, är det en stark signal att det är en sådan "div-knapp" -
#' funktionen skriver då ut ett färdigt exempelanrop att använda. Om
#' elementet inte dyker upp i `visa_kontroller()` alls, kan man hitta det
#' manuellt med en JS-sökning, t.ex.:
#' \preformatted{
#' kor_js(skrap, "JSON.stringify([...document.querySelectorAll('div,span,li')]
#'   .filter(e => e.children.length === 0 && e.textContent.trim() === 'Din text')
#'   .map(e => ({tag: e.tagName.toLowerCase(), class: e.className})))")
#' }
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param klass CSS-klassnamn (utan inledande punkt), t.ex. "big-button".
#' @param text Den synliga text som ska matchas exakt (efter trimning).
#' @param tag Vilken HTML-tagg elementet ska vara, t.ex. "div", "span",
#'   "li". Default "div".
#' @param vanta Om en eventuell sidladdning ska väntas in. Default TRUE.
#' @param grace Respitperiod i sekunder, se klicka_via_id().
#' @param timeout Max antal sekunder att vänta på att en sidladdning blir
#'   klar.
#' @param timeout_finns Max antal sekunder att vänta på att elementet
#'   dyker upp och matchar innan funktionen ger upp och kastar fel - se
#'   klicka_via_text().
#' @param dom_stabil_tid Vidarebefordras till vanta_pa_sidladdning() - se
#'   dokumentationen där.
#' @param iframe Valfri CSS-selektor till ett iframe elementet ligger i.
#'
#' @return Inget (osynligt TRUE). Kastar fel om ingen match hittas.
#'
#' @examples
#' \dontrun{
#' klicka_via_klass_och_text(skrap, "big-button", "Servicetabell")
#' }
#' @export
klicka_via_klass_och_text <- function(skrap, klass, text, tag = "div",
                                      vanta = TRUE, grace = 0.3, timeout = 30,
                                      timeout_finns = 10, dom_stabil_tid = 0.3,
                                      iframe = NULL) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  js <- sprintf(
    "(function(){
       %s
       var els = dok.querySelectorAll(%s);
       for (var i = 0; i < els.length; i++) {
         if (els[i].classList.contains(%s) && els[i].textContent.trim() === %s) {
           window.__skrapKlickMarkering = true;
           %s;
           return true;
         }
       }
       return false;
     })()",
    bygg_dokument_js(iframe),
    jsonlite::toJSON(tag, auto_unbox = TRUE),
    jsonlite::toJSON(klass, auto_unbox = TRUE),
    jsonlite::toJSON(text, auto_unbox = TRUE),
    js_klicka_el("els[i]")
  )

  hittad <- vanta_pa_klicktraff(skrap, js, timeout_finns = timeout_finns)
  if (!isTRUE(hittad)) {
    stop(
      "Hittade inget element med tagg '", tag, "', klass '", klass,
      "' och texten: '", text, "' (vantade i ", timeout_finns,
      " sekunder pa att det skulle dyka upp)"
    )
  }

  if (isTRUE(vanta)) {
    vanta_pa_sidladdning(skrap, grace = grace, timeout = timeout, dom_stabil_tid = dom_stabil_tid)
  }
  invisible(TRUE)
}

#' Läs ut alla options ur en select-lista, i ett enda JavaScript-anrop
#'
#' Snabbare motsvarighet till att loopa `find_elements("option")` +
#' `elem_attr()` per alternativ (som gör ett separat CDP-anrop per
#' `<option>`, och därmed blir märkbart långsamt för listor med många
#' alternativ). Läser istället ut alla `value`/`text`-par i en enda
#' JavaScript-körning.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param css CSS-selektor för `<select>`-elementet, t.ex. `"#AR"`.
#' @param iframe Valfri CSS-selektor (eller vektor för nästlade iframes)
#'   till en iframe select-elementet ligger i. NULL (default) söker i
#'   huvuddokumentet.
#' @param synlig Om TRUE: finns flera `<select>` som matchar `css` (t.ex.
#'   en dold mobil-/skrivbordskopia), läs options från den FÖRSTA som
#'   faktiskt är synlig istället för alltid den första i dokumentordning
#'   - se `js_synlig_villkor()`. Default FALSE (oförändrat beteende).
#'
#' @return En data.frame med kolumnerna `value` och `text`, en rad per
#'   `<option>`.
#'
#' @examples
#' \dontrun{
#' hamta_select_options(skrap, "#AR")
#' }
#' @export
hamta_select_options <- function(skrap, css, iframe = NULL, synlig = FALSE) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  js <- sprintf(
    "(function(){
       %s
       var sel = %s;
       if (!sel) return 'ELEMENT_SAKNAS';
       return JSON.stringify([...sel.options].map(o => ({value: o.value, text: o.text.trim()})));
     })()",
    bygg_dokument_js(iframe),
    js_hitta_element("dok", jsonlite::toJSON(css, auto_unbox = TRUE), synlig)
  )
  
  resultat <- kor_js(skrap, js)
  kontrollera_iframe_svar(resultat)
  
  if (is.null(resultat)) {
    stop(
      "Fick inget svar fran sidan vid avlasning av ", css, ". ",
      "Detta hander typiskt om sidan haller pa att laddas om (t.ex. efter ",
      "en postback) - vanta in ett element med elem_expect(is_visible) ",
      "innan avlasningen."
    )
  }
  if (identical(resultat, "ELEMENT_SAKNAS")) {
    stop("Hittade ingen select-lista som matchar: ", css)
  }
  
  jsonlite::fromJSON(resultat)
}

#' Klicka på ett element via dess CSS-selektor, direkt via JavaScript
#'
#' Som klicka_via_text(), men matchar på en CSS-selektor (t.ex. ett `id`)
#' istället för synlig text, och görs i en enda JavaScript-körning utan
#' seleniders auto-wait. Använd för att snabba upp klick på element du
#' redan vet finns och är synliga - eller som diagnostik för att avgöra om
#' ett långsamt elem_click() beror på seleniders väntelogik eller på att
#' sidan/servern faktiskt är långsam.
#'
#' Med `vanta = TRUE` (default) väntar funktionen automatiskt in en
#' eventuell sidnavigering/postback som klicket utlöser: en markör
#' planteras på sidan i samma ögonblick som klicket, och försvinner den har
#' en ny sida börjat laddas - då väntar funktionen tills den är helt klar.
#' Sker ingen navigering inom respitperioden `grace` släpps koden vidare
#' nästan direkt.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param css CSS-selektor för elementet som ska klickas.
#' @param vanta Om en eventuell sidladdning ska väntas in. Default TRUE.
#' @param grace Respitperiod i sekunder som en navigering får på sig att
#'   börja. Kostnaden när ingen navigering sker. Default 0.3.
#' @param timeout Max antal sekunder att vänta på att en sidladdning blir
#'   klar.
#' @param timeout_finns Max antal sekunder att vänta på att elementet
#'   dyker upp och matchar innan funktionen ger upp och kastar fel - se
#'   klicka_via_text().
#' @param dom_stabil_tid Vidarebefordras till vanta_pa_sidladdning() - se
#'   dokumentationen där.
#' @param iframe Valfri CSS-selektor (eller vektor för nästlade iframes)
#'   till en iframe elementet ligger i. NULL (default) söker i
#'   huvuddokumentet.
#' @param synlig Om TRUE: finns flera element som matchar `css` (t.ex. en
#'   dold mobil-/skrivbordskopia av samma kontroll), klicka på den
#'   FÖRSTA som faktiskt är synlig istället för alltid den första i
#'   dokumentordning - se `js_synlig_villkor()` för vad "synlig" betyder
#'   här. Default FALSE (oförändrat beteende: första träffen oavsett
#'   synlighet).
#'
#' @return Inget (osynligt TRUE). Kastar fel om inget element hittas.
#' @export
klicka_via_id <- function(skrap, css, vanta = TRUE, grace = 0.3, timeout = 30,
                          timeout_finns = 10, dom_stabil_tid = 0.3, iframe = NULL,
                          synlig = FALSE) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  # Markören satts i SAMMA JavaScript-körning som klicket - satts den i ett
  # separat anrop finns en kapplöpning dar navigeringen hinner börja emellan.
  js <- sprintf(
    "(function(){
       %s
       var el = %s;
       if (!el) return false;
       window.__skrapKlickMarkering = true;
       %s;
       return true;
     })()",
    bygg_dokument_js(iframe),
    js_hitta_element("dok", jsonlite::toJSON(css, auto_unbox = TRUE), synlig),
    js_klicka_el("el")
  )

  hittad <- vanta_pa_klicktraff(skrap, js, timeout_finns = timeout_finns)
  if (!isTRUE(hittad)) {
    stop(
      "Hittade inget element som matchar: ", css, " (vantade i ",
      timeout_finns, " sekunder pa att det skulle dyka upp)"
    )
  }

  if (isTRUE(vanta)) {
    vanta_pa_sidladdning(skrap, grace = grace, timeout = timeout, dom_stabil_tid = dom_stabil_tid)
  }
  invisible(TRUE)
}

#' Bygg klick-JS för en enskild kandidat åt klicka_robust() (intern)
#'
#' @param kandidat En lista med `typ` ("css", "text", "klass_text" eller
#'   "text_variant") och de fält den typen kräver - se klicka_robust().
#' @param iframe Vidarebefordras till bygg_dokument_js().
#' @param klick Funktion som tar ett JS-uttryck för elementet och returnerar
#'   den JS som ska köras på det. Default klickar.
#' @return En JS-sträng som returnerar TRUE om kandidaten hittades och
#'   klickades, annars FALSE.
bygg_klick_js_for_kandidat <- function(kandidat, iframe, klick = js_klicka_el) {
  rlang::check_installed("jsonlite")
  dok <- bygg_dokument_js(iframe)

  if (identical(kandidat$typ, "css")) {
    return(sprintf(
      "(function(){
         %s
         var el = dok.querySelector(%s);
         if (!el) return false;
         window.__skrapKlickMarkering = true;
         %s;
         return true;
       })()",
      dok, jsonlite::toJSON(kandidat$css, auto_unbox = TRUE), klick("el")
    ))
  }
  if (identical(kandidat$typ, "text")) {
    selector <- kandidat$selector
    if (is.null(selector)) {
      selector <- "a, button, input[type=button], input[type=submit], label"
    }
    return(sprintf(
      "(function(){
         %s
         var els = dok.querySelectorAll(%s);
         for (var i = 0; i < els.length; i++) {
           if (els[i].textContent.trim() === %s) {
             window.__skrapKlickMarkering = true;
             %s;
             return true;
           }
         }
         return false;
       })()",
      dok, jsonlite::toJSON(selector, auto_unbox = TRUE),
      jsonlite::toJSON(kandidat$text, auto_unbox = TRUE),
      klick("els[i]")
    ))
  }
  if (identical(kandidat$typ, "klass_text")) {
    tag <- if (is.null(kandidat$tag)) "div" else kandidat$tag
    return(sprintf(
      "(function(){
         %s
         var els = dok.querySelectorAll(%s);
         for (var i = 0; i < els.length; i++) {
           if (els[i].classList.contains(%s) && els[i].textContent.trim() === %s) {
             window.__skrapKlickMarkering = true;
             %s;
             return true;
           }
         }
         return false;
       })()",
      dok, jsonlite::toJSON(tag, auto_unbox = TRUE),
      jsonlite::toJSON(kandidat$klass, auto_unbox = TRUE),
      jsonlite::toJSON(kandidat$text, auto_unbox = TRUE),
      klick("els[i]")
    ))
  }
  if (identical(kandidat$typ, "text_variant")) {
    # Som "text", men kraver OCKSA att className innehaller en delstrang
    # (t.ex. en variant-token som "variation-primary") och att elementet ar
    # synligt - for komponentknappar (digi-button/app-* m.fl.) dar tva
    # knappar har EXAKT samma text men olika variant, se
    # klicka_via_text()s klass_innehaller/synlig i den har filen.
    selector <- kandidat$selector
    if (is.null(selector)) {
      selector <- "a, button, input[type=button], input[type=submit], label"
    }
    return(sprintf(
      "(function(){
         %s
         var els = dok.querySelectorAll(%s);
         for (var i = 0; i < els.length; i++) {
           if (els[i].textContent.trim() === %s%s%s) {
             window.__skrapKlickMarkering = true;
             %s;
             return true;
           }
         }
         return false;
       })()",
      dok, jsonlite::toJSON(selector, auto_unbox = TRUE),
      jsonlite::toJSON(kandidat$text, auto_unbox = TRUE),
      js_synlig_villkor("els[i]", TRUE),
      js_klass_innehaller_villkor("els[i]", kandidat$klass_innehaller),
      klick("els[i]")
    ))
  }

  stop(
    "Okand kandidattyp: '", kandidat$typ, "' - giltiga typer ar ",
    "'css', 'text', 'klass_text' och 'text_variant'."
  )
}

#' Beskriv en klicka_robust()-kandidat i klartext (intern)
#'
#' @param kandidat Se bygg_klick_js_for_kandidat().
#' @return En kort textbeskrivning, för loggning/felmeddelanden.
beskriv_kandidat <- function(kandidat) {
  if (identical(kandidat$typ, "css")) {
    return(sprintf("css-selektor '%s'", kandidat$css))
  }
  if (identical(kandidat$typ, "text")) {
    return(sprintf("text '%s'", kandidat$text))
  }
  if (identical(kandidat$typ, "klass_text")) {
    tag <- if (is.null(kandidat$tag)) "div" else kandidat$tag
    return(sprintf("klass '%s' + text '%s' (tagg '%s')", kandidat$klass, kandidat$text, tag))
  }
  if (identical(kandidat$typ, "text_variant")) {
    return(sprintf(
      "text '%s' + klass innehaller '%s' (synlig)", kandidat$text, kandidat$klass_innehaller
    ))
  }
  "okand kandidattyp"
}

#' Kör kandidaternas JS i turordning tills någon träffar (intern)
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param kandidat_js En lista med JS-strängar, en per kandidat, som
#'   returnerar TRUE vid träff - se bygg_klick_js_for_kandidat().
#' @param timeout_per_kandidat,forsprang,iframe Se klicka_robust().
#' @return Index för den kandidat som träffade, eller NULL.
hitta_kandidat <- function(skrap, kandidat_js, timeout_per_kandidat, forsprang, iframe) {
  max_tid <- timeout_per_kandidat * length(kandidat_js)
  prova_alla <- length(kandidat_js) == 1
  start <- Sys.time()

  repeat {
    for (i in if (prova_alla) seq_along(kandidat_js) else 1L) {
      hittad <- kor_js(skrap, kandidat_js[[i]])
      kontrollera_iframe_svar(hittad)
      if (isTRUE(hittad)) return(i)
    }

    tid <- as.numeric(difftime(Sys.time(), start, units = "secs"))
    if (!prova_alla) {
      prova_alla <- tid >= timeout_per_kandidat ||
        (sidan_ar_lugn(skrap, forsprang, iframe) && tid >= forsprang)
      if (prova_alla) next
    } else if (tid > max_tid) {
      return(NULL)
    }
    Sys.sleep(0.2)
  }
}

#' Klicka på ett element via flera kandidat-identifierare, i turordning
#'
#' Bygger vidare på klicka_via_id()/klicka_via_text()/
#' klicka_via_klass_och_text(), men istället för att satsa på EN
#' identifierare provas en lista av kandidater i den ordning du ger dem -
#' den första som hittas och går att klicka på används, och resten
#' hoppas över. Tänkt för sidor där den "bästa" identifieraren (t.ex. ett
#' id) ibland saknas eller slutar fungera (CSS-klasser som hashas om vid
#' en driftsättning, text som inte alltid är unik, en DOM-sökväg som
#' skiftar) - ge flera kandidater i fallande tillförlitlighet så klarar
#' sig skriptet även om den starkaste inte råkar finnas just den här
#' gången.
#'
#' Varje kandidat är en lista med ett `typ`-fält:
#' - `list(typ = "css", css = "...")` - en CSS-selektor (id, attribut som
#'   `[aria-label="..."]`/`[title="..."]`, eller en DOM-sökväg).
#' - `list(typ = "text", text = "...", selector = NULL)` - exakt synlig
#'   text, inom valfri `selector` (default som klicka_via_text()).
#' - `list(typ = "klass_text", klass = "...", text = "...", tag = "div")` -
#'   CSS-klass OCH exakt text, som klicka_via_klass_och_text().
#' - `list(typ = "text_variant", text = "...", klass_innehaller = "...", selector = NULL)` -
#'   exakt synlig text OCH att `className` innehåller en delsträng, bland
#'   bara SYNLIGA element - för komponentknappar (digi-button/app-* m.fl.)
#'   där flera knappar delar exakt samma text men skiljs åt av en
#'   variant-klass (t.ex. `"variation-primary"`), som
#'   `klicka_via_text(..., synlig = TRUE, klass_innehaller = "...")`.
#'
#' Skriver ut (via `message()`) vilken kandidat som faktiskt träffade -
#' kör du skriptet några gånger och ser att det alltid är kandidat 1 som
#' vinner, kan du med gott samvete trimma bort resten och ersätta anropet
#' med en enklare klicka_via_id()/klicka_via_text()-rad. [testa_skript()]
#' tar automatiskt bort kandidater som inte fungerar. Används INTE
#' kandidat 1 varnar funktionen (`varna_om_fallback`) - ett tecken på att
#' sidan börjat bli instabil på just det stället och är värt att undersöka,
#' även om skriptet själv klarade sig den här gången.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param kandidater En lista av kandidater, se ovan - prövas i given
#'   ordning.
#' @param vanta Om en eventuell sidladdning ska väntas in. Default TRUE.
#' @param grace Respitperiod i sekunder, se klicka_via_id().
#' @param timeout Max antal sekunder att vänta på att en sidladdning blir
#'   klar, EFTER ett lyckat klick.
#' @param timeout_per_kandidat Max antal sekunder att vänta på elementet, per
#'   kandidat i listan - tre kandidater ger alltså högst 15 sekunder
#'   totalt med default 5. Är också längsta tiden förstahandskandidaten
#'   får för sig själv, se `forsprang`.
#' @param dom_stabil_tid Vidarebefordras till vanta_pa_sidladdning() - se
#'   dokumentationen där.
#' @param iframe Valfri CSS-selektor (eller vektor för nästlade iframes)
#'   till en iframe elementet ligger i - delas av ALLA kandidater, eftersom
#'   de antas peka på samma fysiska element i samma dokument.
#' @param varna_om_fallback Om TRUE (default), skriv en varning
#'   (`warning()`) om den första kandidaten INTE var den som träffade -
#'   ett tecken på att sidan blivit instabil just där.
#' @param forsprang Antal sekunder som förstahandskandidaten får för sig själv
#'   innan även de övriga provas (därefter provas alla om och om igen, i
#'   turordning). Försprånget förlängs, upp till `timeout_per_kandidat`, så
#'   länge sidan laddas eller dess DOM ändras - annars kunde en mer osäker
#'   kandidat hinna träffa fel element på en långsam sida. Default 1. Höj
#'   om en reservkandidat träffar trots att den första dyker upp senare.
#'
#' @return Index (osynligt) för den kandidat som träffade. Kastar fel om
#'   ingen av kandidaterna gick att klicka på.
#'
#' @examples
#' \dontrun{
#' klicka_robust(skrap, list(
#'   list(typ = "css", css = "#visa-knapp"),
#'   list(typ = "css", css = '[aria-label="Visa"]'),
#'   list(typ = "text", text = "Visa")
#' ))
#' }
#' @export
klicka_robust <- function(skrap, kandidater, vanta = TRUE, grace = 0.3, timeout = 30,
                          timeout_per_kandidat = 5, dom_stabil_tid = 0.3, iframe = NULL,
                          varna_om_fallback = TRUE, forsprang = 1) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  if (!is.list(kandidater) || length(kandidater) == 0) {
    stop("kandidater maste vara en icke-tom lista av kandidat-beskrivningar.")
  }

  traff_index <- hitta_kandidat(
    skrap, lapply(kandidater, bygg_klick_js_for_kandidat, iframe = iframe),
    timeout_per_kandidat, forsprang, iframe
  )

  if (is.null(traff_index)) {
    beskrivningar <- vapply(kandidater, beskriv_kandidat, character(1))
    stop(
      "Hittade inget klickbart element - provade ", length(kandidater),
      " kandidat(er) i tur och ordning:\n  - ",
      paste(beskrivningar, collapse = "\n  - ")
    )
  }

  message(
    "[klicka_robust] Kandidat ", traff_index, " av ", length(kandidater),
    " traffade: ", beskriv_kandidat(kandidater[[traff_index]])
  )
  if (isTRUE(varna_om_fallback) && traff_index > 1) {
    warning(
      "klicka_robust(): forstahandskandidaten fungerade INTE - foll tillbaka ",
      "pa kandidat ", traff_index, " (", beskriv_kandidat(kandidater[[traff_index]]),
      "). Vart att undersoka om sidan andrats.",
      call. = FALSE
    )
  }

  if (isTRUE(vanta)) {
    vanta_pa_sidladdning(skrap, grace = grace, timeout = timeout, dom_stabil_tid = dom_stabil_tid)
  }
  invisible(traff_index)
}

#' Vänta tills ett JavaScript-villkor blir sant
#'
#' Kompletterar elem_expect()/is_visible, som bara kontrollerar DOM-tillstånd
#' (finns elementet, är det synligt). Vissa sidor har element som blir
#' synliga innan sidans egen JavaScript hunnit initiera klart (t.ex. globala
#' variabler som en onchange-hanterare förutsätter finns) - då kan ett klick
#' eller val på ett "synligt" element ändå trigga ett JavaScript-fel. Denna
#' funktion pollar ett godtyckligt JS-uttryck tills det returnerar en sann
#' boolean.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param villkor JavaScript-uttryck som ska utvärderas till en boolean,
#'   t.ex. `"typeof AR !== 'undefined'"`.
#' @param timeout Max antal sekunder att vänta.
#' @param intervall Sekunder mellan varje kontroll.
#'
#' @return Inget (osynligt TRUE). Kastar fel om villkoret aldrig blir sant.
#'
#' @examples
#' \dontrun{
#' vanta_pa_js(skrap, "typeof AR !== 'undefined'")
#'
#' # Vänta tills ett specifikt element faktiskt är synligt (samma enkla
#' # synlighetstest som synlig = TRUE använder i klicka_via_id()/
#' # valj_i_lista() m.fl. - se js_synlig_villkor()) - t.ex. en dialog som
#' # animeras in och inte kan klickas på förrän animationen är klar.
#' vanta_pa_js(skrap, "
#'   (function() {
#'     var e = document.querySelector('app-export');
#'     return !!e && e.getClientRects().length > 0 &&
#'       getComputedStyle(e).visibility !== 'hidden';
#'   })()
#' ")
#' }
#' @export
vanta_pa_js <- function(skrap, villkor, timeout = 30, intervall = 0.25) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  
  start <- Sys.time()
  repeat {
    if (isTRUE(kor_js(skrap, villkor))) {
      return(invisible(TRUE))
    }
    if (as.numeric(difftime(Sys.time(), start, units = "secs")) > timeout) {
      stop("Villkoret blev aldrig sant inom ", timeout, " sekunder: ", villkor)
    }
    Sys.sleep(intervall)
  }
}

#' Markera ett alternativ i en select-lista UTAN att trigga change-eventet
#'
#' Sätter markeringen direkt via JavaScript, utan att skicka det
#' change-event som elem_select() (och en riktig användare) utlöser.
#' Användbar när sidans egen onchange-hanterare är trasig och kraschar -
#' vilket kan hindra sidan från att registrera valet innan t.ex. en
#' ASP.NET-postback läser av det. Markeringen ligger i select-elementets
#' DOM-tillstånd och postas ändå med formuläret vid nästa knapptryck.
#'
#' OBS: eftersom inget change-event skickas körs INTE heller eventuell
#' legitim onchange-logik (t.ex. uppdatering av en räknare pa sidan).
#' Använd elem_select() som förstahandsval och den här bara när sidans
#' onchange bevisligen ställer till problem.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param css CSS-selektor för `<select>`-elementet.
#' @param value Värdet (eller vektor av värden för flervalslista) att
#'   markera. Ersätter eventuell befintlig markering.
#' @param iframe Valfri CSS-selektor (eller vektor för nästlade iframes)
#'   till en iframe select-elementet ligger i. NULL (default) söker i
#'   huvuddokumentet.
#' @param synlig Om TRUE: finns flera `<select>` som matchar `css` (t.ex.
#'   en dold mobil-/skrivbordskopia), markera i den FÖRSTA som faktiskt
#'   är synlig istället för alltid den första i dokumentordning - se
#'   `js_synlig_villkor()`. Default FALSE (oförändrat beteende).
#'
#' @return Inget (osynligt TRUE). Kastar fel om elementet eller något av
#'   värdena inte hittas.
#' @export
valj_option_utan_event <- function(skrap, css, value, iframe = NULL, synlig = FALSE) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  js <- sprintf(
    "(function(){
       %s
       var sel = %s;
       if (!sel) return 'ELEMENT_SAKNAS';
       var varden = %s;
       var saknade = [];
       for (var i = 0; i < sel.options.length; i++) {
         sel.options[i].selected = varden.indexOf(sel.options[i].value) !== -1;
       }
       for (var j = 0; j < varden.length; j++) {
         var finns = [...sel.options].some(o => o.value === varden[j]);
         if (!finns) saknade.push(varden[j]);
       }
       return saknade.length ? 'SAKNAS:' + saknade.join(',') : 'OK';
     })()",
    bygg_dokument_js(iframe),
    js_hitta_element("dok", jsonlite::toJSON(css, auto_unbox = TRUE), synlig),
    jsonlite::toJSON(as.character(value))
  )
  
  resultat <- kor_js(skrap, js)
  kontrollera_iframe_svar(resultat)
  if (identical(resultat, "ELEMENT_SAKNAS")) {
    stop("Hittade ingen select-lista som matchar: ", css)
  }
  if (startsWith(resultat, "SAKNAS:")) {
    stop("Foljande value(s) finns inte i ", css, ": ",
         sub("^SAKNAS:", "", resultat))
  }
  invisible(TRUE)
}

#' JS som väljer ett alternativ i `sel` och triggar change/input (intern)
#'
#' @param value Alternativets `value`-attribut eller synliga text.
#' @return JS-satser som avslutas med `return` av `'OK'`, `'INGEN_MATCH:...'`
#'   eller `'VERIFIERING_MISSLYCKADES:...'` - se kontrollera_val().
js_valj_alternativ <- function(value) {
  sprintf(
    "var sokt = %s;
       var soktLower = String(sokt).toLowerCase();
       var matchning = null;
       for (var i = 0; i < sel.options.length; i++) {
         if (String(sel.options[i].value).toLowerCase() === soktLower) {
           matchning = sel.options[i].value;
           break;
         }
       }
       if (matchning === null) {
         for (var j = 0; j < sel.options.length; j++) {
           if (sel.options[j].text.trim().toLowerCase() === soktLower) {
             matchning = sel.options[j].value;
             break;
           }
         }
       }
       if (matchning === null) {
         return 'INGEN_MATCH:' + JSON.stringify(
           [...sel.options].map(o => ({value: o.value, text: o.text.trim()}))
         );
       }
       window.__skrapKlickMarkering = true;
       sel.value = matchning;
       sel.dispatchEvent(new Event('change', { bubbles: true }));
       sel.dispatchEvent(new Event('input', { bubbles: true }));
       return (sel.value === matchning) ? 'OK' : ('VERIFIERING_MISSLYCKADES:' + sel.value);",
    jsonlite::toJSON(as.character(value), auto_unbox = TRUE)
  )
}

#' Ge ett tydligt fel om valet i en lista misslyckades (intern)
#'
#' @param resultat Svaret från js_valj_alternativ().
#' @param lista Listans selektor eller etikett, för felmeddelandet.
#' @param value Det sökta alternativet.
kontrollera_val <- function(resultat, lista, value) {
  if (is.character(resultat) && startsWith(resultat, "INGEN_MATCH:")) {
    alternativ <- jsonlite::fromJSON(sub("^INGEN_MATCH:", "", resultat))
    giltiga <- paste0(
      '"', alternativ$value, '" (text: "', alternativ$text, '")',
      collapse = ", "
    )
    stop(
      "Hittade inget alternativ i ", lista, " vars varde eller text matchar \"",
      value, "\" (skiftlagesokansligt). Giltiga alternativ: ", giltiga
    )
  }
  if (is.character(resultat) && startsWith(resultat, "VERIFIERING_MISSLYCKADES:")) {
    stop(
      "Forsokte valja \"", value, "\" i ", lista, ", men listans varde blev \"",
      sub("^VERIFIERING_MISSLYCKADES:", "", resultat), "\" istallet - ",
      "sidan har troligen egen logik som andrar valet efter change-eventet."
    )
  }
  invisible(TRUE)
}

#' Kör JS som ändrar ett fält, och vänta tills sidan reagerat klart (intern)
#'
#' Väntar in en eventuell omladdning, och de hämtningar i bakgrunden
#' (XHR/fetch) som påbörjas efter ändringen. Ger aldrig fel för att sidan är
#' långsam - ett skript ska inte stanna för att väntan inte lyckades.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param js JS som returnerar `'OK'` om ändringen gjordes.
#' @param vanta,timeout_svar Se valj_i_lista().
#' @return Svaret från `js`.
valj_och_vanta <- function(skrap, js, vanta = TRUE, timeout_svar = 10) {
  if (isTRUE(vanta)) {
    hamtningar <- lyssna_pa_hamtningar(skrap)
    on.exit(hamtningar$stang(), add = TRUE)
  }
  resultat <- kor_js(skrap, js)
  kontrollera_iframe_svar(resultat)
  if (!isTRUE(vanta) || !identical(resultat, "OK")) return(resultat)

  tryCatch(
    vanta_pa_sidladdning(skrap, dom_stabil_tid = NULL),
    error = function(e) message("[skrapa] ", conditionMessage(e), " Fortsatter anda.")
  )
  slut <- Sys.time() + timeout_svar
  repeat {
    while (hamtningar$pagar() && Sys.time() < slut) hamtningar$vanta(0.1)
    if (hamtningar$pagar()) {
      message(
        "[skrapa] Sidan hamtar fortfarande data ", timeout_svar,
        " sekunder efter valet i listan. Fortsatter anda."
      )
      break
    }
    # Lat sidan visa svaret. Det kan i sin tur starta en ny hamtning.
    try(vanta_pa_stabil_dom(skrap, stabil_tid = 0.3, timeout = 3), silent = TRUE)
    hamtningar$vanta(0)
    if (!hamtningar$pagar()) break
  }
  resultat
}

#' Lyssna på data som sidan hämtar i bakgrunden (intern)
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @return En lista med `pagar()` (TRUE om en XHR/fetch som påbörjats sedan
#'   anropet inte är klar), `vanta(sekunder)` (tar emot händelser, i högst
#'   så lång tid) och `stang()`. Går det inte att lyssna är `pagar()` alltid
#'   FALSE.
lyssna_pa_hamtningar <- function(skrap) {
  pagaende <- character()
  avregistrera <- list()
  klar <- function(e) pagaende <<- setdiff(pagaende, e$requestId)
  tryCatch({
    natverk <- skrap$session$driver$Network
    avregistrera$klar <- natverk$loadingFinished(callback_ = klar)
    avregistrera$fel <- natverk$loadingFailed(callback_ = klar)
    avregistrera$start <- natverk$requestWillBeSent(callback_ = function(e) {
      if (isTRUE(e$type %in% c("XHR", "Fetch"))) pagaende <<- union(pagaende, e$requestId)
    })
  }, error = function(e) NULL)

  list(
    pagar = function() length(pagaende) > 0,
    vanta = function(sekunder) {
      if (length(avregistrera) == 0) return(Sys.sleep(sekunder))
      later::run_now(sekunder, loop = skrap$chrom$get_child_loop())
    },
    stang = function() for (f in avregistrera) try(f(), silent = TRUE)
  )
}

#' Sätt värde i en select-lista och trigga change/input-event
#'
#' Som valj_option_utan_event(), men triggar även change- och input-event
#' efter att värdet satts. Använd den här när sidan (t.ex. Vue/Vuetify-
#' baserade formulär) inte reagerar på att bara value/selected sätts, utan
#' kräver ett riktigt change-event för att uppdatera sitt interna state.
#' Förstahandsvalet är annars selenider::elem_select(), men den kan i vissa
#' fall krascha internt (SyntaxError) beroende på hur selectorn ser ut -
#' då är den här funktionen ett fungerande alternativ.
#'
#' `value` matchas mot alternativens `value`-attribut ELLER deras synliga
#' text, skiftlägesokänsligt (värde-matchning provas först). Matchar inget
#' alternativ kastas ett fel med listan på giltiga värden/texter, istället
#' för att som tidigare tyst gå igenom utan att faktiskt ändra något.
#' Funktionen läser också tillbaka `select.value` efter att change/input
#' skickats och kastar fel om det inte blev det förväntade - t.ex. om
#' sidans egen kod återställer valet.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param css CSS-selektor för `<select>`-elementet, t.ex. "select#AR"
#'   eller `select[name='categories']`.
#' @param value Value-attributet för alternativet som ska väljas, ELLER
#'   dess synliga text (skiftlägesokänsligt) - se hamta_select_options()/
#'   hamta_select_varden() för att lista giltiga värden/texter.
#' @param iframe Valfri CSS-selektor till ett iframe elementet ligger i.
#' @param timeout_finns Max antal sekunder att vänta på att select-listan
#'   dyker upp i DOM:en innan funktionen ger upp (t.ex. om den renderas in
#'   asynkront efter ett föregående klick). Sätt till 0 för att slå av
#'   väntan helt och misslyckas direkt.
#' @param synlig Om TRUE: finns flera `<select>` som matchar `css` (t.ex.
#'   en dold mobil-/skrivbordskopia), sätt värdet i den FÖRSTA som
#'   faktiskt är synlig istället för alltid den första i dokumentordning
#'   - se `js_synlig_villkor()`. Gäller både väntan (`timeout_finns`) och
#'   själva valet. Default FALSE (oförändrat beteende).
#' @param vanta Om TRUE (default), vänta efter valet tills sidan har
#'   reagerat klart: en eventuell omladdning, och data som sidan hämtar i
#'   bakgrunden. Annars kan nästa rad i skriptet hinna före, och t.ex. ladda
#'   ner filen för det gamla valet.
#' @param timeout_svar Max antal sekunder att vänta på data som hämtas i
#'   bakgrunden. Därefter fortsätter skriptet, med ett meddelande.
#'
#' @return Inget (osynligt TRUE). Kastar fel om ingen match hittas, eller
#'   om listans värde efter change/input-eventet inte blev det förväntade
#'   (t.ex. om sidans egen logik återställer valet).
#'
#' @examples
#' \dontrun{
#' valj_i_lista(skrap, "select[name='categories']", "19.4665efe718412b3921e1d45")
#' # funkar aven med den synliga texten istallet for value-attributet:
#' valj_i_lista(skrap, "#format", "CSV")
#' }
#' @export
valj_i_lista <- function(skrap, css, value, iframe = NULL, timeout_finns = 10,
                         synlig = FALSE, vanta = TRUE, timeout_svar = 10) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  if (timeout_finns > 0) {
    finns_js <- sprintf(
      "(function(){ %s return !!(%s); })()",
      bygg_dokument_js(iframe),
      js_hitta_element("dok", jsonlite::toJSON(css, auto_unbox = TRUE), synlig)
    )
    vanta_kor_js(skrap, finns_js, timeout = timeout_finns)
  }

  js <- sprintf(
    "(function(){
       %s
       var sel = %s;
       if (!sel) return 'ELEMENT_SAKNAS';
       %s
     })()",
    bygg_dokument_js(iframe),
    js_hitta_element("dok", jsonlite::toJSON(css, auto_unbox = TRUE), synlig),
    js_valj_alternativ(value)
  )

  resultat <- valj_och_vanta(skrap, js, vanta, timeout_svar)
  if (identical(resultat, "ELEMENT_SAKNAS")) {
    stop("Hittade ingen select-lista som matchar: ", css)
  }
  kontrollera_val(resultat, css, value)
  invisible(TRUE)
}

#' Sätt värde i en select-lista, hittad via sin synliga etikett
#'
#' Som `valj_i_lista()`, men istället för en CSS-selektor anges fältets
#' synliga ETIKETT - den text en användare själv skulle läsa för att
#' förstå vad fältet gäller (`<label for>`, `aria-label`, en omslutande
#' `<label>`, eller annars närmaste komponent-wrappers synliga text - se
#' `js_hitta_via_etikett()`). Användbar när `<select>`-elementets id är
#' genererat/instabilt (se `ar_instabil_identifierare()`) och alltså inte
#' går att lita på mellan sidladdningar, men etiketten gör det.
#'
#' Etiketten matchas som en delsträng, skiftlägesokänsligt. Finns 0 eller
#' fler än 1 träff kvar efter synlighetsfiltreringen (se `synlig`) kastas
#' ett tydligt fel istället för att gissa - ange en snävare etikett, eller
#' `synlig = FALSE` om den rätta listan råkar vara osynlig just då.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param etikett Delsträng att leta efter i fältets synliga etikett,
#'   skiftlägesokänsligt.
#' @param value Alternativet som ska väljas: dess `value`-attribut eller
#'   synliga text, som i valj_i_lista().
#' @param synlig Om TRUE (default): matcha bara synliga `<select>`-element
#'   (se `js_synlig_villkor()`) - annars kastas fel om det finns flera
#'   dolda kopior. FALSE söker bland alla, synliga som dolda.
#' @param iframe Valfri CSS-selektor (eller vektor för nästlade iframes)
#'   till en iframe select-elementet ligger i. NULL (default) söker i
#'   huvuddokumentet.
#' @param vanta,timeout_svar Se valj_i_lista().
#'
#' @return Inget (osynligt TRUE). Kastar fel om det inte finns exakt en
#'   träff, eller om alternativet inte finns i listan.
#'
#' @examples
#' \dontrun{
#' valj_i_lista_via_etikett(skrap, "Filformat", "csv")
#' }
#' @export
valj_i_lista_via_etikett <- function(skrap, etikett, value, synlig = TRUE, iframe = NULL,
                                     vanta = TRUE, timeout_svar = 10) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  js <- sprintf(
    "(function(){
       %s
       var kandidater = %s;
       if (kandidater.length === 0) return 'INGEN_TRAFF';
       if (kandidater.length > 1) return 'FLERA_TRAFFAR:' + kandidater.length;
       var sel = kandidater[0];
       %s
     })()",
    bygg_dokument_js(iframe),
    js_hitta_via_etikett(
      "dok", jsonlite::toJSON(etikett, auto_unbox = TRUE),
      jsonlite::toJSON("select", auto_unbox = TRUE), synlig
    ),
    js_valj_alternativ(value)
  )

  resultat <- valj_och_vanta(skrap, js, vanta, timeout_svar)
  if (identical(resultat, "INGEN_TRAFF")) {
    stop(sprintf(
      'Hittade ingen select-lista med etikett som innehaller "%s".', etikett
    ))
  }
  if (is.character(resultat) && startsWith(resultat, "FLERA_TRAFFAR:")) {
    stop(sprintf(
      'Hittade %s select-listor med etikett som innehaller "%s" - ange en snavare etikett, eller synlig = FALSE/TRUE.',
      sub("^FLERA_TRAFFAR:", "", resultat), etikett
    ))
  }
  kontrollera_val(resultat, etikett, value)
  invisible(TRUE)
}

#' Fyll i text i en textruta, direkt via JavaScript
#'
#' Som valj_option_utan_event(), fast för `input[type=text]`/`textarea`
#' istället för select-listor: sätter `.value` i en enda JavaScript-körning
#' utan seleniders auto-wait. Efteråt utlöses `input`- och `change`-event
#' med `bubbles: true`, precis som en riktig tangenttryckning skulle göra -
#' annars missar sidans egen JavaScript (t.ex. validering eller
#' autocomplete som lyssnar på de eventen) att fältet ändrats.
#'
#' Behöver sidan verkligen simulera tangenttryckning för tecken - t.ex. ett
#' autocomplete-fält som bygger sin sökning stegvis på `keydown`/`keyup` -
#' räcker inte den här funktionen. Använd då
#' `sess |> hitta(css) |> selenider::elem_send_keys(text)` istället.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param css CSS-selektor för textrutan/textarean som ska fyllas i.
#' @param text Texten som ska skrivas in.
#' @param rensa Om fältets befintliga innehåll ska rensas först (default
#'   TRUE, dvs. `text` ersätter allt). Med FALSE läggs `text` på slutet av
#'   det som redan står i fältet.
#' @param iframe Valfri CSS-selektor till ett iframe som textrutan ligger i.
#' @param timeout_finns Max antal sekunder att vänta på att textrutan
#'   dyker upp i DOM:en innan funktionen ger upp (t.ex. om den renderas in
#'   asynkront efter ett föregående klick). Sätt till 0 för att slå av
#'   väntan helt och misslyckas direkt.
#' @param synlig Om TRUE: finns flera fält som matchar `css` (t.ex. en
#'   dold mobil-/skrivbordskopia), skriv i det FÖRSTA som faktiskt är
#'   synligt istället för alltid det första i dokumentordning - se
#'   `js_synlig_villkor()`. Gäller både väntan (`timeout_finns`) och
#'   själva ifyllnaden. Default FALSE (oförändrat beteende).
#'
#' @return Inget (osynligt TRUE). Kastar fel om inget element hittas.
#'
#' @examples
#' \dontrun{
#' sess |> hitta("#sokruta") |> selenider::elem_expect(is_visible, timeout = 30)
#' textruta_inmatning(sess, "#sokruta", "Dalarna")
#' }
#' @export
textruta_inmatning <- function(skrap, css, text, rensa = TRUE, iframe = NULL,
                               timeout_finns = 10, synlig = FALSE) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  if (timeout_finns > 0) {
    finns_js <- sprintf(
      "(function(){ %s return !!(%s); })()",
      bygg_dokument_js(iframe),
      js_hitta_element("dok", jsonlite::toJSON(css, auto_unbox = TRUE), synlig)
    )
    vanta_kor_js(skrap, finns_js, timeout = timeout_finns)
  }

  js <- sprintf(
    "(function(){
       %s
       var el = %s;
       if (!el) return 'ELEMENT_SAKNAS';
       el.value = %s ? %s : (el.value || '') + %s;
       el.dispatchEvent(new Event('input', {bubbles: true}));
       el.dispatchEvent(new Event('change', {bubbles: true}));
       return 'OK';
     })()",
    bygg_dokument_js(iframe),
    js_hitta_element("dok", jsonlite::toJSON(css, auto_unbox = TRUE), synlig),
    if (isTRUE(rensa)) "true" else "false",
    jsonlite::toJSON(as.character(text), auto_unbox = TRUE),
    jsonlite::toJSON(as.character(text), auto_unbox = TRUE)
  )
  
  resultat <- kor_js(skrap, js)
  kontrollera_iframe_svar(resultat)
  if (identical(resultat, "ELEMENT_SAKNAS")) {
    stop("Hittade ingen textruta som matchar: ", css)
  }
  invisible(TRUE)
}

#' Fyll i text i en textruta, hittad via sin synliga etikett
#'
#' Som `textruta_inmatning()`, men istället för en CSS-selektor anges
#' fältets synliga ETIKETT - se `valj_i_lista_via_etikett()` för samma
#' resonemang (gäller textinmatningsfält/textarea istället för
#' select-listor).
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param etikett Delsträng att leta efter i fältets synliga etikett,
#'   skiftlägesokänsligt.
#' @param text Texten som ska skrivas in.
#' @param rensa Om fältets befintliga innehåll ska rensas först (default
#'   TRUE, dvs. `text` ersätter allt). Med FALSE läggs `text` på slutet av
#'   det som redan står i fältet.
#' @param synlig Om TRUE (default): matcha bara synliga fält (se
#'   `js_synlig_villkor()`) - annars kastas fel om det finns flera dolda
#'   kopior. FALSE söker bland alla, synliga som dolda.
#' @param iframe Valfri CSS-selektor till en iframe som fältet ligger i.
#'
#' @return Inget (osynligt TRUE). Kastar fel om det inte finns exakt en
#'   träff.
#'
#' @examples
#' \dontrun{
#' textruta_via_etikett(skrap, "Filnamn", "varsel_lan")
#' }
#' @export
textruta_via_etikett <- function(skrap, etikett, text, rensa = TRUE, synlig = TRUE,
                                 iframe = NULL) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  js <- sprintf(
    "(function(){
       %s
       var kandidater = %s;
       if (kandidater.length === 0) return 'INGEN_TRAFF';
       if (kandidater.length > 1) return 'FLERA_TRAFFAR:' + kandidater.length;
       var el = kandidater[0];
       el.value = %s ? %s : (el.value || '') + %s;
       el.dispatchEvent(new Event('input', {bubbles: true}));
       el.dispatchEvent(new Event('change', {bubbles: true}));
       return 'OK';
     })()",
    bygg_dokument_js(iframe),
    js_hitta_via_etikett(
      "dok", jsonlite::toJSON(etikett, auto_unbox = TRUE),
      jsonlite::toJSON(
        "input:not([type='checkbox']):not([type='radio']):not([type='button']):not([type='submit']):not([type='file']), textarea",
        auto_unbox = TRUE
      ),
      synlig
    ),
    if (isTRUE(rensa)) "true" else "false",
    jsonlite::toJSON(as.character(text), auto_unbox = TRUE),
    jsonlite::toJSON(as.character(text), auto_unbox = TRUE)
  )

  resultat <- kor_js(skrap, js)
  kontrollera_iframe_svar(resultat)
  if (identical(resultat, "INGEN_TRAFF")) {
    stop(sprintf(
      'Hittade inget textfalt med etikett som innehaller "%s".', etikett
    ))
  }
  if (is.character(resultat) && startsWith(resultat, "FLERA_TRAFFAR:")) {
    stop(sprintf(
      'Hittade %s textfalt med etikett som innehaller "%s" - ange en snavare etikett, eller synlig = FALSE/TRUE.',
      sub("^FLERA_TRAFFAR:", "", resultat), etikett
    ))
  }
  invisible(TRUE)
}

#' Markera/avmarkera en kryssruta eller radioknapp, hittad via sin synliga
#' etikett
#'
#' Sätter `.checked` direkt via JavaScript, istället för ett riktigt klick -
#' fältet hittas via sin synliga ETIKETT (se `valj_i_lista_via_etikett()`
#' för samma resonemang) snarare än en CSS-selektor. Rör bara elementet
#' (och avfyrar `change`/`input`) om det nuvarande tillståndet faktiskt
#' skiljer sig från `markerad`.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param etikett Delsträng att leta efter i kryssrutans/radioknappens
#'   synliga etikett, skiftlägesokänsligt.
#' @param markerad TRUE för att kryssa i, FALSE för att kryssa ur.
#' @param synlig Om TRUE (default): matcha bara synliga kontroller (se
#'   `js_synlig_villkor()`) - annars kastas fel om det finns flera dolda
#'   kopior. FALSE söker bland alla, synliga som dolda.
#' @param iframe Valfri CSS-selektor till en iframe kontrollen ligger i.
#'
#' @return Inget (osynligt TRUE). Kastar fel om det inte finns exakt en
#'   träff.
#'
#' @examples
#' \dontrun{
#' kryssruta_via_etikett(skrap, "Jag godkanner villkoren", TRUE)
#' }
#' @export
kryssruta_via_etikett <- function(skrap, etikett, markerad, synlig = TRUE, iframe = NULL) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  markerad_js <- if (isTRUE(markerad)) "true" else "false"
  js <- sprintf(
    "(function(){
       %s
       var kandidater = %s;
       if (kandidater.length === 0) return 'INGEN_TRAFF';
       if (kandidater.length > 1) return 'FLERA_TRAFFAR:' + kandidater.length;
       var el = kandidater[0];
       if (el.checked !== %s) {
         el.checked = %s;
         el.dispatchEvent(new Event('change', { bubbles: true }));
         el.dispatchEvent(new Event('input', { bubbles: true }));
       }
       return 'OK';
     })()",
    bygg_dokument_js(iframe),
    js_hitta_via_etikett(
      "dok", jsonlite::toJSON(etikett, auto_unbox = TRUE),
      jsonlite::toJSON("input[type='checkbox'], input[type='radio']", auto_unbox = TRUE),
      synlig
    ),
    markerad_js, markerad_js
  )

  resultat <- kor_js(skrap, js)
  kontrollera_iframe_svar(resultat)
  if (identical(resultat, "INGEN_TRAFF")) {
    stop(sprintf(
      'Hittade ingen kryssruta/radioknapp med etikett som innehaller "%s".', etikett
    ))
  }
  if (is.character(resultat) && startsWith(resultat, "FLERA_TRAFFAR:")) {
    stop(sprintf(
      'Hittade %s kryssrutor/radioknappar med etikett som innehaller "%s" - ange en snavare etikett, eller synlig = FALSE/TRUE.',
      sub("^FLERA_TRAFFAR:", "", resultat), etikett
    ))
  }
  invisible(TRUE)
}

#' Vänta tills DOM:en slutat ändra sig
#'
#' Ett "network idle"-liknande väntekomplement till vanta_pa_sidladdning(),
#' för SPA:er/inbäddade lösningar (t.ex. Qlik Sense/QlikView) där ett klick
#' inte triggar en riktig sidnavigering - `document.readyState` är redan
#' `'complete'` hela tiden, trots att innehållet fortfarande uppdateras
#' asynkront (typiskt via websocket) långt efter klicket. Sådana sidor kan
#' göra att koden fortsätter (t.ex. klickar på nästa kontroll, eller läser
#' av ett resultat) innan den föregående uppdateringen hunnit rendera klart.
#'
#' Fungerar genom att installera en `MutationObserver` på dokumentet (eller
#' angiven iframe) som stämplar tiden för senaste DOM-ändring, och sedan
#' polla från R-sidan tills det gått `stabil_tid` sekunder sedan senaste
#' ändringen. Observatören installeras bara en gång per dokument (lagras på
#' `document`) - upprepade anrop under samma sida återanvänder den, och en
#' ny sida (efter en riktig navigering) får automatiskt en ny.
#'
#' Generisk med flit: den letar inte efter Qlik-specifika klasser eller
#' attribut, utan efter DOM-aktivitet rent generellt - fungerar därför lika
#' bra för andra ramverk (React, Vue, ...) som råkar rendera om utan
#' fullständig sidnavigering.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param stabil_tid Antal sekunder utan DOM-ändringar som krävs innan
#'   sidan räknas som klar.
#' @param timeout Max antal sekunder att vänta totalt innan funktionen ger
#'   upp och kastar fel.
#' @param intervall Sekunder mellan varje kontroll.
#' @param iframe Valfri CSS-selektor (eller vektor för nästlade iframes)
#'   till en iframe vars innehåll ska övervakas. NULL (default) övervakar
#'   huvuddokumentet.
#'
#' @return Inget (osynligt TRUE). Kastar fel om DOM:en aldrig blir stabil
#'   inom `timeout` sekunder.
#'
#' @examples
#' \dontrun{
#' klicka_via_id(skrap, "#visa-diagram", vanta = FALSE)
#' vanta_pa_stabil_dom(skrap, stabil_tid = 0.5, timeout = 20)
#' }
#' @export
vanta_pa_stabil_dom <- function(skrap, stabil_tid = 0.3, timeout = 30, intervall = 0.1,
                                iframe = NULL) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  # Installerar (om det inte redan finns) en MutationObserver på dokumentet
  # och returnerar millisekunder sedan senaste DOM-ändringen. Görs i EN
  # JS-körning per kontroll, och körs om vid varje poll istället för en gång
  # i förväg - det gör att en navigering som sker UNDER väntan (nytt
  # dokument, ingen observatör installerad än) automatiskt fångas upp och
  # får sin egen observatör, utan att kasta ett iframe/kontext-fel.
  js <- js_dom_tystnad(iframe)

  start <- Sys.time()
  repeat {
    tystnad_ms <- tryCatch(kor_js(skrap, js), error = function(e) NULL)
    kontrollera_iframe_svar(tystnad_ms)

    if (is.numeric(tystnad_ms) && tystnad_ms >= stabil_tid * 1000) {
      return(invisible(TRUE))
    }

    if (as.numeric(difftime(Sys.time(), start, units = "secs")) > timeout) {
      stop(
        "DOM:en slutade aldrig vara stabil i ", stabil_tid, " sekunder, ",
        "inom en total vantetid pa ", timeout, " sekunder. Sidan kan vara ",
        "i en kontinuerlig uppdateringsloop (t.ex. en klocka eller ",
        "auto-uppdaterande widget) - hoj stabil_tid/timeout eller anvand ",
        "vanta_pa_js()/elem_expect() mot ett specifikt element istallet."
      )
    }
    Sys.sleep(intervall)
  }
}

#' Bygg JS som returnerar millisekunder sedan senaste DOM-ändringen (intern)
#'
#' Installerar vid behov en MutationObserver på dokumentet, och returnerar
#' då 0.
#'
#' @param iframe Vidarebefordras till bygg_dokument_js().
#' @return En JS-sträng.
js_dom_tystnad <- function(iframe = NULL) {
  sprintf(
    "(function(){
       %s
       if (!dok.__skrapDomObserver) {
         dok.__skrapSenasteMutation = performance.now();
         var mo = new MutationObserver(function(){
           dok.__skrapSenasteMutation = performance.now();
         });
         mo.observe(dok, {childList: true, subtree: true, attributes: true, characterData: true});
         dok.__skrapDomObserver = mo;
         return 0;
       }
       return performance.now() - dok.__skrapSenasteMutation;
     })()",
    bygg_dokument_js(iframe)
  )
}

#' Är sidan färdigladdad och DOM:en oförändrad sedan en stund? (intern)
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param sekunder Hur länge DOM:en ska ha varit oförändrad.
#' @param iframe Vidarebefordras till bygg_dokument_js().
#' @return TRUE/FALSE. FALSE även om sidan inte svarar (navigering pågår).
sidan_ar_lugn <- function(skrap, sekunder, iframe = NULL) {
  js <- sprintf("document.readyState === 'complete' ? %s : 0", js_dom_tystnad(iframe))
  tystnad_ms <- tryCatch(kor_js(skrap, js), error = function(e) NULL)
  is.numeric(tystnad_ms) && tystnad_ms >= sekunder * 1000
}

#' Vänta in en eventuell sidladdning efter ett klick (intern)
#'
#' Förutsätter att en markör (window.__skrapKlickMarkering) planterades pa
#' sidan i samma JavaScript-körning som klicket. Logiken:
#' - Är markören borta har en navigering skett (den nya sidan har den inte)
#'   - vänta tills document.readyState === 'complete'.
#' - Är markören kvar efter respitperioden `grace` skedde ingen navigering
#'   - släpp vidare direkt.
#' - Svarar sidan inte alls (JS-kontexten riven) pagar navigeringen - vänta.
#'
#' Väntar därefter, som ett sista steg (om `dom_stabil_tid` inte är NULL/0),
#' in att DOM:en slutat ändra sig via vanta_pa_stabil_dom() - detta är vad
#' som gör att klick fungerar tillförlitligt även på SPA:er/inbäddade
#' lösningar (t.ex. Qlik) som aldrig triggar en riktig sidnavigering, men
#' vars innehåll ändå fortsätter uppdateras en stund efter klicket.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param grace Respitperiod i sekunder som en eventuell navigering far pa
#'   sig att börja innan vi drar slutsatsen att ingen kommer.
#' @param timeout Max antal sekunder att vänta pa att en pagaende
#'   sidladdning blir klar, TOTALT inklusive den avslutande
#'   DOM-stabilitetskontrollen.
#' @param intervall Sekunder mellan kontrollerna.
#' @param dom_stabil_tid Antal sekunder utan DOM-ändringar som krävs, som ett
#'   avslutande steg, innan funktionen returnerar - se
#'   vanta_pa_stabil_dom(). Sätt till NULL eller 0 för att stänga av detta
#'   steg (t.ex. om sidan har kontinuerligt uppdaterande innehåll, som en
#'   klocka, som annars aldrig blir "stabilt"). Default 0.3 sekunder, vilket
#'   i normalfallet är en försumbar extra kostnad.
#' @export
vanta_pa_sidladdning <- function(skrap, grace = 0.3, timeout = 30, intervall = 0.1,
                                 dom_stabil_tid = 0.3) {
  start <- Sys.time()
  navigering_sedd <- FALSE

  js <- "(function(){
    if (window.__skrapKlickMarkering === true) {
      return document.readyState === 'complete' ? 'KVAR_KLAR' : 'KVAR_LADDAR';
    }
    return document.readyState === 'complete' ? 'NY_KLAR' : 'NY_LADDAR';
  })()"

  # Avslutar med ett anrop till vanta_pa_stabil_dom() (om aktiverat), med
  # aterstoden av timeout-budgeten - sa att det sammanlagda anropet aldrig
  # far vanta markbart langre an vad `timeout` bads om.
  klar <- function() {
    if (!is.null(dom_stabil_tid) && dom_stabil_tid > 0) {
      atid <- as.numeric(difftime(Sys.time(), start, units = "secs"))
      vanta_pa_stabil_dom(
        skrap,
        stabil_tid = dom_stabil_tid,
        timeout = max(dom_stabil_tid, timeout - atid),
        intervall = intervall
      )
    }
    invisible(TRUE)
  }

  repeat {
    status <- tryCatch(kor_js(skrap, js), error = function(e) NULL)
    tid <- as.numeric(difftime(Sys.time(), start, units = "secs"))

    if (is.null(status) || identical(status, "NY_LADDAR")) {
      # JS-kontexten riven eller ny sida under inladdning - navigering pagar
      navigering_sedd <- TRUE
    } else if (identical(status, "NY_KLAR")) {
      # Ny sida fardigladdad
      return(klar())
    } else if (identical(status, "KVAR_KLAR") && !navigering_sedd && tid >= grace) {
      # Markören kvar och ingen navigering setts under respitperioden
      return(klar())
    }
    # KVAR_LADDAR eller inom respitperioden - fortsatt vanta

    if (tid > timeout) {
      stop("Sidan blev inte fardigladdad inom ", timeout, " sekunder efter klicket.")
    }
    Sys.sleep(intervall)
  }
}

#' Hitta ett element i en skrapsession (genväg)
#'
#' Tunn wrapper runt selenider::find_element() som tar skrapsession-objektet
#' direkt. Motsvarar seleniders s(), som inte kan användas här eftersom den
#' saknar session-argument (och våra sessioner skapas med local = FALSE).
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param ... Vidare till selenider::find_element() (css, xpath, id, ...).
#'
#' @return Ett selenider-element, redo att pipas till elem_click(),
#'   elem_expect() osv.
#'
#' @examples
#' \dontrun{
#' hitta(skrap, "#AR") |> selenider::elem_expect(is_visible)
#' }
#' @export
hitta <- function(skrap, ...) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  selenider::find_element(skrap$session, ...)
}

#' Hitta alla matchande element i en skrapsession (genväg)
#'
#' Som hitta(), men motsvarar selenider::find_elements()/ss().
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param ... Vidare till selenider::find_elements().
#' @export
hitta_alla <- function(skrap, ...) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  selenider::find_elements(skrap$session, ...)
}

#' Hitta ett element via dess synliga text
#'
#' Returnerar det INNERSTA elementet vars hela normaliserade text är exakt
#' lika med `text` (tål blandade text- och elementnoder, t.ex.
#' <label><input>Text</label>). Använd när du behöver ett element-objekt
#' att kedja vidare på (elem_expect, elem_text, ...) - ska elementet bara
#' klickas är klicka_via_text() snabbare, särskilt på sidor med många
#' liknande textmatchningar (se dokumentationen).
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param text Den synliga text som ska matchas exakt.
#'
#' @return Ett selenider-element.
#' @export
hitta_via_text <- function(skrap, text) {
  hitta(skrap, xpath = paste0(
    "//*[normalize-space(.)='", text, "']",
    "[not(.//*[normalize-space(.)='", text, "'])]"
  ))
}

#' Läs ut enbart value-vektorn ur en select-lista
#'
#' Bekvämlighetswrapper runt hamta_select_options() för det vanliga fallet
#' att man bara behöver alternativens value-attribut, t.ex. för att välja
#' alla utom vissa: setdiff(hamta_select_varden(skrap, "#AR"), c("2014")).
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param css CSS-selektor för select-elementet.
#' @param iframe Valfri iframe-selektor, se hamta_select_options().
#'
#' @return En character-vektor med alla option-values.
#' @export
hamta_select_varden <- function(skrap, css, iframe = NULL) {
  hamta_select_options(skrap, css, iframe = iframe)$value
}

#' Hämta ett attributvärde från ett element, direkt via JavaScript
#'
#' Motsvarar Playwrights page.get_attribute() - läser ett godtyckligt
#' HTML-attribut (href, src, data-*, ...) från det första elementet som
#' matchar en CSS-selektor.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param css CSS-selektor för elementet.
#' @param attribut Namnet på attributet att läsa, t.ex. "href".
#' @param iframe Valfri CSS-selektor till ett iframe elementet ligger i.
#' @param synlig Om TRUE: finns flera element som matchar `css` (t.ex.
#'   en dold mobil-/skrivbordskopia), läs attributet från det FÖRSTA som
#'   faktiskt är synligt istället för alltid det första i
#'   dokumentordning - se `js_synlig_villkor()`. Default FALSE
#'   (oförändrat beteende).
#'
#' @return Attributets värde som en textsträng, eller NA_character_ om
#'   elementet finns men saknar attributet.
#'
#' @examples
#' \dontrun{
#' hamta_attribut(sess, "a[href$='.xlsx']", "href")
#' }
#' @export
hamta_attribut <- function(skrap, css, attribut, iframe = NULL, synlig = FALSE) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  js <- sprintf(
    "(function(){
       %s
       var el = %s;
       if (!el) return 'ELEMENT_SAKNAS';
       var v = el.getAttribute(%s);
       return v === null ? 'ATTRIBUT_SAKNAS' : v;
     })()",
    bygg_dokument_js(iframe),
    js_hitta_element("dok", jsonlite::toJSON(css, auto_unbox = TRUE), synlig),
    jsonlite::toJSON(attribut, auto_unbox = TRUE)
  )
  
  resultat <- kor_js(skrap, js)
  kontrollera_iframe_svar(resultat)
  if (is.null(resultat)) {
    stop(
      "Fick inget svar fran sidan vid avlasning av ", css, ". ",
      "Detta hander typiskt om sidan haller pa att laddas om (t.ex. efter ",
      "en postback) - vanta in ett element med elem_expect(is_visible) ",
      "innan avlasningen."
    )
  }
  if (identical(resultat, "ELEMENT_SAKNAS")) {
    stop("Hittade inget element som matchar: ", css)
  }
  if (identical(resultat, "ATTRIBUT_SAKNAS")) {
    return(NA_character_)
  }
  resultat
}

#' Kör kod med en skrapsession och städa bort den automatiskt efteråt
#'
#' Bekvämlighetsfunktion som garanterar städning även om koden i uttrycket
#' kastar ett fel.
#'
#' @param expr Kod att köra. En variabel med namnet `skrap` finns
#'   tillgänglig i uttrycket och pekar på sessionsobjektet.
#' @param ... Argument som skickas vidare till starta_skrapsession().
#'
#' @examples
#' \dontrun{
#' with_skrapsession({
#'   selenider::open_url("https://www.regiondalarna.se", session = skrap$session)
#'   selenider::s(skrap$session, "title") |> selenider::elem_text()
#' })
#' }
#' @export
with_skrapsession <- function(expr, ...) {
  skrap <- starta_skrapsession(...)
  on.exit(stang_skrapsession(skrap), add = TRUE)
  eval(substitute(expr), envir = list(skrap = skrap), enclos = parent.frame())
}

#' Rensa cookies, localStorage och sessionStorage i en skrapsession
#'
#' Bra att köra i BÖRJAN av ett testskript (eller mellan testkörningar i
#' samma R-session) om en sidas tidigare val/filter sitter kvar och stör -
#' t.ex. om du kör om ett inspelat skript flera gånger i samma skrapsession
#' utan att starta en ny. Rensar webbläsarens cookies och cache (via Chrome
#' DevTools-protokollet, för ALLA domäner som laddats i sessionen, inte
#' bara huvuddokumentet) samt `localStorage`/`sessionStorage` för aktuell
#' sida, och laddar därefter om sidan (default) så att den startar om helt
#' från grunden - ungefär som ett första besök.
#'
#' Behövs OFTAST inte: varje `starta_skrapsession()` skapar redan en ny,
#' helt isolerad temp-profil (`profil_dir`) per körning, så cookies/
#' localStorage är redan garanterat tomma mellan två SEPARATA R-sessioner.
#' Den här funktionen är till för att nollställa en sida UTAN att behöva
#' starta om hela skrapsessionen - typiskt praktiskt under testning/
#' utveckling av ett skript, snarare än i ett färdigt produktionsskript
#' (som normalt ändå körs i en helt ny session varje gång).
#'
#' OBS - två saker att tänka på innan du kör den:
#' - Är du inloggad på sidan loggas du med STOR sannolikhet ut, eftersom
#'   inloggning vanligtvis sitter i en cookie/localStorage. Kör
#'   inloggningen på nytt efter rensningen om så behövs.
#' - Eventuella cookie-samtycken ("Vi använder cookies...") återställs
#'   också, så en sådan banner kan dyka upp igen efter omladdningen och
#'   behöva klickas bort på nytt.
#'
#' Av just de anledningarna körs den INTE automatiskt av
#' `starta_skrapsession()` eller något annat i paketet - du kallar på den
#' själv, bara när och om du faktiskt behöver den.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param ladda_om Om sidan ska laddas om efter rensningen. Default TRUE.
#'   Sätt till FALSE om du själv vill styra navigeringen efteråt (t.ex.
#'   med selenider::open_url() till en annan adress).
#'
#' @return Inget (osynligt TRUE).
#'
#' @examples
#' \dontrun{
#' skrap <- starta_skrapsession()
#' selenider::open_url("https://exempel.se/statistik", session = skrap$session)
#' # ... testar skriptet, vill borja om helt ...
#' rensa_webblasardata(skrap)
#' }
#' @export
rensa_webblasardata <- function(skrap, ladda_om = TRUE) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }

  try(skrap$chrom$Network$clearBrowserCookies(), silent = TRUE)
  try(skrap$chrom$Network$clearBrowserCache(), silent = TRUE)
  try(kor_js(skrap, "localStorage.clear(); sessionStorage.clear(); true;"), silent = TRUE)

  if (isTRUE(ladda_om)) {
    skrap$session$driver$Page$reload(ignoreCache = TRUE)
    vanta_pa_sidladdning(skrap)
  }

  invisible(TRUE)
}

#' Hitta en rimlig standardmapp för nedladdningar
#'
#' Används som standardvärde för `nedladdningsmapp` i
#' `inspelningsgadget_starta()`/`generera_skript()`, istället för en
#' platshållarsökväg som annars alltid måste bytas ut för hand innan
#' skriptet går att köra. Provar i turordning:
#'
#' 1. Den inloggade användarens riktiga Hämtade filer/Downloads-mapp
#'    (Windows: `%USERPROFILE%/Downloads`, macOS/Linux: `~/Downloads`) -
#'    om den finns används den, eftersom det redan är en mapp du känner
#'    till och själv håller koll på/tömmer, istället för en ny,
#'    okänd mapp.
#' 2. En session-specifik temp-mapp (`tempdir()`), om Downloads-mappen av
#'    någon anledning saknas (t.ex. en styrd/låst företagsprofil utan en
#'    vanlig användarmapp) - en varning skrivs ut via `message()`,
#'    eftersom mappen (och filerna i den) försvinner när R-sessionen
#'    avslutas.
#'
#' @return Mappens sökväg, med framåtsnedstreck oavsett operativsystem
#'   (säkrast att skriva in i genererad R-kod, se stang_skrapsession()).
#' @examples
#' \dontrun{
#' hitta_nedladdningsmapp()
#' }
#' @export
hitta_nedladdningsmapp <- function() {
  hemmapp <- if (.Platform$OS.type == "windows") {
    Sys.getenv("USERPROFILE")
  } else {
    Sys.getenv("HOME")
  }

  kandidat <- if (nzchar(hemmapp)) file.path(hemmapp, "Downloads") else ""
  if (nzchar(kandidat) && dir.exists(kandidat)) {
    return(gsub("\\\\", "/", kandidat))
  }

  fallback <- file.path(tempdir(), "skrapa-nedladdningar")
  message(
    "[skrapa] Hittade ingen Downloads-mapp for aktuell anvandare - ",
    "anvander en temporar mapp istallet: ", fallback,
    "\nDen forsvinner nar R-sessionen avslutas - flytta filerna darifran ",
    "direkt efter korning, eller ange en egen nedladdningsmapp."
  )
  gsub("\\\\", "/", fallback)
}

#' Ställ in var Edge ska spara nedladdade filer
#'
#' Talar om för Chrome DevTools-protokollet att nedladdningar ska tillåtas
#' och sparas i en specifik mapp. Anropas normalt inte direkt, utan via
#' hamta_nedladdning().
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param mapp Mapp dit nedladdningar ska sparas. Skapas om den inte finns.
#'
#' @return Mappens sökväg (osynligt).
#' @export
stall_in_nedladdningsmapp <- function(skrap, mapp) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  
  dir.create(mapp, showWarnings = FALSE, recursive = TRUE)
  
  # Windows-Edge ar sakrast med backslash-sokvagar i downloadPath
  mapp_norm <- normalizePath(mapp, winslash = "\\", mustWork = FALSE)
  
  # Vilken niva kommandot maste skickas till (hela webblasaren eller den
  # enskilda flikens session) varierar mellan Chrome/Edge-versioner - satt
  # pa BADA for att vara saker. try() pa webblasarnivan eftersom vissa
  # versioner avvisar kommandot dar nar det saknar browserContextId.
  # eventsEnabled = TRUE slar pa Browser.downloadWillBegin/downloadProgress-
  # handelserna CDP annars inte skickar - anvands av inspelningsgadgeten
  # (se kor_nedladdningskontroll() i inspelningsgadget_starta()) for att
  # bekrafta VERKLIGA nedladdningar via webblasarens egen, entydiga
  # (per guid) rapportering istallet for att gissa fran filsystemet (se
  # den funktionens dokumentation for varfor filsystemet inte racker).
  # Ofarligt aven nar inget lyssnar pa handelserna.
  try(
    skrap$chrom$Browser$setDownloadBehavior(
      behavior = "allow",
      downloadPath = mapp_norm,
      eventsEnabled = TRUE
    ),
    silent = TRUE
  )
  skrap$session$driver$Browser$setDownloadBehavior(
    behavior = "allow",
    downloadPath = mapp_norm,
    eventsEnabled = TRUE
  )
  
  invisible(mapp)
}

#' Hitta ett unikt filnamn genom att lägga på _1, _2, ... (intern)
#'
#' Kollar faktiska filer i mappen (inte en egen räknare), så gamla filer
#' från tidigare körningar i samma mapp aldrig skrivs över - bara det
#' först lediga numret i mappen just nu används.
#'
#' @param fil Sökvägen till en fil som redan finns.
#' @return En sökväg i samma mapp som garanterat inte redan är upptagen
#'   av en ANNAN fil (`fil` själv räknas inte som upptagen).
#' @keywords internal
unikt_filnamn <- function(fil) {
  mapp <- dirname(fil)
  namn <- tools::file_path_sans_ext(basename(fil))
  andelse <- tools::file_ext(fil)
  andelse_suffix <- if (nzchar(andelse)) paste0(".", andelse) else ""

  i <- 1
  repeat {
    kandidat <- file.path(mapp, paste0(namn, "_", i, andelse_suffix))
    if (!file.exists(kandidat)) {
      return(kandidat)
    }
    i <- i + 1
  }
}

#' Klicka fram en nedladdning och vänta tills filen är klar
#'
#' Motsvarigheten till Playwrights `expect_download()`. Ställer in en
#' nedladdningsmapp, kör den kod som triggar nedladdningen (t.ex. ett klick
#' på en exportknapp), och väntar sedan tills webbläsaren rapporterar att
#' nedladdningen är klar och filen finns i mappen. Kommer ingen sådan
#' rapport räknas filen istället som klar när den slutat växa i storlek (se
#' `stabil_tid`).
#'
#' Chrome/Edge sparar ofdärdiga nedladdningar med ändelsen `.crdownload`
#' (eller `.tmp`) tills de är klara — dessa ignoreras vid sökningen efter
#' den färdiga filen. En redan existerande fil som skrivs över (vanligt om
#' sidan alltid exporterar till samma filnamn, t.ex. mot en delad eller
#' återanvänd nedladdningsmapp) räknas också som en ny nedladdning - det
#' är filens ändringstidpunkt, inte bara dess namn, som avgör.
#'
#' Sidor som alltid exporterar till samma filnamn (vanligt - namnet
#' bestäms oftast av sidan, inte av dig) skulle annars skriva över samma
#' fil vid varje anrop, så att bara den SISTA nedladdningen finns kvar när
#' skriptet är klart. `unikt_namn = TRUE` (default) döper därför om filen
#' direkt efter att den bekräftats klar, genom att lägga på `_1`, `_2`, ...
#' före filändelsen - numret väljs genom att faktiskt kolla vilka namn som
#' redan finns i mappen (inte en egen räknare), så gamla filer från
#' tidigare körningar i samma mapp aldrig skrivs över heller.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param trigger En funktion utan argument som utför klicket/handlingen som
#'   startar nedladdningen, t.ex.
#'   `function() selenider::s(skrap$session, "button.exportera") |> selenider::elem_click()`.
#' @param nedladdningsmapp Mapp dit filen ska sparas. Default en unik
#'   temp-mapp per anrop.
#' @param monster Valfritt reguljärt uttryck för att bara acceptera filer
#'   som matchar (t.ex. `"\\.xlsx$"`), ifall sidan skapar flera filer
#'   samtidigt och bara en är den du vill ha.
#' @param timeout Max antal sekunder att vänta på att nedladdningen dyker
#'   upp och blir klar.
#' @param stabil_tid Antal sekunder filstorleken måste vara oförändrad
#'   innan filen räknas som klar. Används bara som reserv, om webbläsaren
#'   inte själv rapporterar att nedladdningen är klar.
#' @param unikt_namn Om TRUE (default), döp om den nedladdade filen så den
#'   får ett eget, unikt namn (`_1`, `_2`, ... före filändelsen) istället
#'   för att riskera att skrivas över av en senare nedladdning med samma,
#'   sidgivna filnamn. Sätt till FALSE för att behålla filens namn precis
#'   som sidan gav den.
#'
#' @return Sökvägen till den nedladdade (ev. omdöpta) filen.
#'
#' @examples
#' \dontrun{
#' skrap <- starta_skrapsession()
#' selenider::open_url("https://exempel.se/statistik", session = skrap$session)
#'
#' fil <- hamta_nedladdning(
#'   skrap,
#'   trigger = function() {
#'     selenider::s(skrap$session, "button:has-text('Ladda ner Excel')") |>
#'       selenider::elem_click()
#'   },
#'   nedladdningsmapp = "C:/temp/nedladdningar",
#'   monster = "\\.xlsx$"
#' )
#'
#' fil
#' stang_skrapsession(skrap)
#' }
#' @export
hamta_nedladdning <- function(skrap,
                              trigger,
                              nedladdningsmapp = tempfile("nedladdning-"),
                              monster = NULL,
                              timeout = 30,
                              stabil_tid = 1,
                              unikt_namn = TRUE) {
  
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  if (!is.function(trigger)) {
    stop("trigger maste vara en funktion utan argument, t.ex. ",
         "function() selenider::s(skrap$session, 'button') |> selenider::elem_click()")
  }
  
  stall_in_nedladdningsmapp(skrap, nedladdningsmapp)

  # Mtime (inte bara filnamn) for varje fil som redan fanns i mappen innan
  # klicket - en sida som ateranvander samma filnamn for varje export
  # (vanligt t.ex. mot en delad/aterbesokt nedladdningsmapp) SKRIVER OVER
  # den befintliga filen istallet for att skapa en ny. Ett rent filnamns-
  # diff (setdiff) skulle da aldrig se nagon "ny" fil, trots att
  # nedladdningen faktiskt lyckades - funktionen skulle da vanta hela
  # timeout och kasta ett fel om en fullt fungerande nedladdning.
  filer_innan <- list.files(nedladdningsmapp, full.names = TRUE)
  info_innan <- suppressWarnings(file.info(filer_innan))
  mtid_innan <- stats::setNames(as.numeric(info_innan$mtime), filer_innan)

  lyssnare <- lyssna_pa_nedladdningar(skrap)
  on.exit(lyssnare$stang(), add = TRUE)

  trigger()

  start <- Sys.time()
  senast_storlek <- -1
  stabil_sedan <- NULL

  repeat {
    if (as.numeric(difftime(Sys.time(), start, units = "secs")) > timeout) {
      stop(
        "Ingen nedladdning blev klar inom ", timeout,
        " sekunder i mappen: ", nedladdningsmapp
      )
    }

    # Avlases FORE mappen: ar nedladdningen klar har ligger filen garanterat
    # fardig i listningen nedan.
    klar_enligt_webblasaren <- lyssnare$klar()
    alla_filer <- list.files(nedladdningsmapp, full.names = TRUE)
    if (!is.null(monster)) {
      alla_filer <- alla_filer[grepl(monster, alla_filer)]
    }
    # En fil raknas som en kandidat om den antingen inte fanns alls innan
    # (helt ny), eller fanns men har en NYARE mtime nu (skriven over).
    info_nu <- suppressWarnings(file.info(alla_filer))
    mtid_nu <- stats::setNames(as.numeric(info_nu$mtime), alla_filer)
    nya_filer <- Filter(function(f) {
      if (!(f %in% names(mtid_innan))) return(TRUE)
      gammal <- mtid_innan[[f]]
      is.na(gammal) || is.na(mtid_nu[[f]]) || mtid_nu[[f]] > gammal
    }, alla_filer)
    # Ignorera Edges/Chromes ofardiga nedladdningsfiler
    kandidater <- nya_filer[!grepl("\\.crdownload$|\\.tmp$", nya_filer)]
    
    if (length(kandidater) >= 1) {
      fil <- kandidater[[1]]
      storlek <- suppressWarnings(file.info(fil)$size)
      
      # OBS: kravde tidigare aven storlek > 0, vilket gjorde att en
      # nedladdning som faktiskt blir en tom (0 byte) fil aldrig
      # upptacktes som klar - senast_storlek startar pa -1 (ett omojligt
      # filstorlekvarde), sa en riktig storlek pa 0 bytes ar fortfarande
      # sarskiljbar fran det.
      if (!is.na(storlek) && storlek == senast_storlek) {
        if (is.null(stabil_sedan)) {
          stabil_sedan <- Sys.time()
        }
      } else {
        senast_storlek <- storlek
        stabil_sedan <- NULL
      }

      storlek_stabil <- !is.null(stabil_sedan) &&
        as.numeric(difftime(Sys.time(), stabil_sedan, units = "secs")) >= stabil_tid
      if (klar_enligt_webblasaren || storlek_stabil) {
        if (isTRUE(unikt_namn)) {
          ny_fil <- unikt_filnamn(fil)
          if (!identical(ny_fil, fil)) {
            file.rename(fil, ny_fil)
            fil <- ny_fil
          }
        }
        return(fil)
      }
    }

    lyssnare$vanta(0.3)
  }
}

#' Lyssna på webbläsarens egna nedladdningshändelser (intern)
#'
#' Kräver att `stall_in_nedladdningsmapp()` körts (den slår på händelserna).
#' Går det inte att lyssna rapporteras aldrig något som klart, och
#' `hamta_nedladdning()` faller tillbaka på filstorleken.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @return En lista med funktionerna `klar()` (TRUE när minst en
#'   nedladdning är klar och ingen pågår), `vanta(sekunder)` (väntar, men
#'   avbryter så fort en nedladdning avslutas), `antal(tillstand)` (antal
#'   nedladdningar i något av tillstånden, default alla) och `stang()`.
lyssna_pa_nedladdningar <- function(skrap) {
  status <- character()
  avregistrera <- list()
  tryCatch({
    avregistrera$start <- skrap$chrom$Browser$downloadWillBegin(
      callback_ = function(e) status[[e$guid]] <<- "inProgress"
    )
    avregistrera$progress <- skrap$chrom$Browser$downloadProgress(
      callback_ = function(e) status[[e$guid]] <<- e$state
    )
  }, error = function(e) NULL)

  antal_avslutade <- function() sum(status != "inProgress")

  list(
    klar = function() any(status == "completed") && !any(status == "inProgress"),
    antal = function(tillstand = c("inProgress", "completed", "canceled")) {
      sum(status %in% tillstand)
    },
    vanta = function(sekunder) {
      if (length(avregistrera) == 0) return(Sys.sleep(sekunder))
      innan <- antal_avslutade()
      slut <- Sys.time() + sekunder
      repeat {
        kvar <- as.numeric(difftime(slut, Sys.time(), units = "secs"))
        if (kvar <= 0 || antal_avslutade() > innan) break
        # chromote levererar handelser via en egen later-loop, som bara gar
        # framat nar den pumpas.
        later::run_now(kvar, loop = skrap$chrom$get_child_loop())
      }
    },
    stang = function() for (f in avregistrera) try(f(), silent = TRUE)
  )
}

#' Ladda ner flera filer via länkar/knappar som matchar ett sökord
#'
#' Praktiskt när en sida listar flera nedladdningsbara filer (t.ex. en rad
#' rapporter per år eller kvartal) och du vill ladda ner alla, eller alla
#' som matchar ett sökord - istället för att skriva ett hamta_nedladdning()
#' -anrop för hand per länk. Bygger vidare på hamta_nedladdning() och laddar
#' ner filerna en i taget (så att varje nedladdning hinner bli klar och
#' identifieras korrekt innan nästa klick).
#'
#' Läser av alla matchande element EN gång, innan något klickas - annars
#' riskerar sidan att ha ändrats (t.ex. att en rad försvinner eller
#' ordningen ändras efter varje nedladdning) mellan klicken, vilket skulle
#' göra matchningen opålitlig.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param matchning Text eller reguljärt uttryck som ska matcha länkens/
#'   knappens synliga text. NULL (default) laddar ner alla element som
#'   matchar `css`.
#' @param css CSS-selektor för de klickbara elementen. Default `"a"`
#'   (länkar) - sätt t.ex. till `"a, button"` om nedladdningar även
#'   triggas av knappar.
#' @param fixed Om TRUE tolkas `matchning` som en bokstavlig delsträng
#'   istället för ett reguljärt uttryck (vidarebefordras till `grepl()`).
#' @param nedladdningsmapp Mapp dit filerna ska sparas.
#' @param monster Valfritt reguljärt uttryck för att bara acceptera filer
#'   av en viss typ (vidarebefordras till hamta_nedladdning() för varje
#'   fil), t.ex. `"\\.xlsx$"` om sidan även har andra nedladdningslänkar
#'   som inte ska räknas med.
#' @param timeout_per_fil,stabil_tid,unikt_namn Vidarebefordras till
#'   hamta_nedladdning() för varje enskild fil - `unikt_namn` är extra
#'   viktig här, eftersom flera rader/länkar på samma sida ofta ger
#'   filer med EXAKT samma, sidgivna namn (annars skrivs alla utom den
#'   sista över).
#' @param iframe Vidarebefordras till bygg_dokument_js()/klicka_via_text()
#'   om länkarna ligger i en iframe.
#'
#' @return En namngiven character-vektor med sökvägar till de nedladdade
#'   filerna - namnen är länkarnas/knapparnas synliga text, i samma
#'   ordning som de klickades.
#'
#' @examples
#' \dontrun{
#' skrap <- starta_skrapsession()
#' selenider::open_url("https://exempel.se/rapporter", session = skrap$session)
#'
#' # Alla filer som matchar "Kvartalsrapport":
#' filer <- hamta_flera_nedladdningar(
#'   skrap,
#'   matchning = "Kvartalsrapport",
#'   nedladdningsmapp = "C:/temp/rapporter"
#' )
#' filer
#'
#' # Samtliga nedladdningslänkar på sidan, oavsett text:
#' alla_filer <- hamta_flera_nedladdningar(skrap, nedladdningsmapp = "C:/temp/rapporter")
#'
#' stang_skrapsession(skrap)
#' }
#' @export
hamta_flera_nedladdningar <- function(skrap,
                                       matchning = NULL,
                                       css = "a",
                                       fixed = FALSE,
                                       nedladdningsmapp = tempfile("nedladdningar-"),
                                       monster = NULL,
                                       timeout_per_fil = 30,
                                       stabil_tid = 1,
                                       unikt_namn = TRUE,
                                       iframe = NULL) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed("jsonlite")

  dok <- bygg_dokument_js(iframe = iframe)
  js <- sprintf(
    "JSON.stringify([...%s.querySelectorAll(%s)].map(e => (e.textContent || '').trim()).filter(t => t.length > 0))",
    dok, jsonlite::toJSON(css, auto_unbox = TRUE)
  )
  texter <- jsonlite::fromJSON(kor_js(skrap, js))

  if (!is.null(matchning)) {
    texter <- texter[grepl(matchning, texter, fixed = isTRUE(fixed))]
  }
  # Flera element kan ha identisk text (t.ex. samma "Ladda ner"-etikett
  # upprepad per rad i en tabell) - klicka_via_text() kräver unik träff,
  # så vi håller koll på hur många gånger varje text redan setts och
  # matchar mot n:te förekomsten via hitta_alla()/index istället för
  # klicka_via_text() i det fallet.
  unika_texter <- unique(texter)

  if (length(texter) == 0) {
    stop(
      "Inga element matchade css = '", css, "'",
      if (!is.null(matchning)) paste0(" och matchning = '", matchning, "'"),
      "."
    )
  }

  stall_in_nedladdningsmapp(skrap, nedladdningsmapp)

  resultat <- character(length(texter))
  names(resultat) <- texter
  raknare <- stats::setNames(integer(length(unika_texter)), unika_texter)
  dok <- bygg_dokument_js(iframe = iframe)

  for (i in seq_along(texter)) {
    text <- texter[[i]]
    raknare[[text]] <- raknare[[text]] + 1
    n <- raknare[[text]]

    resultat[[i]] <- hamta_nedladdning(
      skrap,
      trigger = function() {
        # Matchar den n:te förekomsten av exakt den här texten bland de
        # element som matchar css - hanterar fallet att flera rader/länkar
        # på sidan råkar ha identisk synlig text (t.ex. upprepad
        # "Ladda ner"-etikett per rad i en tabell).
        js <- sprintf(
          "(function() { var els = [...%s.querySelectorAll(%s)].filter(function(e){ return (e.textContent||'').trim() === %s; }); var el = els[%d]; if (el) %s; return !!el; })();",
          dok, jsonlite::toJSON(css, auto_unbox = TRUE),
          jsonlite::toJSON(text, auto_unbox = TRUE), n - 1L, js_klicka_el("el")
        )
        traff <- vanta_kor_js(skrap, js)
        if (!isTRUE(traff)) {
          stop("Hittade inte förekomst nr ", n, " av texten '", text, "' (css = '", css, "').")
        }
      },
      nedladdningsmapp = nedladdningsmapp,
      monster = monster,
      timeout = timeout_per_fil,
      stabil_tid = stabil_tid,
      unikt_namn = unikt_namn
    )
  }

  resultat
}

#' Vänta tills inga pågående nedladdningar finns kvar i en mapp
#'
#' Pollar en nedladdningsmapp tills den inte längre innehåller några
#' tillfälliga/ofullständiga nedladdningsfiler (se `ar_tempfil()` - t.ex.
#' `.crdownload`/`.tmp`), eller tills `timeout` löper ut. Användbar som
#' ett sista, defensivt steg precis innan `stang_skrapsession()` - stängs
#' sessionen medan en nedladdning fortfarande pågår avbryts den (filen
#' blir kvar som en ofullständig `.crdownload`-fil för alltid), vilket
#' annars lätt händer i slutet av ett skript om det SISTA klicket råkar
#' trigga en nedladdning utan att vara wrappat i `hamta_nedladdning()`
#' (t.ex. ett klick som inte bekräftades ge en fil under inspelningen -
#' se `generera_skript()`).
#'
#' @param mapp Nedladdningsmappen att kontrollera.
#' @param timeout Max antal sekunder att vänta innan funktionen ger upp.
#'   Default 15.
#' @param intervall Hur ofta (sekunder) mappen kontrolleras igen. Default
#'   0.25.
#' @return Osynligt TRUE om mappen var (eller blev) fri från tillfälliga
#'   filer, FALSE om `timeout` löpte ut medan tillfälliga filer fortfarande
#'   fanns kvar.
#' @examples
#' \dontrun{
#' vanta_pa_nedladdningar_klara(nedladdningsmapp)
#' stang_skrapsession(skrap)
#' }
#' @export
vanta_pa_nedladdningar_klara <- function(mapp, timeout = 15, intervall = 0.25) {
  if (!dir.exists(mapp)) return(invisible(TRUE))

  start <- Sys.time()
  meddelat <- FALSE
  repeat {
    filer <- tryCatch(list.files(mapp, full.names = TRUE), error = function(e) character(0))
    if (!any(ar_tempfil(filer))) return(invisible(TRUE))

    forfluten <- as.numeric(difftime(Sys.time(), start, units = "secs"))
    if (forfluten >= timeout) return(invisible(FALSE))
    if (!meddelat && forfluten > 1) {
      message("[skrapa] vantar pa pagaende nedladdning...")
      meddelat <- TRUE
    }
    Sys.sleep(intervall)
  }
}

#' Initiera en loggfunktion för webbskrapning
#'
#' Skapar och returnerar en loggfunktion som skriver ut meddelanden med
#' förfluten tid sedan start, förutsatt att `verbose` är TRUE. Den
#' returnerade funktionen "minns" (via closure) vilka värden på `verbose`
#' och `tid_start` den skapades med, så att den kan anropas med enbart en
#' textsträng vid varje efterföljande loggning.
#'
#' @param verbose Om TRUE (default) skriver den returnerade loggfunktionen
#'   ut meddelanden. Om FALSE gör den ingenting.
#' @param tid_start Tidpunkt (POSIXct) som förfluten tid ska beräknas från.
#'   Default är aktuell tidpunkt när `loggning_initiera()` anropas (fixeras
#'   direkt med `force()` för att undvika ett negativt första värde).
#'
#' @return En funktion med signaturen `function(txt)` som, när den anropas,
#'   skriver ut `txt` föregånget av förfluten tid i sekunder sedan
#'   `tid_start`, t.ex. `"[  3.2 s] Startar nedladdning..."`.
#'
#' @examples
#' tid_start <- Sys.time()
#' logg <- loggning_initiera(verbose = TRUE, tid_start = tid_start)
#' logg("Startar nedladdning...")
#'

#' @export
loggning_initiera <- function(verbose = TRUE, tid_start = Sys.time()) {
  force(tid_start)
  function(txt) {
    if (isTRUE(verbose)) {
      message(sprintf("[%6.1f s] %s",
                      as.numeric(difftime(Sys.time(), tid_start, units = "secs")),
                      txt))
    }
  }
}

#' Bygg JS för ett Qlik Sense Engine API-hyperkubsanrop (intern)
#'
#' Bygger JavaScript-koden som `hamta_qlik_hyperkub()` kör via `kor_js()`.
#' Utbruten i en egen funktion så att den kan testas utan webbläsare.
#'
#' @param dimensioner Character-vektor med Qlik-fältnamn.
#' @param matt Ett enda Qlik-uttryck (sträng), t.ex.
#'   `"Sum({<Ar={2024}>} Antal)"`.
#' @return En JS-sträng vars uttryck är ett `Promise` som löser till en
#'   JSON-sträng: antingen `{rader, data}` eller `{fel}`.
bygg_qlik_hyperkub_js <- function(dimensioner, matt) {
  rlang::check_installed("jsonlite")
  bredd <- length(dimensioner) + 1

  def <- list(
    qInfo = list(qType = "r_uttag"),
    qHyperCubeDef = list(
      qDimensions = lapply(dimensioner, function(d) {
        list(qDef = list(qFieldDefs = list(d)), qNullSuppression = TRUE)
      }),
      qMeasures = list(list(qDef = list(qDef = matt))),
      qSuppressZero = FALSE,
      qInitialDataFetch = list(list(
        qTop = 0, qLeft = 0,
        qWidth = bredd,
        # Qlik tillater hogst 10 000 celler (rader x kolumner) per hamtning.
        qHeight = 10000 %/% bredd
      ))
    )
  )

  sprintf(
    "new Promise(function(resolve) {
       try {
         require(['js/qlik'], function(qlik) {
           try {
             var app = qlik.openApp(appConfig.appId, config).model.enigmaModel;
             app.createSessionObject(%s)
               .then(function(o) {
                 return o.getLayout().then(function(l) {
                   app.destroySessionObject(o.id);
                   return l;
                 });
               })
               .then(function(l) {
                 resolve(JSON.stringify({
                   rader: l.qHyperCube.qSize.qcy,
                   data: l.qHyperCube.qDataPages[0].qMatrix.map(function(r) {
                     return r.map(function(c) { return c.qText; });
                   })
                 }));
               })
               .catch(function(e) {
                 resolve(JSON.stringify({fel: String((e && e.message) || e)}));
               });
           } catch (e) {
             resolve(JSON.stringify({fel: String((e && e.message) || e)}));
           }
         });
       } catch (e) {
         resolve(JSON.stringify({fel: String((e && e.message) || e)}));
       }
     })",
    jsonlite::toJSON(def, auto_unbox = TRUE)
  )
}

#' Hämta en Qlik Sense-hyperkub direkt via sidans Engine API
#'
#' Qlik Sense-mashupsidor (t.ex. Arbetsförmedlingens statistiksidor) bygger
#' sina tabeller/diagram genom att be sidans egen Qlik Engine API om en
#' "hyperkub" - en kombination av dimensioner (grupperingar) och mått
#' (aggregat) ur appens datamodell. `hamta_qlik_hyperkub()` gör samma
#' anrop direkt, istället för att klicka sig igenom filterkombinationer i
#' sidans grafiska gränssnitt (som `klicka_robust()` m.fl. annars gör) -
#' för en sida med många filterkombinationer (t.ex. kommun × vecka) kan
#' det vara mångdubbelt snabbare än att klicka fram varje kombination
#' för sig.
#'
#' Detta är ett Qlik-specifikt undantag, inte en generell ersättning för
#' paketets övriga DOM-baserade funktioner: den fungerar BARA på sidor där
#' Qlik Sense-mashupramverket har laddat en global `require()`-funktion och
#' där `appConfig`/`config`-variabler är tillgängliga (så som Qlik Sense
#' egna mashup-mallar genererar) - på alla andra sidor ger den ett tydligt
#' fel istället för att hänga eller returnera tomt. Den rör inte DOM:en och
#' simulerar inga klick/events, så den kan användas före, under eller efter
#' en inspelningsgadget-session på samma sida utan att störa den.
#'
#' @param skrap Ett objekt skapat av starta_skrapsession().
#' @param dimensioner Character-vektor med Qlik-fältnamn att gruppera på,
#'   t.ex. `c("Kommun kod", "Kommunnamn", "PERIOD")`. Kan vara
#'   `character(0)` för en hyperkub utan dimensioner (bara mått).
#' @param matt Ett Qlik-uttryck (sträng) för mått-kolumnen, t.ex.
#'   `'Sum({<Ar={2024}>} Antal)'`. Se Qliks dokumentation om set-analys
#'   för hur man filtrerar inom uttrycket.
#' @param timeout Max antal sekunder att vänta på att sidans Qlik-laddare
#'   (`require()`) ska bli tillgänglig.
#' @param intervall Sekunder mellan varje kontroll av om `require()` är
#'   tillgänglig.
#'
#' @return En tibble med en kolumn per `dimensioner` plus en `varde`-kolumn
#'   för `matt`, en rad per unik kombination som Qlik-appen returnerar.
#'   Alla kolumner är text. Qlik tillåter högst 10 000 celler per hämtning
#'   (t.ex. 2 500 rader med tre dimensioner) - ger urvalet fler rader än så
#'   kastas ett fel.
#'
#' @examples
#' \dontrun{
#' skrap <- starta_skrapsession()
#' selenider::open_url(
#'   "https://statistik.arbetsformedlingen.se/extensions/Sokande/Sokande.html",
#'   session = skrap$session
#' )
#' hamta_qlik_hyperkub(
#'   skrap,
#'   dimensioner = c("Kommun kod", "Kommunnamn", "PERIOD"),
#'   matt = 'Sum({<Vecka=, [Rapport (Sökande)]={"INSKRIVNA ARBETSLÖSA"}>} ANTAL_SOKANDE)'
#' )
#' }
#' @export
hamta_qlik_hyperkub <- function(skrap, dimensioner, matt, timeout = 30, intervall = 0.25) {
  if (!inherits(skrap, "skrapsession")) {
    stop("Objektet ar inte skapat av starta_skrapsession().")
  }
  rlang::check_installed(c("jsonlite", "tibble"), reason = "for att hamta en Qlik-hyperkub")

  tryCatch(
    vanta_pa_js(skrap, "typeof require === 'function'", timeout = timeout, intervall = intervall),
    error = function(e) {
      stop(
        "Hittade ingen Qlik Sense-laddare (global require()-funktion) pa sidan ",
        "inom ", timeout, " sekunder. hamta_qlik_hyperkub() fungerar bara pa ",
        "Qlik Sense-mashupsidor som exponerar Engine API:t - kontrollera att ",
        "sidan hunnit laddas klart (se vanta_pa_sidladdning()) och att det ",
        "faktiskt ar en Qlik Sense-sida.",
        call. = FALSE
      )
    }
  )

  js <- bygg_qlik_hyperkub_js(dimensioner, matt)
  svar <- jsonlite::fromJSON(kor_js(skrap, js))

  if (!is.null(svar$fel)) {
    stop("Qlik-fel vid hamtning av hyperkub: ", svar$fel)
  }
  if (svar$rader == 0) {
    svar$data <- matrix(character(), ncol = length(dimensioner) + 1)
  }
  if (svar$rader > nrow(svar$data)) {
    stop(
      "Qlik-hyperkuben har fler rader (", svar$rader, ") an som gar att hamta ",
      "pa en gang (", nrow(svar$data), "). Begransa urvalet i matt-uttrycket ",
      "(set-analys) och hamta i flera omgangar."
    )
  }

  tibble::as_tibble(svar$data, .name_repair = function(x) c(dimensioner, "varde"))
}