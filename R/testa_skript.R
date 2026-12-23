# testa_skript(): provkor ett (inspelat) skript och stada det utifran vad som
# faktiskt hande. Skriptet skrivs om som TEXT, utifran positionerna i R:s
# egen tolkning av koden, sa att kommentarer och formatering bevaras.

klickfunktioner <- c(
  "klicka_robust", "klicka_via_id", "klicka_via_text", "klicka_via_klass_och_text"
)

#' Provkör ett inspelat skript och städa det
#'
#' Kör skriptet i en ny webbläsare, som standard två gånger, och skriver ut
#' en städad version:
#'
#' - **Kandidater:** vid varje `klicka_robust()` kontrolleras alla
#'   kandidater, inte bara den som träffar först. De som inte hittar något
#'   element, eller hittar ett annat element än flertalet, tas bort. Alla
#'   som fungerade i samtliga körningar behålls som reserver.
#' - **Nedladdningar:** ett `fil_N`-block vars klick inte ger någon fil
#'   ersätts med ett vanligt klick. Var det nästa klick som gav filen
#'   (t.ex. formatvalet i en exportmeny) flyttas blocket dit. Körning 2
#'   kontrollerar att det ändrade skriptet ger lika många filer - annars
#'   behålls blocken som de var.
#'
#' **Klicken utförs på riktigt**, och hela skriptet körs (även kod du själv
#' lagt till). Att välja, söka och ladda ner är ofarligt att upprepa, men
#' skickar skriptet in eller ändrar något på webbplatsen sker det en gång
#' per körning. Funktionen ber därför om bekräftelse i två lägen: före
#' testet om ett klick innehåller ord som "Skicka", "Spara" eller "Ta
#' bort", och före nästa körning om sidan skickade data till sin egen
#' webbplats (POST/PUT/PATCH/DELETE). Även en vanlig sökning kan skicka data
#' så. Det går inte att upptäcka alla ändringar - använd `antal = 1` om
#' inget får göras två gånger.
#'
#' Filerna sparas i en tillfällig mapp som tas bort efteråt. Kräver sidan
#' inloggning måste den ingå i skriptet, eftersom webbläsaren startar utan
#' sparade inloggningar.
#'
#' @param skript Skriptet: sökvägen till en R-fil, eller själva koden som
#'   text (t.ex. det `inspelningsgadget_starta()` returnerar). Utelämnas
#'   det läses koden från urklipp. En fil ändras aldrig.
#' @param antal Antal körningar. Två (default) avslöjar id:n som slumpas vid
#'   varje sidladdning. Med 1 kontrolleras inte det ändrade skriptet.
#' @param bekrafta Om TRUE (default), fråga innan klick som kan ändra något
#'   på webbplatsen utförs eller upprepas. I en icke-interaktiv session
#'   räknas frågan som besvarad med nej.
#' @param ... Vidarebefordras till starta_skrapsession() och går före det som står
#'   i skriptet (t.ex. `browser_path`).
#'
#' @return Det städade skriptet som en textsträng (osynligt). Skrivs också
#'   ut i konsolen och kopieras till urklipp. NULL om testet avbröts innan
#'   det började. Stannar skriptet med ett fel under testet kastas ett fel
#'   som anger raden.
#'
#' @examples
#' \dontrun{
#' # Direkt efter en inspelning (koden ligger i urklipp):
#' testa_skript()
#'
#' # En sparad fil:
#' stadat <- testa_skript("hamta_statistik.R")
#' }
#'
#' @export
testa_skript <- function(skript = NULL, antal = 2, bekrafta = TRUE, ...) {
  rlang::check_installed(c("purrr", "jsonlite"), reason = "for att testa skript")
  if (!is.numeric(antal) || length(antal) != 1 || is.na(antal) || antal < 1) {
    stop("antal maste vara ett heltal, minst 1.")
  }

  text <- las_in_skript(skript)
  info <- las_skript(text)
  if (nrow(info$klick) == 0) {
    stop("Skriptet innehaller inga klicka_*()-anrop att testa.")
  }

  message(
    "[testa_skript] Kor skriptet i en ny webblasare, hogst ", antal,
    " gang(er). Klicken utfors pa riktigt."
  )
  riskabla <- hitta_riskabla_klick(info)
  if (isTRUE(bekrafta) && length(riskabla) > 0) {
    message(
      "De har klicken kan skicka in eller andra nagot pa webbplatsen:\n",
      paste0("  - ", riskabla, collapse = "\n")
    )
    if (!fraga_ja_nej("Vill du testa skriptet anda?")) {
      message("[testa_skript] Avbrutet - inget har korts.")
      return(invisible(NULL))
    }
  }

  start_argument <- list(...)
  forsta <- kor_med_sond(info, korning = 1, start_argument)
  observationer <- forsta$kandidater
  rattat <- ratta_nedladdningar(info, forsta)
  aktuell <- las_skript(rattat$text)
  noteringar <- rattat$noteringar
  senaste <- forsta
  korda <- 1

  while (korda < antal) {
    if (isTRUE(bekrafta) && length(senaste$sandningar) > 0) {
      message(
        "Under korning ", korda, " skickades data till webbplatsen av:\n",
        paste0("  - ", senaste$sandningar, collapse = "\n"),
        "\nDet kan vara en vanlig sokning, men ocksa nagot som sparas."
      )
      if (!fraga_ja_nej("Vill du kora skriptet en gang till?")) break
    }
    senaste <- kor_med_sond(aktuell, korning = korda + 1, start_argument)
    korda <- korda + 1
    observationer <- c(observationer, senaste$kandidater)

    if (!identical(aktuell$text, text) &&
        sum(klick_med_fil(aktuell, senaste)) < sum(klick_med_fil(info, forsta))) {
      aktuell <- info
      noteringar <- paste0(
        "Nedladdningarna gav olika resultat i korningarna, sa fil_N-blocken ",
        "ar oforandrade. Kontrollera dem for hand."
      )
    }
  }

  trimmat <- trimma_kandidater(aktuell, observationer)
  noteringar <- c(noteringar, trimmat$noteringar)

  cat(trimmat$text, "\n", sep = "")
  message(
    "\n[testa_skript] Klart efter ", korda, " korning(ar). ",
    if (length(noteringar) == 0) {
      "Inget behovde andras."
    } else {
      paste0("Resultat:\n", paste0("  - ", noteringar, collapse = "\n"))
    }
  )
  if (korda == 1 && !identical(aktuell$text, text)) {
    message("De andrade nedladdningarna ar inte provkorda, eftersom skriptet bara kordes en gang.")
  }
  kopiera_till_urklipp(trimmat$text)
  invisible(trimmat$text)
}

#' Fråga om ett nyinspelat skript ska testas, och testa det (intern)
#'
#' @param skript Det inspelade skriptet.
#' @param ... Vidarebefordras till testa_skript().
#' @return Det städade skriptet, eller `skript` oförändrat om användaren
#'   svarade nej, det saknas klick att testa eller testet inte gick att
#'   genomföra - en inspelning ska aldrig gå förlorad.
erbjud_test <- function(skript, ...) {
  behall <- function(orsak) {
    message("\nTestet avbröts: ", orsak, "\nDet inspelade skriptet är kvar som det var.")
    skript
  }
  tryCatch(
    {
      if (nrow(las_skript(skript)$klick) == 0) return(skript)
      message(
        "\nSkriptet kan testas och städas automatiskt:\n",
        "  - Det körs två gånger i en ny webbläsare.\n",
        "  - Sätt att hitta en knapp som inte fungerar tas bort.\n",
        "  - Nedladdningar kopplas till rätt klick.\n",
        "Klicken görs på riktigt. Svara nej om skriptet skickar in eller ändrar något."
      )
      if (!fraga_ja_nej("Vill du testa skriptet nu?")) return(skript)
      testa_skript(skript, ...) %||% skript
    },
    error = function(e) behall(conditionMessage(e)),
    interrupt = function(e) behall("du stoppade det.")
  )
}

#' Läs in ett skript från fil, text eller urklipp (intern)
#'
#' @param skript Se testa_skript().
#' @return Skriptet som en textsträng med `\n` som radbrytning.
las_in_skript <- function(skript = NULL) {
  if (is.null(skript)) {
    rlang::check_installed("clipr", reason = "for att lasa skriptet fran urklipp")
    skript <- clipr::read_clip()
  }
  if (!is.character(skript) || length(skript) == 0) {
    stop("skript maste vara en sokvag till en R-fil eller kod som text.")
  }
  if (length(skript) == 1 && !grepl("\n", skript, fixed = TRUE)) {
    if (file.exists(skript)) {
      skript <- readLines(skript, encoding = "UTF-8", warn = FALSE)
    } else if (grepl("\\.r$", skript, ignore.case = TRUE)) {
      stop("Hittar inte filen: ", skript)
    }
  }
  sub("\n+$", "", gsub("\r\n?", "\n", paste(enc2utf8(skript), collapse = "\n")))
}

#' Fråga användaren ja eller nej i konsolen (intern)
#'
#' @param fraga Frågan.
#' @return TRUE vid ja. FALSE annars, och alltid i en icke-interaktiv session.
fraga_ja_nej <- function(fraga) {
  if (!interactive()) {
    message(fraga, " Nej (icke-interaktiv session - ange bekrafta = FALSE for att hoppa over fragan).")
    return(FALSE)
  }
  tolower(trimws(readline(paste0(fraga, " (j/n): ")))) %in% c("j", "ja", "y", "yes")
}

#' Tolka ett skript och hitta klick och nedladdningar i det (intern)
#'
#' @param text Skriptet som en textsträng.
#' @return En lista: `text`, `satser` (kod på översta nivån), `klick` och
#'   `block` (hamta_nedladdning()-anrop), de tre som data frames med
#'   teckenpositionerna `start`/`slut` i texten, samt `kandidater` (en lista
#'   med positioner per klick, NULL om de inte står direkt i anropet).
las_skript <- function(text) {
  uttryck <- tryCatch(
    parse(text = text, keep.source = TRUE, encoding = "UTF-8"),
    error = function(e) {
      stop("Skriptet gar inte att tolka som R-kod: ", conditionMessage(e), call. = FALSE)
    }
  )
  pd <- utils::getParseData(uttryck)
  if (is.null(pd)) stop("Skriptet innehaller ingen kod.")

  # Rad/kolumn -> teckenposition. R raknar en tabb som fram till nasta
  # multipel av 8, alla andra tecken som en kolumn.
  rader <- strsplit(text, "\n", fixed = TRUE)[[1]]
  radstart <- cumsum(c(0, nchar(rader) + 1))
  position <- function(rad, kol) {
    har_tabb <- grepl("\t", rader[rad], fixed = TRUE)
    kol[har_tabb] <- purrr::map2_dbl(rad[har_tabb], kol[har_tabb], function(r, k) {
      tecken <- strsplit(rader[r], "")[[1]]
      kolumner <- purrr::accumulate(
        tecken == "\t", function(n, tabb) if (tabb) (n + 8) %/% 8 * 8 else n + 1, .init = 0
      )[-1]
      match(k, kolumner)
    })
    radstart[rad] + kol
  }
  pd$start <- position(pd$line1, pd$col1)
  pd$slut <- position(pd$line2, pd$col2)
  pd <- pd[order(pd$start, -pd$slut), ]
  foralder <- function(id) pd$parent[match(id, pd$id)]
  barn <- function(id) pd[pd$parent == id & pd$token != "COMMENT", ]
  bit <- function(id) {
    i <- match(id, pd$id)
    utdrag(text, pd$start[i], pd$slut[i])
  }

  satser <- pd[pd$parent == 0 & !pd$token %in% c("COMMENT", "';'"), c("id", "start", "slut", "line1")]

  hitta_anrop <- function(funktioner) {
    namn <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% funktioner, ]
    funktion_id <- foralder(namn$id)
    anrop_id <- foralder(funktion_id)
    i <- match(funktion_id, pd$id)
    j <- match(anrop_id, pd$id)
    data.frame(
      id = anrop_id, funktion = namn$text, rad = namn$line1,
      start = pd$start[j], slut = pd$slut[j],
      namn_start = pd$start[i], namn_slut = pd$slut[i],
      sats = findInterval(pd$start[j], satser$start)
    )
  }
  klick <- hitta_anrop(klickfunktioner)
  block <- hitta_anrop("hamta_nedladdning")

  # Ar klicket det enda som star i triggerfunktionen? Da kan blocket
  # ersattas med klicket utan att nagon annan kod gar forlorad.
  ensamt_i_trigger <- function(klick_id, block_id) {
    kropp <- foralder(klick_id)
    if (any(barn(kropp)$token == "'{'")) {
      if (sum(!barn(kropp)$token %in% c("'{'", "'}'")) != 1) return(FALSE)
      kropp <- foralder(kropp)
    }
    any(barn(kropp)$token %in% c("FUNCTION", "'\\\\'")) && foralder(kropp) == block_id
  }

  blockmonster <- "^(([[:alpha:].][[:alnum:]._]*)\\s*(<-|=)\\s*)?(tryCatch\\(\\s*)?(skrapa::)?hamta_nedladdning\\("
  satser$text <- bit(satser$id)
  satser$klick <- purrr::map_int(seq_len(nrow(satser)), function(s) {
    i <- which(klick$sats == s)
    if (length(i) == 1) i else NA_integer_
  })
  satser$block <- purrr::map_int(seq_len(nrow(satser)), function(s) {
    i <- which(block$sats == s)
    if (length(i) == 1) i else NA_integer_
  })
  satser$typ <- purrr::pmap_chr(
    list(satser$id, satser$klick, satser$block, satser$text),
    function(id, k, b, kod) {
      if (is.na(k)) return("annat")
      if (is.na(b)) return(if (klick$id[k] == id) "klick" else "annat")
      if (grepl(blockmonster, kod) && ensamt_i_trigger(klick$id[k], block$id[b])) "block" else "annat"
    }
  )
  satser$namn <- ifelse(
    satser$typ == "block", sub(paste0(blockmonster, "[\\s\\S]*"), "\\2", satser$text, perl = TRUE), ""
  )
  satser$anvands_igen <- purrr::map_lgl(satser$namn, function(namn) {
    nzchar(namn) && sum(pd$token == "SYMBOL" & pd$text == namn) > 1
  })

  strangar <- pd[pd$token == "STR_CONST", ]
  klick$strangar <- purrr::map2(klick$start, klick$slut, function(fran, till) {
    bit(strangar$id[strangar$start >= fran & strangar$slut <= till])
  })

  kandidater <- purrr::map2(klick$id, klick$funktion, function(id, funktion) {
    if (funktion != "klicka_robust") return(NULL)
    argument <- barn(id)
    argument <- argument[argument$token == "expr", ][-1, ]
    listor <- argument$id[grepl("^list\\s*\\(", bit(argument$id))]
    if (length(listor) == 0) return(NULL)
    delar <- barn(listor[1])
    delar[delar$token == "expr", c("start", "slut")][-1, ]
  })

  list(text = text, satser = satser, klick = klick, block = block, kandidater = kandidater)
}

#' Plocka ut avsnitt ur en text (intern)
#'
#' @param text En textsträng.
#' @param start,slut Teckenpositioner. Får vara tomma, till skillnad från i
#'   substring().
#' @return En vektor med ett avsnitt per position.
utdrag <- function(text, start, slut) {
  if (length(start) == 0) character() else substring(text, start, slut)
}

#' Ersätt flera avsnitt i en text (intern)
#'
#' @param text En textsträng.
#' @param start,slut Teckenpositioner för avsnitten, som inte får överlappa.
#' @param nytt Ny text per avsnitt.
#' @return Den ändrade texten.
ersatt_avsnitt <- function(text, start, slut, nytt) {
  ordning <- order(start, decreasing = TRUE)
  purrr::reduce(ordning, function(t, i) {
    paste0(substring(t, 1, start[i] - 1), nytt[i], substring(t, slut[i] + 1))
  }, .init = text)
}

#' Beskriv kod på en rad, för meddelanden (intern)
#'
#' @param rad Radnummer.
#' @param kod Koden.
#' @return T.ex. `rad 12: klicka_via_id(skrap, "#visa")`.
beskriv_kod <- function(rad, kod) {
  sprintf("rad %d: %s", rad, substr(gsub("\\s+", " ", kod), 1, 100))
}

#' Hitta klick som ser ut att skicka in eller ändra något (intern)
#'
#' @param info Resultatet av las_skript().
#' @return En vektor med beskrivningar, tom om inget hittades.
hitta_riskabla_klick <- function(info) {
  monster <- paste0(
    "\\b(skicka|s[a\u00e4]nd|spara|ta bort|radera|best[a\u00e4]ll|boka|k[o\u00f6]p|betala|",
    "anm[a\u00e4]l|registrera|bekr[a\u00e4]fta|publicera|",
    "send|submit|save|delete|remove|buy|pay|checkout|register|confirm|publish)\\b"
  )
  riskabel <- purrr::map_lgl(info$klick$strangar, function(strangar) {
    # input[type=submit] sager inget om vad knappen gor.
    strangar <- gsub("type\\s*=\\s*\\W*submit", " ", strangar, ignore.case = TRUE)
    # "sparaKnapp", "btn_save" -> egna ord.
    strangar <- gsub("([[:lower:]])([[:upper:]])", "\\1 \\2", strangar)
    any(grepl(monster, gsub("[_-]", " ", strangar), ignore.case = TRUE, perl = TRUE))
  })
  klick <- info$klick[riskabel, ]
  beskriv_kod(klick$rad, utdrag(info$text, klick$start, klick$slut))
}

#' Bygg JS som visar vilka kandidater som hittar samma element (intern)
#'
#' Klickar inte.
#'
#' @param kandidater,iframe Se klicka_robust().
#' @return En JS-sträng som returnerar en JSON-vektor med ett tal per
#'   kandidat: 0 om inget hittades, annars numret på den första kandidat som
#'   hittar samma element.
js_jamfor_kandidater <- function(kandidater, iframe = NULL) {
  sok <- purrr::imap_chr(unname(kandidater), function(kandidat, i) {
    bygg_klick_js_for_kandidat(kandidat, iframe, klick = function(el) {
      sprintf("window.__skrapKandidater[%d] = %s", i - 1L, el)
    })
  })
  sprintf(
    "(function(){
       window.__skrapKandidater = [];
       %s;
       var e = window.__skrapKandidater, ut = [];
       for (var i = 0; i < %d; i++) ut.push(e[i] ? e.indexOf(e[i]) + 1 : 0);
       delete window.__skrapKandidater;
       return JSON.stringify(ut);
     })()",
    paste(sok, collapse = ";\n"), length(kandidater)
  )
}

#' Vilken kandidat ska räknas som facit? (intern)
#'
#' @param grupper Resultatet av js_jamfor_kandidater().
#' @return Numret på den första kandidaten i den största gruppen (den
#'   tidigaste vid lika), eller NULL om ingen hittade något.
valj_facit <- function(grupper) {
  hittade <- grupper[grupper > 0]
  if (length(hittade) == 0) return(NULL)
  unika <- sort(unique(hittade))
  unika[which.max(purrr::map_int(unika, function(g) sum(hittade == g)))]
}

#' Kör ett skript och notera vad varje klick ger (intern)
#'
#' Varje klick- och nedladdningsanrop byts mot en numrerad variant
#' (`klicka_robust__3`) som observerar och sedan kör den riktiga funktionen.
#'
#' @param info Resultatet av las_skript().
#' @param korning Körningens nummer, för meddelanden.
#' @param start_argument Argument till starta_skrapsession() som går före
#'   skriptets egna.
#' @return En lista: `kandidater` (en lista med `klick` och `grupper` per
#'   utfört klicka_robust()), `laddningar` (antal påbörjade nedladdningar
#'   per klick), `utforda` (hittade klicket sitt element?), `block_ok`
#'   (TRUE/FALSE/NA per block) och `sandningar` (beskrivningar av kod som
#'   fick sidan att skicka data).
kor_med_sond <- function(info, korning, start_argument = list()) {
  mapp <- tempfile("testa_skript-")
  dir.create(mapp)

  skrap <- NULL
  lyssnare <- NULL
  sluta_lyssna <- NULL
  antal_laddningar <- 0L
  aktuellt_klick <- NA_integer_
  aktuell_sats <- 1L
  soker_fil <- 0L
  kandidater <- list()
  laddningar <- integer(nrow(info$klick))
  utforda <- logical(nrow(info$klick))
  block_ok <- rep(NA, nrow(info$block))
  sandande_satser <- integer()

  koppla_loss <- function() {
    if (!is.null(lyssnare)) lyssnare$stang()
    if (!is.null(sluta_lyssna)) try(sluta_lyssna(), silent = TRUE)
    lyssnare <<- NULL
    sluta_lyssna <<- NULL
    skrap <<- NULL
  }
  koppla <- function(ny) {
    if (!is.null(skrap) && identical(skrap$chrom, ny$chrom)) return(invisible())
    koppla_loss()
    skrap <<- ny
    stall_in_nedladdningsmapp(ny, mapp)
    lyssnare <<- lyssna_pa_nedladdningar(ny)
    antal_laddningar <<- 0L
    sluta_lyssna <<- tryCatch(
      ny$session$driver$Network$requestWillBeSent(callback_ = function(e) {
        if (ar_sandning(e)) sandande_satser <<- c(sandande_satser, aktuell_sats)
      }),
      error = function(e) NULL
    )
  }
  # Tar emot vantande handelser och skriver upp nya nedladdningar pa det
  # senaste klicket.
  bokfor <- function(sekunder = 0.1) {
    if (is.null(lyssnare)) return(invisible())
    lyssnare$vanta(sekunder)
    nu <- lyssnare$antal(c("inProgress", "completed"))
    if (nu > antal_laddningar && !is.na(aktuellt_klick)) {
      laddningar[aktuellt_klick] <<- laddningar[aktuellt_klick] + nu - antal_laddningar
    }
    antal_laddningar <<- nu
  }
  borja_klick <- function(skrap, nr) {
    koppla(skrap)
    bokfor()
    aktuellt_klick <<- nr
  }

  sond_enkelt_klick <- function(nr, funktion) {
    riktig <- get(funktion, envir = environment(kor_med_sond))
    function(skrap, ...) {
      borja_klick(skrap, nr)
      resultat <- riktig(skrap, ...)
      utforda[nr] <<- TRUE
      invisible(resultat)
    }
  }
  sond_robust <- function(nr) {
    function(skrap, kandidater, ..., timeout_per_kandidat = 5, iframe = NULL,
             varna_om_fallback = TRUE, forsprang = 1) {
      borja_klick(skrap, nr)
      js <- js_jamfor_kandidater(kandidater, iframe)
      # Samma vantan som klicka_robust(), men utan att klicka.
      traff <- hitta_kandidat(
        skrap,
        purrr::map(kandidater, bygg_klick_js_for_kandidat, iframe = iframe, klick = function(el) ""),
        timeout_per_kandidat, forsprang, iframe
      )
      grupper <- integer(length(kandidater))
      if (!is.null(traff)) {
        # Lat ovriga kandidater hinna dyka upp innan de doms ut.
        try(vanta_pa_stabil_dom(skrap, stabil_tid = 1, timeout = 5, iframe = iframe), silent = TRUE)
        grupper <- as.integer(jsonlite::fromJSON(kor_js(skrap, js)))
      }
      registrera_kandidater(nr, grupper)
      facit <- valj_facit(grupper) %||% traff
      if (is.null(facit)) {
        stop(
          "ingen av kandidaterna hittades: ",
          paste(purrr::map_chr(kandidater, beskriv_kandidat), collapse = ", ")
        )
      }
      suppressMessages(klicka_robust(skrap, kandidater[facit], ..., iframe = iframe))
      utforda[nr] <<- TRUE
      invisible(facit)
    }
  }
  registrera_kandidater <- function(nr, grupper) {
    kandidater[[length(kandidater) + 1]] <<- list(klick = nr, grupper = grupper)
  }
  sond_block <- function(nr) {
    function(skrap, trigger, nedladdningsmapp = NULL, ...) {
      koppla(skrap)
      bokfor()
      fore <- sum(laddningar)
      resultat <- tryCatch(
        hamta_nedladdning(skrap, trigger, nedladdningsmapp = mapp, ...),
        error = function(e) e
      )
      bokfor()
      block_ok[nr] <<- !inherits(resultat, "error")
      if (inherits(resultat, "error")) {
        # Filen kan komma forst efter nasta klick - se efter_sats().
        if (sum(laddningar) == fore) soker_fil <<- 3L
        stop(conditionMessage(resultat), call. = FALSE)
      }
      resultat
    }
  }

  # Skriptets egen kod ligger i ett barn till den har miljon, sa namnen har
  # hittas fore paketets.
  masker <- new.env(parent = globalenv())
  purrr::iwalk(info$klick$funktion, function(funktion, nr) {
    assign(
      paste0(funktion, "__", nr),
      if (funktion == "klicka_robust") sond_robust(nr) else sond_enkelt_klick(nr, funktion),
      envir = masker
    )
  })
  purrr::walk(seq_len(nrow(info$block)), function(nr) {
    assign(paste0("hamta_nedladdning__", nr), sond_block(nr), envir = masker)
  })
  riktig_start <- starta_skrapsession
  riktigt_stopp <- stang_skrapsession
  riktig_vantan <- vanta_pa_nedladdningar_klara
  riktig_flera <- hamta_flera_nedladdningar
  list2env(list(
    starta_skrapsession = function(...) {
      ny <- do.call(riktig_start, utils::modifyList(list(...), start_argument))
      koppla(ny)
      ny
    },
    stang_skrapsession = function(skrap) {
      # En fil fran det sista klicket kan droja lite.
      if (!is.na(aktuellt_klick) && laddningar[aktuellt_klick] == 0) bokfor(2)
      koppla_loss()
      riktigt_stopp(skrap)
    },
    hitta_nedladdningsmapp = function() mapp,
    stall_in_nedladdningsmapp = function(skrap, ...) koppla(skrap),
    vanta_pa_nedladdningar_klara = function(...) riktig_vantan(mapp),
    hamta_flera_nedladdningar = function(..., nedladdningsmapp = NULL) {
      riktig_flera(..., nedladdningsmapp = mapp)
    }
  ), envir = masker)

  on.exit({
    if (!is.null(skrap)) {
      oppen <- skrap
      koppla_loss()
      try(riktigt_stopp(oppen), silent = TRUE)
    }
    unlink(mapp, recursive = TRUE)
  }, add = TRUE)

  # Gav ett fil_N-block ingen fil: vanta lite extra efter de narmast
  # foljande klicken, for att se om det ar nagot av dem som ger den.
  efter_sats <- function(typ) {
    if (typ == "annat") soker_fil <<- 0L
    if (typ == "klick" && soker_fil > 0) {
      slut <- Sys.time() + 10
      while (laddningar[aktuellt_klick] == 0 && Sys.time() < slut) bokfor(0.3)
      soker_fil <<- if (laddningar[aktuellt_klick] > 0) 0L else soker_fil - 1L
    }
    bokfor()
  }

  anrop <- rbind(
    info$klick[c("namn_start", "namn_slut", "funktion")],
    info$block[c("namn_start", "namn_slut", "funktion")]
  )
  nummer <- c(seq_len(nrow(info$klick)), seq_len(nrow(info$block)))
  uttryck <- parse(text = ersatt_avsnitt(
    info$text, anrop$namn_start, anrop$namn_slut, paste0(anrop$funktion, "__", nummer)
  ), encoding = "UTF-8")

  message("[testa_skript] Korning ", korning, " ...")
  miljo <- new.env(parent = masker)
  tryCatch(
    purrr::walk(seq_along(uttryck), function(i) {
      aktuell_sats <<- i
      eval(uttryck[[i]], miljo)
      efter_sats(info$satser$typ[i])
    }),
    error = function(e) {
      orsak <- if (inherits(e$parent, "error")) e$parent else e
      stop(
        "Skriptet stannade i korning ", korning, " vid ",
        beskriv_kod(info$satser$line1[aktuell_sats], info$satser$text[aktuell_sats]),
        "\n  Fel: ", conditionMessage(orsak),
        "\n  Inget har andrats i skriptet.",
        call. = FALSE
      )
    }
  )

  i <- sort(unique(sandande_satser))
  i <- i[grepl("klicka_|valj_|textruta_|kryssruta_|hamta_|kor_js", info$satser$text[i])]
  list(
    kandidater = kandidater, laddningar = laddningar, utforda = utforda, block_ok = block_ok,
    sandningar = beskriv_kod(info$satser$line1[i], info$satser$text[i])
  )
}

#' Är en nätverksbegäran data som skickas till sidans egen webbplats? (intern)
#'
#' @param e En `Network.requestWillBeSent`-händelse.
#' @return TRUE/FALSE. Besöksstatistik till andra webbplatser räknas inte.
ar_sandning <- function(e) {
  # De tva sista leden i vardnamnet, utan port.
  webbplats <- function(url) {
    vard <- sub("^[a-z]+://([^/:?#]*).*$", "\\1", tolower(url %||% ""))
    paste(utils::tail(strsplit(vard, ".", fixed = TRUE)[[1]], 2), collapse = ".")
  }
  isTRUE(e$request$method %in% c("POST", "PUT", "PATCH", "DELETE")) &&
    isTRUE(e$type %in% c("Document", "XHR", "Fetch")) &&
    identical(webbplats(e$request$url), webbplats(e$documentURL))
}

#' Vilka klick på översta nivån gav en fil? (intern)
#'
#' @param info Resultatet av las_skript().
#' @param korning Resultatet av kor_med_sond().
#' @return En logisk vektor, ett värde per sats.
klick_med_fil <- function(info, korning) {
  s <- info$satser
  s$typ != "annat" & (
    korning$laddningar[s$klick] > 0 | (s$typ == "block" & korning$block_ok[s$block] %in% TRUE)
  )
}

#' Flytta fil_N-blocken till de klick som faktiskt gav en fil (intern)
#'
#' @param info Resultatet av las_skript().
#' @param korning Resultatet av kor_med_sond().
#' @return En lista med `text` (skriptet) och `noteringar`.
ratta_nedladdningar <- function(info, korning) {
  s <- info$satser
  gav_fil <- klick_med_fil(info, korning)
  klickkod <- function(i) {
    k <- info$klick[s$klick[i], ]
    fore <- sub(".*\n", "", substring(info$text, 1, k$start - 1))
    indrag <- nchar(sub("^(\\s*).*", "\\1", fore))
    gsub(sprintf("\n {0,%d}", indrag), "\n", substring(info$text, k$start, k$slut))
  }
  # Klicket som ett tomt block horde ihop med: det forsta av de direkt
  # foljande vanliga klicken som gav en fil.
  partner_till <- function(i) {
    efter <- seq_len(nrow(s))[-seq_len(i)]
    efter <- efter[cumsum(s$typ[efter] != "klick") == 0]
    efter[gav_fil[efter]][1]
  }

  # Hittades inte ens knappen sager den uteblivna filen inget om blocket, och
  # utan tryCatch() skulle skriptet stanna dar.
  utan_fil <- which(s$typ == "block" & !gav_fil)
  utfort <- korning$utforda[s$klick[utan_fil]]
  ej_utforda <- utan_fil[!utfort]
  tomma <- utan_fil[utfort]
  partner <- purrr::map_int(tomma, partner_till)
  # Tva tomma block fore samma klick: det narmaste blocket flyttas.
  partner[duplicated(partner, fromLast = TRUE)] <- NA
  lases_igen <- is.na(partner) & s$anvands_igen[tomma]
  behalls <- tomma[lases_igen]
  flyttas <- !is.na(partner)
  oinslagna <- setdiff(which(s$typ == "klick" & gav_fil), partner)

  max_nr <- max(0, as.integer(sub("fil_", "", grep("^fil_[0-9]+$", s$namn, value = TRUE))))
  nya_namn <- paste0("fil_", max_nr + seq_along(oinslagna))[seq_along(oinslagna)]
  mapp <- if (any(grepl("^nedladdningsmapp\\s*(<-|=)", s$text))) {
    "nedladdningsmapp"
  } else {
    "hitta_nedladdningsmapp()"
  }

  flyttat_block <- purrr::map2_chr(tomma[flyttas], partner[flyttas], function(b, p) {
    k <- info$klick[s$klick[b], ]
    fore <- substring(info$text, s$start[b], k$start - 1)
    indrag <- strrep(" ", nchar(sub("^(\\s*).*", "\\1", sub(".*\n", "", fore))))
    paste0(fore, gsub("\n", paste0("\n", indrag), klickkod(p)), substring(info$text, k$slut + 1, s$slut[b]))
  })

  i <- c(tomma[!lases_igen], partner[flyttas], oinslagna)
  nytt <- c(
    purrr::map_chr(tomma[!lases_igen], klickkod),
    flyttat_block,
    purrr::map2_chr(purrr::map_chr(oinslagna, klickkod), nya_namn, wrappa_nedladdning, mapp = mapp)
  )
  granser <- purrr::map(i, function(j) med_genererad_kommentar(info$text, s$start[j], s$slut[j], s$typ[j]))

  rad <- function(j) s$line1[j]
  visat_namn <- function(j) ifelse(nzchar(s$namn[j]), s$namn[j], "Blocket")
  list(
    text = ersatt_avsnitt(
      info$text, purrr::map_dbl(granser, 1), purrr::map_dbl(granser, 2), nytt
    ),
    noteringar = c(
      sprintf(
        "%s (rad %d) flyttades till klicket pa rad %d, som ar det som ger filen.",
        visat_namn(tomma[flyttas]), rad(tomma[flyttas]), rad(partner[flyttas])
      ),
      sprintf(
        "%s (rad %d) gav ingen fil och ar nu ett vanligt klick.",
        visat_namn(tomma[!flyttas & !lases_igen]), rad(tomma[!flyttas & !lases_igen])
      ),
      sprintf(
        "%s (rad %d) gav ingen fil, men anvands langre ner i skriptet och ar darfor kvar.",
        visat_namn(behalls), rad(behalls)
      ),
      sprintf(
        "%s (rad %d) ar oforandrat: klicket hittade inget element. Kontrollera det for hand.",
        visat_namn(ej_utforda), rad(ej_utforda)
      ),
      sprintf("Klicket pa rad %d gav en fil och sparas nu som %s.", rad(oinslagna), nya_namn)
    )
  )
}

#' Utöka ett avsnitt med inspelningens kommentar om nedladdningen (intern)
#'
#' Kommentarerna ber användaren kontrollera det som testet nu har
#' kontrollerat. Egna kommentarer rörs inte.
#'
#' @param text Skriptet.
#' @param start,slut Satsens positioner.
#' @param typ `"block"` eller `"klick"`.
#' @return `c(start, slut)`.
med_genererad_kommentar <- function(text, start, slut, typ) {
  if (typ == "block") {
    fore <- regexpr("(^|(?<=\n))# OBS: detta klick [^\n]*\n(#[^\n]*\n)*$", substring(text, 1, start - 1), perl = TRUE)
    if (fore > 0) start <- as.integer(fore)
    efter <- regexpr("^[ \t]*# OBS: satt monster[^\n]*", substring(text, slut + 1))
  } else {
    efter <- regexpr(
      "^\n# OBS: (klickets text/|klicket startade)[^\n]*(\n#[^\n]*?)*?se \\?hamta_nedladdning\\.",
      substring(text, slut + 1), perl = TRUE
    )
  }
  if (efter > 0) slut <- slut + attr(efter, "match.length")
  c(start, slut)
}

#' Ta bort kandidater som inte fungerade i testet (intern)
#'
#' @param info Resultatet av las_skript().
#' @param observationer `kandidater` från en eller flera kor_med_sond().
#' @return En lista med `text` (skriptet) och `noteringar`.
trimma_kandidater <- function(info, observationer) {
  andringar <- purrr::map(seq_len(nrow(info$klick)), function(nr) {
    delar <- info$kandidater[[nr]]
    grupper <- purrr::map(purrr::keep(observationer, function(o) o$klick == nr), "grupper")
    if (is.null(delar) || length(grupper) == 0 || any(lengths(grupper) != nrow(delar))) return(NULL)

    ratt <- purrr::reduce(purrr::map(grupper, function(g) g %in% valj_facit(g)), `&`)
    rad <- info$klick$rad[nr]
    if (all(ratt)) return(NULL)
    if (!any(ratt)) {
      return(list(notering = sprintf(
        "Rad %d: ingen kandidat fungerade i alla korningar, sa alla ar kvar. Leta garna upp en stabilare identifierare.",
        rad
      )))
    }

    kvar <- which(ratt)
    # Varje del tar med sig det som star fram till nasta (komma, kommentar),
    # utom den sista som behalls.
    till <- c(delar$start[-1] - 1, delar$slut[nrow(delar)])[kvar]
    till[length(till)] <- delar$slut[max(kvar)]
    fel_element <- purrr::reduce(
      purrr::map(grupper, function(g) g > 0 & !g %in% valj_facit(g)), `|`
    )
    bort <- which(!ratt)
    list(
      start = delar$start[1], slut = delar$slut[nrow(delar)],
      nytt = paste(utdrag(info$text, delar$start[kvar], till), collapse = ""),
      notering = sprintf(
        "Rad %d: tog bort %s (%s).", rad,
        gsub("\\s+", " ", utdrag(info$text, delar$start[bort], delar$slut[bort])),
        ifelse(fel_element[bort], "hittade ett annat element", "hittades inte i alla korningar")
      )
    )
  })
  andringar <- purrr::compact(andringar)
  ersatts <- purrr::keep(andringar, function(a) !is.null(a$nytt))
  list(
    text = ersatt_avsnitt(
      info$text, purrr::map_dbl(ersatts, "start"), purrr::map_dbl(ersatts, "slut"),
      purrr::map_chr(ersatts, "nytt")
    ),
    noteringar = unlist(purrr::map(andringar, "notering"))
  )
}
