# Inloggningsuppgifter fran keyring: tva funktioner som inspelade skript
# anropar, och fragorna som inspelningsgadgeten staller nar den ar klar.

#' Hämta användarnamn eller lösenord från keyring
#'
#' Läser en post i datorns nyckelring via paketet keyring, så att
#' inloggningsuppgifter inte behöver stå i skriptet. En post består av en
#' tjänst, ett användarnamn och ett lösenord. Inspelade skript använder
#' funktionerna om du väljer en post när inspelningen är klar.
#'
#' Skapa en post med `keyring::key_set("tjänst", "användarnamn")`, som
#' frågar efter lösenordet i en dold ruta.
#'
#' Saknas posten, eller paketet keyring, läses uppgifterna istället från
#' miljövariabler (för tjänsten `"exempel"`: `EXEMPEL_ANVANDARE` och
#' `EXEMPEL_LOSENORD`). Finns inte de heller får du skriva in uppgifterna, se
#' [hamta_losenord()]. Samma skript fungerar därför även för den som inte
#' använder keyring.
#'
#' @param service Tjänstens namn i keyring.
#' @param anvandare Användarnamnet. Behövs bara om tjänsten har flera
#'   användare.
#'
#' @return Användarnamnet respektive lösenordet (osynligt). Fel om tjänsten
#'   har flera användare och ingen är angiven, eller om uppgiften saknas
#'   och inte går att fråga efter.
#'
#' @examples
#' \dontrun{
#' textruta_inmatning(skrap, "#namn", hamta_keyring_anvandare("exempel"))
#' textruta_inmatning(skrap, "#losenord", hamta_keyring_losenord("exempel"))
#' }
#' @name hamta_keyring
NULL

#' @rdname hamta_keyring
#' @export
hamta_keyring_anvandare <- function(service) {
  anvandare <- keyring_anvandare(service)
  if (length(anvandare) > 1) {
    stop(
      "Tjansten \"", service, "\" har flera anvandare i keyring: ",
      paste(anvandare, collapse = ", "), ". Ange vilken som ska anvandas."
    )
  }
  if (length(anvandare) == 0) return(hamta_anvandare(variabelnamn(service, "ANVANDARE")))
  invisible(anvandare)
}

#' @rdname hamta_keyring
#' @export
hamta_keyring_losenord <- function(service, anvandare = NULL) {
  finns <- keyring_anvandare(service)
  if (is.null(anvandare) && length(finns) > 0) anvandare <- hamta_keyring_anvandare(service)
  if (!is.null(anvandare) && anvandare %in% finns) {
    return(invisible(keyring::key_get(service, anvandare)))
  }
  hamta_losenord(variabelnamn(c(service, anvandare), "LOSENORD"))
}

#' Användarnamnen som finns för en tjänst i keyring (intern)
#'
#' @param service Tjänstens namn.
#' @return En teckenvektor, tom om tjänsten eller keyring saknas.
keyring_anvandare <- function(service) {
  if (!har_keyring()) return(character())
  poster <- tryCatch(keyring_poster(), error = function(e) {
    message("Keyring gick inte att läsa: ", conditionMessage(e))
    NULL
  })
  unique(poster$username[poster$service == service])
}

#' Alla poster i keyring, utan lösenord (intern)
#'
#' @return En data frame med `service` och `username`.
keyring_poster <- function() {
  keyring::key_list()[c("service", "username")]
}

#' Hitta inloggningar i en inspelning (intern)
#'
#' Användarnamnet antas vara det textfält som fylldes i närmast före
#' lösenordet.
#'
#' @param handelser Tibblen från inspelningen.
#' @return En lista med en post per inloggning: `losenord` och `anvandare`,
#'   radnummer i `handelser` (`anvandare` tom om inget fält hittades).
hitta_inloggningar <- function(handelser) {
  andring <- handelser$hantelse == "change" & handelser$tag %in% "input"
  losenord <- which(andring & handelser$typ %in% "password")
  textfalt <- textfalt_rader(handelser)
  # Samma falt kan ha fyllts i flera ganger.
  falt <- falt_nyckel(handelser)

  anvandare <- purrr::map_chr(losenord, function(i) {
    narmast <- utils::tail(textfalt[textfalt < i], 1)
    if (length(narmast) == 0) "" else falt[narmast]
  })
  purrr::map(unique(anvandare), function(f) {
    list(losenord = losenord[anvandare == f], anvandare = textfalt[falt[textfalt] == f])
  })
}

#' Rader i en inspelning där ett vanligt textfält fylldes i (intern)
#'
#' @param handelser Tibblen från inspelningen.
#' @return Radnummer.
textfalt_rader <- function(handelser) {
  which(
    handelser$hantelse == "change" & handelser$tag %in% "input" &
      handelser$typ %in% c("text", "email", "tel", "number") &
      !is.na(handelser$varde) & nzchar(handelser$varde)
  )
}

#' En nyckel som är lika för händelser i samma fält (intern)
#'
#' @param handelser Tibblen från inspelningen.
#' @return En teckenvektor, ett värde per rad.
falt_nyckel <- function(handelser) {
  paste(handelser$iframe, handelser$id, handelser$sokvag, handelser$etikett)
}

#' Erbjud att hämta inspelade inloggningar från keyring (intern)
#'
#' @param handelser Tibblen från inspelningen.
#' @param url Webbplatsens adress, eller NULL.
#' @return `handelser`, med kolumnen `varde_kod` (koden som ersätter det
#'   inskrivna värdet) om användaren valde en post. Oförändrad om skriptet
#'   inte loggar in, keyring inte går att använda eller frågorna avbryts.
erbjud_keyring <- function(handelser, url = NULL) {
  if (!interaktiv()) return(handelser)
  inloggningar <- hitta_inloggningar(handelser)
  if (length(inloggningar) == 0) return(handelser)

  utan_keyring <- function(orsak) {
    message("\nInloggningen lämnas som den är: ", orsak)
    handelser
  }
  tryCatch(
    {
      if (!har_keyring()) {
        val <- fraga_val(
          paste0(
            "Skriptet loggar in", pa_webbplats(url),
            ". Hur ska skriptet få uppgifterna?"
          ),
          c("Fråga efter dem när skriptet körs", "Från keyring (paketet installeras nu)"),
          nej = "Skriv användarnamnet i skriptet, och fråga bara efter lösenordet"
        )
        if (val == 0) return(handelser)
        if (val == 1) return(purrr::reduce(inloggningar, fraga_vid_korning, url = url, .init = handelser))
        installera_keyring()
      }
      purrr::reduce(inloggningar, valj_keyring_post, url = url, .init = handelser)
    },
    error = function(e) utan_keyring(conditionMessage(e)),
    interrupt = function(e) utan_keyring("du avbröt frågorna.")
  )
}

#' `" på exempel"`, eller NULL om adressen är okänd (intern)
#'
#' @param url Webbplatsens adress, eller NULL.
pa_webbplats <- function(url) {
  webbplats <- webbplats_namn(url)
  if (nzchar(webbplats)) paste0(" på ", webbplats)
}

#' Installera keyring efter användarens val (intern)
#'
#' @return Inget. Fel om installationen misslyckades.
installera_keyring <- function() {
  utils::install.packages("keyring")
  if (!har_keyring()) stop("keyring gick inte att installera.")
}

#' Låt skriptet fråga efter användarnamnet när det körs (intern)
#'
#' Lösenordet får redan hamta_losenord() av generera_rad().
#'
#' @param handelser,inloggning,url Se valj_keyring_post().
#' @return `handelser` med `varde_kod` ifylld för användarnamnet.
fraga_vid_korning <- function(handelser, inloggning, url = NULL) {
  if (!"varde_kod" %in% names(handelser)) handelser$varde_kod <- NA_character_
  handelser$varde_kod[inloggning$anvandare] <- sprintf(
    'hamta_anvandare("%s")', variabelnamn(webbplats_namn(url), "ANVANDARE")
  )
  handelser
}

#' Låt användaren välja keyring-post för en inloggning (intern)
#'
#' @param handelser Tibblen från inspelningen.
#' @param inloggning En post från hitta_inloggningar().
#' @param url Webbplatsens adress, eller NULL.
#' @return `handelser`, eventuellt med `varde_kod` ifylld.
valj_keyring_post <- function(handelser, inloggning, url = NULL) {
  webbplats <- webbplats_namn(url)
  inskrivet <- utils::tail(handelser$varde[inloggning$anvandare], 1)

  poster <- unique(keyring_poster())
  # Poster som heter som webbplatsen forst.
  traff <- nzchar(webbplats) & grepl(webbplats, tolower(poster$service), fixed = TRUE)
  poster <- poster[order(!traff, tolower(poster$service), tolower(poster$username)), ]

  val <- fraga_val(
    paste0(
      "Skriptet loggar in", pa_webbplats(url),
      ". Hämta uppgifterna från keyring?"
    ),
    c(
      sprintf("%s (användare: %s)", poster$service, poster$username),
      "Spara en ny post"
    ),
    nej = "Nej, låt skriptet vara"
  )
  if (val == 0) return(handelser)

  post <- if (val <= nrow(poster)) {
    as.list(poster[val, ])
  } else {
    skapa_keyring_post(poster, service = webbplats, anvandare = inskrivet)
  }
  if (is.null(post)) return(handelser)

  rader_anvandare <- valj_anvandarfalt(handelser, inloggning$anvandare, post$username)
  # Har tjansten en enda anvandare behover namnet inte sta i skriptet.
  ensam <- sum(keyring_poster()$service == post$service) == 1
  kod <- function(x) encodeString(x, quote = "\"")

  if (!"varde_kod" %in% names(handelser)) handelser$varde_kod <- NA_character_
  handelser$varde_kod[rader_anvandare] <- if (ensam) {
    sprintf("hamta_keyring_anvandare(%s)", kod(post$service))
  } else {
    kod(post$username)
  }
  handelser$varde_kod[inloggning$losenord] <- if (ensam) {
    sprintf("hamta_keyring_losenord(%s)", kod(post$service))
  } else {
    sprintf("hamta_keyring_losenord(%s, %s)", kod(post$service), kod(post$username))
  }
  handelser
}

#' Avgör vilket fält användarnamnet skrevs i (intern)
#'
#' Frågar bara om det inskrivna värdet skiljer sig från postens
#' användarnamn.
#'
#' @param handelser Tibblen från inspelningen.
#' @param gissning Radnummer för det troliga fältet.
#' @param anvandare Användarnamnet i den valda posten.
#' @return Radnummer för fältet, tomt om inget ska ersättas.
valj_anvandarfalt <- function(handelser, gissning, anvandare) {
  if (length(gissning) > 0 &&
      identical(tolower(utils::tail(handelser$varde[gissning], 1)), tolower(anvandare))) {
    return(gissning)
  }
  textfalt <- textfalt_rader(handelser)
  if (length(textfalt) == 0) return(integer())

  # Det senaste vardet per falt, gissningen forst.
  falt <- falt_nyckel(handelser)[textfalt]
  sista <- textfalt[!duplicated(falt, fromLast = TRUE)]
  sista <- sista[order(!sista %in% gissning)]
  namn <- purrr::map_chr(sista, function(i) {
    kandidater <- unlist(handelser[i, c("etikett", "namn", "id", "sokvag")])
    kandidater <- kandidater[!is.na(kandidater) & nzchar(kandidater)]
    if (length(kandidater) == 0) "okänt fält" else kandidater[[1]]
  })
  val <- fraga_val(
    "Vilket fält är användarnamnet?",
    sprintf("%s (du skrev: %s)", namn, handelser$varde[sista]),
    nej = "Inget av dem"
  )
  if (val == 0) return(integer())
  textfalt[falt == falt_nyckel(handelser)[sista[val]]]
}

#' Fråga efter uppgifter och spara en ny post i keyring (intern)
#'
#' @param poster Befintliga poster.
#' @param service,anvandare Förslag som används om svaret lämnas tomt.
#' @return En lista med `service` och `username`, eller NULL om inget
#'   sparades.
skapa_keyring_post <- function(poster, service = "", anvandare = "") {
  fraga_med_forslag <- function(fraga, forslag) {
    har_forslag <- length(forslag) == 1 && !is.na(forslag) && nzchar(forslag)
    svar <- trimws(fraga_text(paste0(
      fraga, if (har_forslag) paste0(" [Enter = ", forslag, "]"), ": "
    )))
    if (nzchar(svar) || !har_forslag) svar else forslag
  }
  service <- fraga_med_forslag("Tjänst", service)
  anvandare <- fraga_med_forslag("Användarnamn", anvandare)
  if (!nzchar(service) || !nzchar(anvandare)) {
    message("Tjänst och användarnamn behövs. Ingen post sparades.")
    return(NULL)
  }
  finns <- any(poster$service == service & poster$username == anvandare)
  if (finns && !fraga_ja_nej("Posten finns redan. Vill du skriva över lösenordet?")) {
    return(list(service = service, username = anvandare))
  }
  losenord <- fraga_losenord(paste0("Lösenord för ", anvandare, ": "))
  if (is.null(losenord) || !nzchar(losenord)) {
    message("Inget lösenord angavs. Ingen post sparades.")
    return(NULL)
  }
  keyring::key_set_with_value(service, anvandare, losenord)
  list(service = service, username = anvandare)
}

#' Fråga användaren i konsolen (intern)
#'
#' Egna funktioner så att testerna kan ersätta svaren.
#'
#' @param rubrik,fraga Texten som visas.
#' @param alternativ Valen, som numreras från 1.
#' @param nej Texten för val 0.
#' @return `fraga_val()`: det valda numret, 0 för nej. `fraga_text()`:
#'   svaret som text. `interaktiv()` och `har_keyring()`: TRUE/FALSE.
fraga_val <- function(rubrik, alternativ, nej) {
  message(
    "\n", rubrik, "\n",
    paste0("  ", c(seq_along(alternativ), 0), ": ", c(alternativ, nej), collapse = "\n")
  )
  repeat {
    svar <- suppressWarnings(as.integer(trimws(fraga_text("Val: "))))
    if (svar %in% c(0L, seq_along(alternativ))) return(svar)
    message("Skriv ett tal mellan 0 och ", length(alternativ), ".")
  }
}

# Se fraga_val().
fraga_text <- function(fraga) readline(fraga)

# Se fraga_val().
interaktiv <- function() interactive()

# Se fraga_val().
har_keyring <- function() rlang::is_installed("keyring")
