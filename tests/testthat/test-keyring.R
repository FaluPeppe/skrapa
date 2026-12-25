rad <- function(typ, varde, id, hantelse = "change", tag = "input", ...) {
  falt <- list(
    hantelse = hantelse, tid = 0, tag = tag, id = id, id_antal = 1,
    id_antal_synligt = 1, klass = NA_character_, text = NA_character_,
    namn = NA_character_, typ = typ, varde = varde, vald_text = NA_character_,
    iframe = NA_character_, sokvag = paste0("#", id), text_antal = NA_real_,
    klass_text_antal = NA_real_, variant_klass = NA_character_,
    text_variant_antal = NA_real_, aria_label = NA_character_,
    aria_label_antal = NA_real_, etikett = NA_character_, etikett_antal = NA_real_,
    title = NA_character_, title_antal = NA_real_, href = NA_character_,
    nedladdning = FALSE, markerad = NA
  )
  tibble::as_tibble(utils::modifyList(falt, list(...)))
}
login <- function(anvandare = "anna") {
  dplyr::bind_rows(
    rad("text", "soktext", "sok"),
    rad("text", "ana", "namn"),
    rad("text", anvandare, "namn"),
    rad("password", NA_character_, "pw"),
    rad("submit", NA_character_, "ok", hantelse = "click", tag = "button"),
    rad("text", "efter", "filter")
  )
}
poster <- function(...) {
  p <- c(...)
  data.frame(service = names(p), username = unname(p))
}
# Kor fragorna med givna svar. `lager` ar keyring, och kan andras.
fraga <- function(handelser, svar, lager, url = "https://www.exempel.se/") {
  given <- 0
  local_mocked_bindings(
    interaktiv = function() TRUE,
    keyring_poster = function() lager,
    fraga_text = function(fraga) {
      given <<- given + 1
      if (given > length(svar)) stop("ovantad fraga: ", fraga)
      svar[given]
    },
    har_keyring = function() TRUE
  )
  ut <- suppressMessages(erbjud_keyring(handelser, url))
  expect_equal(given, length(svar))
  ut
}

test_that("anvandarnamnet ar textfaltet narmast fore losenordet", {
  expect_identical(hitta_inloggningar(login()), list(list(losenord = 4L, anvandare = 2:3)))
  expect_identical(hitta_inloggningar(login()[4, ]), list(list(losenord = 1L, anvandare = integer())))
  expect_length(hitta_inloggningar(login()[1:3, ]), 0)
  expect_length(hitta_inloggningar(dplyr::bind_rows(login(), rad("email", "b", "epost"), rad("password", NA, "pw2"))), 2)
})

test_that("en vald post ersatter bade anvandarnamn och losenord", {
  ut <- fraga(login(), "1", poster(annan = "x", exempel = "Anna"))
  skript <- generera_skript(ut)
  expect_match(skript, '"#namn", hamta_keyring_anvandare("exempel"))', fixed = TRUE)
  expect_match(skript, '"#pw", hamta_keyring_losenord("exempel"))', fixed = TRUE)
  expect_no_match(skript, "\"anna\"|\"ana\"|_LOSENORD=")
  expect_match(skript, '"#sok", "soktext"', fixed = TRUE)
  expect_match(skript, '"#filter", "efter"', fixed = TRUE)
  expect_no_error(parse(text = skript))
})

test_that("har tjansten flera anvandare skrivs den valda ut", {
  skript <- generera_skript(fraga(login(), "2", poster(exempel = "a", exempel = "anna")))
  expect_match(skript, '"#namn", "anna")', fixed = TRUE)
  expect_match(skript, 'hamta_keyring_losenord("exempel", "anna")', fixed = TRUE)
})

test_that("nej, avbrott och fel lamnar inspelningen orord", {
  lager <- poster(exempel = "anna")
  expect_identical(fraga(login(), "0", lager), login())
  # Fragan stalls om vid ogiltigt svar.
  expect_identical(fraga(login(), c("x", "9", "", "0"), lager), login())
  # Inget losenord inspelat: inga fragor.
  expect_identical(fraga(login()[1:3, ], character(), lager), login()[1:3, ])
  # Slut pa svar ger ett fel mitt i fragorna.
  local_mocked_bindings(
    interaktiv = function() TRUE, har_keyring = function() TRUE,
    keyring_poster = function() stop("last")
  )
  expect_message(ut <- erbjud_keyring(login()), "last")
  expect_identical(ut, login())
})

test_that("stammer inte anvandarnamnet far man valja falt", {
  lager <- poster(exempel = "bertil")
  # Gissningen star forst.
  ut <- fraga(login(), c("1", "1"), lager)
  expect_identical(which(!is.na(ut$varde_kod)), 2:4)
  ut <- fraga(login(), c("1", "2"), lager)
  expect_identical(which(!is.na(ut$varde_kod)), c(1L, 4L))
  ut <- fraga(login(), c("1", "0"), lager)
  expect_identical(which(!is.na(ut$varde_kod)), 4L)
})

test_that("en ny post sparas, men skriver inte over utan lov", {
  skip_if_not_installed("keyring")
  sparat <- list()
  svar <- character()
  local_mocked_bindings(
    fraga_text = function(fraga) { s <- svar[1]; svar <<- svar[-1]; s },
    fraga_losenord = function(fraga) "nytt",
    fraga_ja_nej = function(fraga) FALSE
  )
  local_mocked_bindings(
    key_set_with_value = function(service, username, password, ...) {
      sparat[[length(sparat) + 1]] <<- c(service, username, password)
    },
    .package = "keyring"
  )
  svar <- c("", "")
  post <- skapa_keyring_post(poster(annan = "x"), "exempel", "anna")
  expect_identical(post, list(service = "exempel", username = "anna"))
  expect_identical(sparat, list(c("exempel", "anna", "nytt")))

  svar <- c("annan", "x")
  expect_identical(skapa_keyring_post(poster(annan = "x"))$service, "annan")
  expect_length(sparat, 1)

  svar <- c("", "")
  expect_message(expect_null(skapa_keyring_post(poster(annan = "x"))), "Ingen post sparades")
})

test_that("hamta_keyring_* laser ratt post", {
  skip_if_not_installed("keyring")
  local_mocked_bindings(keyring_poster = function() poster(en = "a", tva = "a", tva = "b"))
  local_mocked_bindings(key_get = function(service, username, ...) paste(service, username), .package = "keyring")

  expect_identical(hamta_keyring_anvandare("en"), "a")
  expect_identical(hamta_keyring_losenord("en"), "en a")
  expect_identical(hamta_keyring_losenord("tva", "b"), "tva b")
  expect_invisible(hamta_keyring_losenord("en"))
  expect_error(hamta_keyring_losenord("tva"), "flera anvandare")
})

test_that("utan keyring eller post anvands miljovariabler, och annars fragas anvandaren", {
  namn <- c("SVENSKA_LAG_ANVANDARE", "SVENSKA_LAG_LOSENORD", "SVENSKA_LAG_BO_LOSENORD")
  on.exit({
    Sys.unsetenv(namn)
    suppressWarnings(rm(list = namn, envir = losenord_minne))
  })
  prova <- function() c(hamta_keyring_anvandare("svenska_lag"), hamta_keyring_losenord("svenska_lag"))
  kan_svara <- FALSE
  installerat <- FALSE
  local_mocked_bindings(
    har_keyring = function() installerat,
    keyring_poster = function() poster(annan = "x"),
    fraga_anvandare = function(fraga) if (kan_svara) "anna",
    fraga_losenord = function(fraga) if (kan_svara) paste("svar", fraga)
  )
  expect_error(prova(), "SVENSKA_LAG_ANVANDARE=")
  Sys.setenv(SVENSKA_LAG_ANVANDARE = "env", SVENSKA_LAG_LOSENORD = "hemligt")
  expect_identical(prova(), c("env", "hemligt"))
  Sys.unsetenv(namn)

  # Paketet finns, men inte posten.
  installerat <- TRUE
  kan_svara <- TRUE
  expect_identical(prova(), c("anna", "svar Lösenord (SVENSKA_LAG_LOSENORD): "))
  kan_svara <- FALSE
  expect_identical(prova()[1], "anna")
  expect_error(hamta_keyring_losenord("svenska_lag", "bo"), "SVENSKA_LAG_BO_LOSENORD=")

  local_mocked_bindings(keyring_poster = function() stop("last"))
  expect_message(prova(), "gick inte att läsa: last")
})

test_that("utan keyring kan skriptet fraga vid korning, eller sa installeras paketet", {
  installerat <- FALSE
  svar <- "1"
  local_mocked_bindings(
    interaktiv = function() TRUE,
    har_keyring = function() installerat,
    installera_keyring = function() installerat <<- TRUE,
    keyring_poster = function() poster(exempel = "anna"),
    fraga_text = function(fraga) { s <- svar[1]; svar <<- svar[-1]; s }
  )
  kor <- function() suppressMessages(erbjud_keyring(login(), "https://exempel.se"))

  skript <- generera_skript(kor(), url = "https://exempel.se")
  expect_match(skript, '"#namn", hamta_anvandare("EXEMPEL_ANVANDARE"))', fixed = TRUE)
  expect_match(skript, '"#pw", hamta_losenord("EXEMPEL_LOSENORD"))', fixed = TRUE)
  expect_match(skript, "#   EXEMPEL_ANVANDARE=", fixed = TRUE)
  expect_no_match(skript, "keyring|\"anna\"")

  svar <- "0"
  expect_identical(kor(), login())

  svar <- c("2", "1")
  skript <- generera_skript(kor())
  expect_match(skript, 'hamta_keyring_losenord("exempel")', fixed = TRUE)
  expect_true(installerat)
})
