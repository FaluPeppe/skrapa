handelse <- function(...) {
  falt <- list(
    hantelse = "change", tid = 0, tag = "input", id = "login", id_antal = 1,
    id_antal_synligt = 1, klass = NA_character_, text = NA_character_,
    typ = "password", varde = "hemligt123", vald_text = NA_character_,
    iframe = NA_character_, sokvag = NA_character_, text_antal = NA_real_,
    klass_text_antal = NA_real_, variant_klass = NA_character_,
    text_variant_antal = NA_real_, aria_label = NA_character_,
    aria_label_antal = NA_real_, etikett = NA_character_, etikett_antal = NA_real_,
    title = NA_character_, title_antal = NA_real_, href = NA_character_,
    nedladdning = FALSE, markerad = NA
  )
  tibble::as_tibble(utils::modifyList(falt, list(...)))
}

test_that("losenord skrivs aldrig ut, oavsett hur faltet hittas", {
  alla <- list(
    handelse(),
    handelse(id = NA_character_, etikett = "Lösenord", etikett_antal = 1),
    handelse(id = NA_character_, sokvag = "#f > input:nth-of-type(2)"),
    handelse(id = NA_character_)
  )
  kod <- purrr::map_chr(alla, generera_rad)
  expect_no_match(kod, "hemligt123", fixed = TRUE)
  expect_match(kod, 'hamta_losenord("SKRAPA_LOSENORD")', fixed = TRUE)
  expect_identical(kod[1], 'textruta_inmatning(skrap, "#login", hamta_losenord("SKRAPA_LOSENORD"))')

  skript <- generera_skript(handelse(), url = "https://www.exempel.se/logga-in")
  expect_match(skript, 'hamta_losenord("EXEMPEL_LOSENORD")', fixed = TRUE)
  expect_match(skript, "#   EXEMPEL_LOSENORD=", fixed = TRUE)
  expect_no_error(parse(text = skript))
})

test_that("vanliga textfalt fungerar som forut", {
  expect_identical(
    generera_rad(handelse(typ = "text", varde = "peter")),
    'textruta_inmatning(skrap, "#login", "peter")'
  )
  expect_no_match(generera_skript(handelse(typ = NA_character_, varde = "x")), "_LOSENORD=")
})

test_that("ett klick pa en listruta hoppas over, men valet behalls", {
  expect_identical(generera_rad(handelse(hantelse = "click", tag = "select", typ = "select-one")), NA_character_)
  expect_identical(
    generera_rad(handelse(tag = "select", id = "ar", typ = "select-one", vald_text = "2027")),
    'valj_i_lista(skrap, "#ar", "2027")'
  )
})

test_that("losenord_namn_for ger ett giltigt variabelnamn", {
  namn <- purrr::map_chr(
    list("https://www.scb.se/a.b", "https://min-sida.se:8080", "http://localhost:80/", "http://127.0.0.1:1/", NULL),
    losenord_namn_for
  )
  expect_identical(namn, c("SCB", "MIN_SIDA", "LOCALHOST", "SKRAPA", "SKRAPA") |> paste0("_LOSENORD"))
})

test_that("hamta_losenord laser miljovariabeln, fragar annars en gang och minns svaret", {
  namn <- "SKRAPA_TEST_LOSENORD"
  on.exit({
    Sys.unsetenv(namn)
    suppressWarnings(rm(list = namn, envir = losenord_minne))
  })
  antal <- 0
  svar <- NULL
  local_mocked_bindings(fraga_losenord = function(fraga) { antal <<- antal + 1; svar })

  expect_error(hamta_losenord(namn), "SKRAPA_TEST_LOSENORD=")
  svar <- "a"
  expect_identical(hamta_losenord(namn), "a")
  svar <- "b"
  expect_identical(hamta_losenord(namn), "a")
  expect_identical(antal, 2)
  expect_identical(hamta_losenord(namn, fraga_igen = TRUE), "b")
  do.call(Sys.setenv, stats::setNames(list("c"), namn))
  expect_identical(hamta_losenord(namn), "c")
  expect_invisible(hamta_losenord(namn))
})
