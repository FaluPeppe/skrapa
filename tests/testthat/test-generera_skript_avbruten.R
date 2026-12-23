knapp_klick <- function(id, ...) {
  falt <- list(
    hantelse = "click", tid = 0, tag = "button", id = id, id_antal = 1,
    id_antal_synligt = 1, klass = NA_character_, text = NA_character_,
    namn = NA_character_, typ = NA_character_, varde = NA_character_,
    vald_text = NA_character_, iframe = NA_character_, sokvag = NA_character_,
    text_antal = NA_real_, klass_text_antal = NA_real_,
    variant_klass = NA_character_, text_variant_antal = NA_real_,
    aria_label = NA_character_, aria_label_antal = NA_real_,
    etikett = NA_character_, etikett_antal = NA_real_, title = NA_character_,
    title_antal = NA_real_, href = NA_character_, nedladdning = TRUE,
    markerad = NA, nedladdning_bekraftad = NA, nedladdning_guid = NA_character_
  )
  tibble::as_tibble(utils::modifyList(falt, list(...)))
}

test_that("ett klick vars nedladdning avbrots ger inget fil_N-block, men en kommentar", {
  kod <- generera_skript(dplyr::bind_rows(
    knapp_klick("avbruten", nedladdning_guid = "g1"),
    knapp_klick("klar", nedladdning_bekraftad = TRUE, nedladdning_guid = "g2")
  ))

  expect_identical(lengths(regmatches(kod, gregexpr("fil_[0-9]+ <- tryCatch", kod))), 1L)
  expect_match(kod, "klicka_via_id(skrap, '#avbruten')\n# OBS: klicket startade", fixed = TRUE)
  expect_no_error(parse(text = kod))
})

test_that("generera_skript fungerar utan nedladdning_guid-kolumnen", {
  df <- knapp_klick("klar", nedladdning_bekraftad = TRUE)
  df$nedladdning_guid <- NULL
  expect_match(generera_skript(df), "fil_1 <- tryCatch", fixed = TRUE)

  df$nedladdning_bekraftad <- NA
  expect_no_match(generera_skript(df), "fil_1 <- tryCatch", fixed = TRUE)
})

test_that("en sokvag som bara ar elementets id ger ingen dubblett", {
  kod <- function(...) generera_skript(knapp_klick(..., nedladdning = FALSE))
  ensam <- kod("visa", sokvag = "#visa")
  expect_match(ensam, "klicka_via_id(skrap, '#visa')", fixed = TRUE)
  expect_no_match(ensam, "klicka_robust(skrap, list(\n", fixed = TRUE)

  med_text <- kod("visa", text = "Visa", text_antal = 1, sokvag = "#visa")
  expect_length(gregexpr("'#visa'", med_text, fixed = TRUE)[[1]], 1)
  expect_match(med_text, 'text = "Visa"', fixed = TRUE)
})
