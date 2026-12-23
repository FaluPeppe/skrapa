klick2 <- function(tid_s, nedladdning = FALSE) {
  tibble::tibble(
    hantelse = "click",
    tid = tid_s * 1000,
    nedladdning = nedladdning,
    nedladdning_bekraftad = NA
  )
}

tom_nedladdningar <- function() {
  tibble::tibble(
    guid = character(), start_ms = double(), filnamn = character(), status = character()
  )
}

start_handelse <- function(guid, tid_s, filnamn = NA_character_) {
  list(typ = "start", guid = guid, filnamn = filnamn, status = NA_character_, ms = tid_s * 1000)
}

progress_handelse <- function(guid, tid_s, status) {
  list(typ = "progress", guid = guid, filnamn = NA_character_, status = status, ms = tid_s * 1000)
}

test_that("tva guid i samma tick ger tva krediter", {
  handelser <- dplyr::bind_rows(klick2(0, TRUE), klick2(0.3, TRUE))
  ko <- list(start_handelse("g1", 1), start_handelse("g2", 1.1))

  resultat <- bearbeta_nedladdningshandelser(ko, handelser, tom_nedladdningar())

  expect_identical(resultat$handelser$nedladdning_bekraftad, c(TRUE, TRUE))
  expect_identical(sort(resultat$nedladdningar$guid), c("g1", "g2"))
})

test_that("samma guid tva ganger ger bara en kredit", {
  handelser <- dplyr::bind_rows(klick2(0, TRUE), klick2(10, TRUE))
  ko <- list(start_handelse("g1", 1), start_handelse("g1", 2))

  resultat <- bearbeta_nedladdningshandelser(ko, handelser, tom_nedladdningar())

  expect_identical(resultat$handelser$nedladdning_bekraftad, c(TRUE, NA))
  expect_identical(nrow(resultat$nedladdningar), 1L)
})

test_that("progress utan foregaende start ger ingen kredit och kastar inget fel", {
  handelser <- klick2(0, TRUE)
  ko <- list(progress_handelse("okant-guid", 1, "completed"))

  resultat <- bearbeta_nedladdningshandelser(ko, handelser, tom_nedladdningar())

  expect_identical(resultat$handelser$nedladdning_bekraftad, NA)
  expect_identical(nrow(resultat$nedladdningar), 0L)
})

test_that("progress uppdaterar status for ett kant guid, utan att andra krediten", {
  handelser <- klick2(0, TRUE)
  ko <- list(start_handelse("g1", 1), progress_handelse("g1", 2, "completed"))

  resultat <- bearbeta_nedladdningshandelser(ko, handelser, tom_nedladdningar())

  expect_identical(resultat$handelser$nedladdning_bekraftad, TRUE)
  expect_identical(resultat$nedladdningar$status, "completed")
})

test_that("en avbruten nedladdning forlorar sin kredit men behaller sitt guid", {
  handelser <- klick2(0, TRUE)
  ko <- list(start_handelse("g1", 1), progress_handelse("g1", 2, "canceled"))

  expect_message(
    resultat <- bearbeta_nedladdningshandelser(ko, handelser, tom_nedladdningar()),
    "avbr"
  )

  expect_identical(resultat$handelser$nedladdning_bekraftad, NA)
  expect_identical(resultat$handelser$nedladdning_guid, "g1")
  expect_identical(resultat$nedladdningar$status, "canceled")
})

test_that("bara det avbrutna klicket forlorar krediten, aven i en senare pollning", {
  handelser <- dplyr::bind_rows(klick2(0, TRUE), klick2(10, TRUE))

  forsta <- bearbeta_nedladdningshandelser(
    list(start_handelse("g1", 1), start_handelse("g2", 11)), handelser, tom_nedladdningar()
  )
  expect_message(
    andra <- bearbeta_nedladdningshandelser(
      list(progress_handelse("g1", 12, "canceled"), progress_handelse("g2", 13, "completed")),
      forsta$handelser, forsta$nedladdningar
    ),
    "avbr"
  )

  expect_identical(andra$handelser$nedladdning_bekraftad, c(NA, TRUE))
})

test_that("en omstartad nedladdning med nytt guid krediterar samma klick igen", {
  handelser <- dplyr::bind_rows(klick2(0, FALSE), klick2(10, TRUE))
  ko <- list(
    start_handelse("g1", 11), progress_handelse("g1", 11.5, "canceled"),
    start_handelse("g2", 12), progress_handelse("g2", 13, "completed")
  )

  suppressMessages(
    resultat <- bearbeta_nedladdningshandelser(ko, handelser, tom_nedladdningar())
  )

  expect_identical(resultat$handelser$nedladdning_bekraftad, c(NA, TRUE))
  expect_identical(resultat$handelser$nedladdning_guid, c(NA, "g2"))
})

test_that("det verkliga 10-klicksfallet krediterar exakt ratt sex klick", {
  handelser <- dplyr::bind_rows(
    klick2(0, TRUE),   # 1: Konsumtion (Lan)
    klick2(10, TRUE),  # 2: Produktion (Lan)
    klick2(20, FALSE), # 3: oppna geografivaljaren (Kommun)
    klick2(22, FALSE), # 4: valj "Kommun"
    klick2(30, TRUE),  # 5: Konsumtion (Kommun)
    klick2(40, TRUE),  # 6: Produktion (Kommun)
    klick2(50, FALSE), # 7: oppna geografivaljaren (Riket)
    klick2(52, FALSE), # 8: valj "Riket" - FELAKTIGT flaggad i tidigare forsok, ingen start har
    klick2(60, TRUE),  # 9: Konsumtion (Riket)
    klick2(70, TRUE)   # 10: Produktion (Riket)
  )

  ko <- list(
    start_handelse("g1", 2),
    start_handelse("g2", 12),
    start_handelse("g3", 32),
    start_handelse("g4", 42),
    start_handelse("g5", 62),
    start_handelse("g6", 72)
  )

  resultat <- bearbeta_nedladdningshandelser(ko, handelser, tom_nedladdningar())

  vantat <- rep(NA, 10)
  vantat[c(1, 2, 5, 6, 9, 10)] <- TRUE
  expect_identical(resultat$handelser$nedladdning_bekraftad, vantat)
  expect_identical(nrow(resultat$nedladdningar), 6L)
})
