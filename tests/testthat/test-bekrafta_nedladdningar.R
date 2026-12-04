klick <- function(tid_s, nedladdning = FALSE) {
  tibble::tibble(
    hantelse = "click",
    tid = tid_s * 1000,
    nedladdning = nedladdning,
    nedladdning_bekraftad = NA
  )
}

test_that("bekrafta_nedladdningar matchar ratt klick mot ratt fil i det verkliga fallet", {
  handelser <- dplyr::bind_rows(
    klick(0, TRUE),   # 1: Konsumtion (Lan)
    klick(10, TRUE),  # 2: Produktion (Lan)
    klick(20, FALSE), # 3: oppna geografivaljaren (Kommun)
    klick(22, FALSE), # 4: valj "Kommun"
    klick(30, TRUE),  # 5: Konsumtion (Kommun)
    klick(40, TRUE),  # 6: Produktion (Kommun)
    klick(50, FALSE), # 7: oppna geografivaljaren (Riket)
    klick(52, FALSE), # 8: valj "Riket"
    klick(60, TRUE),  # 9: Konsumtion (Riket)
    klick(70, TRUE)   # 10: Produktion (Riket)
  )

  for (t in c(2, 12, 32, 42, 62, 72)) {
    handelser <- bekrafta_nedladdningar(handelser, antal_nya = 1, observerad_ms = t * 1000)
  }

  vantat <- rep(NA, 10)
  vantat[c(1, 2, 5, 6, 9, 10)] <- TRUE
  expect_identical(handelser$nedladdning_bekraftad, vantat)
})

test_that("senaste-klicket-regeln ensam ger samma resultat nar nedladdning-flaggan saknas", {
  handelser <- dplyr::bind_rows(
    klick(0, FALSE), klick(10, FALSE), klick(20, FALSE), klick(22, FALSE),
    klick(30, FALSE), klick(40, FALSE), klick(50, FALSE), klick(52, FALSE),
    klick(60, FALSE), klick(70, FALSE)
  )

  for (t in c(2, 12, 32, 42, 62, 72)) {
    handelser <- bekrafta_nedladdningar(handelser, antal_nya = 1, observerad_ms = t * 1000)
  }

  vantat <- rep(NA, 10)
  vantat[c(1, 2, 5, 6, 9, 10)] <- TRUE
  expect_identical(handelser$nedladdning_bekraftad, vantat)
})

test_that("snabbt dubbelklick: tva filer upptackta samtidigt bekraftar bada klicken", {
  handelser <- dplyr::bind_rows(
    klick(0, TRUE),
    klick(0.3, TRUE)
  )

  handelser <- bekrafta_nedladdningar(handelser, antal_nya = 2, observerad_ms = 1000)

  expect_identical(handelser$nedladdning_bekraftad, c(TRUE, TRUE))
})

test_that("ett troligt klick vinner over ett senare, icke-troligt klick", {
  handelser <- dplyr::bind_rows(
    klick(0, TRUE),   # klick 6 i beskrivningen - troligt
    klick(1, FALSE)   # klick 7 - inte troligt, men senare
  )

  handelser <- bekrafta_nedladdningar(handelser, antal_nya = 1, observerad_ms = 2000)

  expect_identical(handelser$nedladdning_bekraftad, c(TRUE, NA))
})

test_that("ett klick aldre an fonster_sek far aldrig kredit", {
  handelser <- klick(0, TRUE)

  handelser <- bekrafta_nedladdningar(
    handelser, antal_nya = 1, observerad_ms = 121 * 1000, fonster_sek = 120
  )

  expect_identical(handelser$nedladdning_bekraftad, NA)
})

test_that("antal_nya = 0 eller tom handelser-tibble andrar ingenting", {
  handelser <- klick(0, TRUE)
  expect_identical(
    bekrafta_nedladdningar(handelser, antal_nya = 0, observerad_ms = 1000),
    handelser
  )

  tom <- handelser[0, ]
  expect_identical(
    bekrafta_nedladdningar(tom, antal_nya = 1, observerad_ms = 1000),
    tom
  )
})

test_that("ett gammalt felflaggat klick kapar inte krediten for ett farskt, oflaggat klick", {
  # Reproducerar Riket-fallet: click_7 oppnar bara en panel men blev av
  # misstag flaggad TRUE av troligNedladdning() (click-eventets mal
  # landade pa en stor behallare med nedladdningsrelaterad text nagonstans
  # i sig). click_10 ar den riktiga nedladdningen, men aldrig flaggad.
  handelser <- dplyr::bind_rows(
    klick(50, TRUE),   # 7: oppna panelen - FELAKTIGT flaggad
    klick(53, FALSE),  # 8: valj rad i panelen
    klick(60, TRUE),   # 9: riktig nedladdning, flaggad
    klick(70, FALSE)   # 10: riktig nedladdning, inte flaggad
  )

  handelser <- bekrafta_nedladdningar(handelser, antal_nya = 1, observerad_ms = 62 * 1000)
  handelser <- bekrafta_nedladdningar(handelser, antal_nya = 1, observerad_ms = 72 * 1000)

  expect_identical(handelser$nedladdning_bekraftad, c(NA, NA, TRUE, TRUE))
})

test_that("ar_tempfil identifierar tillfalliga nedladdningsfiler", {
  expect_true(ar_tempfil("mapp/fil.xlsx.crdownload"))
  expect_true(ar_tempfil("mapp/Obekraftad 123.crdownload"))
  expect_true(ar_tempfil("mapp/~$fil.xlsx"))
  expect_false(ar_tempfil("mapp/fil.xlsx"))

  expect_identical(
    ar_tempfil(c("a.xlsx.crdownload", "b.xlsx", "~$c.xlsx")),
    c(TRUE, FALSE, TRUE)
  )
})
