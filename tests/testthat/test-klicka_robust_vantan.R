# Latsas-session: kandidaten "#a" finns fran och med `a_efter` sekunder,
# "#b" finns alltid, och DOM:en ar oforandrad om `lugn` ar TRUE.
latsas_skrap <- function(a_efter = Inf, b_finns = TRUE, lugn = TRUE) {
  start <- Sys.time()
  tid <- function() as.numeric(difftime(Sys.time(), start, units = "secs"))
  evaluate <- function(js, ...) {
    svar <- if (grepl("__skrapDomObserver", js, fixed = TRUE)) {
      if (lugn) 1e6 else 0
    } else if (grepl("#a", js, fixed = TRUE)) {
      tid() >= a_efter
    } else {
      b_finns
    }
    list(result = list(value = svar))
  }
  structure(
    list(session = list(driver = list(Runtime = list(evaluate = evaluate)))),
    class = "skrapsession"
  )
}

kandidater_ab <- list(list(typ = "css", css = "#a"), list(typ = "css", css = "#b"))

klicka_ab <- function(skrap, ...) {
  suppressMessages(klicka_robust(skrap, kandidater_ab, vanta = FALSE, ...))
}

test_that("forsta kandidaten vinner direkt nar den finns", {
  expect_identical(klicka_ab(latsas_skrap(a_efter = 0)), 1L)
})

test_that("en inaktuell forsta kandidat ger snabbt vika pa en lugn sida", {
  tid <- system.time(
    expect_warning(traff <- klicka_ab(latsas_skrap(), forsprang = 0.3), "forstahandskandidaten")
  )[["elapsed"]]
  expect_identical(traff, 2L)
  expect_gte(tid, 0.3)
  expect_lt(tid, 2)
})

test_that("forsta kandidaten far langre tid sa lange sidan andras", {
  skrap <- latsas_skrap(a_efter = 0.8, lugn = FALSE)
  expect_identical(klicka_ab(skrap, forsprang = 0.1), 1L)
})

test_that("en sida som aldrig blir lugn slapper fram reserven efter timeout_per_kandidat", {
  skrap <- latsas_skrap(lugn = FALSE)
  expect_warning(traff <- klicka_ab(skrap, forsprang = 0.1, timeout_per_kandidat = 0.5))
  expect_identical(traff, 2L)
})

test_that("alla kandidater provas aven med timeout_per_kandidat = 0", {
  expect_warning(traff <- klicka_ab(latsas_skrap(), timeout_per_kandidat = 0))
  expect_identical(traff, 2L)
  expect_error(
    klicka_ab(latsas_skrap(b_finns = FALSE), timeout_per_kandidat = 0),
    "provade 2 kandidat"
  )
})
