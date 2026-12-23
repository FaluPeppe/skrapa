latsas_webblasare <- function() {
  cb <- new.env()
  loop <- later::create_loop(parent = NULL)
  list(
    start = function(guid) cb$start(list(guid = guid)),
    progress = function(guid, state) cb$progress(list(guid = guid, state = state)),
    loop = loop,
    skrap = list(chrom = list(
      Browser = list(
        downloadWillBegin = function(callback_) { cb$start <- callback_; function() cb$start <- NULL },
        downloadProgress = function(callback_) { cb$progress <- callback_; function() cb$progress <- NULL }
      ),
      get_child_loop = function() loop
    )),
    cb = cb
  )
}

test_that("klar() kraver en klar nedladdning och att ingen pagar", {
  w <- latsas_webblasare()
  lyssnare <- lyssna_pa_nedladdningar(w$skrap)
  expect_false(lyssnare$klar())

  w$start("g1"); w$start("g2")
  w$progress("g1", "completed")
  expect_false(lyssnare$klar())

  w$progress("g2", "canceled")
  expect_true(lyssnare$klar())
})

test_that("bara en avbruten nedladdning raknas inte som klar", {
  w <- latsas_webblasare()
  lyssnare <- lyssna_pa_nedladdningar(w$skrap)
  w$start("g1"); w$progress("g1", "canceled")
  expect_false(lyssnare$klar())
})

test_that("vanta() avbryts nar en nedladdning blir klar, och stang() avregistrerar", {
  w <- latsas_webblasare()
  lyssnare <- lyssna_pa_nedladdningar(w$skrap)
  w$start("g1")
  later::later(function() w$progress("g1", "completed"), 0.1, loop = w$loop)
  expect_lt(system.time(lyssnare$vanta(5))[["elapsed"]], 2)
  # En redan rapporterad nedladdning far inte ge en tat loop utan paus.
  expect_gte(system.time(lyssnare$vanta(0.3))[["elapsed"]], 0.25)
  lyssnare$stang()
  expect_null(w$cb$start)
})

test_that("utan handelser rapporteras aldrig nagot klart, och vanta() pausar anda", {
  lyssnare <- lyssna_pa_nedladdningar(list(chrom = NULL))
  expect_false(lyssnare$klar())
  expect_gte(system.time(lyssnare$vanta(0.2))[["elapsed"]], 0.15)
  expect_no_error(lyssnare$stang())
})
