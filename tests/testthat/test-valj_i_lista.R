# Latsas-session. `svar` ar det valet returnerar; `handelser(cb, loop)` far
# skicka natverkshandelser nar valet gors.
latsas_lista <- function(svar = "OK", handelser = function(cb, loop) NULL, lyssna = TRUE) {
  cb <- new.env()
  loop <- later::create_loop(parent = NULL)
  lagg_till <- function(namn) function(callback_) {
    if (!lyssna) stop("stods inte")
    cb[[namn]] <- callback_
    function() rm(list = namn, envir = cb)
  }
  evaluate <- function(js, ...) {
    v <- if (grepl("var sokt", js, fixed = TRUE)) {
      handelser(cb, loop)
      svar
    } else if (grepl("__skrapDomObserver", js, fixed = TRUE)) {
      1e6
    } else if (grepl("KVAR_KLAR", js, fixed = TRUE)) {
      "KVAR_KLAR"
    } else TRUE
    list(result = list(value = v))
  }
  structure(list(
    cb = cb,
    chrom = list(get_child_loop = function() loop),
    session = list(driver = list(
      Runtime = list(evaluate = evaluate),
      Network = list(
        requestWillBeSent = lagg_till("start"), loadingFinished = lagg_till("klar"),
        loadingFailed = lagg_till("fel")
      )
    ))
  ), class = "skrapsession")
}
tid <- function(kod) system.time(kod)[["elapsed"]]
begaran <- function(id, typ = "XHR") list(requestId = id, type = typ)

test_that("valet vantar in data som hamtas i bakgrunden, aven kedjade hamtningar", {
  skrap <- latsas_lista(handelser = function(cb, loop) {
    cb$start(begaran("a"))
    later::later(function() { cb$start(begaran("b", "Fetch")); cb$klar(begaran("a")) }, 0.6, loop)
    later::later(function() cb$fel(begaran("b")), 1.2, loop)
  })
  expect_gte(tid(valj_i_lista(skrap, "#ar", "2027")), 1.1)
  expect_length(ls(skrap$cb), 0)
})

test_that("bilder m.m. vantas inte in, och vanta = FALSE stanger av", {
  bild <- function(cb, loop) cb$start(begaran("a", "Image"))
  expect_lt(tid(valj_i_lista(latsas_lista(handelser = bild), "#ar", "2027")), 2)
  expect_lt(tid(valj_i_lista(latsas_lista(), "#ar", "2027", vanta = FALSE)), 0.25)
  expect_lt(tid(valj_i_lista_via_etikett(latsas_lista(), "År", "2027", vanta = FALSE)), 0.25)
})

test_that("en hamtning som aldrig blir klar ger ett meddelande, inte ett fel", {
  skrap <- latsas_lista(handelser = function(cb, loop) cb$start(begaran("a")))
  expect_message(valj_i_lista(skrap, "#ar", "2027", timeout_svar = 0.5), "hamtar fortfarande data")
})

test_that("valet fungerar aven om det inte gar att lyssna", {
  expect_no_error(valj_i_lista(latsas_lista(lyssna = FALSE), "#ar", "2027"))
})

test_that("bada funktionerna ger fel om alternativet saknas", {
  saknas <- 'INGEN_MATCH:[{"value":"1","text":"Ett"}]'
  expect_error(valj_i_lista(latsas_lista(saknas), "#ar", "2"), '"1" (text: "Ett")', fixed = TRUE)
  expect_error(valj_i_lista_via_etikett(latsas_lista(saknas), "År", "2"), "Giltiga alternativ")
  expect_error(valj_i_lista_via_etikett(latsas_lista("INGEN_TRAFF"), "År", "2"), "etikett")
  expect_error(valj_i_lista(latsas_lista("VERIFIERING_MISSLYCKADES:x"), "#ar", "2"), "blev")
})
