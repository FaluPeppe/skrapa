sats_block <- function(klick, namn = "fil_1") {
  paste0(
    "# OBS: detta klick sags faktiskt ge en fil\n# mer text\n",
    wrappa_nedladdning(klick, namn),
    "  # OBS: satt monster (t.ex. \"\\\\.xlsx$\") om flera filtyper kan laddas ner. Länk: okänd"
  )
}
korning <- function(laddningar, block_ok = logical(), utforda = rep(TRUE, length(laddningar))) {
  list(
    laddningar = as.integer(laddningar), utforda = utforda, block_ok = block_ok,
    kandidater = list(), sandningar = character()
  )
}
giltig <- function(text) expect_no_error(parse(text = text))

robust <- paste(
  "klicka_robust(skrap, list(",
  "    list(typ = \"css\", css = '#å1'),  # slumpat",
  "    list(typ = \"text\", text = \"Visa, (allt)\"),",
  "    list(typ = \"css\", css = 'div > a')",
  "  ), iframe = \"#x\")", sep = "\n"
)

test_that("las_skript hittar satser, klick och kandidater, aven med tabbar och svenska tecken", {
  info <- las_skript(paste0("å <- 'ä'; b <- 1\n\tif (TRUE)\tklicka_via_text(skrap, \"Å\tä\")\n", robust))
  expect_identical(info$satser$typ, c("annat", "annat", "annat", "klick"))
  expect_identical(
    substring(info$text, info$klick$start, info$klick$slut),
    c("klicka_via_text(skrap, \"Å\tä\")", robust)
  )
  delar <- info$kandidater[[2]]
  expect_identical(
    substring(info$text, delar$start, delar$slut)[2:3],
    c("list(typ = \"text\", text = \"Visa, (allt)\")", "list(typ = \"css\", css = 'div > a')")
  )
  expect_error(las_skript("a <- ("), "tolka")
})

test_that("bara block vars klick star ensamt i triggern far andras", {
  typ <- function(kod) las_skript(kod)$satser$typ
  expect_identical(typ(sats_block("klicka_via_id(skrap, '#a')")), "block")
  expect_identical(typ("hamta_nedladdning(skrap, function() klicka_via_id(skrap, '#a'))"), "block")
  expect_identical(typ(sats_block("scrolla(skrap)\nklicka_via_id(skrap, '#a')")), "annat")
  expect_identical(typ(sats_block("purrr::walk(x, function(v) klicka_via_id(skrap, v))")), "annat")
  expect_identical(typ("filer <- purrr::map(x, function(v) hamta_nedladdning(skrap, function() klicka_via_id(skrap, v)))"), "annat")
})

test_that("trimma_kandidater tar bara bort det som inte fungerar", {
  info <- las_skript(paste0("a <- 1\n", robust, "\nb <- 2"))
  trimma <- function(...) trimma_kandidater(info, purrr::map(list(...), function(g) list(klick = 1L, grupper = g)))

  expect_identical(trimma(c(1L, 1L, 1L))$text, info$text)
  expect_identical(trimma()$text, info$text)

  # Slumpat id: fungerar i forsta korningen men inte i andra.
  t <- trimma(c(1L, 1L, 1L), c(0L, 2L, 2L))
  giltig(t$text)
  expect_no_match(t$text, "#å1|slumpat")
  expect_match(t$text, "Visa, (allt)\"),\n    list(typ = \"css\", css = 'div > a')\n  ), iframe", fixed = TRUE)
  expect_match(t$noteringar, "^Rad 2: .*#å1.*hittades inte")

  t <- trimma(c(1L, 1L, 3L))
  giltig(t$text)
  expect_no_match(t$text, "div > a")
  expect_match(t$noteringar, "ett annat element")

  t <- trimma(c(1L, 0L, 3L))
  giltig(t$text)
  expect_no_match(t$text, "Visa|div")

  t <- trimma(c(1L, 0L, 0L), c(0L, 2L, 0L))
  expect_identical(t$text, info$text)
  expect_match(t$noteringar, "ingen kandidat fungerade")
})

test_that("valj_facit tar storsta gruppen, och den forsta vid lika", {
  expect_null(valj_facit(c(0L, 0L)))
  expect_identical(valj_facit(c(1L, 2L)), 1L)
  expect_identical(valj_facit(c(1L, 2L, 2L)), 2L)
})

test_that("ett tomt block flyttas till det foljande klick som gav filen", {
  text <- paste0("a <- 1\n", sats_block(robust), "\nklicka_via_id(skrap, 'li')\nb <- fil_1")
  ut <- ratta_nedladdningar(las_skript(text), korning(c(0, 1), FALSE))
  giltig(ut$text)
  expect_identical(
    ut$text,
    paste0("a <- 1\n", robust, "\n", wrappa_nedladdning("klicka_via_id(skrap, 'li')", "fil_1"), "\nb <- fil_1")
  )
  expect_match(ut$noteringar, "fil_1 .*flyttades")
})

test_that("ett tomt block utan partner blir ett vanligt klick, om det inte anvands igen", {
  klick <- "klicka_via_id(skrap, '#a')"
  ut <- ratta_nedladdningar(las_skript(paste0(sats_block(klick), "\nb <- 1")), korning(0, FALSE))
  expect_identical(ut$text, paste0(klick, "\nb <- 1"))

  text <- paste0(sats_block(klick), "\nread.csv(fil_1)")
  ut <- ratta_nedladdningar(las_skript(text), korning(0, FALSE))
  expect_identical(ut$text, text)
  expect_match(ut$noteringar, "anvands langre ner")
})

test_that("ett block vars klick inte hittade nagot element lamnas orort", {
  text <- paste0(sats_block("klicka_via_id(skrap, '#a')"), "\nklicka_via_id(skrap, '#b')")
  ut <- ratta_nedladdningar(las_skript(text), korning(c(0, 0), FALSE, c(FALSE, TRUE)))
  expect_identical(ut$text, text)
  expect_match(ut$noteringar, "hittade inget element")
})

test_that("ett klick langre bort an nasta kodrad ar inte partner, men slas in", {
  text <- paste0(
    sats_block("klicka_via_id(skrap, '#a')", "fil_4"), "\nscrolla(skrap)\nklicka_via_id(skrap, '#b')",
    "\n# OBS: klickets text/aria-label/title innehöll ett\n# ord - se ?hamta_nedladdning.\n# Min egen kommentar"
  )
  ut <- ratta_nedladdningar(las_skript(text), korning(c(0, 1), FALSE))
  expect_identical(ut$text, paste0(
    "klicka_via_id(skrap, '#a')\nscrolla(skrap)\n",
    wrappa_nedladdning("klicka_via_id(skrap, '#b')", "fil_5", "hitta_nedladdningsmapp()"),
    "\n# Min egen kommentar"
  ))
})

test_that("block som gav en fil lamnas helt orort", {
  text <- paste0(sats_block("klicka_via_id(skrap, '#a')"), "\n", sats_block("klicka_via_id(skrap, '#b')", "fil_2"))
  ut <- ratta_nedladdningar(las_skript(text), korning(c(1, 0), c(TRUE, TRUE)))
  expect_identical(ut$text, text)
  expect_length(ut$noteringar, 0)
})

test_that("riskabla klick hittas pa hela ord", {
  risk <- function(...) length(hitta_riskabla_klick(las_skript(sprintf("klicka_via_text(skrap, \"%s\")", c(...)) |> paste(collapse = "\n"))))
  expect_identical(risk("Skicka in", "Ta bort", "SPARA ändringar", "#sparaKnapp", "#btn_save", "Beställ"), 6L)
  expect_identical(risk("Visa", "Sök", "Exportera", "Ladda ner", "Registrerade arbetslösa", "#facebook", "[type=submit]"), 0L)
})

test_that("ar_sandning raknar bara data till den egna webbplatsen", {
  h <- function(metod, url, typ = "XHR") {
    list(type = typ, documentURL = "https://www.exempel.se/a", request = list(method = metod, url = url))
  }
  expect_true(ar_sandning(h("POST", "https://api.exempel.se/x")))
  expect_true(ar_sandning(h("DELETE", "https://www.exempel.se:443/x?y=1", "Fetch")))
  expect_false(ar_sandning(h("GET", "https://www.exempel.se/x")))
  expect_false(ar_sandning(h("POST", "https://statistik.annan.se/x")))
  expect_false(ar_sandning(h("POST", "https://www.exempel.se/x", "Ping")))
})

test_that("las_in_skript laser fil och text, och saknad fil ger tydligt fel", {
  fil <- tempfile(fileext = ".R")
  on.exit(unlink(fil))
  writeBin(charToRaw(enc2utf8("a <- 'å'\r\nb\r\n")), fil)
  expect_identical(las_in_skript(fil), "a <- 'å'\nb")
  expect_identical(las_in_skript(c("a", "b")), "a\nb")
  expect_error(las_in_skript("finns_inte.R"), "Hittar inte filen")
})

test_that("erbjud_test behaller inspelningen vid nej, fel och avbrott", {
  skript <- "klicka_via_id(skrap, '#a')"
  svar <- TRUE
  testa <- function(skript, ...) "stadat"
  local_mocked_bindings(
    fraga_ja_nej = function(fraga) svar,
    testa_skript = function(skript, ...) testa(skript, ...)
  )
  expect_message(ut <- erbjud_test(skript), "Klicken görs på riktigt")
  expect_identical(ut, "stadat")

  testa <- function(skript, ...) list(...)
  expect_identical(suppressMessages(erbjud_test(skript, browser_path = "x")), list(browser_path = "x"))
  testa <- function(skript, ...) NULL
  expect_identical(suppressMessages(erbjud_test(skript)), skript)
  testa <- function(skript, ...) stop("natet nere")
  expect_message(ut <- erbjud_test(skript), "natet nere")
  expect_identical(ut, skript)

  testa <- function(skript, ...) stop("ska inte koras")
  svar <- FALSE
  expect_identical(suppressMessages(erbjud_test(skript)), skript)
  expect_no_message(expect_identical(erbjud_test("a <- 1"), "a <- 1"))
})
