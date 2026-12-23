test_that("bygg_qlik_hyperkub_js bygger ratt dimensioner och matt", {
  js <- bygg_qlik_hyperkub_js(c("Kommun kod", "Kommunnamn"), "Sum(ANTAL)")

  expect_match(js, '"qFieldDefs":\\["Kommun kod"\\]')
  expect_match(js, '"qFieldDefs":\\["Kommunnamn"\\]')
  expect_match(js, '"qDef":"Sum\\(ANTAL\\)"')
  expect_match(js, '"qWidth":3')
})

test_that("en hamtning haller sig inom Qliks tak pa 10 000 celler", {
  tal <- function(js, falt) {
    as.numeric(sub(paste0('.*"', falt, '":([0-9]+).*'), "\\1", js))
  }
  for (n in 0:12) {
    js <- gsub("\n", " ", bygg_qlik_hyperkub_js(rep("FALT", n), "Sum(ANTAL)"))
    expect_identical(tal(js, "qWidth"), n + 1)
    expect_lte(tal(js, "qWidth") * tal(js, "qHeight"), 10000)
  }
})

test_that("hamta_qlik_hyperkub tolkar svaret, aven tomt, avkortat och fel", {
  svara <- function(json) {
    evaluate <- function(js, ...) {
      list(result = list(value = if (grepl("^typeof", js)) TRUE else json))
    }
    skrap <- structure(
      list(session = list(driver = list(Runtime = list(evaluate = evaluate)))),
      class = "skrapsession"
    )
    hamta_qlik_hyperkub(skrap, c("Kommun", "PERIOD"), "Sum(ANTAL)")
  }

  df <- svara('{"rader":2,"data":[["Falun","2026-01","5"],["Mora","2026-01","7"]]}')
  expect_named(df, c("Kommun", "PERIOD", "varde"))
  expect_identical(df$varde, c("5", "7"))

  tom <- svara('{"rader":0,"data":[]}')
  expect_named(tom, c("Kommun", "PERIOD", "varde"))
  expect_identical(nrow(tom), 0L)

  expect_error(svara('{"rader":9999,"data":[["Falun","2026-01","5"]]}'), "fler rader")
  expect_error(svara('{"fel":"trasigt"}'), "trasigt")
})

test_that("bygg_qlik_hyperkub_js hanterar noll dimensioner (bara matt)", {
  js <- bygg_qlik_hyperkub_js(character(0), "Sum(ANTAL)")

  expect_match(js, '"qDimensions":\\[\\]')
  expect_match(js, '"qWidth":1')
})

test_that("bygg_qlik_hyperkub_js anropar sidans Engine API via require(['js/qlik'])", {
  js <- bygg_qlik_hyperkub_js("PERIOD", "Sum(ANTAL)")

  expect_match(js, "require(['js/qlik'], function(qlik)", fixed = TRUE)
  expect_match(js, "qlik.openApp(appConfig.appId, config)", fixed = TRUE)
  expect_match(js, "app.createSessionObject(", fixed = TRUE)
  expect_match(js, "app.destroySessionObject(o.id)", fixed = TRUE)
})

test_that("bygg_qlik_hyperkub_js ar ett Promise-uttryck som alltid resolvar (aven vid fel)", {
  js <- bygg_qlik_hyperkub_js("PERIOD", "Sum(ANTAL)")

  expect_match(js, "^new Promise\\(function\\(resolve\\)")
  # Tre nivaer dar nagot kan ga fel - saknad require(), synkront kastat fel
  # (t.ex. saknad appConfig), och ett avvisat Promise fran Qlik-anropet -
  # alla tre ska resultera i resolve(JSON med ett "fel"-falt), aldrig en
  # okastad exception som skulle fa kor_js()/Runtime.evaluate att krascha.
  expect_identical(lengths(regmatches(js, gregexpr("resolve(JSON.stringify({fel:", js, fixed = TRUE))), 3L)
  expect_match(js, "l.qHyperCube.qSize.qcy", fixed = TRUE)
  expect_match(js, "l.qHyperCube.qDataPages[0].qMatrix", fixed = TRUE)
})
