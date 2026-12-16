test_that("bygg_qlik_hyperkub_js bygger ratt dimensioner och matt", {
  js <- bygg_qlik_hyperkub_js(c("Kommun kod", "Kommunnamn"), "Sum(ANTAL)")

  expect_match(js, '"qFieldDefs":\\["Kommun kod"\\]')
  expect_match(js, '"qFieldDefs":\\["Kommunnamn"\\]')
  expect_match(js, '"qDef":"Sum\\(ANTAL\\)"')
  expect_match(js, '"qWidth":3')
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
