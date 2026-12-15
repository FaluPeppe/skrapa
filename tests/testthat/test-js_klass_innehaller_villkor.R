test_that("js_klass_innehaller_villkor ger tom strang nar klass_innehaller ar NULL (oforandrat)", {
  expect_identical(js_klass_innehaller_villkor("els[i]"), "")
  expect_identical(js_klass_innehaller_villkor("els[i]", klass_innehaller = NULL), "")
})

test_that("js_klass_innehaller_villkor bygger ratt JS-villkor nar klass_innehaller ar satt", {
  resultat <- js_klass_innehaller_villkor("els[i]", klass_innehaller = "variation-primary")
  expect_match(resultat, "^ && ")
  expect_match(resultat, "typeof els[i].className === 'string'", fixed = TRUE)
  expect_match(resultat, 'indexOf("variation-primary") !== -1', fixed = TRUE)
})

test_that("klicka_via_text har klass_innehaller = NULL och nr = 1 som bakatkompatibla defaultvarden", {
  formaler <- formals(klicka_via_text)
  expect_identical(eval(formaler$klass_innehaller), NULL)
  expect_identical(eval(formaler$nr), 1)
})
