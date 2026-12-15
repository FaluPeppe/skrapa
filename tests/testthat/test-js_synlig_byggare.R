test_that("js_synlig_villkor ger tom strang nar synlig ar FALSE (oforandrat)", {
  expect_identical(js_synlig_villkor("el"), "")
  expect_identical(js_synlig_villkor("el", synlig = FALSE), "")
})

test_that("js_synlig_villkor bygger ratt JS-villkor nar synlig ar TRUE", {
  resultat <- js_synlig_villkor("els[i]", synlig = TRUE)
  expect_match(resultat, "^ && ")
  expect_match(resultat, "els[i].getClientRects().length > 0", fixed = TRUE)
  expect_match(resultat, "getComputedStyle(els[i]).visibility !== 'hidden'", fixed = TRUE)
})

test_that("js_hitta_element ger ett bart querySelector-uttryck nar synlig ar FALSE (oforandrat)", {
  expect_identical(js_hitta_element("dok", '"#id"'), 'dok.querySelector("#id")')
  expect_identical(js_hitta_element("dok", '"#id"', synlig = FALSE), 'dok.querySelector("#id")')
})

test_that("js_hitta_element bygger ett synlighetsfiltrerat uttryck nar synlig ar TRUE", {
  resultat <- js_hitta_element("dok", '"#id"', synlig = TRUE)
  expect_match(resultat, 'dok.querySelectorAll("#id")', fixed = TRUE)
  expect_match(resultat, ".find(", fixed = TRUE)
  expect_match(resultat, "getClientRects().length > 0", fixed = TRUE)
  expect_match(resultat, "visibility !== 'hidden'", fixed = TRUE)
})
