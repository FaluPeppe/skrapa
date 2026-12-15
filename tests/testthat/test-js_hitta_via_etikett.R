test_that("js_hitta_via_etikett bygger ett uttryck som soker bland querySelectorAll-traffar", {
  resultat <- js_hitta_via_etikett("dok", '"Filformat"', '"select"', synlig = FALSE)
  expect_match(resultat, 'dok.querySelectorAll("select")', fixed = TRUE)
  expect_match(resultat, ".filter(", fixed = TRUE)
  expect_match(resultat, "aria-label", fixed = TRUE)
  expect_match(resultat, 'toLowerCase().indexOf("Filformat".toLowerCase())', fixed = TRUE)
})

test_that("js_hitta_via_etikett laggar till ett synlighetsvillkor bara nar synlig = TRUE", {
  utan_synlig <- js_hitta_via_etikett("dok", '"X"', '"select"', synlig = FALSE)
  expect_false(grepl("getClientRects", utan_synlig, fixed = TRUE))

  med_synlig <- js_hitta_via_etikett("dok", '"X"', '"select"', synlig = TRUE)
  expect_match(med_synlig, "k.el.getClientRects().length > 0", fixed = TRUE)
  expect_match(med_synlig, "visibility !== 'hidden'", fixed = TRUE)
})

test_that("js_hitta_via_etikett ar synlig = TRUE som default", {
  resultat <- js_hitta_via_etikett("dok", '"X"', '"select"')
  expect_match(resultat, "getClientRects", fixed = TRUE)
})

test_that("js_hitta_via_etikett provar label[for], omslutande label och komponent-wrapper", {
  resultat <- js_hitta_via_etikett("dok", '"X"', '"select"', synlig = FALSE)
  expect_match(resultat, "label[for=", fixed = TRUE)
  expect_match(resultat, "el.closest('label')", fixed = TRUE)
  expect_match(resultat, "tagName.toLowerCase().indexOf('-')", fixed = TRUE)
})
