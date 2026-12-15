test_that("instabila_monster ger en icke-tom, namngiven teckenvektor", {
  m <- instabila_monster()
  expect_type(m, "character")
  expect_gt(length(m), 0)
  expect_true(all(nzchar(names(m))))
})

test_that("kanda instabila monster (ramverksgenererade id:n/klasser) kanns igen", {
  expect_true(ar_instabil_identifierare("digi-form-select-tsg38"))
  expect_true(ar_instabil_identifierare("digi-button-xxxxx"))
  expect_true(ar_instabil_identifierare("svid12_4b184c191a12f8ab5a925e7"))
  expect_true(ar_instabil_identifierare("ng-tns-c123-0"))
  expect_true(ar_instabil_identifierare("ng-star-inserted"))
  expect_true(ar_instabil_identifierare("ng-untouched"))
  expect_true(ar_instabil_identifierare("sc-digi-button-ab12cd"))
  expect_true(ar_instabil_identifierare(":r3h:"))
  expect_true(ar_instabil_identifierare("mat-form-field-5"))
  expect_true(ar_instabil_identifierare("ember482"))
  expect_true(ar_instabil_identifierare("a1b2c3d4-e5f6-7890-abcd-ef1234567890"))
  expect_true(ar_instabil_identifierare("a1b2c3d4-e5f6-7890-abcd-ef1234567890-3"))
  expect_true(ar_instabil_identifierare("svelte-zhv9wr"))
})

test_that("stabila, handskrivna id:n/klasser flaggas INTE som instabila", {
  # Exemplen fran instruktionen (INSTRUKTION_revidera_skrapa.md, punkt D).
  expect_false(ar_instabil_identifierare("afCookieDecline"))
  expect_false(ar_instabil_identifierare("visa-knapp"))

  expect_false(ar_instabil_identifierare("sok-faltet"))
  expect_false(ar_instabil_identifierare("huvudmeny"))
  expect_false(ar_instabil_identifierare("btn-primary"))

  # Medvetet SKARPARE an "^ng-" rakt av (se roxygen-kommentaren i
  # instabila_monster()) - en klass som bara RAKAR borja pa "ng-" utan
  # att vara nagon av Angulars egna injicerade tillstandsklasser ska
  # inte flaggas.
  expect_false(ar_instabil_identifierare("ng-value-selector"))
})

test_that("NA och tom strang ar aldrig instabila", {
  expect_false(ar_instabil_identifierare(NA_character_))
  expect_false(ar_instabil_identifierare(""))
})

test_that("ar_instabil_identifierare ar vektoriserad", {
  resultat <- ar_instabil_identifierare(c("afCookieDecline", "digi-form-select-tsg38", NA, ""))
  expect_identical(resultat, c(FALSE, TRUE, FALSE, FALSE))
})

test_that("extra_monster lagger till, ersatter inte, standardlistan", {
  expect_false(ar_instabil_identifierare("custom-123"))
  expect_true(ar_instabil_identifierare("custom-123", extra_monster = "^custom-\\d+$"))
  # Standardmonstren galler fortfarande nar extra_monster anges.
  expect_true(ar_instabil_identifierare("digi-form-select-tsg38", extra_monster = "^custom-\\d+$"))
})
