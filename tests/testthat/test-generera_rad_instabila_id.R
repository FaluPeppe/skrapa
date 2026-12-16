# Minimal "rad"-lista (en handelse), med sensibla NA-default for alla
# falt generera_rad() kan lasa - overridas per test via ...
bygg_rad <- function(...) {
  bas <- list(
    hantelse = "click", tid = 0, tag = "div", id = NA_character_, id_antal = NA_real_,
    id_antal_synligt = NA_real_,
    klass = NA_character_, text = NA_character_, namn = NA_character_, typ = NA_character_,
    varde = NA_character_, vald_text = NA_character_, iframe = NA_character_,
    sokvag = NA_character_, text_antal = NA_real_, klass_text_antal = NA_real_,
    variant_klass = NA_character_, text_variant_antal = NA_real_,
    aria_label = NA_character_, aria_label_antal = NA_real_,
    etikett = NA_character_, etikett_antal = NA_real_, title = NA_character_,
    title_antal = NA_real_, href = NA_character_, nedladdning = FALSE,
    nedladdning_bekraftad = NA, markerad = NA
  )
  utils::modifyList(bas, list(...))
}

test_that("ett instabilt id anvands INTE som klick-kandidat", {
  rad <- bygg_rad(id = "digi-button-xxxxx", id_antal = 1)
  kod <- generera_rad(rad)
  expect_false(grepl("digi-button-xxxxx", kod, fixed = TRUE))
  expect_match(kod, "^# OBS: kunde inte generera klick automatiskt")
})

test_that("ett instabilt id-klick faller tillbaka pa sokvagen istallet", {
  rad <- bygg_rad(
    id = "digi-button-xxxxx", id_antal = 1,
    sokvag = "#stabilt-id > div:nth-of-type(1) > button:nth-of-type(1)"
  )
  kod <- generera_rad(rad)
  expect_false(grepl("digi-button-xxxxx", kod, fixed = TRUE))
  expect_match(kod, "#stabilt-id", fixed = TRUE)
})

test_that("ett stabilt id-klick fungerar precis som forut", {
  rad <- bygg_rad(id = "visa-knapp", id_antal = 1)
  kod <- generera_rad(rad)
  expect_identical(kod, "klicka_via_id(skrap, '#visa-knapp')")
})

test_that("ett instabilt id pa en select-rad faller tillbaka pa sokvagen, med brackligt-varning", {
  rad <- bygg_rad(
    hantelse = "change", tag = "select",
    id = "digi-form-select-tsg38", id_antal = 1,
    sokvag = "#stabilt-id > select:nth-of-type(1)", vald_text = "CSV"
  )
  kod <- generera_rad(rad)
  expect_false(grepl("digi-form-select-tsg38", kod, fixed = TRUE))
  expect_match(kod, "#stabilt-id", fixed = TRUE)
  expect_match(kod, "bräckligt", fixed = TRUE)
})

test_that("ett stabilt id pa en select-rad anvands utan varning, precis som forut", {
  rad <- bygg_rad(
    hantelse = "change", tag = "select",
    id = "huvudmeny-select", id_antal = 1, vald_text = "CSV"
  )
  kod <- generera_rad(rad)
  expect_identical(kod, 'valj_i_lista(skrap, "#huvudmeny-select", "CSV")')
})

test_that("ett instabilt id pa en textrute-rad faller tillbaka pa sokvagen", {
  rad <- bygg_rad(
    hantelse = "change", tag = "input", typ = "text",
    id = "digi-form-input-ab12cd", id_antal = 1,
    sokvag = "#stabilt-id > input:nth-of-type(1)", varde = "Dalarna"
  )
  kod <- generera_rad(rad)
  expect_false(grepl("digi-form-input-ab12cd", kod, fixed = TRUE))
  expect_match(kod, "#stabilt-id", fixed = TRUE)
  expect_match(kod, "bräckligt", fixed = TRUE)
})

test_that("en instabil klass anvands INTE som klass_text-kandidat", {
  # Tva kandidater - id OCH klass+text - men id:t ar ocksa instabilt, sa
  # BARA klass+text-kandidaten ska bli kvar (som en enkel rad, inte en
  # klicka_robust()-lista, eftersom bara en kandidat ar kvar efter
  # filtreringen).
  rad <- bygg_rad(
    klass = "ng-star-inserted knapp-primar", text = "Ladda ner tabell",
    text_antal = 2, klass_text_antal = 1, tag = "button"
  )
  kod <- generera_rad(rad)
  expect_false(grepl("ng-star-inserted", kod, fixed = TRUE))
  expect_match(kod, "knapp-primar", fixed = TRUE)
})

test_that("en select-rad med instabilt id men unik etikett anvander etikett-fallback, inte sokvagen", {
  rad <- bygg_rad(
    hantelse = "change", tag = "select",
    id = "digi-form-select-tsg38", id_antal = 1,
    sokvag = "#stabilt-id > select:nth-of-type(1)", vald_text = "CSV",
    etikett = "Filformat", etikett_antal = 1
  )
  kod <- generera_rad(rad)
  expect_false(grepl("digi-form-select-tsg38", kod, fixed = TRUE))
  expect_false(grepl("stabilt-id", kod, fixed = TRUE))
  expect_identical(
    kod,
    'valj_i_lista_via_etikett(skrap, "Filformat", "CSV")  # OBS: vald via etikett - id saknas/är instabilt/är en odetekterad dubblett, verifiera'
  )
})

test_that("en select-rad med instabilt id och ICKE unik etikett faller tillbaka pa sokvagen", {
  rad <- bygg_rad(
    hantelse = "change", tag = "select",
    id = "digi-form-select-tsg38", id_antal = 1,
    sokvag = "#stabilt-id > select:nth-of-type(1)", vald_text = "CSV",
    etikett = "Filformat", etikett_antal = 2
  )
  kod <- generera_rad(rad)
  expect_false(grepl("via_etikett", kod, fixed = TRUE))
  expect_match(kod, "#stabilt-id", fixed = TRUE)
  expect_match(kod, "bräckligt", fixed = TRUE)
})

test_that("ett stabilt id pa en select-rad vinner over en unik etikett", {
  rad <- bygg_rad(
    hantelse = "change", tag = "select",
    id = "huvudmeny-select", id_antal = 1, vald_text = "CSV",
    etikett = "Filformat", etikett_antal = 1
  )
  kod <- generera_rad(rad)
  expect_identical(kod, 'valj_i_lista(skrap, "#huvudmeny-select", "CSV")')
})

test_that("en textrute-rad med instabilt id men unik etikett anvander etikett-fallback", {
  rad <- bygg_rad(
    hantelse = "change", tag = "input", typ = "text",
    id = "digi-form-input-ab12cd", id_antal = 1,
    sokvag = "#stabilt-id > input:nth-of-type(1)", varde = "varsel_lan",
    etikett = "Filnamn", etikett_antal = 1
  )
  kod <- generera_rad(rad)
  expect_false(grepl("digi-form-input-ab12cd", kod, fixed = TRUE))
  expect_false(grepl("stabilt-id", kod, fixed = TRUE))
  expect_identical(
    kod,
    'textruta_via_etikett(skrap, "Filnamn", "varsel_lan")  # OBS: vald via etikett - id saknas/är instabilt/är en odetekterad dubblett, verifiera'
  )
})

test_that("en textrute-rad med instabilt id och ICKE unik etikett faller tillbaka pa sokvagen", {
  rad <- bygg_rad(
    hantelse = "change", tag = "input", typ = "text",
    id = "digi-form-input-ab12cd", id_antal = 1,
    sokvag = "#stabilt-id > input:nth-of-type(1)", varde = "varsel_lan",
    etikett = "Filnamn", etikett_antal = NA_real_
  )
  kod <- generera_rad(rad)
  expect_false(grepl("via_etikett", kod, fixed = TRUE))
  expect_match(kod, "#stabilt-id", fixed = TRUE)
  expect_match(kod, "bräckligt", fixed = TRUE)
})

test_that("ett stabilt men delat select-id med exakt en synlig kopia anvands med synlig = TRUE", {
  rad <- bygg_rad(
    hantelse = "change", tag = "select",
    id = "huvudmeny-select", id_antal = 2, id_antal_synligt = 1, vald_text = "CSV"
  )
  kod <- generera_rad(rad)
  expect_identical(
    kod,
    'valj_i_lista(skrap, "#huvudmeny-select", "CSV", synlig = TRUE)  # OBS: id:t delas av flera element, men bara en kopia var synlig - verifiera'
  )
})

test_that("ett stabilt select-id som delas men INTE har exakt en synlig kopia faller tillbaka pa sokvagen", {
  rad <- bygg_rad(
    hantelse = "change", tag = "select",
    id = "huvudmeny-select", id_antal = 2, id_antal_synligt = 2,
    sokvag = "#stabilt-id > select:nth-of-type(1)", vald_text = "CSV"
  )
  kod <- generera_rad(rad)
  expect_false(grepl("huvudmeny-select", kod, fixed = TRUE))
  expect_match(kod, "#stabilt-id", fixed = TRUE)
  expect_match(kod, "bräckligt", fixed = TRUE)
})

test_that("ett delat select-id med en unik etikett anvander etikett-fallback nar synligheten inte raddar id:t", {
  rad <- bygg_rad(
    hantelse = "change", tag = "select",
    id = "huvudmeny-select", id_antal = 2, id_antal_synligt = 2,
    sokvag = "#stabilt-id > select:nth-of-type(1)", vald_text = "CSV",
    etikett = "Filformat", etikett_antal = 1
  )
  kod <- generera_rad(rad)
  expect_identical(
    kod,
    'valj_i_lista_via_etikett(skrap, "Filformat", "CSV")  # OBS: vald via etikett - id saknas/är instabilt/är en odetekterad dubblett, verifiera'
  )
})

test_that("ett stabilt men delat textrute-id med exakt en synlig kopia anvands med synlig = TRUE", {
  rad <- bygg_rad(
    hantelse = "change", tag = "input", typ = "text",
    id = "sokfalt", id_antal = 2, id_antal_synligt = 1, varde = "Dalarna"
  )
  kod <- generera_rad(rad)
  expect_identical(
    kod,
    'textruta_inmatning(skrap, "#sokfalt", "Dalarna", synlig = TRUE)  # OBS: id:t delas av flera element, men bara en kopia var synlig - verifiera'
  )
})

test_that("tva knappar med samma text men olika variant-klass skiljs at med klass_innehaller", {
  rad <- bygg_rad(
    tag = "button", text = "Ladda ner tabell", text_antal = 2,
    variant_klass = "variation-primary", text_variant_antal = 1
  )
  kod <- generera_rad(rad)
  expect_identical(
    kod,
    'klicka_via_text(skrap, "Ladda ner tabell", synlig = TRUE, klass_innehaller = "variation-primary")'
  )
})

test_that("variant-klass-kandidaten anvands INTE om text redan ar unik", {
  rad <- bygg_rad(
    tag = "button", text = "Ladda ner tabell", text_antal = 1,
    variant_klass = "variation-primary", text_variant_antal = 1
  )
  kod <- generera_rad(rad)
  expect_identical(kod, 'klicka_via_text(skrap, "Ladda ner tabell")')
})

test_that("variant-klass-kandidaten anvands INTE om text+variant anda inte ar unikt", {
  rad <- bygg_rad(
    tag = "button", text = "Ladda ner tabell", text_antal = 2,
    variant_klass = "variation-primary", text_variant_antal = 2,
    sokvag = "#stabilt-id > button:nth-of-type(1)"
  )
  kod <- generera_rad(rad)
  expect_false(grepl("klass_innehaller", kod, fixed = TRUE))
  expect_match(kod, "#stabilt-id", fixed = TRUE)
})

test_that("bygg_klick_js_for_kandidat() for text_variant bygger ratt JS-villkor", {
  js <- bygg_klick_js_for_kandidat(
    list(typ = "text_variant", text = "Ladda ner tabell", klass_innehaller = "variation-primary"),
    iframe = NULL
  )
  expect_match(js, "textContent.trim() === \"Ladda ner tabell\"", fixed = TRUE)
  expect_match(js, "getClientRects().length > 0", fixed = TRUE)
  expect_match(js, 'indexOf("variation-primary") !== -1', fixed = TRUE)
})

test_that("beskriv_kandidat() for text_variant ger en begriplig beskrivning", {
  beskrivning <- beskriv_kandidat(
    list(typ = "text_variant", text = "Ladda ner tabell", klass_innehaller = "variation-primary")
  )
  expect_match(beskrivning, "Ladda ner tabell", fixed = TRUE)
  expect_match(beskrivning, "variation-primary", fixed = TRUE)
})

test_that("klick pa en kryssruta utan anvandbart id men med unik etikett anvander kryssruta_via_etikett(TRUE)", {
  rad <- bygg_rad(
    tag = "input", typ = "checkbox", markerad = TRUE,
    id = "mat-mdc-checkbox-14", id_antal = 1,
    etikett = "Jag godkanner villkoren", etikett_antal = 1
  )
  kod <- generera_rad(rad)
  expect_identical(
    kod,
    'kryssruta_via_etikett(skrap, "Jag godkanner villkoren", TRUE)  # OBS: vald via etikett - id saknas/är instabilt/är en odetekterad dubblett, verifiera'
  )
})

test_that("klick pa en radioknapp utan anvandbart id men med unik etikett anvander kryssruta_via_etikett(FALSE)", {
  rad <- bygg_rad(
    tag = "input", typ = "radio", markerad = FALSE,
    sokvag = "#stabilt-id > input:nth-of-type(1)",
    etikett = "Nej tack", etikett_antal = 1
  )
  kod <- generera_rad(rad)
  expect_identical(
    kod,
    'kryssruta_via_etikett(skrap, "Nej tack", FALSE)  # OBS: vald via etikett - id saknas/är instabilt/är en odetekterad dubblett, verifiera'
  )
})

test_that("kryssruta_via_etikett anvands INTE om id:t gar att lita pa - faller tillbaka pa vanligt klick", {
  rad <- bygg_rad(
    tag = "input", typ = "checkbox", markerad = TRUE,
    id = "godkann-villkor", id_antal = 1,
    etikett = "Jag godkanner villkoren", etikett_antal = 1
  )
  kod <- generera_rad(rad)
  expect_identical(kod, "klicka_via_id(skrap, '#godkann-villkor')")
})

test_that("kryssruta_via_etikett anvands INTE om etiketten delas av flera kontroller", {
  rad <- bygg_rad(
    tag = "input", typ = "checkbox", markerad = TRUE,
    id = "digi-form-checkbox-9fa2", id_antal = 1,
    sokvag = "#stabilt-id > input:nth-of-type(1)",
    etikett = "Jag godkanner villkoren", etikett_antal = 2
  )
  kod <- generera_rad(rad)
  expect_false(grepl("kryssruta_via_etikett", kod, fixed = TRUE))
  expect_match(kod, "#stabilt-id", fixed = TRUE)
})

test_that("kryssruta_via_etikett anvands INTE om markerad saknas (aldre inspelning utan kolumnen)", {
  rad <- bygg_rad(
    tag = "input", typ = "checkbox", markerad = NA,
    id = "digi-form-checkbox-9fa2", id_antal = 1,
    sokvag = "#stabilt-id > input:nth-of-type(1)",
    etikett = "Jag godkanner villkoren", etikett_antal = 1
  )
  kod <- generera_rad(rad)
  expect_false(grepl("kryssruta_via_etikett", kod, fixed = TRUE))
  expect_match(kod, "#stabilt-id", fixed = TRUE)
})

antal_kandidater <- function(kod) {
  lengths(regmatches(kod, gregexpr("list(typ = ", kod, fixed = TRUE)))
}

test_that("bara narmaste sokvagsnivan behalls nar en palitligare kandidat redan finns", {
  rad <- bygg_rad(
    id = "visa-knapp", id_antal = 1,
    sokvag = paste(
      "#forsta-sidan > div:nth-of-type(1)",
      "#andra-sidan > div:nth-of-type(2)",
      "#tredje-sidan > div:nth-of-type(3)",
      sep = "\n"
    )
  )
  kod <- generera_rad(rad)
  expect_identical(antal_kandidater(kod), 2L)
  expect_match(kod, "#visa-knapp", fixed = TRUE)
  expect_match(kod, "#forsta-sidan", fixed = TRUE)
  expect_false(grepl("#andra-sidan", kod, fixed = TRUE))
  expect_false(grepl("#tredje-sidan", kod, fixed = TRUE))
})

test_that("samma trimning galler nar aria-label (inte id) ar den palitligare kandidaten", {
  rad <- bygg_rad(
    aria_label = "Stang dialogen", aria_label_antal = 1,
    sokvag = paste(
      "#forsta-sidan > button:nth-of-type(1)",
      "#andra-sidan > button:nth-of-type(2)",
      sep = "\n"
    )
  )
  kod <- generera_rad(rad)
  expect_identical(antal_kandidater(kod), 2L)
  expect_match(kod, "Stang dialogen", fixed = TRUE)
  expect_match(kod, "#forsta-sidan", fixed = TRUE)
  expect_false(grepl("#andra-sidan", kod, fixed = TRUE))
})

test_that("hela sokvagskedjan behalls oforandrad nar sokvag ar enda strategin", {
  rad <- bygg_rad(
    sokvag = paste(
      "#forsta-sidan > div:nth-of-type(1)",
      "#andra-sidan > div:nth-of-type(2)",
      "#tredje-sidan > div:nth-of-type(3)",
      sep = "\n"
    )
  )
  kod <- generera_rad(rad)
  expect_identical(antal_kandidater(kod), 3L)
  expect_match(kod, "#forsta-sidan", fixed = TRUE)
  expect_match(kod, "#andra-sidan", fixed = TRUE)
  expect_match(kod, "#tredje-sidan", fixed = TRUE)
})
