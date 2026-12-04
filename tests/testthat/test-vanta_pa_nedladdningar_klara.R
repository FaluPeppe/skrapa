test_that("returnerar TRUE direkt om mappen inte finns", {
  expect_true(vanta_pa_nedladdningar_klara(file.path(tempdir(), "finns-inte-alls-12345")))
})

test_that("returnerar TRUE direkt om mappen inte har tillfalliga filer", {
  mapp <- tempfile("klar-mapp-")
  dir.create(mapp)
  on.exit(unlink(mapp, recursive = TRUE))

  file.create(file.path(mapp, "fil.xlsx"))

  expect_true(vanta_pa_nedladdningar_klara(mapp, timeout = 1))
})

test_that("returnerar FALSE om en tillfallig fil finns kvar efter timeout", {
  mapp <- tempfile("pagaende-mapp-")
  dir.create(mapp)
  on.exit(unlink(mapp, recursive = TRUE))

  file.create(file.path(mapp, "fil.xlsx.crdownload"))

  expect_false(vanta_pa_nedladdningar_klara(mapp, timeout = 0.5, intervall = 0.1))
})
