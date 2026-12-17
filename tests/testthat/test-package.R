test_that("seluruh berkas R paket dapat diparse", {
  rdir <- system.file("R", package = "irtcompass")
  skip_if(!nzchar(rdir))
  for (f in list.files(rdir, pattern = "[.]R$", full.names = TRUE)) {
    expect_no_error(parse(f))
  }
})

test_that("run_app dan irtcompass terekspor", {
  expect_true(exists("run_app", where = asNamespace("irtcompass")))
  expect_true(exists("irtcompass", where = asNamespace("irtcompass")))
})

test_that("aset aplikasi lengkap", {
  expect_true(file.exists(system.file("app", "app.R", package = "irtcompass")))
  expect_true(file.exists(system.file("app", "www", "kompas.svg", package = "irtcompass")))
  expect_false(nzchar(system.file("app", "IRTcompass_report.Rmd", package = "irtcompass")))
})
