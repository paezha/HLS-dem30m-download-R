test_that("installed package includes the application and CLI", {
  app_dir <- system.file("satellite-app", package = "dem30mDownloadR")
  expect_true(file.exists(file.path(app_dir, "app.R")))
  expect_true(file.exists(file.path(app_dir, "hls_sites_core.R")))
  expect_true(file.exists(file.path(app_dir, "gedtm30_core.R")))
  expect_true(file.exists(file.path(app_dir, "run_cli.R")))
})

test_that("CLI help works without credentials or network access", {
  expect_equal(run_satellite_cli("--help"), 0L)
})
