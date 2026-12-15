skip_if_not_installed("ncdf4")

write_ts_nc <- function(dir, run_id, year, days_offset, values) {
  run_dir <- file.path(dir, run_id)
  dir.create(run_dir, recursive = TRUE, showWarnings = FALSE)
  time <- ncdf4::ncdim_def(
    "time",
    paste0("days since ", year, "-01-01"),
    days_offset
  )
  vars <- lapply(names(values), function(name) {
    ncdf4::ncvar_def(name, "kg m-2 s-1", list(time), -9999)
  })
  nc <- ncdf4::nc_create(file.path(run_dir, paste0(year, ".nc")), vars)
  on.exit(ncdf4::nc_close(nc))
  for (name in names(values)) {
    ncdf4::ncvar_put(nc, name, values[[name]])
  }
}

write_ens_manifest <- function(dir, rows) {
  manifest_path <- file.path(dir, "runs_manifest.csv")
  utils::write.csv(rows, manifest_path, row.names = FALSE)
  manifest_path
}

test_that("read.ensemble.ts.efi rolls up monthly output across two sites and members", {
  dir <- withr::local_tempdir()
  manifest <- data.frame(
    run_id = c("ENS-00001-siteA", "ENS-00002-siteA", "ENS-00001-siteB", "SA-00001-siteA"),
    site_id = c("siteA", "siteA", "siteB", "siteA"),
    ens_num = c(1, 2, 1, NA),
    type = c("Ensemble", "Ensemble", "Ensemble", "Sensitivity"),
    stringsAsFactors = FALSE
  )
  manifest_path <- write_ens_manifest(dir, manifest)

  write_ts_nc(dir, "ENS-00001-siteA", 2005, c(0, 10, 31), list(GPP = c(1, 3, 5), TotSoilCarb = c(10, 20, 30)))
  write_ts_nc(dir, "ENS-00002-siteA", 2005, c(0, 10, 31), list(GPP = c(2, 4, 6), TotSoilCarb = c(12, 16, 24)))
  write_ts_nc(dir, "ENS-00001-siteB", 2005, c(0, 31), list(GPP = c(7, 9), TotSoilCarb = c(40, 50)))
  write_ts_nc(dir, "SA-00001-siteA", 2005, c(0, 31), list(GPP = c(99, 99), TotSoilCarb = c(99, 99)))

  res <- read.ensemble.ts.efi(
    outdir = dir,
    manifest = manifest_path,
    variables = c("GPP", "TotSoilCarb"),
    start.date = "2005-01-01",
    end.date = "2005-12-31",
    timestep = "month"
  )

  expect_identical(
    names(res),
    c("datetime", "site_id", "parameter", "variable", "variable_type", "prediction")
  )
  expect_s3_class(res$datetime, "POSIXct")
  expect_equal(sort(unique(res$site_id)), c("siteA", "siteB"))
  expect_equal(sort(unique(res$parameter)), c(1, 2))

  jan_gpp_a1 <- res[
    res$site_id == "siteA" & res$parameter == 1 &
      res$variable == "GPP" & format(res$datetime, "%Y-%m", tz = "UTC") == "2005-01",
  ]
  expect_equal(nrow(jan_gpp_a1), 1)
  expect_equal(jan_gpp_a1$prediction, 2)
  expect_equal(jan_gpp_a1$variable_type, "flux")

  feb_soc_a2 <- res[
    res$site_id == "siteA" & res$parameter == 2 &
      res$variable == "TotSoilCarb" & format(res$datetime, "%Y-%m", tz = "UTC") == "2005-02",
  ]
  expect_equal(nrow(feb_soc_a2), 1)
  expect_equal(feb_soc_a2$prediction, 24)
  expect_equal(feb_soc_a2$variable_type, "pool")
})

test_that("read.ensemble.ts.efi supports native, day, and year timesteps and skips missing runs", {
  dir <- withr::local_tempdir()
  manifest <- data.frame(
    run_id = c("ENS-00001-s1", "ENS-00002-s1"),
    site_id = c("s1", "s1"),
    ens_num = c(1, 2),
    type = c("Ensemble", "Ensemble"),
    stringsAsFactors = FALSE
  )
  manifest_path <- write_ens_manifest(dir, manifest)
  write_ts_nc(dir, "ENS-00001-s1", 2005, c(0, 0.5, 31), list(GPP = c(2, 4, 6)))

  res_native <- read.ensemble.ts.efi(
    outdir = dir,
    manifest = manifest_path,
    variables = "GPP",
    start.date = "2005-01-01",
    end.date = "2005-12-31",
    timestep = "native"
  )
  expect_equal(nrow(res_native), 3)

  res_day <- read.ensemble.ts.efi(
    outdir = dir,
    manifest = manifest_path,
    variables = "GPP",
    start.date = "2005-01-01",
    end.date = "2005-12-31",
    timestep = "day"
  )
  expect_equal(nrow(res_day), 2)
  expect_equal(res_day$prediction[1], 3)

  res_year <- read.ensemble.ts.efi(
    outdir = dir,
    manifest = manifest_path,
    variables = "GPP",
    start.date = 2005,
    end.date = 2005,
    timestep = "year"
  )
  expect_equal(nrow(res_year), 1)
  expect_equal(res_year$prediction, 4)
})
