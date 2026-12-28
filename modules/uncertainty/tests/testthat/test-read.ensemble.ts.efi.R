skip_if_not_installed("ncdf4")

# One run's daily output for 2001, one value per day starting on 1 January.
write_daily_nc <- function(outdir, run_id, values) {
  run_dir <- file.path(outdir, run_id)
  dir.create(run_dir, recursive = TRUE)
  time <- ncdf4::ncdim_def(
    "time", "days since 2001-01-01", seq_along(values[[1]]) - 1
  )
  vars <- lapply(names(values), function(name) {
    ncdf4::ncvar_def(name, "kg m-2", list(time), -9999)
  })
  nc <- ncdf4::nc_create(file.path(run_dir, "2001.nc"), vars)
  on.exit(ncdf4::nc_close(nc))
  for (name in names(values)) {
    ncdf4::ncvar_put(nc, name, values[[name]])
  }
}

write_manifest <- function(pecandir, runs) {
  utils::write.csv(runs, file.path(pecandir, "runs_manifest.csv"), row.names = FALSE)
}

local_ensemble <- function(env = parent.frame()) {
  pecandir <- withr::local_tempdir(.local_envir = env)
  outdir <- file.path(pecandir, "out")
  runs <- data.frame(
    run_id = c("ENS-00001-s1", "ENS-00002-s1", "ENS-00001-s2", "ENS-00002-s2"),
    site_id = c("s1", "s1", "s2", "s2"),
    ens_num = c(1, 2, 1, 2),
    type = "Ensemble"
  )
  write_manifest(pecandir, runs)
  for (i in seq_len(nrow(runs))) {
    write_daily_nc(outdir, runs$run_id[i], list(GPP = i * c(1, 2, 3)))
  }
  list(pecandir = pecandir, outdir = outdir)
}

test_that("each ensemble member at each site becomes EFI long rows", {
  ens <- local_ensemble()

  out <- read.ensemble.ts.efi(
    ens$pecandir, ens$outdir, "GPP", "2001-01-01", "2001-01-03"
  )

  expect_named(
    out, c("datetime", "site_id", "parameter", "variable", "variable_type", "prediction")
  )
  expect_s3_class(out$datetime, "POSIXct")
  expect_equal(nrow(out), 4 * 3)
  s2_member2 <- out[out$site_id == "s2" & out$parameter == 2, ]
  expect_equal(s2_member2$prediction, 4 * c(1, 2, 3))
  expect_equal(
    format(s2_member2$datetime, "%Y-%m-%d"), c("2001-01-01", "2001-01-02", "2001-01-03")
  )
})

test_that("runs are rolled up to the timestep by the mean", {
  pecandir <- withr::local_tempdir()
  outdir <- file.path(pecandir, "out")
  write_manifest(
    pecandir, data.frame(run_id = "a", site_id = "s1", ens_num = 1, type = "Ensemble")
  )
  write_daily_nc(outdir, "a", list(GPP = 1:59))

  monthly <- read.ensemble.ts.efi(
    pecandir, outdir, "GPP", "2001-01-01", "2001-02-28", timestep = "month"
  )
  expect_equal(format(monthly$datetime, "%Y-%m-%d"), c("2001-01-01", "2001-02-01"))
  expect_equal(monthly$prediction, c(mean(1:31), mean(32:59)))

  yearly <- read.ensemble.ts.efi(
    pecandir, outdir, "GPP", "2001-01-01", "2001-12-31", timestep = "year"
  )
  expect_equal(yearly$prediction, mean(1:59))
})

test_that("pools and fluxes are tagged from standard_vars", {
  pecandir <- withr::local_tempdir()
  outdir <- file.path(pecandir, "out")
  write_manifest(
    pecandir, data.frame(run_id = "a", site_id = "s1", ens_num = 1, type = "Ensemble")
  )
  write_daily_nc(outdir, "a", list(GPP = 1, TotSoilCarb = 2, not_a_standard_var = 3))

  out <- read.ensemble.ts.efi(
    pecandir, outdir, c("GPP", "TotSoilCarb", "not_a_standard_var"),
    "2001-01-01", "2001-01-01"
  )

  types <- stats::setNames(out$variable_type, out$variable)
  expect_equal(
    types[c("GPP", "TotSoilCarb", "not_a_standard_var")],
    c(GPP = "flux", TotSoilCarb = "pool", not_a_standard_var = "unknown")
  )
})

test_that("only the manifest's ensemble runs are read", {
  ens <- local_ensemble()
  sa_run <- data.frame(run_id = "SA-1", site_id = "s1", ens_num = NA, type = "SA")
  manifest <- utils::read.csv(file.path(ens$pecandir, "runs_manifest.csv"))
  write_manifest(ens$pecandir, rbind(manifest, sa_run))
  write_daily_nc(ens$outdir, "SA-1", list(GPP = c(99, 99, 99)))

  out <- read.ensemble.ts.efi(
    ens$pecandir, ens$outdir, "GPP", "2001-01-01", "2001-01-03"
  )

  expect_false(99 %in% out$prediction)
  expect_equal(nrow(out), 4 * 3)
})

test_that("ens.run.ids replaces the manifest", {
  ens <- local_ensemble()
  runs <- data.frame(run_id = "ENS-00002-s1", site_id = "s1", ens_num = 2)

  out <- read.ensemble.ts.efi(
    ens$pecandir, ens$outdir, "GPP", "2001-01-01", "2001-01-03", ens.run.ids = runs
  )

  expect_equal(unique(out$parameter), 2)
  expect_equal(out$prediction, 2 * c(1, 2, 3))
})

test_that("only dates from start.date through end.date are kept", {
  ens <- local_ensemble()

  out <- read.ensemble.ts.efi(
    ens$pecandir, ens$outdir, "GPP", "2001-01-02", "2001-01-02"
  )

  expect_equal(unique(format(out$datetime, "%Y-%m-%d")), "2001-01-02")
  expect_equal(nrow(out), 4)
})

test_that("a run without output is left out", {
  ens <- local_ensemble()
  unlink(file.path(ens$outdir, "ENS-00001-s2"), recursive = TRUE)
  dir.create(file.path(ens$outdir, "ENS-00001-s2"))

  out <- read.ensemble.ts.efi(
    ens$pecandir, ens$outdir, "GPP", "2001-01-01", "2001-01-03"
  )

  expect_equal(nrow(out), 3 * 3)
  expect_false(any(out$site_id == "s2" & out$parameter == 1))
})
