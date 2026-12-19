# Tests for read.sa.output

quantiles <- c("15.9", "50", "84.1")

# one manifest shared by two sites, as a multisite run writes it
write_two_site_manifest <- function(dir) {
  sites <- rep(c(1001, 1002), each = 3)
  manifest <- data.frame(
    run_id   = paste(c("lo", "med", "hi"), sites, sep = "-"),
    site_id  = sites,
    pft_name = "pft1",
    trait    = "SLA",
    quantile = quantiles,
    type     = "Sensitivity"
  )
  utils::write.csv(manifest, file.path(dir, "runs_manifest.csv"), row.names = FALSE)
}

site_run_ids <- function(site) {
  design <- data.frame(
    sa_pft      = c(NA, "pft1", "pft1"),
    sa_trait    = c(NA, "SLA", "SLA"),
    sa_quantile = c("50", "15.9", "84.1")
  )
  sa_run_id_table(design, paste(c("med", "lo", "hi"), site, sep = "-"))
}

read_sla <- function(dir, sa.run.ids) {
  # each run's output is the site in its run id
  mockery::stub(read.sa.output, "PEcAn.utils::read.output",
                function(runid, ...) list(NPP = as.numeric(sub(".*-", "", runid))))
  read.sa.output(
    traits = "SLA", quantiles = quantiles, pecandir = dir, outdir = dir,
    pft.name = "pft1", start.year = 2001, end.year = 2001,
    variable = list(expression = "NPP", variables = "NPP"),
    sa.run.ids = sa.run.ids
  )
}


test_that("each site reads its own runs when sites share a manifest", {
  dir <- withr::local_tempdir()
  write_two_site_manifest(dir)

  expect_equal(read_sla(dir, site_run_ids(1001))$SLA, rep(1001, 3))
  expect_equal(read_sla(dir, site_run_ids(1002))$SLA, rep(1002, 3))
})


test_that("without run ids, runs are looked up in the manifest", {
  dir <- withr::local_tempdir()
  write_two_site_manifest(dir)
  manifest <- utils::read.csv(file.path(dir, "runs_manifest.csv"))
  utils::write.csv(manifest[manifest$site_id == 1001, ],
                   file.path(dir, "runs_manifest.csv"), row.names = FALSE)

  expect_equal(read_sla(dir, NULL)$SLA, rep(1001, 3))
})

write_sa_output_nc <- function(dir, run_id, values) {
  run_dir <- file.path(dir, run_id)
  dir.create(run_dir)
  time <- ncdf4::ncdim_def(
    "time", "days since 2001-01-01", seq_along(values[[1]]) - 1
  )
  vars <- lapply(names(values), function(name) {
    ncdf4::ncvar_def(name, "kg m-2 s-1", list(time), -9999)
  })
  nc <- ncdf4::nc_create(file.path(run_dir, "2001.nc"), vars)
  on.exit(ncdf4::nc_close(nc))
  for (name in names(values)) {
    ncdf4::ncvar_put(nc, name, values[[name]])
  }
}

read_sa_runs <- function(dir, run_ids, variable) {
  quantiles <- as.character(seq_along(run_ids))
  utils::write.csv(data.frame(
    run_id = run_ids, pft_name = "pft1", trait = "SLA",
    quantile = quantiles, type = "Sensitivity"
  ), file.path(dir, "runs_manifest.csv"), row.names = FALSE)
  read.sa.output(
    traits = "SLA", quantiles = quantiles, pecandir = dir, outdir = dir,
    pft.name = "pft1", start.year = 2001, end.year = 2001,
    variable = variable
  )$SLA
}

test_that("missing sensitivity runs do not reuse neighboring quantile outputs", {
  skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  write_sa_output_nc(dir, "valid", list(NPP = c(10, 20)))
  dir.create(file.path(dir, "empty"))
  variable <- list(expression = "NPP", variables = "NPP")

  expect_identical(read_sa_runs(dir, c("valid", "empty"), variable),
                   c(15, NA_real_))
  expect_identical(read_sa_runs(dir, c("empty", "valid"), variable),
                   c(NA_real_, 15))
})

test_that("partial sensitivity outputs keep present variables and reset missing ones", {
  skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  write_sa_output_nc(dir, "both", list(GPP = c(10, 20), NPP = c(2, 4)))
  write_sa_output_nc(dir, "gpp", list(GPP = c(4, 6)))
  write_sa_output_nc(dir, "npp", list(NPP = c(3, 9)))
  ids <- c("both", "gpp", "npp")
  variable <- list(expression = "GPP + NPP", variables = c("GPP", "NPP"))

  expect_identical(read_sa_runs(dir, ids, variable),
                   c(18, NA_real_, NA_real_))
  variable$expression <- "sum(GPP, NPP, na.rm = TRUE)"
  expect_identical(read_sa_runs(dir, ids, variable), c(36, 10, 12))
})

test_that("discovered sensitivity variables are refreshed for each run", {
  skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  write_sa_output_nc(dir, "both", list(GPP = c(2, 4), NPP = c(3, 5)))
  write_sa_output_nc(dir, "npp", list(NPP = c(7, 9)))
  variable <- list(expression = "sum(get0('GPP'), NPP, na.rm = TRUE)")

  expect_identical(read_sa_runs(dir, c("npp", "both", "npp"), variable),
                   c(16, 14, 16))
})
