context("met2model")

outfolder <- tempfile()
setup(dir.create(outfolder, showWarnings = FALSE))
teardown(unlink(outfolder, recursive = TRUE))

add_gaps_to_nc <- function(src_nc, gapped_nc,
                           indices = c(1:5, 10, 15:30),
                           varname = "eastward_wind") {
  file.copy(src_nc, gapped_nc)
  nc <- ncdf4::nc_open(gapped_nc, write = TRUE)
  v <- ncdf4::ncvar_get(nc, varname)
  v[indices] <- NA
  ncdf4::ncvar_put(nc, varname, v)
  ncdf4::nc_close(nc)
}

test_that("Met conversion runs without error", {
  nc_path <- system.file(
    "test-data",
    "CRUNCEP.2000.nc",
    package = "PEcAn.utils"
  )
  in.path <- dirname(nc_path)
  in.prefix <- "CRUNCEP"
  start_date <- "2000-01-01"
  end_date <- "2000-12-31"
  result <- met2model.SIPNET(in.path, in.prefix, outfolder, start_date, end_date)
  expect_s3_class(result, "data.frame")
  expect_true(file.exists(result[["file"]][[1]]))
})

test_that("Missing data throws an error", {
  full_nc <- system.file("test-data", "CRUNCEP.2000.nc", package = "PEcAn.utils")
  withr::with_tempdir({
    add_gaps_to_nc(full_nc, "gapped.2000.nc")
    msg <- capture.output(
      result <- met2model.SIPNET(
        in.path = ".",
        in.prefix = "gapped",
        outfolder = ".",
        start_date = "2000-01-01",
        end_date = "2000-12-31"
      ),
      type = "message"
    )
    expect_match(msg, "22 (of 1464 total) rows", all = FALSE, fixed = TRUE)
    expect_null(result)
    expect_length(list.files(".", "*.clim"), 0)
  })
})


test_that("clim format switch", {
  full_nc <- system.file("test-data", "CRUNCEP.2000.nc", package = "PEcAn.utils")

  outdir1 <- withr::local_tempdir()
  outdir2 <- withr::local_tempdir()

  res1 <- met2model.SIPNET(
    in.path = dirname(full_nc),
    in.prefix = "CRUNCEP",
    outfolder = outdir1,
    start_date = "2000-01-01",
    end_date = "2000-12-31",
    clim_format_version = "v1"
  )
  res2 <- met2model.SIPNET(
    in.path = dirname(full_nc),
    in.prefix = "CRUNCEP",
    outfolder = outdir2,
    start_date = "2000-01-01",
    end_date = "2000-12-31",
    clim_format_version = "v2"
  )

  expect_true(file.exists(res1$file[[1]]))
  clim1 <- read.table(res1$file[[1]], header = FALSE, sep = "")
  expect_equal(ncol(clim1), 14)
  expect_true(all(clim1[, 1] == 0))
  expect_true(all(clim1[, 14] == 0.6))

  expect_true(file.exists(res2$file[[1]]))
  clim2 <- read.table(res2$file[[1]], header = FALSE, sep = "")
  expect_equal(ncol(clim2), 12)
  expect_true(all(clim1[, 2:13] == clim2))
})

test_that("Missing soil temperature always uses the causal filter", {
  src <- system.file("test-data", "CRUNCEP.2000.nc", package = "PEcAn.utils")
  nc <- ncdf4::nc_open(src)
  air <- ncdf4::ncvar_get(nc, "air_temperature") - 273.15
  lat <- ncdf4::ncvar_get(nc, "latitude")
  ncdf4::nc_close(nc)

  out <- withr::local_tempdir()
  read_soil <- function(...) {
    result <- met2model.SIPNET(
      dirname(src), "CRUNCEP", out, "2000-01-01", "2000-12-31",
      overwrite = TRUE, ...
    )
    utils::read.table(result$file[[1]])[[6]]
  }

  # The fixture has four records per day. Use an independent recurrence
  # and the same output precision as the .clim writer.
  expected <- function(forcing, tau) {
    decay <- exp(-0.25 / tau)
    soil <- Reduce(function(prev, x) decay * prev + (1 - decay) * x,
                   forcing, accumulate = TRUE)
    as.numeric(format(soil, digits = 4))
  }

  default <- read_soil()
  expect_equal(default, expected(air, 15))
  expect_equal(read_soil(pfr_sites = NULL), default)
  site <- data.frame(index = 1L, is_permafrost = FALSE, sand_pct = 40)
  tau <- -19.822558 + 0.691479 * lat + 0.035727 * site$sand_pct
  expect_equal(read_soil(pfr_sites = site), expected(air, tau))

  site$is_permafrost <- TRUE
  forcing <- -0.6322846 + 0.8057916 * pmax(air, 0) + 0.2547151 * pmin(air, 0)
  tau <- max(-89.857348 + 1.471765 * lat - 0.040394 * site$sand_pct, 0.125)
  expect_equal(read_soil(pfr_sites = site), expected(forcing, tau))
  site$sand_pct <- NA_real_
  expect_equal(read_soil(pfr_sites = site), expected(forcing, 15))
  site$is_permafrost <- NA
  expect_equal(read_soil(pfr_sites = site), default)
})

test_that("NetCDF soil temperature takes precedence over the PFR model", {
  src <- system.file("test-data", "CRUNCEP.2000.nc", package = "PEcAn.utils")
  out <- withr::local_tempdir()
  path <- file.path(out, "measured.2000.nc")
  file.copy(src, path, copy.mode = FALSE)
  nc <- ncdf4::nc_open(path, write = TRUE)
  soil <- ncdf4::ncvar_def("soil_temperature", "K", list(nc$dim$time), prec = "double")
  nc <- ncdf4::ncvar_add(nc, soil)
  ncdf4::ncvar_put(nc, "soil_temperature", rep(283.15, nc$dim$time$len))
  ncdf4::nc_close(nc)

  result <- met2model.SIPNET(
    out, "measured", out, "2000-01-01", "2000-12-31",
    pfr_sites = data.frame(index = 1L, is_permafrost = TRUE, sand_pct = 40)
  )
  expect_true(all(utils::read.table(result$file[[1]])[[6]] == 10))
})
