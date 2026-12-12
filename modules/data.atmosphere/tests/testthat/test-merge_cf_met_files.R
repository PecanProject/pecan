write_cf_merge_fixture <- function(path, times, values, dims = "time",
                                   longitude = 1, time_units = "days since 1700-01-01",
                                   other_values = NULL) {
  time_dim <- ncdf4::ncdim_def("time", time_units, times)
  lon_dim <- ncdf4::ncdim_def("longitude", "degrees_east", longitude)
  lat_dim <- ncdf4::ncdim_def("latitude", "degrees_north", 1)
  dimensions <- list(time = time_dim, longitude = lon_dim, latitude = lat_dim)[dims]
  var <- ncdf4::ncvar_def("air_temperature", "K", dimensions,
                         missval = -9999, prec = "double")
  vars <- if (is.null(other_values)) var else list(
    var, ncdf4::ncvar_def("precipitation_flux", "kg m-2 s-1", dimensions,
                         missval = -9999, prec = "double")
  )
  nc <- ncdf4::nc_create(path, vars)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  ncdf4::ncvar_put(nc, "air_temperature", values)
  if (!is.null(other_values)) {
    ncdf4::ncvar_put(nc, "precipitation_flux", other_values)
  }
}

test_that("merge_cf_met_files fills NA values only", {

  skip_if_not_installed("ncdf4")

  tmp <- tempdir()

  primary <- file.path(tmp, "primary.nc")
  secondary <- file.path(tmp, "secondary.nc")
  out <- file.path(tmp, "out.nc")

  # ---- define dimensions and variable
  dim_t <- ncdf4::ncdim_def(
    name  = "time",
    units = "days",
    vals  = 1:3
  )

  var_tair <- ncdf4::ncvar_def(
    name     = "air_temperature",
    units    = "K",
    dim      = dim_t,
    missval  = NA_real_,
    prec     = "double"
  )

  # ---- create primary file (contains NA)
  nc_primary <- ncdf4::nc_create(primary, vars = var_tair)
  ncdf4::ncvar_put(
    nc_primary,
    varid = "air_temperature",
    vals  = c(280, NA, 282)
  )
  ncdf4::nc_close(nc_primary)

  # ---- create secondary file (no NA)
  nc_secondary <- ncdf4::nc_create(secondary, vars = var_tair)
  ncdf4::ncvar_put(
    nc_secondary,
    varid = "air_temperature",
    vals  = c(281, 281, 281)
  )
  ncdf4::nc_close(nc_secondary)

  # ---- run merge
  result <- merge_cf_met_files(
    primary_cf   = primary,
    secondary_cf = secondary,
    vars         = "air_temperature",
    out_file     = out
  )


  # ---- verify output path returned
  expect_identical(result, out)
  expect_true(file.exists(out))

  # ---- verify merged values
  nc_out <- ncdf4::nc_open(out)
  vals <- ncdf4::ncvar_get(nc_out, "air_temperature")
  ncdf4::nc_close(nc_out)

  expect_equal(as.numeric(vals), c(280, 281, 282))
})

test_that("aligned merge fills matched gaps and preserves the primary time axis", {
  skip_if_not_installed("ncdf4")
  skip_if_not_installed("PEcAn.utils")
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  primary <- file.path(tmp, "primary.nc")
  secondary <- file.path(tmp, "secondary.nc")
  out <- file.path(tmp, "out.nc")

  write_cf_merge_fixture(primary, 0:4, c(10, 20, NA, 40, 50), other_values = 5:9)
  write_cf_merge_fixture(secondary, 1:3, c(21, 31, 41))
  checksums <- tools::md5sum(c(primary, secondary))

  expect_identical(merge_cf_met_files(primary, secondary, "air_temperature",
                                      out, align_time = TRUE), out)
  expect_true(file.exists(out))
  local({
    nc <- ncdf4::nc_open(out)
    on.exit(ncdf4::nc_close(nc), add = TRUE)
    expect_equal(as.numeric(ncdf4::ncvar_get(nc, "air_temperature")),
                 c(10, 20, 31, 40, 50))
    expect_equal(as.numeric(ncdf4::ncvar_get(nc, "precipitation_flux")), 5:9)
    expect_identical(nc$var$precipitation_flux$units, "kg m-2 s-1")
    expect_equal(as.numeric(ncdf4::ncvar_get(nc, "time")), 0:4)
    expect_equal(nc$var$air_temperature$varsize, 5)
  })
  expect_identical(tools::md5sum(c(primary, secondary)), checksums)

  write_cf_merge_fixture(primary, 0:2, c(NA, 0, NA))
  write_cf_merge_fixture(secondary, 1:3, c(99, 120, 130))
  expect_identical(merge_cf_met_files(primary, secondary, "air_temperature",
                                      out, align_time = TRUE), out)
  local({
    nc <- ncdf4::nc_open(out)
    on.exit(ncdf4::nc_close(nc), add = TRUE)
    expect_equal(as.numeric(ncdf4::ncvar_get(nc, "air_temperature")), c(NA, 0, 120))
    expect_equal(as.numeric(ncdf4::ncvar_get(nc, "time")), 0:2)
  })

  write_cf_merge_fixture(primary, 0:2, c(NA, 2, 3))
  write_cf_merge_fixture(secondary, 0:2, c(10, 20, 30))
  expect_identical(merge_cf_met_files(primary, secondary, "air_temperature",
                                      out, align_time = TRUE), out)
  local({
    nc <- ncdf4::nc_open(out)
    on.exit(ncdf4::nc_close(nc), add = TRUE)
    expect_equal(as.numeric(ncdf4::ncvar_get(nc, "air_temperature")), c(10, 2, 3))
  })

  write_cf_merge_fixture(primary, 0, 0)
  write_cf_merge_fixture(secondary, 0, 99)
  expect_identical(merge_cf_met_files(primary, secondary, "air_temperature",
                                      out, align_time = TRUE), out)
  expect_identical(unname(tools::md5sum(out)), unname(tools::md5sum(primary)))

  write_cf_merge_fixture(primary, 0, NA)
  merge_cf_met_files(primary, secondary, "air_temperature", out, align_time = TRUE)
  local({
    nc <- ncdf4::nc_open(out)
    on.exit(ncdf4::nc_close(nc), add = TRUE)
    expect_equal(as.numeric(ncdf4::ncvar_get(nc, "air_temperature")), 99)
  })
})

test_that("aligned merge supports singleton spatial dimensions in either order", {
  skip_if_not_installed("ncdf4")
  skip_if_not_installed("PEcAn.utils")
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  primary <- file.path(tmp, "primary.nc")
  secondary <- file.path(tmp, "secondary.nc")
  out <- file.path(tmp, "out.nc")

  for (dims in list(c("longitude", "latitude", "time"),
                    c("time", "latitude", "longitude"))) {
    secondary_dims <- if (dims[1] == "time") c("longitude", "latitude", "time") else
      c("time", "latitude", "longitude")
    write_cf_merge_fixture(primary, 0:4, c(NA, 0, NA, NA, NA), dims)
    write_cf_merge_fixture(secondary,
                           as.numeric(as.POSIXct("1700-01-01", tz = "UTC")) + 86400 * (1:3),
                           c(99, 120, NA), secondary_dims,
                           time_units = "seconds since 1970-01-01")
    expect_identical(merge_cf_met_files(primary, secondary, "air_temperature",
                                        out, align_time = TRUE), out)
    local({
      nc <- ncdf4::nc_open(out)
      on.exit(ncdf4::nc_close(nc), add = TRUE)
      expect_equal(as.numeric(ncdf4::ncvar_get(nc, "air_temperature")),
                   c(NA, 0, 120, NA, NA))
      expect_equal(vapply(nc$var$air_temperature$dim, function(d) d$name, character(1)), dims)
      expect_equal(nc$var$air_temperature$varsize,
                   if (dims[1] == "time") c(5, 1, 1) else c(1, 1, 5))
    })
  }
})

test_that("aligned merge rejects variables with multiple observations per time", {
  skip_if_not_installed("ncdf4")
  skip_if_not_installed("PEcAn.utils")
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  primary <- file.path(tmp, "primary.nc")
  secondary <- file.path(tmp, "secondary.nc")
  out <- file.path(tmp, "out.nc")

  for (multi_site_input in c("primary", "secondary")) {
    write_cf_merge_fixture(primary, 0:2, c(NA, 2, 3))
    write_cf_merge_fixture(secondary, 0:2, c(10, 20, 30))
    write_cf_merge_fixture(if (multi_site_input == "primary") primary else secondary,
                           0:2, 1:6, c("longitude", "time"), longitude = 1:2)
    expect_error(merge_cf_met_files(primary, secondary, "air_temperature",
                                    out, align_time = TRUE), "air_temperature.*non-time")
    expect_false(file.exists(out))
  }
})

test_that("aligned merge rejects missing time dimensions and disjoint timestamps", {
  skip_if_not_installed("ncdf4")
  skip_if_not_installed("PEcAn.utils")
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  primary <- file.path(tmp, "primary.nc")
  secondary <- file.path(tmp, "secondary.nc")
  out <- file.path(tmp, "out.nc")

  write_cf_merge_fixture(primary, 0:2, c(1, 2, 3))
  write_cf_merge_fixture(secondary, 4:6, c(4, 5, 6))
  expect_error(merge_cf_met_files(primary, secondary, "air_temperature",
                                  out, align_time = TRUE), "No overlapping CF time")
  expect_false(file.exists(out))

  time_dim <- ncdf4::ncdim_def("time", "days since 1700-01-01", 0:2)
  lon_dim <- ncdf4::ncdim_def("longitude", "degrees_east", 1)
  air <- ncdf4::ncvar_def("air_temperature", "K", lon_dim, missval = -9999)
  marker <- ncdf4::ncvar_def("marker", "1", time_dim)
  local({
    nc <- ncdf4::nc_create(primary, list(air, marker))
    on.exit(ncdf4::nc_close(nc), add = TRUE)
    ncdf4::ncvar_put(nc, "air_temperature", 10)
  })
  write_cf_merge_fixture(secondary, 0:2, c(4, 5, 6))
  expect_error(merge_cf_met_files(primary, secondary, "air_temperature",
                                  out, align_time = TRUE), "air_temperature.*time dimension")
  expect_false(file.exists(out))

  time_dim <- ncdf4::ncdim_def("time", "", 1:3, create_dimvar = FALSE)
  air <- ncdf4::ncvar_def("air_temperature", "K", time_dim, missval = -9999)
  local({
    nc <- ncdf4::nc_create(primary, air)
    on.exit(ncdf4::nc_close(nc), add = TRUE)
    ncdf4::ncvar_put(nc, "air_temperature", 1:3)
  })
  expect_error(merge_cf_met_files(primary, secondary, "air_temperature",
                                  out, align_time = TRUE), "Primary CF file does not contain a 'time' variable")
  expect_false(file.exists(out))
})
