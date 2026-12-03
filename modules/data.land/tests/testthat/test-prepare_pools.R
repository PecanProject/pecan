test_that("prepare_pools converts carbon pools from the units in the file", {
  write_ic <- function(units) {
    path <- withr::local_tempfile(fileext = ".nc", .local_envir = parent.frame())
    time_dim <- ncdf4::ncdim_def("time", "days since 2025-01-01", 0)
    soil_var <- ncdf4::ncvar_def("soil_organic_carbon_content", units, time_dim)
    nc <- ncdf4::nc_create(path, soil_var)
    ncdf4::ncvar_put(nc, soil_var, 5000)
    ncdf4::nc_close(nc)
    path
  }

  expect_equal(prepare_pools(write_ic("g C m-2"))$soil, 5)
  expect_error(prepare_pools(write_ic("kg kg-1")), "not convertible")
})
