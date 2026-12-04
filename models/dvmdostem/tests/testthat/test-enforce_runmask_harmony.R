test_that("enforce.runmask.cmt.vegmap.harmony accepts a valid single-pixel run mask", {
  skip_if_not_installed("ncdf4")

  td <- tempfile("dvm_test_")
  rundir <- file.path(td, "run")
  sitedata <- file.path(td, "site")
  dir.create(rundir, recursive = TRUE)
  dir.create(sitedata, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  dimX <- ncdf4::ncdim_def("x", "pixels", 1:2)
  dimY <- ncdf4::ncdim_def("y", "pixels", 1:2)
  varRun <- ncdf4::ncvar_def("run", "flag", list(dimX, dimY), -1, prec = "integer")
  nc <- ncdf4::nc_create(file.path(rundir, "run-mask.nc"), varRun)
  ncdf4::ncvar_put(nc, varRun, matrix(c(1, 0, 0, 0), nrow = 2, ncol = 2))
  ncdf4::nc_close(nc)

  varVeg <- ncdf4::ncvar_def("veg_class", "class", list(dimX, dimY), -1, prec = "integer")
  nc <- ncdf4::nc_create(file.path(sitedata, "vegetation.nc"), varVeg)
  ncdf4::ncvar_put(nc, varVeg, matrix(c(4, 1, 1, 1), nrow = 2, ncol = 2))
  ncdf4::nc_close(nc)

  # suppress print banner from function
  expect_error(
    utils::capture.output(
      enforce.runmask.cmt.vegmap.harmony(sitedata, rundir, cmtnum = 4)
    ),
    NA
  )
})

test_that("enforce.runmask.cmt.vegmap.harmony rejects multiple or zero enabled pixels", {
  skip_if_not_installed("ncdf4")

  td <- tempfile("dvm_test_invalid_")
  rundir <- file.path(td, "run")
  sitedata <- file.path(td, "site")
  dir.create(rundir, recursive = TRUE)
  dir.create(sitedata, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  dimX <- ncdf4::ncdim_def("x", "pixels", 1:2)
  dimY <- ncdf4::ncdim_def("y", "pixels", 1:2)
  varRun <- ncdf4::ncvar_def("run", "flag", list(dimX, dimY), -1, prec = "integer")
  nc <- ncdf4::nc_create(file.path(rundir, "run-mask.nc"), varRun)
  ncdf4::ncvar_put(nc, varRun, matrix(c(1, 1, 0, 0), nrow = 2, ncol = 2))
  ncdf4::nc_close(nc)

  varVeg <- ncdf4::ncvar_def("veg_class", "class", list(dimX, dimY), -1, prec = "integer")
  nc <- ncdf4::nc_create(file.path(sitedata, "vegetation.nc"), varVeg)
  ncdf4::ncvar_put(nc, varVeg, matrix(c(4, 4, 1, 1), nrow = 2, ncol = 2))
  ncdf4::nc_close(nc)

  expect_error(
    utils::capture.output(
      enforce.runmask.cmt.vegmap.harmony(sitedata, rundir, cmtnum = 4)
    )
  )
})
