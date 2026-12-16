test_that("MODIS phenology preserves automatic core selection and caps explicit cores", {
  skip_if_not_installed("testthat", minimum_version = "3.2.0")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("lubridate")

  calls <- list()
  testthat::local_mocked_bindings(
    call_MODIS = function(var, site_info, run_parallel, ncores, ...) {
      calls[[length(calls) + 1L]] <<- list(var, run_parallel, ncores)
      data.frame(
        calendar_date = as.Date("2024-01-01"),
        site_id = site_info$site_id,
        lat = site_info$lat,
        lon = site_info$lon,
        data = switch(var,
          Greenup = as.integer(as.Date("2024-04-01")),
          Greendown = as.integer(as.Date("2024-10-01")),
          QA = 0L
        )
      )
    },
    .package = "PEcAn.data.remote"
  )

  site <- data.frame(site_id = "test", lat = 42, lon = -71)
  outdir <- tempfile("modis-phenology-")
  dir.create(outdir)
  on.exit(unlink(outdir, recursive = TRUE), add = TRUE)

  for (parallel in c(TRUE, FALSE)) {
    for (cores in list(NULL, 1L, 12L)) {
      calls <- list()
      expected <- if (identical(cores, 12L)) 10 else cores
      path <- extract_phenology_MODIS(
        site, "2024-01-01", "2024-12-31", outdir,
        run_parallel = parallel, ncores = cores
      )
      expect_identical(calls, list(
        list("Greenup", parallel, expected),
        list("Greendown", parallel, expected),
        list("QA", parallel, expected)
      ))
      result <- utils::read.csv(path)
      expect_equal(result[c("year", "leafonday", "leafoffday")],
                   data.frame(year = 2024L, leafonday = 92L, leafoffday = 275L))
    }
  }
})
