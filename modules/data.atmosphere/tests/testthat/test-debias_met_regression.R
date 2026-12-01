test_that("debias.met.regression pairs matching multi-column ensembles when pair.ens = TRUE", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("ncdf4")

  set.seed(1)
  ndays <- 20
  hours <- c(0, 6, 12, 18)
  n <- ndays * length(hours)

  train.data <- list(
    time = data.frame(
      Year = rep(2000, n),
      DOY = rep(seq_len(ndays), each = length(hours)),
      Hour = rep(hours, ndays)
    ),
    air_temperature = data.frame(
      ens1 = stats::rnorm(n, 280, 3),
      ens2 = stats::rnorm(n, 281, 3)
    )
  )

  source.data <- list(
    time = data.frame(
      Year = rep(2000, n),
      DOY = rep(seq_len(ndays), each = length(hours)),
      Hour = rep(hours, ndays)
    ),
    air_temperature = data.frame(
      ens1 = stats::rnorm(n, 279, 3),
      ens2 = stats::rnorm(n, 280, 3)
    )
  )

  outdir <- tempfile("debias_pair_ens_")
  dir.create(outdir)
  on.exit(unlink(outdir, recursive = TRUE), add = TRUE)

  suppressWarnings(
    debias.met.regression(
      train.data = train.data,
      source.data = source.data,
      n.ens = 2,
      vars.debias = "air_temperature",
      pair.ens = TRUE,
      save.diagnostics = FALSE,
      ens.name = "testens",
      lat.in = 40,
      lon.in = -88,
      outfolder = outdir
    )
  )

  expect_true(file.exists(file.path(outdir, "testens_1", "testens.1.2000.nc")))
  expect_true(file.exists(file.path(outdir, "testens_2", "testens.2.2000.nc")))
})

test_that("debias.met.regression errors when pair.ens = TRUE and ensemble sizes differ", {
  train.data <- list(
    time = data.frame(Year = c(2000, 2000), DOY = c(1, 1), Hour = c(0, 1)),
    air_temperature = data.frame(ens1 = c(280, 281), ens2 = c(282, 283))
  )

  source.data <- list(
    time = data.frame(Year = c(2000, 2000), DOY = c(1, 1), Hour = c(0, 1)),
    air_temperature = data.frame(ens1 = c(279, 280), ens2 = c(281, 282), ens3 = c(283, 284))
  )

  expect_error(
    suppressWarnings(
      debias.met.regression(
        train.data = train.data,
        source.data = source.data,
        n.ens = 2,
        vars.debias = "air_temperature",
        pair.ens = TRUE,
        save.diagnostics = FALSE,
        outfolder = tempfile("debias_mismatch_")
      )
    ),
    "Cannot pair ensembles of different size"
  )
})
