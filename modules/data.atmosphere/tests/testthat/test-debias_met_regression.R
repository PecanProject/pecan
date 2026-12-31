context("debias.met.regression")

make_debias_input <- function(offset = 0, n_ens = 2, years = 2000:2001) {
  time <- expand.grid(DOY = 1:365, Year = years)[, c("Year", "DOY")]
  time$Hour <- 0
  d <- 2 * pi * (time$DOY - 1) / 365
  base <- 280 + 10 * sin(d) + offset
  values <- lapply(
    seq_len(n_ens),
    function(i) base + 0.1 * i * sin(d * 2) + 0.05 * i
  )
  names(values) <- paste0("ens", seq_len(n_ens))
  list(time = time, air_temperature = as.data.frame(values))
}

test_that("pair.ens compares ensemble column counts", {
  train <- make_debias_input(0, 2)
  source <- make_debias_input(-1, 2)

  expect_no_error(
    suppressWarnings(
      debias.met.regression(
        train.data = train,
        source.data = source,
        n.ens = 2,
        vars.debias = "air_temperature",
        pair.ens = TRUE,
        save.diagnostics = FALSE,
        outfolder = tempdir(),
        lat.in = 0,
        lon.in = 0,
        ens.name = "test"
      )
    )
  )

  source_one <- make_debias_input(-1, 1)
  expect_error(
    suppressWarnings(
      debias.met.regression(
        train.data = train,
        source.data = source_one,
        n.ens = 2,
        vars.debias = "air_temperature",
        pair.ens = TRUE,
        save.diagnostics = FALSE,
        outfolder = tempdir(),
        lat.in = 0,
        lon.in = 0,
        ens.name = "test"
      )
    ),
    "Cannot pair ensembles of different size"
  )
})
