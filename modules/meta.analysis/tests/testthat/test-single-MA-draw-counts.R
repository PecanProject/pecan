test_that("single.MA returns consistent draw counts with and without retry", {
  skip_if_not_installed("rjags")
  skip_if_not_installed("mockery")
  skip_on_cran()

  # Check that JAGS is available
  jags_available <- tryCatch({
    rjags::jags.model(
      textConnection("model { x ~ dnorm(0, 1) }"),
      data = list(),
      n.chains = 1,
      quiet = TRUE
    )
    TRUE
  }, error = function(e) FALSE)

  skip_if(!jags_available, "JAGS not available")

  # Prepare realistic data for single.MA()
  raw_data <- create_test_trait_data(
    n_obs = 15,
    trait_mean = 20,
    trait_sd = 2
  )

  jagged_data <- PEcAn.MA::jagify(raw_data)

  # Keep only the columns used by the JAGS model
  jagged_data <- jagged_data[, c(
    "Y", "n", "site", "trt", "ghs", "obs.prec"
  )]

  prior <- create_test_priors("SLA")

  retry_model_file <- tempfile(fileext = ".bug")
  normal_model_file <- tempfile(fileext = ".bug")

  on.exit(unlink(c(retry_model_file, normal_model_file)), add = TRUE)

  # Control the convergence check to test both execution paths
  gelman_diag_called <- 0
  mock_mpsrf <- 1.3

  mockery::stub(
    PEcAn.MA::single.MA,
    "coda::gelman.diag",
    function(...) {
      gelman_diag_called <<- gelman_diag_called + 1
      list(mpsrf = mock_mpsrf)
    }
  )

  # Test the retry path (mpsrf > 1.2)
  retry_result <- PEcAn.MA::single.MA(
    data = jagged_data,
    j.chains = 4,
    j.iter = 3000,
    tauA = 1,
    tauB = 1,
    prior = prior,
    jag.model.file = retry_model_file,
    overdispersed = FALSE
  )

  expect_s3_class(retry_result, "mcmc.list")
  expect_length(retry_result, 4)

  retry_draws <- vapply(retry_result, nrow, integer(1))

  expect_equal(
    unname(retry_draws),
    rep(1500L, 4)
  )

  # Test the normal path (mpsrf <= 1.2)
  mock_mpsrf <- 1.1

  normal_result <- PEcAn.MA::single.MA(
    data = jagged_data,
    j.chains = 4,
    j.iter = 3000,
    tauA = 1,
    tauB = 1,
    prior = prior,
    jag.model.file = normal_model_file,
    overdispersed = FALSE
  )

  expect_equal(gelman_diag_called, 2)
  expect_s3_class(normal_result, "mcmc.list")
  expect_length(normal_result, 4)

  normal_draws <- vapply(normal_result, nrow, integer(1))

  expect_equal(
    unname(normal_draws),
    rep(1500L, 4)
  )
})
