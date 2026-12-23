## Tests for flux.uncertainty()
##
## flux.uncertainty() fits separate error-vs-magnitude slopes for positive
## (slopeP) and negative (slopeN) fluxes. Callers build parameter vectors with
## c(intercept, slopeP, slopeN), so the result must always contain all three,
## each of length 1:
##   - both fitted: each has its own slope
##   - only one fitted: the other is set equal to it
##   - neither fitted: both are NA (with a logged warning)
## Previously a missing positive model raised "object 'mp' not found", and a
## missing negative model dropped slopeN from the result.

## Helper: create paired flux measurements where even-indexed values
## (which become the "magnitude" in flux.uncertainty) span a requested range.
make_flux_series <- function(range_lo, range_hi, n_pairs = 80, sd_noise = 0.2, seed = 1) {
  set.seed(seed)
  base <- seq(range_lo, range_hi, length.out = n_pairs)
  # interleave: odd positions = one reading, even positions = paired reading
  meas <- as.vector(rbind(
    base + stats::rnorm(n_pairs, sd = sd_noise),
    base + stats::rnorm(n_pairs, sd = sd_noise)
  ))
  QC <- rep(0L, length(meas))
  list(measurement = meas, QC = QC)
}

run_flux_uncertainty <- function(d, ...) {
  capture.output(val <- flux.uncertainty(d$measurement, QC = d$QC, ...))
  val
}

expect_complete_result <- function(val) {
  expect_type(val, "list")
  expect_true(all(c("mag", "err", "bias", "n", "intercept", "slopeP", "slopeN") %in% names(val)))
  expect_length(val$intercept, 1)
  expect_length(val$slopeP, 1)
  expect_length(val$slopeN, 1)
}

test_that("both slopes are fitted for mixed positive/negative flux", {
  val <- run_flux_uncertainty(make_flux_series(-15, 15), bin.num = 8, minBin = 3)
  expect_complete_result(val)
  expect_false(is.na(val$slopeP))
  expect_false(is.na(val$slopeN))
})

test_that("slopeP falls back to slopeN when the positive model cannot be fitted", {
  # Almost entirely negative: positive side has too few points per bin
  val <- run_flux_uncertainty(make_flux_series(-20, 0.5, seed = 3), bin.num = 8, minBin = 5)
  expect_complete_result(val)
  expect_false(is.na(val$slopeN))
  expect_equal(val$slopeP, val$slopeN)
})

test_that("slopeN falls back to slopeP when the negative model cannot be fitted", {
  # Almost entirely positive: negative side has too few points per bin
  val <- run_flux_uncertainty(make_flux_series(-0.5, 20, seed = 3), bin.num = 8, minBin = 5)
  expect_complete_result(val)
  expect_false(is.na(val$slopeP))
  expect_equal(val$slopeN, val$slopeP)
})

test_that("both slopes are NA, not missing or an error, when neither model can be fitted", {
  # All negative: no zero-crossing bin and no positive bins (the original crash)
  neg <- make_flux_series(-20, -2)
  val <- run_flux_uncertainty(neg, bin.num = 5, minBin = 3)
  expect_complete_result(val)
  expect_true(is.na(val$slopeP))
  expect_true(is.na(val$slopeN))
  expect_true(is.na(val$intercept))

  # All positive behaves the same way
  pos <- make_flux_series(2, 20)
  val <- run_flux_uncertainty(pos, bin.num = 5, minBin = 3)
  expect_complete_result(val)
  expect_true(is.na(val$slopeP))
  expect_true(is.na(val$slopeN))

  # c(intercept, slopeP, slopeN), as built by the PDA callers, keeps length 3
  expect_length(c(val$intercept, val$slopeP, val$slopeN), 3)
})
