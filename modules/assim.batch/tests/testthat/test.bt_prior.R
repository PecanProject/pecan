library(PEcAn.assim.batch)
library(testthat)

context("BayesianTools prior functions")

set.seed(26353451)

prior_list <- list(list('normal', 'norm', 0.5, 2),
                   list('lognormal', 'lnorm', 1, 1),
                   list('gamma', 'gamma', 0.5, 0.5))
prior_df <- do.call(rbind.data.frame, prior_list)
colnames(prior_df) <- c('param_name', 'distn', 'parama', 'paramb')

prior <- pda.create.btprior(prior_df)

x <- c(2, 3, 4)
correct_dens <- with(prior_df, dnorm(x[1], parama[1], paramb[1], log = TRUE) + 
                        dlnorm(x[2], parama[2], paramb[2], log = TRUE) + 
                        dgamma(x[3], parama[3], paramb[3], log = TRUE))
prior_dens <- prior$density(x)

test_that('Prior returns correct density', expect_equal(correct_dens, prior_dens))

correct_mean <- with(prior_df, c(parama[1],
                                 exp(parama[2] + paramb[2]^2 / 2),
                                 parama[3] / paramb[3]))
correct_var <- with(prior_df, c(paramb[1]^2,
                                (exp(paramb[2]^2) - 1) * exp(2 * parama[2] + paramb[2]^2),
                                parama[3] / paramb[3]^2))
names(correct_mean) <- names(correct_var) <- prior_df[['param_name']]

nsamp <- 10000
prior_samples <- vapply(seq_len(nsamp), function(x) prior$sampler(), numeric(3))
prior_sampmean <- rowMeans(prior_samples)
prior_sampvar <- apply(prior_samples, 1, var)

test_that('Prior sampler returns reasonable values', {
              expect_equal(correct_mean, prior_sampmean, tolerance = 0.1)
              expect_equal(correct_var, prior_sampvar, tolerance = 0.25)
                        })

test_that("Exponential priors work with missing or zero paramb", {
  rate <- 2
  for (paramb_val in c(NA_real_, 0)) {
    exp_df <- data.frame(
      param_name = "exp_param",
      distn = "exp",
      parama = rate,
      paramb = paramb_val,
      stringsAsFactors = FALSE
    )
    exp_prior <- pda.create.btprior(exp_df)

    expect_equal(exp_prior$density(0.5), dexp(0.5, rate = rate, log = TRUE))
    expect_equal(exp_prior$density(2.0), dexp(2.0, rate = rate, log = TRUE))

    set.seed(26353451)
    draws <- vapply(seq_len(10000), function(i) exp_prior$sampler(), numeric(1))
    expect_equal(mean(draws), 1 / rate, tolerance = 0.05)
    expect_equal(var(draws), 1 / rate^2, tolerance = 0.05)
  }
})

test_that("Mixed priors with normal and exponential distributions work", {
  mixed_df <- data.frame(
    param_name = c("norm_param", "exp_param"),
    distn = c("norm", "exp"),
    parama = c(0.5, 2),
    paramb = c(2, NA_real_),
    stringsAsFactors = FALSE
  )
  mixed_prior <- pda.create.btprior(mixed_df)

  x_vals <- c(1.5, 0.75)
  expected_dens <- dnorm(x_vals[1], 0.5, 2, log = TRUE) +
    dexp(x_vals[2], rate = 2, log = TRUE)
  expect_equal(mixed_prior$density(x_vals), expected_dens)

  set.seed(26353451)
  draws <- vapply(seq_len(10000), function(i) mixed_prior$sampler(), numeric(2))
  expect_equal(rownames(draws), c("norm_param", "exp_param"))
  expect_equal(rowMeans(draws), c(norm_param = 0.5, exp_param = 0.5), tolerance = 0.1)
  expect_equal(apply(draws, 1, var), c(norm_param = 4, exp_param = 0.25), tolerance = 0.25)
})

test_that("Distributions with optional second parameter preserve paramb", {
  ncp_df <- data.frame(
    param_name = c("chisq_param", "t_param"),
    distn = c("chisq", "t"),
    parama = c(2, 3),
    paramb = c(0, 0),
    stringsAsFactors = FALSE
  )
  ncp_prior <- pda.create.btprior(ncp_df)

  x_vals <- c(1.2, -0.4)
  expected_dens <- dchisq(x_vals[1], df = 2, ncp = 0, log = TRUE) +
    dt(x_vals[2], df = 3, ncp = 0, log = TRUE)
  expect_equal(ncp_prior$density(x_vals), expected_dens)
})
