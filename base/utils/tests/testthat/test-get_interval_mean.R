test_that("get_interval_mean ignores missing values in the requested variable", {
  ens <- data.frame(NEE = c(-4, NA, 0), Qle = c(10, 20, 30))
  expect_equal(get_interval_mean(ens, "NEE"), -2)
  expect_equal(get_interval_mean(ens, "Qle"), 20)
  expect_equal(get_interval_mean(list(GPP = c(NA, 5)), "GPP"), 5)
})

test_that("get_interval_mean reports absent, empty and all-missing variables", {
  ens <- list(Qle = numeric(0), GPP = c(NA, NaN))
  expect_error(get_interval_mean(ens, "NEE"), "Variable `NEE` is missing")
  expect_error(get_interval_mean(ens, "Qle"), "Variable `Qle` has no valid values")
  expect_error(get_interval_mean(ens, "GPP"), "Variable `GPP` has no valid values")
})
