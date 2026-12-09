library(testthat)

model_df <- data.frame(
  time  = as.POSIXct(seq(0, 3600*3, by = 3600), origin = "1970-01-01", tz = "UTC"),
  value = c(1, 2, 3, 4)
)
obs_df <- data.frame(
  time  = as.POSIXct(seq(0, 3600*3, by = 3600), origin = "1970-01-01", tz = "UTC"),
  value = c(1.1, 1.9, 3.2, 3.9)
)

test_that("run_benchmark returns correct structure", {
  res <- run_benchmark(model_df, obs_df, metrics = c("RMSE", "MAE"))
  expect_true("metrics" %in% names(res))
  expect_true("aligned" %in% names(res))
  expect_true("plot"    %in% names(res))
  expect_equal(nrow(res$metrics), 1)
})

test_that("bm_validate rejects bad input", {
  bad_type_df <- data.frame(time = c("2023-01-01"), value = c(1.0))
  expect_error(bm_validate(bad_type_df, obs_df), "POSIXct")
  
  missing_time_df <- data.frame(timestamp = as.POSIXct("2023-01-01"), value = c(1.0))
  expect_error(bm_validate(missing_time_df, obs_df), "Missing required column: 'time'")
  
  missing_val_df <- data.frame(time = as.POSIXct("2023-01-01"), val = c(1.0))
  expect_error(bm_validate(missing_val_df, obs_df), "Missing required column: 'value'")
})

test_that("compute_metrics returns correct values", {
  aligned <- data.frame(
    time  = model_df$time,
    model = c(1, 2, 3, 4),
    obvs  = c(1, 2, 3, 4)
  )
  res <- compute_metrics(aligned, c("RMSE", "MAE", "NSE", "R2"))
  expect_equal(res$RMSE[1], 0)
  expect_equal(res$MAE[1],  0)
  expect_equal(res$NSE[1],  1)
  expect_equal(res$R2[1],   1)
})

test_that("register_metric extends the registry", {
  aligned <- data.frame(
    time  = as.POSIXct("2023-01-01", tz="UTC"),
    model = 1,
    obvs  = 1
  )
  register_metric("CUSTOM", function(dat) 999)
  res <- compute_metrics(aligned, c("CUSTOM"))
  expect_equal(res$CUSTOM[1], 999)
})

test_that("align_by_time matches exact timestamps", {
  aligned <- align_by_time(model_df, obs_df)
  expect_equal(nrow(aligned), 4)
  expect_true(all(c("model", "obvs", "time") %in% names(aligned)))
  expect_equal(aligned$model, c(1, 2, 3, 4))
  expect_equal(aligned$obvs, c(1.1, 1.9, 3.2, 3.9))
})

test_that("align_by_time pairs each observation with exactly one model prediction", {
  monthly_model <- data.frame(
    time = as.POSIXct(seq(as.Date("2020-01-01"), as.Date("2020-12-01"), by = "month")),
    value = 1:12
  )
  annual_obs <- data.frame(
    time = as.POSIXct(c("2020-06-01", "2020-11-01")),
    value = c(6.1, 11.2)
  )

  aligned <- align_by_time(monthly_model, annual_obs, tolerance_secs = 365 * 86400)

  expect_equal(nrow(aligned), nrow(annual_obs))
  expect_equal(length(unique(aligned$obs_time)), nrow(annual_obs))
})

test_that("compute_metrics correctly subsets ensemble_matrix by site for CRPS", {
  aligned <- data.frame(
    time = as.POSIXct(c("2020-01-01", "2020-02-01", "2020-01-01", "2020-02-01"), tz = "UTC"),
    model = c(10, 20, 100, 200),
    obvs  = c(10, 20, 100, 200),
    site  = c("SiteA", "SiteA", "SiteB", "SiteB")
  )

  ens_mat <- matrix(c(
    9, 11,
    19, 21,
    98, 102,
    198, 202
  ), nrow = 4, byrow = TRUE)

  attr(aligned, "ensemble_matrix") <- ens_mat

  res <- compute_metrics(aligned, metrics = c("CRPS"))

  expect_equal(nrow(res), 4) # SiteA, SiteB, Rollup (Mean), Rollup (Median)
  expect_true(all(c("SiteA", "SiteB") %in% res$Site))
  expect_true(is.numeric(res$CRPS))
  expect_false(any(is.na(res$CRPS)))

  # Directly compute expected CRPS per site to pin exact matrix slicing
  siteA_df <- aligned[aligned$site == "SiteA", ]
  attr(siteA_df, "ensemble_matrix") <- ens_mat[1:2, , drop = FALSE]
  expected_crps_A <- metric_CRPS(siteA_df)

  siteB_df <- aligned[aligned$site == "SiteB", ]
  attr(siteB_df, "ensemble_matrix") <- ens_mat[3:4, , drop = FALSE]
  expected_crps_B <- metric_CRPS(siteB_df)

  expect_equal(res$CRPS[res$Site == "SiteA"], expected_crps_A)
  expect_equal(res$CRPS[res$Site == "SiteB"], expected_crps_B)
})

test_that("compute_metrics fails when ensemble_matrix dimensions mismatch or type is invalid", {
  aligned <- data.frame(
    time = as.POSIXct(c("2020-01-01", "2020-02-01"), tz = "UTC"),
    model = c(10, 20),
    obvs  = c(10, 20),
    site  = c("SiteA", "SiteB")
  )

  # Mismatched row count (3 rows vs 2 rows in aligned)
  bad_mat_rows <- matrix(1:6, nrow = 3, ncol = 2)
  attr(aligned, "ensemble_matrix") <- bad_mat_rows
  expect_error(compute_metrics(aligned, metrics = "CRPS"), "nrow equal to nrow")

  # Non-matrix attribute (vector)
  attr(aligned, "ensemble_matrix") <- c(1, 2, 3)
  expect_error(compute_metrics(aligned, metrics = "CRPS"), "nrow equal to nrow")
})

test_that("align_by_time drops points outside tolerance", {
  model_df_tol <- data.frame(
    time = as.POSIXct(c(0, 3600), origin = "1970-01-01", tz = "UTC"),
    value = c(1, 2)
  )
  obs_df_tol <- data.frame(
    time = as.POSIXct(c(10, 5000), origin = "1970-01-01", tz = "UTC"),
    value = c(1.1, 2.1)
  )
  
  # Tolerance of 20 seconds should keep the first point (diff=10s) but drop the second (diff=1400s)
  aligned <- align_by_time(model_df_tol, obs_df_tol, tolerance_secs = 20)
  expect_equal(nrow(aligned), 1)
  expect_equal(aligned$model, 1)
  expect_equal(aligned$obvs, 1.1)
})

test_that("align_by_time passes through metadata columns", {
  model_df_meta <- data.frame(
    time = as.POSIXct(c(0, 3600), origin = "1970-01-01", tz = "UTC"),
    value = c(1, 2),
    model_q025 = c(0.5, 1.5),
    model_q975 = c(1.5, 2.5)
  )
  obs_df_meta <- data.frame(
    time = as.POSIXct(c(0, 3600), origin = "1970-01-01", tz = "UTC"),
    value = c(1.1, 1.9),
    obs_se = c(0.1, 0.2),
    obs_n = c(3, 3)
  )
  
  aligned <- align_by_time(model_df_meta, obs_df_meta)
  expect_true(all(c("model_q025", "model_q975", "obs_se", "obs_n") %in% names(aligned)))
})

test_that("metric_Coverage calculates correct fraction", {
  aligned <- data.frame(
    model = c(1, 2, 3),
    obvs = c(1, 4, 3),
    model_q025 = c(0.5, 1.5, 2.5),
    model_q975 = c(1.5, 2.5, 3.5)
  )
  
  expect_equal(metric_Coverage(aligned), 2/3)
})

test_that("metric_PMU calculates correct pooled uncertainty", {
  aligned <- data.frame(
    obs_se = c(0.1, 0.2),
    obs_n = c(3, 5)
  )
  
  expect_equal(metric_PMU(aligned), sqrt(0.23/8))
})

test_that("align_by_time matches single-timestep inputs with identical timestamps", {
  timestamp <- as.POSIXct("2020-01-01", tz = "UTC")
  m_df <- data.frame(time = timestamp, value = 10)
  o_df <- data.frame(time = timestamp, value = 11)

  aligned <- align_by_time(m_df, o_df, tolerance_secs = 0)
  expect_equal(nrow(aligned), 1)
  expect_equal(aligned$model, 10)
  expect_equal(aligned$obvs, 11)
})

test_that("shared timestamps give independent site scores and rollups", {
  model <- data.frame(site = rep(c("A", "B"), each = 2),
                      time = rep(model_df$time[1:2], 2),
                      value = c(10, 20, 110, 120))
  obs <- model
  expected <- data.frame(Site = c("A", "B", "Rollup (Mean)", "Rollup (Median)"),
                         RMSE = rep(0, 4), MAE = rep(0, 4))

  for (rows in list(1:4, 4:1)) {
    result <- run_benchmark(model[rows, ], obs, tolerance_secs = 0)
    expect_equal(result$metrics, expected)
    expect_equal(result$aligned$model, result$aligned$obvs)
    expect_equal(nrow(result$aligned), 4L)
  }

  names(obs)[1] <- "site_id"
  expect_equal(run_benchmark(model, obs, tolerance_secs = 0)$metrics, expected)
  names(model)[1] <- "site_id"
  expect_equal(run_benchmark(model, obs, tolerance_secs = 0)$metrics, expected)
})

test_that("nearest predictions must meet the within-site tolerance", {
  start <- model_df$time[1]
  model <- data.frame(site = factor(c("A", "B")), time = start + c(5, 0),
                      value = c(10, 20))
  obs <- data.frame(site = c("A", "A", "C", NA), time = start + c(0, -1, 0, 0),
                    value = 10)
  aligned <- align_by_time(model, obs, tolerance_secs = 5)
  expect_equal(aligned$model, 10)
  expect_equal(aligned$obs_time, start)
  expect_equal(compute_metrics(aligned)$Site, "A")
  expect_error(run_benchmark(model, obs, tolerance_secs = 0),
               "No observations matched")
})

test_that("time-only alignment still works with site metadata on one input", {
  model <- transform(model_df, site = "A")
  aligned <- align_by_time(model, obs_df, tolerance_secs = 0)
  expect_equal(aligned$site, model$site)
  expect_equal(aligned$obvs, obs_df$value)

  obs <- transform(obs_df, site_id = "A")
  aligned <- align_by_time(model_df, obs, tolerance_secs = 0)
  expect_equal(aligned$site_id, obs$site_id)
  expect_equal(aligned$model, model_df$value)
})
