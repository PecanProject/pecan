source("../workflowPlot_fcns.R", local = TRUE)

testthat::test_that("selected runs keep their decimal directory names", {
  ids <- parse_run_ids(c("workflow 1, run 99000000000", "workflow 2, run 22"))
  testthat::expect_identical(ids$wID, c("1", "2"))
  testthat::expect_identical(ids$runID, c("99000000000", "22"))
})

testthat::test_that("both run summary formats have the same fields", {
  ensemble <- read_run_summary("pft names : Oak")
  sensitivity <- read_run_summary(
    c("pft name : Oak", "trait : SLA", "quantile : 0.5")
  )
  testthat::expect_identical(ensemble$field, sensitivity$field)
  testthat::expect_identical(ensemble$value, c("Oak", "-", "-"))
  testthat::expect_identical(sensitivity$value, c("Oak", "SLA", "0.5"))
})

testthat::test_that("timestamps stay in one summary field", {
  info <- read_run_summary(" start date  :  2002-01-01 00:00:00 ")
  start <- info$value[info$field == "start date"]
  testthat::expect_identical(start, "2002-01-01 00:00:00")
})
