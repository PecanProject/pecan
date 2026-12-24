test_that("transformstats converts MSD to SE correctly", {
  input <- data.frame(
    Y = 1,
    stat = 1,
    n = 4,
    statname = "MSD"
  )

  result <- transformstats(input)

  expected <- 1 / (
    stats::qt(0.975, df = 2 * input$n - 2) * sqrt(2)
  )

  expect_equal(result$stat, expected)
  expect_identical(as.character(result$statname), "SE")
})
