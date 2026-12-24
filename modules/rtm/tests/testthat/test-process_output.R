test_that("summary_simple rejects sample matrices without column names", {
  unnamed <- matrix(1:6, nrow = 3)

  expect_error(summary_simple(unnamed), "colnames\\(samples\\)")
})

test_that("summary_mvnorm rejects sample matrices without column names", {
  skip_if_not_installed("mclust")
  unnamed <- matrix(1:6, nrow = 3)

  expect_error(summary_mvnorm(unnamed), "colnames\\(samples\\)")
})

test_that("summary_simple returns parameter-prefixed stats when colnames exist", {
  named <- matrix(c(1, 2, 3, 4, 5, 6), nrow = 3, dimnames = list(NULL, c("a", "b")))
  res <- summary_simple(named)

  expect_true(all(c("a.mu", "b.mu", "a.med", "b.med", "a.q975", "b.q975") %in% names(res)))
  expect_equal(res$a.mu, 2)
  expect_equal(res$b.mu, 5)
})
