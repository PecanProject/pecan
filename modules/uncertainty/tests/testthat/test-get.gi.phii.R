test_that("get.gi.phii works on list input when maxn is omitted", {
  trait.samples <- list(trait_a = c(1, 2), trait_b = c(10, 20))
  splinefuns <- list(trait_a = identity, trait_b = identity)

  result <- get.gi.phii(splinefuns, trait.samples)

  expect_equal(dim(result), c(2, 2))
  expect_equal(colnames(result), c("trait_a", "trait_b"))
  expect_equal(unname(result[, "trait_a"]), c(1, 2))
  expect_equal(unname(result[, "trait_b"]), c(10, 20))
})

test_that("get.gi.phii subsamples list input when maxn is smaller than sample count", {
  trait.samples <- list(trait_a = 1:10, trait_b = 11:20)
  splinefuns <- list(trait_a = identity, trait_b = identity)

  result <- get.gi.phii(splinefuns, trait.samples, maxn = 5)

  expect_equal(nrow(result), 5)
})