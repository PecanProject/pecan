test_that("invalid parameter indices fail before any configs are written", {
  directory <- withr::local_tempdir()
  settings <- list(run = list(inputs = list()), rundir = file.path(directory, "run"),
                   modeloutdir = file.path(directory, "out"))
  samples <- list(pft1 = data.frame(SLA = c(10, 20, 30, 40)))
  invalid <- list(c(1, NA), c(0, 1), c(-1, 1), c(1.5, 2), c(Inf, 2),
                  c(NaN, 2), c("1", "2"), 1L, c(1, 5))
  for (indices in invalid) {
    expect_error(write.ensemble.configs(
      input_design = data.frame(param = indices), ensemble.size = 2,
      defaults = list(), ensemble.samples = samples, settings = settings,
      model = "FAKE", write.to.db = FALSE),
      "input_design$param", fixed = TRUE)
    expect_false(dir.exists(settings$rundir))
  }
})

test_that("parameter indices must fit every PFT sample table", {
  samples <- list(pft1 = data.frame(SLA = 1:4), pft2 = data.frame(SLA = 1:2))
  expect_error(write.ensemble.configs(
    input_design = data.frame(param = c(1L, 3L)), ensemble.size = 2,
    defaults = list(), ensemble.samples = samples,
    settings = list(run = list(inputs = list())), model = "FAKE", write.to.db = FALSE),
    "available sample rows for PFT.*pft2")
})

test_that("repeated and reordered parameter indices select matching trait values", {
  written <- list()
  writer_name <- "write.config.ISSUE4221"
  old_writer <- get0(writer_name, envir = .GlobalEnv, inherits = FALSE)
  assign(writer_name, function(defaults, trait.values, settings, run.id) {
    written[[run.id]] <<- trait.values
  }, envir = .GlobalEnv)
  withr::defer({
    if (is.null(old_writer)) rm(list = writer_name, envir = .GlobalEnv)
    else assign(writer_name, old_writer, envir = .GlobalEnv)
  })

  directory <- withr::local_tempdir()
  settings <- list(
    rundir = file.path(directory, "run"),
    modeloutdir = file.path(directory, "out"),
    model = list(type = "ISSUE4221"),
    run = list(site = list(id = 1), inputs = list(met = list(path = "met"))))
  samples <- list(pft1 = data.frame(SLA = c(10, 20, 30, 40)))
  result <- write.ensemble.configs(
    input_design = data.frame(param = c(4L, 2L, 4L, 1L)),
    ensemble.size = 4, defaults = list(), ensemble.samples = samples,
    settings = settings, model = "ISSUE4221", write.to.db = FALSE)

  expected <- c(40, 20, 40, 10)
  expect_equal(unname(vapply(written[result$runs$id], function(traits) {
    traits$pft1$SLA
  }, numeric(1))), expected)
  expect_equal(result$samples$parameters$samples$pft1$SLA, expected)
})
