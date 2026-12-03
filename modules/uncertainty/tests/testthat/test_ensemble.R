
# Mock a model write.configs function to avoid model-specific errors
make_write_env <- function() {
  e <- new.env()
  e$write.configs.SIPNET <- function(...) TRUE

  e
}

# 1. One input, no samples → should pass
test_that("1 input, no samples: passes", {
  settings <- list(run = list(inputs = list(input = list(path = "IC1"))))
  ensemble.samples <- NULL
  defaults <- list()
  
  withr::with_environment(
    make_write_env(),
    expect_silent(write.ensemble.configs(
      defaults = defaults,
      ensemble.samples = ensemble.samples,
      settings = settings,
      model = "SIPNET",
      write.to.db = FALSE
    ))
  )
})



test_that("no input error", {
  settings <- list(run = list(inputs = list(input = NULL)))
  ensemble.samples <- NULL
  defaults <- list()
  
  # Capture logger message
 withr::with_environment(
    make_write_env(),
     expect_silent(write.ensemble.configs(
      defaults = defaults,
      ensemble.samples = ensemble.samples,
      settings = settings,
      model = "SIPNET",
      write.to.db = FALSE
    ))
  )
})




  



test_that("multiple inputs and multiple samples", {
  # Mock the SIPNET config writer
  mockery::stub(write.ensemble.configs, "write.config.SIPNET", function(...) TRUE)
  
  # Create temp directories
  temp_rundir <- tempfile()
  temp_modeloutdir <- tempfile()
  dir.create(temp_rundir)
  dir.create(temp_modeloutdir)
  on.exit({
    unlink(temp_rundir, recursive = TRUE)
    unlink(temp_modeloutdir, recursive = TRUE)
  }, add = TRUE)
  
  # Complete settings
  settings <- list(
    run = list(
      inputs = list(input = list(path = "IC1")),
      site = list(id = 1, name = "Test Site"),
      start.date = "2000-01-01",
      end.date = "2000-12-31",
      outdir = temp_modeloutdir
    ),
    ensemble = list(size = 5),
    database = NULL,
    rundir = temp_rundir,
    modeloutdir = temp_modeloutdir,
    host = list(
      rundir = temp_rundir,
      outdir = temp_modeloutdir
    ),
    model = list(id = "SIPNET", type = "SIPNET"),
    pfts = list(
      list(name = "temperate", 
           constants = list(1),
           posteriorid = 1)
    )
  )
  
  # Sample parameters
  ensemble.samples <- list(
    temperate = data.frame(
      SLA = c(15.2, 16.8, 14.7, 18.1, 17.5),
      Vm0 = c(45.0, 50.3, 47.8, 49.1, 51.0)
    )
  )
  
  # Default PFT settings
  defaults <- list(
    list(
      name = "temperate",
      constants = list(1),
      posteriorid = 1
    )
  )
  
  input_design <- data.frame(
    met = c(1,7,3,5,6),
    poolinitcond = c(43,48,4,21,39),
    param = 1:5 # Or your actual param column
  )
  
  # Run test - should create directories and configs
  result <- expect_silent(
     withr::with_environment(
      make_write_env(),
      write.ensemble.configs(
        defaults = defaults,
        ensemble.size = 5,
        ensemble.samples = ensemble.samples,
        settings = settings,
        model = "SIPNET",
        write.to.db = FALSE,
        input_design = input_design
      )
    )
  )
  
  # Verify outputs
  expect_type(result, "list")
  expect_named(result, c("runs", "ensemble.id", "samples", "manifest"))
  expect_equal(nrow(result$runs), settings$ensemble$size)
})


test_that("get.ensemble.samples", {
  pft_samp <- list(
    a = data.frame(aa = c(1, 5, 2, 8, 2)),
    b = data.frame(aa = c(20, 44, 53, 70, 65), bb = c(1, 5, 3, 4, 2))
  )

  res <- get.ensemble.samples(2, pft_samp)
  res_idx <- attr(res, "sampled.indices")
  expect_type(res, "list")
  expect_named(res, c("a", "b"))
  expect_true(all(sapply(res, inherits, "data.frame")))
  expect_equal(lengths(res), c(a = 1, b = 2))
  expect_equal(sapply(res, nrow), c(a = 2, b = 2))

  expect_type(res_idx, "list")
  expect_named(res_idx, c("a", "b"))
  expect_true(all(sapply(res_idx, inherits, "matrix")))
  expect_equal(sapply(res_idx, ncol), c(a = 1, b = 2))
  expect_equal(sapply(res_idx, nrow), c(a = 2, b = 2))
  # pft_samp has 5 rows -> all indices <= 5
  expect_true(all(sapply(res_idx, \(mat)all(mat %in% 1:5))))

  # a single run is taken at the median
  expect_named(get.ensemble.samples(1, pft_samp), c("a", "b"))
})


test_that("write.ensemble.configs accepts samples with no PFTs", {
  # With no sampled traits, ensemble.samples is an empty list. It used to always
  # hold an empty `env` entry, so the `nrow(ensemble.samples[[1]])` check could
  # not fail; now it has to be guarded. write.config.SIPNET is stubbed here
  # because its handling of empty trait values is tested in PEcAn.SIPNET.
  passed <- list()
  mockery::stub(
    write.ensemble.configs, "write.config.SIPNET",
    function(trait.values, ...) {
      passed[[length(passed) + 1]] <<- trait.values
      TRUE
    }
  )
  tmp <- withr::local_tempdir()
  settings <- list(
    run = list(site = list(id = 1)),
    rundir = file.path(tmp, "run"),
    modeloutdir = file.path(tmp, "out"),
    host = list(rundir = file.path(tmp, "run"), outdir = file.path(tmp, "out")),
    model = list(id = 1)
  )

  result <- write.ensemble.configs(
    defaults = list(),
    ensemble.size = 2,
    ensemble.samples = get.ensemble.samples(2, list(), method = "uniform"),
    settings = settings,
    model = "SIPNET",
    write.to.db = FALSE,
    input_design = data.frame(param = 1:2)
  )

  expect_equal(nrow(result$runs), 2)
  # each run hands the model an empty trait list instead of failing
  expect_equal(passed, list(list(), list()))
})

test_that("get.ensemble.samples accepts every documented sampling method", {
  pft_samp <- list(p = data.frame(a = c(1, 5, 2, 8, 2), b = c(20, 44, 53, 70, 65)))
  for (method in c("random", "uniform", "halton", "sobol", "torus", "lhc")) {
    res <- get.ensemble.samples(4, pft_samp, method = method, independent = TRUE)
    expect_equal(dim(res$p), c(4, 2), info = method)
  }
  expect_error(
    get.ensemble.samples(4, pft_samp, method = "nonsense", independent = TRUE),
    "Invalid sampling method"
  )
})

test_that("get.ensemble.samples by default draws every parameter of a PFT from one row", {
  # 20 members from 10 rows, so rows are drawn with replacement
  a <- stats::rnorm(10)
  pft_samp <- list(p = list(a = a, b = 2 * a, c = -a))
  res <- get.ensemble.samples(20, pft_samp)
  expect_equal(res$p$b, 2 * res$p$a)
  expect_equal(res$p$c, -res$p$a)
  expect_true(all(res$p$a %in% a))
})

test_that("get.ensemble.samples draws the parameters in param.names by whole row", {
  a <- stats::rnorm(50)
  pft_samp <- list(p = list(a = a, b = 2 * a, c = -a))
  res <- get.ensemble.samples(20, pft_samp, param.names = list(p = c("a", "b")))
  expect_equal(res$p$b, 2 * res$p$a)
  expect_true(all(res$p$a %in% a))
  # c is not listed, so it does not follow the row of a and b
  expect_false(isTRUE(all.equal(res$p$c, -res$p$a)))
})

test_that("get.ensemble.samples rejects parameters sampled jointly that differ in length", {
  pft_samp <- list(p = list(a = 1:5, b = 1:4))
  expect_error(
    get.ensemble.samples(3, pft_samp, param.names = list(p = c("a", "b"))),
    "differ in length: 5, 4"
  )
})
