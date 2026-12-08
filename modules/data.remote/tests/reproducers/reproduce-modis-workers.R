# Reproduce PecanProject/pecan#4332 with base R only.
# Usage: Rscript --vanilla reproduce-modis-workers.R before.R after.R
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Supply call_MODIS.R from before and after the fix.")
}

probe <- function(path, cores, workers = NULL, parallel_run = TRUE) {
  env <- new.env(parent = baseenv())
  requested <- NA_integer_
  outcome <- "error"

  # Intercept only the lookups needed by this copy. No package bindings change.
  env[["::"]] <- function(package, name) {
    pkg <- as.character(substitute(package))
    fun <- as.character(substitute(name))
    key <- paste(pkg, fun, sep = "::")
    switch(key,
      "parallel::detectCores" = function(...) {
        stopifnot(is.null(workers))
        cores
      },
      "parallel::makeCluster" = function(n, ...) {
        requested <<- as.integer(n)
        # Only invalid sizes reach the real constructor; it rejects them
        # before workers start. Stop at the boundary for valid sizes.
        if (n < 1L) return(parallel::makeCluster(n, ...))
        outcome <<- "cluster"
        stop("Stopped before cluster startup")
      },
      "MODISTools::mt_products" = function(...) {
        outcome <<- "serial"
        stop("Stopped before MODIS access")
      },
      getExportedValue(pkg, fun)
    )
  }

  sys.source(path, envir = env)
  message <- tryCatch({
    env$call_MODIS("lai", "MOD15A2H", "Lai_500m",
      site_info = list(site_id = 1L, lon = 90, lat = 44),
      product_dates = c("2001150", "2001365"),
      ncores = workers, run_parallel = parallel_run
    )
    "Unexpected return"
  }, error = conditionMessage)
  list(outcome = outcome, workers = requested, message = message)
}

run_cases <- function(path, patched) {
  cores <- c(1L, 2L, 3L, 8L, 32L, NA_integer_, NA_integer_, NA_integer_, NA_integer_)
  explicit <- c(rep(list(NULL), 6L), list(4L, 20L, NULL))
  use_parallel <- c(rep(TRUE, 8L), FALSE)
  expected_workers <- if (patched) {
    c(1L, 1L, 1L, 6L, 10L, 1L, 4L, 10L, NA_integer_)
  } else {
    c(-1L, 0L, 1L, 6L, 10L, NA_integer_, 4L, 10L, NA_integer_)
  }
  expected_outcome <- if (patched) {
    c(rep("cluster", 8L), "serial")
  } else {
    c("error", "error", "cluster", "cluster", "cluster", "error", "cluster", "cluster", "error")
  }

  cat("\n", if (patched) "AFTER" else "BEFORE", ": ", path, "\n", sep = "")
  for (i in seq_along(cores)) {
    result <- probe(path, cores[i], explicit[[i]], use_parallel[i])
    cat(sprintf(
      "cores=%s requested=%s parallel=%s workers=%s: %s\n",
      cores[i], if (is.null(explicit[[i]])) "auto" else explicit[[i]],
      use_parallel[i], result$workers, result$message
    ))
    stopifnot(identical(result$outcome, expected_outcome[i]),
              identical(result$workers, expected_workers[i]))
  }
}

run_cases(args[[1L]], patched = FALSE)
run_cases(args[[2L]], patched = TRUE)
cat("\nAll 18 before/after expectations matched. No workers started and no MODIS calls were made.\n")
