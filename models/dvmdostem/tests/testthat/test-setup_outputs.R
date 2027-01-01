# Stand-in for dvmdostem's outspec_utils.py that only records how it was called
fake_dvmdostem <- function() {
  app <- tempfile("dvmdostem_")
  dir.create(file.path(app, "scripts"), recursive = TRUE)
  script <- file.path(app, "scripts", "outspec_utils.py")
  writeLines(
    c(
      "#!/bin/sh",
      'echo "$*" >> "$(dirname "$0")/calls.log"',
      'case "$*" in',
      '  *--csv*) printf "Name,Yearly\\nGPP,y\\n" ;;',
      '  *--summary*) printf " Name Units\\n GPP g\\n AVLN g\\n" ;;',
      "esac"
    ),
    script
  )
  Sys.chmod(script, "755")
  app
}

vars_turned_on <- function(app) {
  calls <- readLines(file.path(app, "scripts", "calls.log"))
  sub(".*--on ([A-Z]+) .*", "\\1", grep("--on ", calls, value = TRUE))
}

run_setup <- function(calibration, vars, spec = NULL) {
  app <- fake_dvmdostem()
  rundir <- tempfile("run_")
  dir.create(rundir)
  res <- setup.outputs.dvmdostem(
    dvmdostem_calibration = calibration,
    pecan_requested_outputs = vars,
    dvmdostem_output_spec = spec,
    run_directory = rundir,
    run_id = "1",
    appbinary_path = app
  )
  list(spec_path = res[1], vars = res[2], on = vars_turned_on(app))
}

default_spec <- system.file("output_spec.csv", package = "PEcAn.dvmdostem")

test_that("requested variables are looked up by their dvmdostem names", {
  expect_equal(
    requested_vars_string2list("GPP, AutoResp", default_spec),
    c("GPP", "RM", "RG")
  )
})

test_that("a variable missing from the output spec is an error", {
  spec <- tempfile(fileext = ".csv")
  writeLines(c("Name,Yearly", "NPP,"), spec)
  expect_error(requested_vars_string2list("GPP", spec))
})

test_that("normal run turns on the requested variables", {
  res <- run_setup("no", "GPP, AutoResp")
  expect_true(file.exists(res$spec_path))
  expect_equal(res$on, c("GPP", "RM", "RG"))
  expect_equal(res$vars, "GPP RM RG")
})

test_that("default variables are used if only an output spec is given", {
  res <- run_setup("no", NULL, default_spec)
  expect_true(all(c("GPP", "NPP", "SOMA", "VEGC", "LAI") %in% res$on))
})

test_that("calibration run adds only variables that are not already on", {
  res <- run_setup("yes", "GPP,AvailN")
  expect_equal(res$on, "AVLN")
  expect_equal(res$vars, "GPP AVLN")
})
