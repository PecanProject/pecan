test_that("build_X passes interval bounds and uses previous run IDs only at restart", {
  times <- as.POSIXct(c("2019-12-16 00:00:00", "2020-01-15 23:59:59",
                        "2020-02-15 23:59:59"), tz = "UTC")
  reader <- function(outdir, runid, stop.time, settings, var.names, params, start.time) {
    list(id = runid, start = start.time, stop = stop.time, member = params)
  }
  read_step <- function(t, restart_flag) {
    build_X(
      out.configs = list(list(runs = list(id = c(11, 12)))),
      settings = list(list(run = list(id = c(21, 22)))),
      new.params = list(list("a", "b")), nens = 2, read_restart_times = times,
      outdir = "out", t = t, var.names = c("NEE", "Qle"),
      my.read_restart = reader, restart_flag = restart_flag
    )[[1]]
  }

  expect_equal(read_step(1, FALSE)[[1]]$id, "11")
  first <- read_step(1, TRUE)[[2]]
  expect_equal(first, list(id = "22", start = times[1], stop = times[2], member = "b"))
  next_step <- read_step(2, TRUE)[[1]]
  expect_equal(next_step, list(id = "11", start = times[2] + 1, stop = times[3], member = "a"))
})

test_that("build_X passes site settings without sending start.time to legacy readers", {
  reader <- function(outdir, runid, stop.time, settings, var.names, params) {
    list(id = runid, site = settings$run$site$id, stop = stop.time)
  }
  times <- as.POSIXct(c("2020-01-01", "2020-12-31"), tz = "UTC")
  result <- build_X(
    out.configs = list(list(runs = list(id = 11)), list(runs = list(id = 12))),
    settings = list(list(run = list(site = list(id = "A"))),
                    list(run = list(site = list(id = "B")))),
    new.params = list(list(list()), list(list())), nens = 1, read_restart_times = times,
    outdir = "out", var.names = "LAI", my.read_restart = reader
  )
  expect_length(result[[1]], 1L)
  expect_equal(result[[1]][[1]], list(id = "11", site = "A", stop = times[2]))
  expect_equal(result[[2]][[1]], list(id = "12", site = "B", stop = times[2]))
})
