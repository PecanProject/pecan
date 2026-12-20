test_that("bundled sshtunnel.sh is installed in PEcAn.remote with executable permissions", {
  script <- system.file("sshtunnel.sh", package = "PEcAn.remote")
  expect_true(nzchar(script))
  expect_true(file.exists(script))
  expect_match(readLines(script, n = 1L, warn = FALSE), "^#!/usr/bin/expect")
  if (.Platform$OS.type == "unix") {
    expect_equal(unname(file.access(script, 1)), 0L)
  }
})

test_that("open_tunnel fails fast when tunnel_script is missing", {
  tdir <- withr::local_tempdir()
  sleep_mock <- mockery::mock()
  mockery::stub(open_tunnel, "Sys.sleep", sleep_mock)

  res <- open_tunnel(
    remote_host = "example.org",
    user = "alice",
    password = "secret",
    tunnel_dir = tdir,
    tunnel_script = file.path(tdir, "missing-sshtunnel.sh")
  )

  expect_false(res)
  expect_false(file.exists(file.path(tdir, "password")))
  mockery::expect_called(sleep_mock, 0)
})

test_that("open_tunnel fails fast when expect is missing for Expect scripts", {
  tdir <- withr::local_tempdir()
  sleep_mock <- mockery::mock()
  mockery::stub(open_tunnel, "Sys.which", "")
  mockery::stub(open_tunnel, "Sys.sleep", sleep_mock)

  res <- open_tunnel(
    remote_host = "example.org",
    user = "alice",
    password = "secret",
    tunnel_dir = tdir
  )

  expect_false(res)
  expect_false(file.exists(file.path(tdir, "password")))
  mockery::expect_called(sleep_mock, 0)
})

test_that("open_tunnel returns TRUE when tunnel socket already exists", {
  tdir <- withr::local_tempdir()
  file.create(file.path(tdir, "tunnel"))
  sys2_mock <- mockery::mock(0L)
  mockery::stub(open_tunnel, "Sys.which", "/usr/bin/expect")
  mockery::stub(open_tunnel, "system2", sys2_mock)

  res <- open_tunnel(
    remote_host = "example.org",
    user = "alice",
    password = "secret",
    tunnel_dir = tdir
  )

  expect_true(res)
  mockery::expect_called(sys2_mock, 0)
})

test_that("open_tunnel invokes bundled sshtunnel.sh and returns PID on success", {
  tdir <- withr::local_tempdir()
  expected_script <- system.file("sshtunnel.sh", package = "PEcAn.remote")
  observed_pass <- NULL
  observed_call <- NULL

  sys2_stub <- function(command, args = character(), wait = TRUE, ...) {
    observed_call <<- list(command = command, args = args, wait = wait)
    pass_file <- file.path(tdir, "password")
    expect_true(file.exists(pass_file))
    observed_pass <<- readLines(pass_file, warn = FALSE)
    unlink(pass_file)
    writeLines("4321", file.path(tdir, "pid"))
    0L
  }
  sleep_mock <- mockery::mock()

  mockery::stub(open_tunnel, "Sys.which", "/usr/bin/expect")
  mockery::stub(open_tunnel, "system2", sys2_stub)
  mockery::stub(open_tunnel, "Sys.sleep", sleep_mock)

  res <- open_tunnel(
    remote_host = "example.org",
    user = "alice",
    password = "secret",
    tunnel_dir = tdir,
    wait.time = 1
  )

  expect_equal(res, 4321)
  expect_equal(observed_pass, "secret")
  expect_equal(observed_call$command, expected_script)
  expect_equal(observed_call$args, c("example.org", "alice", tdir))
  expect_false(observed_call$wait)
  mockery::expect_called(sleep_mock, 1)
})

test_that("open_tunnel cleans up password file and returns FALSE when tunnel fails", {
  tdir <- withr::local_tempdir()
  sys2_mock <- mockery::mock(0L)
  sleep_mock <- mockery::mock()

  mockery::stub(open_tunnel, "Sys.which", "/usr/bin/expect")
  mockery::stub(open_tunnel, "system2", sys2_mock)
  mockery::stub(open_tunnel, "Sys.sleep", sleep_mock)

  res <- open_tunnel(
    remote_host = "example.org",
    user = "alice",
    password = "secret",
    tunnel_dir = tdir,
    wait.time = 1
  )

  expect_false(res)
  expect_false(file.exists(file.path(tdir, "password")))
  mockery::expect_called(sys2_mock, 1)
  mockery::expect_called(sleep_mock, 1)
})
