test_that("`get_machine_info()` handles NULL and NA input.id without error", {
  fake_machine <- data.frame(id = 1L, hostname = "localhost", stringsAsFactors = FALSE)
  mockery::stub(
    get_machine_info,
    "get_machine_host",
    list(machine.host = "localhost", machine = fake_machine)
  )

  res_null <- get_machine_info(host = list(name = "localhost"), input.args = list(), input.id = NULL)
  expect_equal(res_null$machine, fake_machine)
  expect_null(res_null$input)
  expect_null(res_null$dbfile)

  res_na <- get_machine_info(host = list(name = "localhost"), input.args = list(), input.id = NA)
  expect_equal(res_na$machine, fake_machine)
  expect_null(res_na$input)
  expect_null(res_na$dbfile)
})
