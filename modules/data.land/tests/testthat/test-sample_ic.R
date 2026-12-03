test_that("sample_ic preserves single-plot Herb and SoilCarbon records when plot ID > 1", {
  td <- withr::local_tempdir()
  out <- file.path(td, "out")
  dir.create(out)

  herb <- data.frame(year = 2020, dryMass = 120, plot = 10)
  tree <- data.frame(year = 2020, DBH = 15, plot = 10)
  soil <- data.frame(year = 2020, SoilCarbon = 30, plot = 10)
  saveRDS(list(herb, tree, soil), file.path(td, "veg.rds"))

  set.seed(42)
  res <- sample_ic(
    in.path = td,
    in.name = "veg.rds",
    start_date = "2020-01-01",
    end_date = "2020-12-31",
    outfolder = out,
    n.ensemble = 1,
    machine_host = "localhost",
    source = "test",
    bin_var = c("dryMass", "SoilCarbon")
  )

  sampled <- readRDS(res$file[1])
  expect_equal(nrow(sampled[[1]]), 1)
  expect_equal(sampled[[1]]$plot, 10)
  expect_equal(nrow(sampled[[3]]), 1)
  expect_equal(sampled[[3]]$plot, 10)
})
