test_that("ensemble ids come back sorted on their number", {
  dir <- withr::local_tempdir()
  # Written scrambled, in an order where sorting as text and as numbers differ
  irr_ids <- c("irr_ens_10", "irr_ens_2", "irr_ens_1000", "irr_ens_001", "irr_ens_999")
  arrow::write_parquet(
    data.frame(
      site_id = rep(1:3, each = length(irr_ids)),
      event_member_id = rep(irr_ids, times = 3),
      date = as.Date("2020-01-01"),
      amount_mm = 1
    ),
    file.path(dir, "irrigation.parquet")
  )
  arrow::write_parquet(
    data.frame(
      site_id = 1L,
      event_member_id = c(10L, 2L, 100L, 1L, 20L),
      date = as.Date("2020-01-01")
    ),
    file.path(dir, "planting.parquet")
  )
  arrow::write_parquet(
    data.frame(site_id = 1L, date = as.Date("2020-01-01")),
    file.path(dir, "harvest.parquet")
  )

  # SELECT DISTINCT alone returned a different order from call to call
  for (i in 1:5) {
    ids <- get_event_ensemble_ids(parquet_dir = dir)
    expect_identical(
      ids$irrigation,
      c("irr_ens_001", "irr_ens_2", "irr_ens_10", "irr_ens_999", "irr_ens_1000")
    )
    expect_identical(ids$planting, c(1L, 2L, 10L, 20L, 100L))
    expect_identical(ids$harvest, "_NO_EVENT_ENSEMBLE")
  }
})

test_that("ties and ids without a number sort byte by byte, whatever the locale", {
  # en_US collation puts "alt" before "Base"; byte order puts capitals first
  suppressWarnings(withr::local_collate("en_US.UTF-8"))
  skip_if_not(
    Sys.getlocale("LC_COLLATE") == "en_US.UTF-8",
    "en_US.UTF-8 collation not available"
  )
  dir <- withr::local_tempdir()
  arrow::write_parquet(
    data.frame(
      site_id = 1L,
      event_member_id = c("ens_10", "alt", "b_2", "Base", "a_2"),
      date = as.Date("2020-01-01")
    ),
    file.path(dir, "tillage.parquet")
  )
  expect_identical(
    get_event_ensemble_ids(parquet_dir = dir)$tillage,
    c("a_2", "b_2", "ens_10", "Base", "alt")
  )
})
