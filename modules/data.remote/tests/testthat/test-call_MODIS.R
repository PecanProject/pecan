# Stands in for the MODIS server: good quality at latitude 10, bad everywhere else
fake_subset <- function(product, band, lat, lon, site_name = "sitename", ...) {
  is_qc <- band == "FparLai_QC"
  data.frame(
    modis_date = c("A2001001", "A2001009"),
    calendar_date = c("2001-01-01", "2001-01-09"),
    band = band,
    tile = "h12v04",
    site = site_name,
    latitude = lat,
    longitude = lon,
    pixel = 1,
    value = if (!is_qc) 20 else if (lat == 10) 0 else 157,
    scale = if (is_qc) NA else 0.1
  )
}

call_with_sites <- function(ids, lats, ...) {
  local_mocked_bindings(
    mt_products = function(...) data.frame(product = "MOD15A2H"),
    mt_bands = function(...) data.frame(band = c("Lai_500m", "FparLai_QC")),
    mt_dates = function(...) data.frame(modis_date = c("A2001001", "A2001009")),
    mt_subset = fake_subset,
    .package = "MODISTools"
  )
  call_MODIS(
    var = "lai",
    product = "MOD15A2H",
    band = "Lai_500m",
    site_info = list(site_id = ids, lat = lats, lon = rep(5, length(ids))),
    product_dates = c("2001001", "2001009"),
    run_parallel = FALSE,
    ncores = 1,
    ...
  )
}

test_that("QC filter uses the flags of each site", {
  res <- call_with_sites(c(1, 2), c(10, 20), QC_filter = TRUE)
  expect_equal(res$site_id, c(1, 1))
  expect_equal(res$lat, c(10, 10))
  expect_equal(res$qc, c("000", "000"))

  # the order of the sites must not matter
  res <- call_with_sites(c(2, 1), c(20, 10), QC_filter = TRUE)
  expect_equal(res$site_id, c(1, 1))
})

test_that("site ids are kept in the result and in the saved files", {
  outdir <- tempfile("modis")
  dir.create(outdir)
  on.exit(unlink(outdir, recursive = TRUE))

  res <- call_with_sites(c(1, 2), c(10, 20), outdir = outdir)
  expect_equal(res$site_id, c(1, 1, 2, 2))

  files <- list.files(outdir, recursive = TRUE, full.names = TRUE)
  expect_length(files, 2)
  for (f in files) {
    saved <- utils::read.csv(f)
    expect_equal(nrow(saved), 2)
    expect_equal(as.character(unique(saved$site_id)), basename(dirname(f)))
  }
})
