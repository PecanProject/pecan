test_that("PalEON_soil is processed when settings has no model type", {
  dbfiles <- withr::local_tempdir()

  # Answer only the queries that are needed to process the file
  fake_query <- function(query, con) {
    if (grepl("from Inputs", query)) {
      data.frame(id = 7, site_id = 99)
    } else if (grepl("FROM dbfiles", query)) {
      data.frame(id = numeric(0))
    } else {
      data.frame(id = 1)
    }
  }
  registered <- NULL
  local_mocked_bindings(
    db.open = function(...) "con",
    db.close = function(...) NULL,
    db.query = fake_query,
    dbfile.check = function(...) {
      data.frame(file_path = "/soil", file_name = "paleon_soil.nc")
    },
    dbfile.input.insert = function(in.path, in.prefix, siteid, ...) {
      registered <<- c(registered, paste0(in.path, in.prefix))
    },
    .package = "PEcAn.DB"
  )
  local_mocked_bindings(
    extract_soil_nc = function(in.file, outdir, lat, lon) {
      list(path = file.path(outdir, "paleon_soil.nc"))
    }
  )

  settings <- list(
    run = list(site = list(id = 1, lat = 45, lon = -90)),
    model = list(id = 1000000014),
    host = list(name = "localhost"),
    database = list(bety = list())
  )
  res <- soil_process(
    settings,
    input = list(source = "PalEON_soil", id = 7),
    dbfiles = dbfiles
  )

  outfolder <- file.path(dbfiles, "PalEON_soil_site_1")
  expect_equal(res$path, file.path(outfolder, "paleon_soil.nc"))
  expect_equal(registered, file.path(outfolder, "paleon_soil"))
})
