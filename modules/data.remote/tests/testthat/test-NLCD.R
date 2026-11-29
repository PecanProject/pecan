test_that("download.NLCD collapses multiple machine_ids into a single SQL query", {
  con <- structure(list(), class = "mock_con")
  captured_query <- NULL

  testthat::with_mocked_bindings(
    dbfile.check = function(type, id, con) {
      data.frame(id = c(101, 102), machine_id = c(11, 22), file_path = c("/path1", "/path2"))
    },
    db.query = function(query, con) {
      captured_query <<- query
      data.frame(id = c(11, 22), hostname = c("remotehost", "myhost"))
    },
    .package = "PEcAn.DB",
    code = {
      testthat::with_mocked_bindings(
        fqdn = function() "myhost",
        .package = "PEcAn.remote",
        code = {
          res <- download.NLCD(outdir = tempdir(), year = 2011, con = con)
          expect_equal(length(captured_query), 1)
          expect_match(captured_query, "SELECT \\* from machines where id in \\(\\s*11,22\\s*\\)")
          expect_equal(res, 102)
        }
      )
    }
  )
})

test_that("extract_NLCD collapses multiple machine_ids into a single SQL query", {
  con <- structure(list(), class = "mock_con")
  captured_query <- NULL
  tmpdir <- tempdir()
  dummy_img <- file.path(tmpdir, "nlcd_2011_landcover_2011_edition_2014_10_10.img")
  file.create(dummy_img)
  on.exit(unlink(dummy_img), add = TRUE)

  testthat::with_mocked_bindings(
    dbfile.check = function(type, id, con) {
      data.frame(id = c(101, 102), machine_id = c(11, 22), file_path = c("/path1", tmpdir))
    },
    db.query = function(query, con) {
      captured_query <<- query
      data.frame(id = c(11, 22), hostname = c("remotehost", "myhost"))
    },
    .package = "PEcAn.DB",
    code = {
      testthat::with_mocked_bindings(
        fqdn = function() "myhost",
        .package = "PEcAn.remote",
        code = {
          # raster::raster may fail on a dummy empty file, so we expect the query to have succeeded
          suppressWarnings(tryCatch({
            extract_NLCD(year = 2011, coords = c(40, -88), con = con)
          }, error = function(e) NULL))
          expect_equal(length(captured_query), 1)
          expect_match(captured_query, "SELECT \\* from machines where id in \\(\\s*11,22\\s*\\)")
        }
      )
    }
  )
})
