context("testing csv import using met2CF.csv")
format <- list(
       header = 1,
       time_zone = "GMT",
       time.row = 1,
       skip = 0,
       unit.row = TRUE,
       na.strings = NA,
       vars = list(
              input_name = c(
                     "Corrected Date/Time", "Solar Radiation (W/m2)", "Temp (C)",
                     "PAR_(umol_m-2_s-1)", "PAR_(mol_m-2_h-1)", "RH (%)", "Wind Speed (m/s)",
                     "VPD", "Rain (mm)"
              ),
              input_units = c(
                     NA, "W m-2", "celsius",
                     "umol m-2 s-1", "mol m-2 h-1", "%", "m s-1", "Pa", "mm h-1"
              ),
              bety_name = c(
                     "datetime", "solar_radiation", "airT",
                     "PAR", NA, "relative_humidity", "Wspd", NA, "precipitation_rate"
              ),
              storage_type = c(
                     "%m/%d/%y %H:%M", NA, NA, NA, NA, NA, NA, NA, NA
              )
       ),
       lat <- 42 + 47 / 60 + 30 / 6000,
       lon <- 76 + 7 / 60 + 20 / 6000
)
# met2CF.csv(in.path = "data", in.file = "met2CF.csv.csv", outfolder = tempdir(),
#            format = format,
#            lat = 42 + 47/60 + 30/6000,
#            lon = 76 + 7/60 + 20/6000)


outfolder <- tempdir()

# Initial test suite to test the met2CF.csv function
test_that("met2CF.csv function works correctly", {
       output <- PEcAn.data.atmosphere::met2CF.csv(
              in.path = "data",
              in.prefix = "test.met2CF.csv.csv",
              outfolder = outfolder,
              start_date = lubridate::ymd_hm("2013-03-01 18:00"),
              end_date = lubridate::ymd_hm("2013-03-27 17:00"),
              format = format,
              lat = format$lat,
              lon = format$lon,
              overwrite = TRUE
       )
       nc_files <- list.files(outfolder, pattern = "\\.nc$", full.names = TRUE)

       expect_true(file.exists(nc_files))
       expect_true(file.size(nc_files) > 0)
       expect_equal(nc_files, file.path(outfolder, "test.met2CF.2013.nc"))
})

test_that("met2CF.csv gives the same flux for equivalent depths and rates", {
  start <- as.POSIXct("2020-06-01 00:00", tz = "UTC")
  metadata <- list(
    header = 1L, time.row = 1L, time_zone = "UTC", skip = 0L, na.strings = "NA",
    vars = data.frame(
      input_name = c("time", "temp", "rain"),
      input_units = c(NA, "celsius", NA),
      bety_name = c("datetime", "airT", "precipitation_flux"),
      storage_type = c("%Y-%m-%d %H:%M", NA, NA)
    )
  )

  for (minutes in c(60, 30)) {
    # A constant 3.6 mm/h delivers 3.6 mm in an hour and 1.8 mm in half an hour.
    depth_mm <- 3.6 * minutes / 60
    wet_values <- c(
      mm = depth_mm, m = depth_mm / 1000, `in` = depth_mm / 25.4,
      `mm h-1` = 3.6, `kg m-2 (30 minute)-1` = 1.8, `kg m-2 hr-1` = 3.6
    )
    for (unit in names(wet_values)) {
      work <- withr::local_tempdir()
      station <- data.frame(
        time = format(start + c(0, minutes * 60), "%Y-%m-%d %H:%M", tz = "UTC"),
        temp = 15, rain = c(0, wet_values[[unit]])
      )
      utils::write.csv(
        station, file.path(work, "station.csv"), row.names = FALSE
      )
      metadata$vars$input_units[3] <- unit
      output <- PEcAn.data.atmosphere::met2CF.csv(
        work, "station.csv", work, as.Date(start), as.Date(start), metadata,
        lat = 45, lon = -90
      )
      nc <- ncdf4::nc_open(output$file)
      units <- ncdf4::ncatt_get(nc, "precipitation_flux", "units")$value
      flux <- as.numeric(ncdf4::ncvar_get(nc, "precipitation_flux"))
      ncdf4::nc_close(nc)

      case <- paste(unit, "at", minutes, "minute intervals")
      expect_identical(units, "kg m-2 s-1", info = case)
      expect_equal(flux, c(0, 0.001), tolerance = 1e-7, info = case)
    }
  }
})

test_that("met2CF.csv preserves data rows when header > 1", {
  work <- withr::local_tempdir()
  csv_path <- file.path(work, "multi_header.csv")
  writeLines(
    c(
      "time,temp,rain",
      "UTC,celsius,mm h-1",
      "2020-06-01 00:00,15,0",
      "2020-06-01 01:00,16,3.6"
    ),
    csv_path
  )
  metadata <- list(
    header = 2L,
    time.row = 1L,
    time_zone = "UTC",
    skip = 0L,
    na.strings = "NA",
    vars = data.frame(
      input_name = c("time", "temp", "rain"),
      input_units = c(NA, "celsius", "mm h-1"),
      bety_name = c("datetime", "airT", "precipitation_flux"),
      storage_type = c("%Y-%m-%d %H:%M", NA, NA)
    )
  )

  output <- PEcAn.data.atmosphere::met2CF.csv(
    work, "multi_header.csv", work,
    as.Date("2020-06-01"), as.Date("2020-06-01"),
    metadata, lat = 45, lon = -90
  )
  nc <- ncdf4::nc_open(output$file)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  temp <- as.numeric(ncdf4::ncvar_get(nc, "air_temperature"))
  expect_length(temp, 2)
  expect_equal(temp, c(288.15, 289.15), tolerance = 1e-4)
})
