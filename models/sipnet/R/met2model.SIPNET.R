#' met2model wrapper for SIPNET
#'
#' Reads weather data from CF-formatted NetCDFs and writes it in the `.clim`
#' format expected by SIPNET: a 12-column tab-separated table with no headers.
#'
#' The columns of the output file are:
#'    * 4-digit year
#'    * Day of year
#'    * Hour of day
#'    * Timestep size (days)
#'    * Air temperature (degrees C)
#'    * Soil temperature (degrees C)
#'    * PAR (mol/m2/hr)
#'    * Precip (mm)
#'    * VPD (Pa)
#'    * VPD of soil (Pa)
#'    * Canopy vapor pressure (Pa)
#'    * Wind speed (m/s)
#'
#' When clim_format_version is "v1", the table has 14 columns:
#'
#'  * column 1 is a spatial grid index, always set to 0
#'  * columns 2-13 are the 12 described above
#'  * column 14 is soil wetness as a fraction of saturation, always set to 0.6
#'
#' These were needed by older versions of Sipnet, but never had any effect on
#'  PEcAn runs: PEcAn never used gridded runs and always configured Sipnet to
#'  calculate soil moisture internally.
#' Model support for both the spatial index and soil moisture columns was removed from Sipnet >= v2.0.
#' Newer versions now accept 14-column files, but ignore the first
#'  and last columns with a warning.
#'
#' SIPNET does not allow missing values in its inputs. If the result contains
#' NAs after conversion, no file is written and the process returns an error.
#' To fix this, consider using a formal gap-filling method such as
#' `PEcAn.data.atmosphere::metgapfill()` before calling met2model.
#'
#' @md
#' @return a dataframe containing information about the files created
#' @export
#' @param in.path location on disk where inputs are stored
#' @param in.prefix prefix of input and output files,
#   OR the full file name if year.fragment = TRUE
#' @param outfolder location on disk where outputs will be stored
#' @param start_date the start date of the data to be downloaded
#'  (will only use the year part of the date)
#' @param end_date the end date of the data to be downloaded
#'  (will only use the year part of the date)
#' @param var.names character: list of variable names to be extracted.
#'  Default NULL uses all variables from input file
#' @param overwrite should existing files be overwritten
#' @param verbose should the function be very verbose
#' @param year.fragment the function should ignore whether or not the data is
#'  stored as a set of complete years (such as for forecasts).
#' @param clim_format_version SIPNET clim file format to generate.
#'  Default "v2" writes 12 columns, "v1" writes the legacy 14-column format.
#' @param ... Additional arguments, currently ignored
#' @param pfr_sites Optional one-row data frame for the current site, supplied
#'   by name. Include `index`, logical `is_permafrost`, and, if available,
#'   numeric `sand_pct` (percent). Input `soil_temperature` takes priority.
#'   Otherwise SIPNET uses a causal first-order filter, carrying the last
#'   soil temperature across annual files. The default (`NULL`) uses unadjusted
#'   air temperature and a fixed 15-day time constant. A known permafrost site
#'   uses separate warm and cold air temperature responses. With a known class
#'   and sand percentage, the time constant is estimated from the class,
#'   latitude and sand percentage. Missing class or sand data leave it at
#'   15 days. Use a new output folder or `overwrite = TRUE` to replace cached
#'   results when changing the inputs.
#' @author Luke Dramko, Michael Dietze, Alexey Shiklomanov, Rob Kooper
met2model.SIPNET <- function(in.path,
                             in.prefix,
                             outfolder,
                             start_date,
                             end_date,
                             var.names = NULL,
                             overwrite = FALSE,
                             verbose = FALSE,
                             year.fragment = FALSE,
                             clim_format_version = c("v2", "v1"),
                             ...,
                             pfr_sites = NULL) {

  use_legacy_format <- isTRUE(match.arg(clim_format_version) == "v1")

  seconds_per_day <- PEcAn.utils::ud_convert(1, "day", "s")

  if (verbose) {
    PEcAn.logger::logger.info("START met2model.SIPNET")
  }
  start_date <- as.POSIXlt(start_date, tz = "UTC")
  end_date <- as.POSIXlt(end_date, tz = "UTC")
  if (year.fragment) { # in.prefix is not guaranteed to contain the file extension.
    escaped <- gsub("(\\W)", "\\\\\\1", in.prefix) # The file name may contain special characters that could mess up the regular expression.
    matching_files <- grep(escaped, list.files(in.path), value=TRUE) 
    if (length(matching_files) == 0) {
      PEcAn.logger::logger.severe(paste0("No files found matching ", in.prefix, "; cannot process data."))
    }
    
    # This function is supposed to process netcdf files, so we'll search for files with the extension .nc and use those first.
    nc_file = grep("\\.nc$", matching_files)
    if (length(nc_file) > 0) {
      if (grepl("\\.nc$", in.prefix)) {
        out.file <- sub("\\.nc$", ".clim", in.prefix)
      } else {
        out.file <- paste0(in.prefix, ".clim")
        in.prefix <- paste0(in.prefix, ".nc")
      }
    } else { # no .nc files found... it could be that the extension was left off, or some other problem
      PEcAn.logger::logger.warn("No files found with extension '.nc'.  Using the first file in the list below:")
      PEcAn.logger::logger.warn(matching_files)
      in.prefix <- matching_files[1]
    }
  } else { # Default behavior
    out.file <- paste(in.prefix, strptime(start_date, "%Y-%m-%d"),
                      strptime(end_date, "%Y-%m-%d"),
                      "clim",
                      sep = ".")
  }
  
  out.file.full <- file.path(outfolder, out.file)
  
  results <- data.frame(file = out.file.full,
                        host = PEcAn.remote::fqdn(),
                        mimetype = "text/csv",
                        formatname = "Sipnet.climna",
                        startdate = start_date,
                        enddate = end_date,
                        dbfile.name = out.file,
                        stringsAsFactors = FALSE)
  if (verbose) {
    PEcAn.logger::logger.info("internal results")
    PEcAn.logger::logger.info(results)
  }
  
  if (file.exists(out.file.full) && !overwrite) {
    if (verbose) {
      PEcAn.logger::logger.debug("File '", out.file.full, "' already exists, skipping to next file.")
    }
    return(invisible(results))
  }
  
  ## check to see if the outfolder is defined, if not create directory for output
  if (!file.exists(outfolder)) {
    dir.create(outfolder)
  }
  
  out <- NULL
  
  # get start/end year since inputs are specified on year basis
  # only if year.fragment = FALSE
  start_year <- lubridate::year(start_date)
  if (year.fragment) {
    end_year <- lubridate::year(start_date) # Start year is listed twice because there's only one file. start_year and end_year only control
    # the loop and file name, which are overriden for year.fragment
  } else {
    end_year <- lubridate::year(end_date)
  }
  
  ## keep SoilT state continuous across annual files
  soilT_prev <- NULL
  soil_site <- NULL

  ## loop over files
  for (year in start_year:end_year) {
    
    skip <- FALSE
    if (verbose) {
      PEcAn.logger::logger.info(year)
    }
    
    diy <- PEcAn.utils::days_in_year(year)
    
    if (!year.fragment) { # default behavior
      old.file <- file.path(in.path, paste(in.prefix, year, "nc", sep = "."))
    } else { # Use the supplied file name
      old.file <- file.path(in.path, in.prefix)
    }
    
    if (file.exists(old.file)) {
      ## open netcdf
      nc <- ncdf4::nc_open(old.file)
      if (!is.null(var.names)) {
        nc.var.names <- var.names
      } else {
        nc.var.names <- names(nc$var)
      }
      ## convert time to seconds
      sec <- nc$dim$time$vals
      sec <- PEcAn.utils::ud_convert(sec, unlist(strsplit(nc$dim$time$units, " "))[1], "seconds")
      
      # Calculate the delta time.  If using whole-year data, the appropriate length in seconds is 
      # fetched; otherwise, it is assumed that the length of time provided in the time dimension of
      # the input file is correct.
      if (year.fragment) {
        dt <- mean(diff(sec), na.rm=TRUE)
        
      } else {
        dt <- PEcAn.utils::seconds_in_year(year) / length(sec)
      }
      tstep <- round(seconds_per_day / dt)
      dt <- seconds_per_day / tstep
      
      ## extract variables
      lat <- ncdf4::ncvar_get(nc, "latitude")
      lon <- ncdf4::ncvar_get(nc, "longitude")
      Tair <-ncdf4::ncvar_get(nc, "air_temperature")  ## in Kelvin
      Tair_C <- PEcAn.utils::ud_convert(Tair, "K", "degC")
      Qair <-ncdf4::ncvar_get(nc, "specific_humidity")  #humidity (kg/kg)
      
      # if we have wind speed.
      if ("wind_speed" %in% nc.var.names) {
        ws <- ncdf4::ncvar_get(nc, "wind_speed")
      } else {
        U <- ncdf4::ncvar_get(nc, "eastward_wind")
        V <- ncdf4::ncvar_get(nc, "northward_wind")
        ws <- sqrt(U ^ 2 + V ^ 2)
        if (verbose) {
          PEcAn.logger::logger.info("wind_speed absent; calculated from eastward_wind and northward_wind")
        }
      }
      
      Rain <- ncdf4::ncvar_get(nc, "precipitation_flux")
      
      press <- ncdf4::ncvar_get(nc,'air_pressure') ## in pascal

      SW <- ncdf4::ncvar_get(nc, "surface_downwelling_shortwave_flux_in_air")  ## in W/m2
      
      # if we have PAR.
      if ("surface_downwelling_photosynthetic_photon_flux_in_air" %in% nc.var.names) {
        PAR <- ncdf4::ncvar_get(nc, "surface_downwelling_photosynthetic_photon_flux_in_air")
      } else {
        PAR <- PEcAn.utils::ud_convert(PEcAn.data.atmosphere::sw2ppfd(SW), "umol ", "mol")
        if (verbose) {
          PEcAn.logger::logger.info("surface_downwelling_photosynthetic_photon_flux_in_air absent; PAR set to SW * 0.45")
        }
      }
      # if we have soil temperature.
      if ("soil_temperature" %in% nc.var.names) {
        soilT <- ncdf4::ncvar_get(nc, "soil_temperature")
        soilT <- PEcAn.utils::ud_convert(soilT, "K", "degC")
        soilT_prev <- utils::tail(soilT, 1)
      } else {
        if (is.null(soil_site)) {
          soil_site <- tryCatch(
            sipnet_soil_site(pfr_sites),
            error = function(e) {
              ncdf4::nc_close(nc)
              stop(e)
            }
          )
        }
        Tair_eff <- Tair_C
        # The permafrost fit uses separate slopes for air above and below 0 deg C.
        if (isTRUE(soil_site$permafrost)) {
          Tair_eff <- -0.6322846 + 0.8057916 * pmax(Tair_C, 0) + 0.2547151 * pmin(Tair_C, 0)
        }

        # Use the same causal filter when site properties are unavailable.
        tau_days <- 15
        if (!is.na(soil_site$permafrost) && !is.na(soil_site$sand_pct)) {
          # Regressions of site-level fitted response times (days) on
          # latitude (degrees north) and sand content (%) by permafrost class.
          tau_days <- if (soil_site$permafrost) {
            -89.857348 + 1.471765 * lat - 0.040394 * soil_site$sand_pct
          } else {
            -19.822558 + 0.691479 * lat + 0.035727 * soil_site$sand_pct
          }
          if (length(tau_days) != 1L || !is.finite(tau_days)) {
            ncdf4::nc_close(nc)
            stop("Expected a single finite soil temperature response time.", call. = FALSE)
          }
          # The three-hour lower bound keeps the fitted response time positive.
          if (tau_days < 0.125) {
            if (verbose) {
              PEcAn.logger::logger.warn("SoilT tau below 0.125 days, using 0.125 days.")
            }
            tau_days <- 0.125
          }
        }
        alpha <- 1 - exp(-(dt / seconds_per_day) / tau_days)
        soilT <- numeric(length(Tair_eff))
        if (is.null(soilT_prev)) {
          soilT[1] <- Tair_eff[1]
        } else {
          soilT[1] <- soilT_prev + alpha * (Tair_eff[1] - soilT_prev)
        }
        if (length(soilT) > 1L) {
          for (i in 2:length(soilT)) {
            soilT[i] <- soilT[i - 1L] + alpha * (Tair_eff[i] - soilT[i - 1L])
          }
        }
        soilT_prev <- utils::tail(soilT, 1)
        if (verbose) {
          PEcAn.logger::logger.info(
            "Causal soil temperature filter, permafrost = ", soil_site$permafrost,
            ", tau = ", round(tau_days, 3), " days"
          )
        }
      }
      SVP <- PEcAn.utils::ud_convert(PEcAn.data.atmosphere::get.es(Tair_C), "millibar", "Pa")  ## Saturation vapor pressure
      
      # if we have VPD.
      if ("water_vapor_saturation_deficit" %in% nc.var.names) {
        VPD <- ncdf4::ncvar_get(nc, "water_vapor_saturation_deficit")
      } else {
        VPD <- SVP * (1 - PEcAn.data.atmosphere::qair2rh(Qair, Tair_C, press = press/100))
        if (verbose) {
          PEcAn.logger::logger.info("water_vapor_saturation_deficit absent; VPD calculated from Qair, Tair, and SVP (saturation vapor pressure) ")
        }
      }
      e_a <- SVP - VPD
      VPDsoil <- PEcAn.utils::ud_convert(PEcAn.data.atmosphere::get.es(soilT), "millibar", "Pa") *
        (1 - PEcAn.data.atmosphere::qair2rh(Qair, soilT, press/100))
      
      ncdf4::nc_close(nc)
    } else {
      if (verbose) {
        PEcAn.logger::logger.info("Skipping to next year")
      }
      next
    }
    
    ## build time variables (year, month, day of year)
    steps_per_day <- as.integer(
      round(seconds_per_day / dt)
    )
    hour_sequence <- seq(
      from = 0,
      by = 24 / steps_per_day,
      length.out = steps_per_day
    )
    nyr <- floor(
      length(sec) /
        seconds_per_day /
        365 *
        dt
    )
    yr <- NULL
    doy <- NULL
    hr <- NULL
    for (y in year + 1:nyr - 1) {
      ytmp <- rep(
        y,
        diy * steps_per_day
      )
      dtmp <- rep(
        seq_len(diy),
        each = steps_per_day
      )
      if (is.null(yr)) {
        yr <- ytmp
        doy <- dtmp
        hr <- rep(NA_real_, length(dtmp))
      } else {
        yr <- c(yr, ytmp)
        doy <- c(doy, dtmp)
        hr <- c(hr, rep(NA_real_, length(dtmp)))
      }
      rng <- length(doy) - length(ytmp):1 + 1
      if (!all(rng >= 0)) {
        skip <- TRUE
        PEcAn.logger::logger.warn(
          paste(
            year,
            "is not a complete year and will not be included"
          )
        )
        break
      }
      hr[rng] <- rep(
        hour_sequence,
        length.out = length(rng)
      )
    }
    if (length(yr) < length(sec)) {
      rng <- (length(yr) + 1):length(sec)
      if (!all(rng >= 0)) {
        skip <- TRUE
        PEcAn.logger::logger.warn(
          paste(
            year,
            "is not a complete year and will not be included"
          )
        )
        break
      }
      yr[rng] <- rep(
        y + 1,
        length(rng)
      )
      doy[rng] <- rep(
        1:366,
        each = steps_per_day
      )[1:length(rng)]
      hr[rng] <- rep(
        hour_sequence,
        length.out = length(rng)
      )
    }
    if (length(yr) < length(sec)) {
      rng <- (length(yr) + 1):length(sec)
      if (!all(rng >= 0)) {
        skip <- TRUE
        PEcAn.logger::logger.warn(paste(year, "is not a complete year and will not be included"))
        break
      }
      yr[rng] <- rep(y + 1, length(rng))
      doy[rng] <- rep(1:366, each = seconds_per_day / dt)[1:length(rng)]
      hr[rng] <- rep(seq(0, length = seconds_per_day / dt, by = dt/seconds_per_day * 24), 366)[1:length(rng)]
    }
    if (skip) {
      PEcAn.logger::logger.info("Skipping to next year")
      next
    }

    ## [loc] YEAR DAY HOUR TIMESTEP AirT SoilT PAR PRECIP VPD VPD_Soil AirVP(e_a) WIND [SoilM]
    # loc and SoilM were previously required by Sipnet but never used by PEcAn,
    # now accepted but ignored with a warning by Sipnet >= v2.0
    ## matrix
    n <- length(Tair)
    tmp <- cbind(
      if (use_legacy_format) rep(0, n),
      yr[1:n],
      doy[1:n],
      hr[1:n],
      rep(dt / seconds_per_day, n),
      Tair_C,
      soilT,
      PAR * dt,  # mol/m2/hr
      Rain * dt, # converts from mm/s to mm
      VPD,
      VPDsoil,
      e_a,
      ws, # wind
      if (use_legacy_format) rep(0.6, n) # put soil water at a constant. Don't use, set SIPNET to MODEL_WATER = 1
    )

    ## quick error check, sometimes get a NA in the last hr
    hr.na <- which(is.na(tmp[, 4]))
    if (length(hr.na) > 0) {
      tmp[hr.na, 4] <- tmp[hr.na - 1, 4] + dt/seconds_per_day * 24
    }
    
    ## filter out days not included in start or end date if not a year fragment. (This procedure would be nonsensible for a year
    ## fragment, as it would filter out all of the days.)
    if(year == start_year && !year.fragment){
      extra.days <- length(as.Date(paste0(start_year, "-01-01")):as.Date(start_date)) #extra days length includes the start date
      if (extra.days > 1){
        PEcAn.logger::logger.info("Subsetting SIPNET met to match start date")
        start.row <-  ((extra.days - 1) * seconds_per_day / dt) + 1 #subtract to include start.date, add to exclude last half hour of day before
        tmp <- tmp[start.row:nrow(tmp),]
      }
    }
    if (year == end_year && !year.fragment){
      if(year == start_year){
        extra.days  <- length(as.Date(start_date):as.Date(end_date))
        if (extra.days > 1){
          PEcAn.logger::logger.info("Subsetting SIPNET met to match end date")
          end.row <-  extra.days * seconds_per_day / dt  #subtract to include end.date
          tmp <- tmp[1:end.row,]
        }
      } else{
        extra.days <- length(as.Date(end_date):as.Date(paste0(end_year, "-12-31"))) #extra days length includes the end date
        if (extra.days > 1){
          PEcAn.logger::logger.info("Subsetting SIPNET met to match end date")
          end.row <-  nrow(tmp) - ((extra.days - 1) * seconds_per_day / dt)  #subtract to include end.date
          tmp <- tmp[1:end.row,]
        }
      }
    }
 
  if(year.fragment){ #gets correct DOY for fragmented years
   
    doy.start.index <- which(doy == lubridate::yday(start_date))  #which part of full doy set matches the start and end date
    doy.end.index <- which(doy == lubridate::yday(end_date))
    #need to use the start and end time to figure out how many time steps to include in the doy subset 
    doy.start <- doy.start.index[ifelse(lubridate::hour(start_date) == 0, 1, lubridate::hour(start_date) / (24 / (seconds_per_day / dt)))] 
    doy.end <- doy.end.index[ifelse(lubridate::hour(end_date) == 0, 1, lubridate::hour(end_date) / (24 / (seconds_per_day / dt)))]
    #check to see if doy matches with downloaded data dims, if not last time is removed
    if(length(doy) != n){d<-doy[doy.start:(doy.end - 1)] }else{d<-(doy[doy.start:(doy.end)])  }
    
    if(year.fragment){ #gets correct DOY for fragmented years using start date, time since start date and end date
      doy.seq <- as.Date(seq(from = start_date + sec[1], to = end_date, length.out = length(sec)))
      doy <- as.numeric(strftime(doy.seq, format = "%j")) #starts with 1 on 1-01
      #doy.start <-  length(as.Date(paste0(start_year, "-01-01")):as.Date(start_date)) * (seconds_per_day / dt) + 1 #subtract to include start.date, add to exclude last half hour of day before
      #doy.end <-  length(as.Date(paste0(start_year, "-01-01")):as.Date(end_date)) * (seconds_per_day / dt)
      #doy <- doy[doy.start:doy.end]
      year <- as.numeric(strftime(doy.seq, format = "%Y"))
      tmp[,3] <- doy
      tmp[,2] <- year
    }
  }


    out <- rbind(out, tmp)

  }  ## end loop over years

  if (!is.null(out)) {

    # Sipnet does not know how to handle missing values in clim files.
    if (anyNA(out)) {
      n_bad <- nrow(out) - nrow(stats::na.omit(out))
      PEcAn.logger::logger.error(
        "Result contains", n_bad, "(of", nrow(out), "total)",
        "rows with missing values, which are not allowed in SIPNET inputs.",
        "No output written."
      )
      return(invisible(NULL))
    }

    ## write output
    utils::write.table(
      # as.data.frame to avoid writing integers as floats
      x = format(as.data.frame(out), digits = 4),
      file = out.file.full,
      quote = FALSE,
      sep = "\t",
      row.names = FALSE,
      col.names = FALSE
    )
    return(invisible(results))
  } else {
    PEcAn.logger::logger.info("NO MET TO OUTPUT")
    return(invisible(NULL))
  }
} # met2model.SIPNET

# Resolve site information only when soil temperature needs to be estimated.
sipnet_soil_site <- function(pfr_sites) {
  if (is.null(pfr_sites)) {
    return(list(permafrost = NA, sand_pct = NA_real_))
  }
  if (!is.data.frame(pfr_sites) || nrow(pfr_sites) != 1L ||
      !all(c("index", "is_permafrost") %in% names(pfr_sites))) {
    stop("`pfr_sites` must contain one row with index and is_permafrost.", call. = FALSE)
  }
  flag <- pfr_sites[["is_permafrost"]]
  if (!is.logical(flag) || length(flag) != 1L) {
    stop("`is_permafrost` must be logical.", call. = FALSE)
  }
  sand <- pfr_sites[["sand_pct"]]
  if (is.null(sand) || identical(sand, NA)) {
    sand <- NA_real_
  }
  if (!is.numeric(sand) || length(sand) != 1L ||
      (!is.na(sand) && (sand < 0 || sand > 100))) {
    stop("`sand_pct` must be a numeric percentage from 0 to 100 or NA.", call. = FALSE)
  }
  list(permafrost = flag, sand_pct = sand)
}
