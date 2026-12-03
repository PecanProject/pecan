##' write_restart.SIPNET
##'
##' Write restart files for SIPNET.
##' WARNING: Some variables produce illegal values < 0 and have been hardcoded to correct these values!!
##'
##' @author Ann Raiho \email{araiho@@nd.edu}
##'
##' @param outdir output directory
##' @param runid run ID
##' @param start.time start date and time for each SDA ensemble
##' @param stop.time stop date and time for each SDA ensemble
##' @param settings PEcAn settings object
##' @param new.state analysis state vector
##' @param RENAME flag to either rename output file or not
##' @param new.params list of parameters to convert between different states 
##' @param inputs list of model inputs to use in write.configs.SIPNET
##' @param verbose decide if we want to print the outputs.
##' 
##' @return NONE
##'
##' @importFrom dplyr %>%
##' @export
write_restart.SIPNET <- function(outdir, runid, start.time, stop.time, settings, new.state,
                                 RENAME = TRUE, new.params = FALSE, inputs, verbose = FALSE) {

  rundir <- settings$host$rundir
  variables <- colnames(new.state)
  # values that will be used for updating other states deterministically depending on the SDA states
  if (length(new.params$restart) > 0) {
    IC_extra <- data.frame(t(new.params$restart))
  } else{
    IC_extra <- data.frame()
  }  
  
  if (RENAME) {
    file.rename(file.path(outdir, runid, "sipnet.out"),
                file.path(outdir, runid, paste0("sipnet.", as.Date(start.time), ".out")))
    system(paste("rm", file.path(rundir, runid, "sipnet.clim")))
  } else {
    if (verbose) {
      print(paste("Files not renamed -- Need to rerun timestep", start.time, "before next time step"))
    }
  }
  
  settings$run$start.date <- start.time
  settings$run$end.date <- stop.time
  
  ## Converting to sipnet units
  prior.sla <- new.params[[which(!names(new.params) %in% c("soil", "soil_SDA", "restart"))[1]]]$SLA
  
  analysis.save <- list()
  
  if ("NPP" %in% variables) {
    analysis.save[[length(analysis.save) + 1]] <- PEcAn.utils::ud_convert(new.state$NPP, "kg/m^2/s", "Mg/ha/yr")
    names(analysis.save[[length(analysis.save)]]) <- c("NPP")
  }

  if ("NEE" %in% variables) {
    analysis.save[[length(analysis.save) + 1]] <- new.state$NEE
    names(analysis.save[[length(analysis.save)]]) <- c("NEE")
  }
  
  if ("Qle" %in% variables) {
    analysis.save[[length(analysis.save) + 1]] <- new.state$Qle
    names(analysis.save[[length(analysis.save)]]) <- c("Qle")
  }
  
  
  
  if ("AbvGrndWood" %in% variables) {
    AbvGrndWood <- PEcAn.utils::ud_convert(new.state$AbvGrndWood,  "Mg/ha", "g/m^2")
    analysis.save[[length(analysis.save) + 1]] <- AbvGrndWood
    names(analysis.save[[length(analysis.save)]]) <- c("AbvGrndWood")
  }
  
  if ("LeafC" %in% variables) {
    analysis.save[[length(analysis.save) + 1]] <- new.state$LeafC * prior.sla * 2  ## kgC/m2*m2/kg*2kg/kgC -> m2/m2
    if (new.state$LeafC < 0) analysis.save[[length(analysis.save)]] <- 0
    names(analysis.save[[length(analysis.save)]]) <- c("lai")
  }
  
  if ("litter_carbon_content" %in% variables) {
    analysis.save[[length(analysis.save) + 1]] <- PEcAn.utils::ud_convert(new.state$litter_carbon_content, 'kg m-2', 'g m-2') # kgC/m2 -> gC/m2
    if (new.state$litter_carbon_content < 0) analysis.save[[length(analysis.save)]] <- 0
    names(analysis.save[[length(analysis.save)]]) <- c("litter_carbon_content")
  }
  
  if ("TotSoilCarb" %in% variables) {
    # Analyzed total soil + litter carbon: kg C/m2 -> g C/m2
    total_g <- as.numeric(PEcAn.utils::ud_convert(
      new.state$TotSoilCarb, "kg m-2", "g m-2"
    ))
    
    # Litter retained by read_restart; already in g C/m2
    litter_g <- as.numeric(
      new.params$restart["litter_carbon_content"]
    )
    
    if (length(total_g) != 1L ||
        length(litter_g) != 1L ||
        any(!is.finite(c(total_g, litter_g))) ||
        any(c(total_g, litter_g) < 0)) {
      stop("Invalid total or litter carbon at restart.")
    }
    
    if (total_g < litter_g) {
      stop(
        "Analyzed TotSoilCarb is smaller than retained litter; ",
        "a consistent soil/litter partition is required."
      )
    }
    
    soil_g <- total_g - litter_g
    
    analysis.save[[length(analysis.save) + 1]] <-
      stats::setNames(soil_g, "soil")
  }
  
  if("litter_mass_content_of_water" %in% variables){
    analysis.save[[length(analysis.save) + 1]] <- new.state$litter_mass_content_of_water  ## unitless
    if (new.state$litter_mass_content_of_water < 0 || new.state$litter_mass_content_of_water > 1) analysis.save[[length(analysis.save)]] <- 0.5
    names(analysis.save[[length(analysis.save)]]) <- c("litter_mass_content_of_water")
  }
  
  if ("SoilMoist" %in% variables) {
    analysis.save[[length(analysis.save) + 1]] <- new.state$SoilMoist
    if (new.state$SoilMoist < 0) analysis.save[[length(analysis.save)]] <- 0
    names(analysis.save[[length(analysis.save)]]) <- c("soilWater")
  }
  
  if ("SoilMoistFrac" %in% variables) {
    analysis.save[[length(analysis.save) + 1]] <- new.state$SoilMoistFrac/100  ## unitless
    if (analysis.save[[length(analysis.save)]] < 0 || analysis.save[[length(analysis.save)]] > 1) analysis.save[[length(analysis.save)]] <- 0.5
    names(analysis.save[[length(analysis.save)]]) <- c("soilWFrac")
  }
  
  if ("SWE" %in% variables) {
    analysis.save[[length(analysis.save) + 1]] <- new.state$SWE/10
    if (analysis.save[[length(analysis.save)]] < 0) analysis.save[[length(analysis.save)]] <- 0
    names(analysis.save[[length(analysis.save)]]) <- c("SWE")
  }

  if ("LAI" %in% variables) {
    analysis.save[[length(analysis.save) + 1]] <- new.state$LAI  
    if (new.state$LAI < 0) analysis.save[[length(analysis.save)]] <- 0
    names(analysis.save[[length(analysis.save)]]) <- c("lai")
  }
  
  if (!is.null(analysis.save) && length(analysis.save)>0){
    analysis.save.mat <- data.frame(matrix(unlist(analysis.save, use.names = TRUE), nrow = 1))
    colnames(analysis.save.mat) <- names(unlist(analysis.save))
    analysis.save.mat <- cbind(analysis.save.mat, IC_extra) #add in all restart values
  }else{
    analysis.save.mat <- NULL
  }

  if (verbose) {
    print(runid %>% as.character())
    print(analysis.save.mat)
  }
  do.call(write.config.SIPNET, args = list(defaults = NULL,
                                           trait.values = new.params,
                                           settings = settings,
                                           run.id = runid,
                                           inputs = inputs,
                                           IC = analysis.save.mat))
  print(runid)
} # write_restart.SIPNET