#' @description This function provides complete support for the multi-core and multi-node computation on the general HPC system.
#' Thus, this script will be more computationally efficient, making it possible to run SDA over thousands of locations.
#' @title sda.enkf_local
#' @name  sda.enkf_local
#' @author Dongchen Zhang \email{zhangdc@@bu.edu}
#' 
#' @param settings  PEcAn settings object
#' @param obs.mean  Lists of date times named by time points, which contains lists of sites named by site ids, which contains observation means for each state variables of each site for each time point. 
#' @param obs.cov   Lists of date times named by time points, which contains lists of sites named by site ids, which contains observation covariances for all state variables of each site for each time point. 
#' @param Q         Process covariance matrix given if there is no data to estimate it.
#' @param pre_enkf_params Used for passing pre-existing time-series of process error into the current SDA runs to ignore the impact by the differences between process errors.
#' @param ensemble.samples list of ensemble parameters across PFTs. Default is NULL.
#' @param outdir physical path to the folder that stores the SDA outputs. Default is NULL.
#' @param control   List of flags controlling the behavior of the SDA. 
#' `TimeseriesPlot` for post analysis examination; 
#' `OutlierDetection` decide if we want to execute the outlier detection each time after the model forecasting;
#' `send_email` contains lists for sending email to report the SDA progress;
#' `keepNC` decide if we want to keep the NetCDF files inside the out directory;
#' `forceRun` decide if we want to proceed the Bayesian MCMC sampling without observations;
#' `MCMC.args` include lists for controling the MCMC sampling process (iteration, nchains, burnin, and nthin.).
#' `merge_nc` determine if we want to merge all netCDF files across sites and ensembles.
#' If it's set as `TRUE`, we will then combine all netCDF files into the `merged_nc` folder within the `outdir`.
#' @param debias List: R list containing 
#' the covariance directory (`cov.dir`), 
#' start year (`start.year`), 
#' start time point (`t.start`),
#' if we want to include the `residual.lag` as additional covariate,
#' and the ML function (`fun`).
#' covariance directory should include GeoTIFF files named by year.
#' start time point is numeric input which decide when to start the debiasing feature.
#' `residual.lag` is either TRUE or FALSE.
#' 
#' @return NONE
#' @export
#' 
sda.enkf_local <- function(settings, 
                           obs.mean, 
                           obs.cov, 
                           Q = NULL, 
                           pre_enkf_params = NULL,
                           ensemble.samples = NULL,
                           outdir = NULL,
                           control=list(TimeseriesPlot = FALSE,
                                        OutlierDetection = FALSE,
                                        send_email = NULL,
                                        keepNC = TRUE,
                                        forceRun = TRUE,
                                        MCMC.args = NULL,
                                        merge_nc = TRUE),
                           debias = list(cov.dir = NULL, 
                                         start.year = NULL, 
                                         t.start = NULL, 
                                         residual.lag = NULL, 
                                         fun = NULL)) {
  # grab cores from settings.
  cores <- as.numeric(settings$state.data.assimilation$batch.settings$general.job$cores)
  # if we didn't assign number of CPUs in the settings.
  if (length(cores) == 0 | is.null(cores)) {
    cores <- parallel::detectCores()
  }
  cores <- cores - 1
  # if we only have one CPU.
  if (cores < 1) cores <- 1
  # initialize parallel.
  if (future::supportsMulticore()) {
    future::plan(future::multicore, workers = cores)
  } else {
    future::plan(future::multisession, workers = cores)
  }
  # Tweak outdir if it's specified from outside.
  if (!is.null(outdir)) {
    PEcAn.logger::logger.info(paste0("Replacing model output directories with ", outdir, "."))
    PEcAn.logger::logger.info("Please note that the workflow will only work locally.")
    PEcAn.logger::logger.info("Please swap the SDA function to `sda.enkf.multisite` function if you would like to run jobs through remote server.")
    settings$outdir <- outdir
    settings$rundir <- file.path(outdir, "run")
    settings$modeloutdir <- file.path(outdir, "out")
    settings$host$folder <- file.path(outdir, "out")
    settings$host$outdir <- file.path(outdir, "out")
    settings$host$rundir <- file.path(outdir, "run")
  }
  ###-------------------------------------------------------------------###
  ### read settings                                                     ###
  ###-------------------------------------------------------------------###
  adjustment <- settings$state.data.assimilation$adjustment
  model      <- settings$model$type
  defaults   <- settings$pfts
  outdir     <- settings$modeloutdir # currently model runs locally, this will change if remote is enabled
  rundir     <- settings$host$rundir
  nens       <- as.numeric(settings$ensemble$size)
  var.names <- sapply(settings$state.data.assimilation$state.variable, '[[', "variable.name")
  names(var.names) <- NULL
  #--------Initialization
  restart.list <- NULL
  #create SDA folder to store output
  if(!dir.exists(settings$outdir)) dir.create(settings$outdir, showWarnings = FALSE)
  
  ##### Creating matrices that describe the bounds of the state variables
  ##### interval is remade everytime depending on the data at time t
  ##### state.interval stays constant and converts new.analysis to be within the correct bounds
  interval    <- NULL
  state.interval <- cbind(as.numeric(lapply(settings$state.data.assimilation$state.variables,'[[','min_value')),
                          as.numeric(lapply(settings$state.data.assimilation$state.variables,'[[','max_value')))
  rownames(state.interval) <- var.names
  #------------------------------Multi - site specific - settings
  #Here I'm trying to make a temp config list name and put it into map to iterate
  conf.settings <- settings
  site.ids <- conf.settings %>% purrr::map(~.x[['run']] ) %>% purrr::map('site') %>% purrr::map('id') %>% base::unlist() %>% base::as.character()
  # a matrix ready to be sent to spDistsN1 in sp package - first col is the long second is the lat and row names are the site ids
  site.locs <- conf.settings %>% purrr::map(~.x[['run']] ) %>% 
    purrr::map('site') %>% purrr::map(function(s){
      temp <- as.numeric(c(s$lon, s$lat))
      names(temp) <- c("Lon", "Lat")
      temp
    }) %>% 
    dplyr::bind_rows() %>% 
    as.data.frame() %>%
    `rownames<-`(site.ids)
  ###-------------------------------------------------------------------###
  ### check dates before data assimilation                              ###
  ###-------------------------------------------------------------------###----  
  #filtering obs data based on years specifited in setting > state.data.assimilation
  start.cut <- lubridate::ymd_hms(settings$state.data.assimilation$start.date, truncated = 3)
  Start.year <- (lubridate::year(settings$state.data.assimilation$start.date))
  End.year <- lubridate::year(settings$state.data.assimilation$end.date) # dates that assimilations will be done for - obs will be subsetted based on this
  assim.sda <- Start.year:End.year
  obs.mean <- obs.mean[sapply(lubridate::year(names(obs.mean)), function(obs.year) obs.year %in% (assim.sda))] #checks obs.mean dates against assimyear dates
  obs.cov <- obs.cov[sapply(lubridate::year(names(obs.cov)), function(obs.year) obs.year %in% (assim.sda))] #checks obs.cov dates against assimyear dates
  #checking that there are dates in obs.mean and adding midnight as the time
  obs.times <- names(obs.mean)
  obs.times.POSIX <- lubridate::ymd_hms(obs.times)
  for (i in seq_along(obs.times)) {
    if (is.na(obs.times.POSIX[i])) {
      if (is.na(lubridate::ymd(obs.times[i]))) {
        PEcAn.logger::logger.warn("Error: no dates associated with observations")
      } else {
        ### Data does not have time associated with dates 
        ### Adding 12:59:59PM assuming next time step starts one second later
        # PEcAn.logger::logger.warn("Pumpkin Warning: adding one minute before midnight time assumption to dates associated with data")
        obs.times.POSIX[i] <- lubridate::ymd_hms(paste(obs.times[i], "23:59:59"))
      }
    }
  }
  obs.times <- obs.times.POSIX
  first_stop <- lubridate::ymd_hms(obs.times[1], truncated = 3)
  read_restart_times <- c(lubridate::ymd_hms(start.cut, truncated = 3), obs.times)
  nt  <- length(obs.times) #sets length of for loop for Forecast/Analysis
  if (nt==0) PEcAn.logger::logger.severe('There has to be at least one Obs.')
  
  # Model Specific Setup ----------------------------------------------------
  #--get model specific functions
  do.call("library", list(paste0("PEcAn.", model)))
  my.write_restart <- paste0("write_restart.", model)
  my.read_restart <- paste0("read_restart.", model)
  my.split_inputs  <- paste0("split_inputs.", model)
  #- Double checking some of the inputs
  if (is.null(adjustment)) adjustment <- TRUE
  # models that don't need split_inputs, check register file for that
  register.xml <- system.file(paste0("register.", model, ".xml"), package = paste0("PEcAn.", model))
  register <- XML::xmlToList(XML::xmlParse(register.xml))
  no_split <- !as.logical(register$exact.dates)
  if (!exists(my.split_inputs)  &  !no_split) {
    PEcAn.logger::logger.warn(my.split_inputs, "does not exist")
    PEcAn.logger::logger.severe("please make sure that the PEcAn interface is loaded for", model)
    PEcAn.logger::logger.warn(my.split_inputs, "If your model does not need the split function you can specify that in register.Model.xml in model's inst folder by adding <exact.dates>FALSE</exact.dates> tag.")
    
  }
  #split met if model calls for it
  #create a folder to store extracted met files
  if(!file.exists(paste0(settings$outdir, "/Extracted_met/"))){
    dir.create(paste0(settings$outdir, "/Extracted_met/"))
  }
  raw.met.paths.by.site <- as.list(conf.settings) %>%
    purrr::map(function(s) s$run$inputs$met$path)
  
  PEcAn.logger::logger.info("Splitting mets!")
  conf.settings <- conf.settings %>%
    `class<-`(c("list")) %>%
    furrr::future_map(function(settings) {
      library(paste0("PEcAn.", settings$model$type), character.only = TRUE)
      if (!no_split) {
        for (i in seq_along(settings$run$inputs$met$path)) {
          split_args <- list(
            start.time = start.cut, stop.time = first_stop,
            inputs = settings$run$inputs$met$path[[i]],
            outpath = file.path(settings$outdir, "Extracted_met", settings$run$site$id),
            overwrite = TRUE
          )
          if (settings$model$type == "SIPNET") {
            split_args$inputs <- list(met = list(path = split_args$inputs))
          } else {
            split_args <- c(list(settings = settings), split_args)
          }
          split_file <- do.call(my.split_inputs, args = split_args)
          if (settings$model$type == "SIPNET") split_file <- split_file$met$path
          settings$run$inputs$met$path[[i]] <- split_file
          settings$run$start.date <- start.cut
          settings$run$end.date <- first_stop
        }
      }
      settings
    }, .progress = FALSE)
  conf.settings <- PEcAn.settings::as.MultiSettings(conf.settings)
  ###-------------------------------------------------------------------###
  ### set up for data assimilation                                      ###
  ###-------------------------------------------------------------------###----
  # Reading param samples------------------------------- 
  #create params object using samples generated from TRAITS functions
  if (is.null(ensemble.samples)) {
    load(file.path(settings$outdir, "samples.Rdata"))
  }
  #reformatting params
  new.params <- sda_matchparam(settings, ensemble.samples, site.ids, nens)
  # get the joint input design.
  for (i in seq_along(settings)) {
    # get the input names that are registered for sampling.
    names.sampler <- names(settings$ensemble$samplingspace)
    # get the input names for the current site.
    names.site.input <- names(settings[[i]]$run$inputs)
    # remove parameters field from the list.
    names.sampler <- names.sampler[-which(names.sampler == "parameters")]
    # find a site that has all registered inputs except for the parameter field.
    if (all(names.sampler %in% names.site.input)) {
      input_design <- PEcAn.uncertainty::generate_joint_ensemble_design(settings = settings[[i]], 
                                                                        ensemble_size = nens)[[1]]
      break
    }
  }
  ###------------------------------------------------------------------------------------------------###
  ### loop over time                                                                                 ###
  ###------------------------------------------------------------------------------------------------###
  # initialize the lists of forecasts for all time points.
  all.X <- vector("list", length = nt)
  for (t in 1:nt) {
    # initialize dat for saving memory usage.
    sda.outputs <- FORECAST <- enkf.params <- ANALYSIS <- ens_weights <- list()
    obs.t <- as.character(lubridate::date(obs.times[t]))
    obs.year <- lubridate::year(obs.t)
    PEcAn.logger::logger.info(paste("Processing date:", obs.t))
    ###-------------------------------------------------------------------------###
    ###  Taking care of Forecast. Splitting /  Writting / running / reading back###
    ###-------------------------------------------------------------------------###-----  
    #- Check to see if this is the first run or not and what inputs needs to be sent to write.ensemble configs
    if (t>1){
      #for next time step split the met if model requires
      #-Splitting the input for the models that they don't care about the start and end time of simulations and they run as long as their met file.
      PEcAn.logger::logger.info("Splitting mets!")
      inputs.split <- furrr::future_pmap(
        list(
          conf.settings %>% `class<-`(c("list")),
          inputs, raw.met.paths.by.site, model
        ),
        function(settings, inputs.template, raw.met.paths, model) {
          library(paste0("PEcAn.", model), character.only = TRUE)
          inputs.split <- inputs.template
          if (!no_split) {
            raw.met.paths <- unlist(raw.met.paths, use.names = FALSE)
            n.raw.met <- length(raw.met.paths)
            if (!n.raw.met) {
              PEcAn.logger::logger.severe("No raw met paths for site", settings$run$site$id)
            }
            if (n.raw.met == 1) raw.met.paths <- rep(raw.met.paths, nens)
            interval_start <- lubridate::ymd_hms(obs.times[t - 1], truncated = 3) +
              lubridate::seconds(1)
            interval_stop <- lubridate::ymd_hms(obs.times[t], truncated = 3)
            site_met_outpath <- file.path(settings$outdir, "Extracted_met", settings$run$site$id)
            dir.create(site_met_outpath, recursive = TRUE, showWarnings = FALSE)
            for (i in seq_len(nens)) {
              met_index <- if ("met" %in% colnames(input_design)) {
                input_design[["met"]][i]
              } else {
                1L
              }
              if (is.na(met_index) || met_index < 1 || met_index > n.raw.met) {
                PEcAn.logger::logger.severe(
                  paste0("Invalid met_index for site ", settings$run$site$id, ", ensemble ", i)
                )
              }
              raw.met.i <- raw.met.paths[[met_index]]
              if (!file.exists(raw.met.i)) {
                PEcAn.logger::logger.severe("Raw met file does not exist:", raw.met.i)
              }
              split_args <- list(
                start.time = interval_start, stop.time = interval_stop,
                inputs = raw.met.i, outpath = site_met_outpath, overwrite = TRUE
              )
              if (model == "SIPNET") {
                split_args$inputs <- list(met = list(path = raw.met.i))
              } else {
                split_args <- c(list(settings = settings), split_args)
              }
              split_file <- do.call(my.split_inputs, args = split_args)
              if (model == "SIPNET") split_file <- split_file$met$path
              if (is.null(split_file) || !file.exists(split_file)) {
                PEcAn.logger::logger.severe(
                  paste0("No valid split met file for site ", settings$run$site$id, ", ensemble ", i)
                )
              }
              inputs.split$met$samples[[i]] <- split_file
            }
          }
          inputs.split
        }
      )
      #---------------- setting up the restart argument for each site separately and keeping them in a list
      PEcAn.logger::logger.info("Collecting restart info!")
      restart.list <-
        furrr::future_pmap(list(out.configs, conf.settings %>% `class<-`(c("list")), params.list, inputs.split),
                           function(configs, settings, new.params, inputs) {
                             #if the new state for each site only has one row/col.
                             #then we need to convert it to matrix to solve the indexing issue.
                             new_state_site <- new.state[, which(attr(X, "Site") %in% settings$run$site$id)]
                             if(is.vector(new_state_site)){
                               new_state_site <- matrix(new_state_site)
                             }
                             list(
                               runid = configs$runs$id,
                               start.time = lubridate::ymd_hms(obs.times[t - 1], truncated = 3) + lubridate::seconds(1),
                               stop.time = lubridate::ymd_hms(obs.times[t], truncated = 3),
                               settings = settings,
                               new.state = new_state_site,
                               new.params = new.params,
                               inputs = inputs,
                               RENAME = FALSE,
                               ensemble.id = settings$ensemble$ensemble.id
                             )
                           })
    } else { ## t == 1
      restart.list <- vector("list", length(conf.settings))
    }
    # release memory.
    gc()
    # submit jobs for writing configs.
    # writing configs for each settings
    PEcAn.logger::logger.info("Writting configs!")
    # here we use the foreach instead of furrr
    # because for some reason, the furrr has problem returning the sample paths.
    cl <- parallel::makeCluster(cores)
    doSNOW::registerDoSNOW(cl)
    temp.settings <- NULL
    restart.arg <- NULL
    out.configs <- foreach::foreach(temp.settings = as.list(conf.settings), 
                                    restart.arg = restart.list,
                                    .packages = c("Kendall", 
                                                  "purrr", 
                                                  "PEcAn.uncertainty", 
                                                  paste0("PEcAn.", model), 
                                                  "PEcAnAssimSequential")) %dopar% {
                                                    temp <- PEcAn.uncertainty::write.ensemble.configs(
                                                      input_design = input_design,
                                                      ensemble.size = nens,
                                                      defaults = temp.settings$pfts,
                                                      ensemble.samples = ensemble.samples,
                                                      settings = temp.settings,
                                                      model = temp.settings$model$type,
                                                      write.to.db = temp.settings$database$bety$write,
                                                      restart = restart.arg,
                                                      # samples=inputs,
                                                      rename = identical(temp.settings$model$type, "SIPNET")
                                                    )
                                                    return(temp)
                                                  } %>% stats::setNames(site.ids)
    parallel::stopCluster(cl)
    foreach::registerDoSEQ()
    # update the file paths of different inputs when t = 1.
    if (t == 1) {
      inputs <- out.configs %>% purrr::map(~.x$samples)
    }
    # collect run info.
    # get ensemble ids for each site.
    ensemble.ids <- site.ids %>% furrr::future_map(function(i){
      run.list <- c()
      for (j in 1:nens) {
        run.list <- c(run.list, paste0("ENS-", sprintf("%05d", j), "-", i))
      }
      return(run.list)}, .progress = F) %>% unlist
    runs.tmp <- file.path(rundir, ensemble.ids)
    # local model executions.
    PEcAn.logger::logger.info("Running models!")
    job.files <- file.path(runs.tmp, "job.sh")
    temp <- job.files %>% furrr::future_map(function(f){
      cmd <- paste0("cd ", shQuote(dirname(f)), " && ./job.sh")
      system(cmd, intern = F, ignore.stdout = T, ignore.stderr = T)
    }, .progress = F)
    # submit jobs for reading sda outputs.
    PEcAn.logger::logger.info("Reading forecast outputs!")
    reads <- build_X(out.configs = out.configs, 
                     settings = settings, 
                     new.params = new.params, 
                     nens = nens, 
                     read_restart_times = read_restart_times, 
                     outdir = outdir, 
                     t = t, 
                     var.names = var.names, 
                     my.read_restart = my.read_restart,
                     restart_flag = FALSE)
    #let's read the parameters of each site/ens
    params.list <- reads %>% purrr::map(~.x %>% purrr::map("params"))
    # add namespace for variables inside the foreach.
    X <- reads %>% furrr::future_map(function(r){
      r %>% purrr::map_df(~.x[["X"]] %>% t %>% as.data.frame)
    })
    #replacing crazy outliers before it's too late
    if (control$OutlierDetection){
      X <- outlier_detector_boxplot(X)
      PEcAn.logger::logger.info("Outlier Detection.")
    }
    # convert from forecast list to data frame.
    X <- seq_along(X) %>% furrr::future_map(function(i){
      temp <- do.call(cbind, X[i])
      colnames(temp) <- paste0(var.names, ".", i)
      return(temp)
    }) %>% 
      dplyr::bind_cols() %>%
      `colnames<-`(c(rep(var.names, length(X)))) %>%
      `attr<-`('Site',c(rep(site.ids, each=length(var.names))))
    all.X[[t]] <- X
    # start debiasing.
    debias.out <- NULL
    if (!is.null(debias$t.start)) {
      if (obs.year >= debias$start.year) {
        PEcAn.logger::logger.info("Start debiasing!")
        debias.out <- sda.bias.correction(settings = settings, 
                                          t = t, 
                                          t.start = debias$t.start, 
                                          dates = assim.sda, 
                                          all.X = all.X, 
                                          obs.mean = obs.mean, 
                                          state.interval = state.interval, 
                                          cov.dir = debias$cov.dir, 
                                          residual.lag = debias$residual.lag, 
                                          py.init = debias$fun)
        X <- debias.out$X
      }
    }
    FORECAST[[obs.t]] <- all.X[[t]] <- X
    gc()
    ###-------------------------------------------------------------------###
    ###  preparing OBS                                                    ###
    ###-------------------------------------------------------------------###---- 
    #To trigger the analysis function with free run, you need to first specify the control$forceRun as TRUE,
    #Then specify the settings$state.data.assimilation$scalef as 0, and settings$state.data.assimilation$free.run as TRUE.
    if (!is.null(obs.mean[[t]][[1]]) || (as.logical(settings$state.data.assimilation$free.run) & control$forceRun)) {
      #decide if we want the block analysis function or multi-site analysis function.
      #initialize block.list.all.
      if (t == 1 || !exists("block.list.all")) {
        block.list.all <- obs.mean %>% purrr::map(function(l){NULL})
      }
      #initialize MCMC arguments.
      if (is.null(control$MCMC.args)) {
        MCMC.args <- list(niter = 1e5,
                          nthin = 10,
                          nchain = 1,
                          nburnin = 5e4)
      } else {
        MCMC.args <- control$MCMC.args
      }
      #running analysis function.
      # forbid submitting jobs to remote.
      settings$state.data.assimilation$batch.settings$analysis <- NULL
      enkf.params[[obs.t]] <- analysis_sda_block(settings, block.list.all, X, obs.mean, obs.cov, t, nt, MCMC.args, pre_enkf_params)
      enkf.params[[obs.t]] <- c(enkf.params[[obs.t]], RestartList = list(restart.list %>% stats::setNames(site.ids)))
      block.list.all <- enkf.params[[obs.t]]$block.list.all
      #Forecast
      mu.f <- enkf.params[[obs.t]]$mu.f
      Pf <- enkf.params[[obs.t]]$Pf
      #Analysis
      Pa <- enkf.params[[obs.t]]$Pa
      mu.a <- enkf.params[[obs.t]]$mu.a
    } else {
      mu.f <- colMeans(X) #mean Forecast - This is used as an initial condition
      mu.a <- mu.f
      if(is.null(Q)){
        q.bar <- diag(ncol(X))
        PEcAn.logger::logger.warn('Process variance not estimated. Analysis has been given uninformative process variance')
      }
      Pf <- stats::cov(X)
      Pa <- Pf
      enkf.params[[obs.t]] <- list(mu.f = mu.f, Pf = Pf, mu.a = mu.a, Pa = Pa)
    }
    ###-------------------------------------------------------------------###
    ### adjust/update state matrix                                   ###
    ###-------------------------------------------------------------------###---- 
    # if we don't have the analysis from the analysis function.
    if (is.null(enkf.params[[obs.t]]$analysis)) {
      analysis <- as.data.frame(mvtnorm::rmvnorm(as.numeric(nrow(X)), mu.a, Pa, method = "svd"))
    } else {
      analysis <- enkf.params[[obs.t]]$analysis
    }
    enkf.params[[obs.t]]$analysis <- NULL
    ##### Mapping analysis vectors to be in bounds of state variables
    for(i in 1:ncol(analysis)){
      int.save <- state.interval[which(startsWith(colnames(analysis)[i], var.names)),]
      analysis[analysis[,i] < int.save[1],i] <- int.save[1]
      analysis[analysis[,i] > int.save[2],i] <- int.save[2]
    }
    ## in the future will have to be separated from analysis
    new.state  <- as.data.frame(analysis)
    ANALYSIS[[obs.t]] <- analysis
    ens_weights[[obs.t]] <- PEcAnAssimSequential::sda_weights_site(FORECAST, ANALYSIS, 1, nens)
    ###-------------------------------------------------------------------###
    ### save outputs                                                      ###
    ###-------------------------------------------------------------------###---- 
    sda.outputs <- list(obs.mean = obs.mean[[t]],
                        obs.cov = obs.cov[[t]],
                        forecast = FORECAST[[obs.t]],
                        analysis = ANALYSIS[[obs.t]],
                        enkf.params = enkf.params[[obs.t]],
                        ens_weights[[obs.t]],
                        params.list = params.list,
                        restart.list = restart.list,
                        debias.out = debias.out)
    
    # save file to the out folder.
    save(sda.outputs, file = file.path(settings$outdir, paste0("sda.output", t, ".Rdata")))
    # remove files as SDA runs
    if (!(control$keepNC) && t == 1){
      PEcAn.logger::logger.info("Deleting NC files!")
      outs.tmp <- file.path(outdir, ensemble.ids)
      temp <- outs.tmp %>% furrr::future_map(function(f){
        temp <- list.files(f, "*.nc", full.names = T)
        unlink(temp)
      }, .progress = F)
    }
    if(!is.null(control$send_email)){
      sendmail <- Sys.which("sendmail")
      mailfile <- tempfile("mail")
      cat(paste0("From: ", control$send_email$from, "\n", "Subject: ", "SDA progress report", "\n", "To: ", control$send_email$to, "\n", "\n", paste("Time point:", obs.times[t], "has been completed!")), file = mailfile)
      system2(sendmail, c("-f", paste0("\"", control$send_email$from, "\""), paste0("\"", control$send_email$to, "\""), "<", mailfile))
      unlink(mailfile)
    }
  }
  # assemble results.
  sda.out.files <- file.path(settings$outdir, paste0("sda.output", 1:nt, ".Rdata"))
  analysis.all <- forecast.all <- vector("list", nt)
  for (file in seq_along(sda.out.files)) {
    res_env <- new.env()
    load(sda.out.files[file], envir = res_env)
    analysis.all[[file]] <- res_env$sda.outputs$analysis
    forecast.all[[file]] <- res_env$sda.outputs$forecast
  }
  names(analysis.all) <- as.character(lubridate::date(obs.times))
  names(forecast.all) <- as.character(lubridate::date(obs.times))
  save(list = c("analysis.all", "forecast.all"), file = file.path(settings$outdir, "sda.all.forecast.analysis.Rdata"))
  # merge NC files.
  if (control$merge_nc) {
    nc.folder <- file.path(settings$outdir, "merged_nc")
    if (file.exists(nc.folder)) unlink(nc.folder)
    dir.create(nc.folder)
    temp <- PEcAn.utils::nc_merge_all_sites_by_year(model.outdir = outdir, 
                                                    nc.outdir = nc.folder, 
                                                    ens.num = nens, 
                                                    site.ids = as.numeric(site.ids), 
                                                    start.date = obs.times[1], 
                                                    end.date = obs.times[length(obs.times)], 
                                                    time.step = paste(1, settings$state.data.assimilation$forecast.time.step), 
                                                    cores = cores)
    # remove rundir and outdir.
    unlink(rundir, recursive = T)
    unlink(outdir, recursive = T)
  }
  # remove met files.
  unlink(file.path(settings$outdir, "Extracted_met"), recursive = T)
  gc()
}


##' This function provides means to split large SDA runs into separate `qsub` jobs.
##' Including job creation, submission, and assemble.
##' @title qsub_sda
#' @param settings  PEcAn settings object
#' @param obs.mean  Lists of date times named by time points, which contains lists of sites named by site ids, which contains observation means for each state variables of each site for each time point. 
#' @param obs.cov   Lists of date times named by time points, which contains lists of sites named by site ids, which contains observation covariances for all state variables of each site for each time point. 
#' @param Q         Process covariance matrix given if there is no data to estimate it.
#' @param pre_enkf_params Used for passing pre-existing time-series of process error into the current SDA runs to ignore the impact by the differences between process errors.
#' @param ensemble.samples Pass ensemble.samples from outside to avoid GitHub check issues.
#' @param outdir Physical path to the folder where the SDA outputs will be stored. 
#' The default is NULL, where we will be using outdir from the settings object.
#' @param control   List of flags controlling the behavior of the SDA. 
#' `TimeseriesPlot` for post analysis examination; 
#' `OutlierDetection` decide if we want to execute the outlier detection each time after the model forecasting;
#' `send_email` contains lists for sending email to report the SDA progress;
#' `keepNC` decide if we want to keep the NetCDF files inside the out directory;
#' `forceRun` decide if we want to proceed the Bayesian MCMC sampling without observations;
#' `MCMC.args` include lists for controling the MCMC sampling process (iteration, nchains, burnin, and nthin.).
#' @param block.index list of site ids for each block, default is NULL. This is used when the localization turns on.
#' Please keep using the default value because the localization feature is still in development.
#' @param debias List: R list containing 
#' the covariance directory (`cov.dir`), 
#' start year (`start.year`), 
#' start time point (`t.start`),
#' if we want to include the `residual.lag` as additional covariate,
#' and the ML function (`fun`).
#' covariance directory should include GeoTIFF files named by year.
#' start time point is numeric input which decide when to start the debiasing feature.
#' `residual.lag` is either TRUE or FALSE.
#' @param prefix character: the desired folder name to store the outputs.
#' 
#' @author Dongchen Zhang
#' @return NONE
#' @export
qsub_sda <- function(settings, 
                     obs.mean, 
                     obs.cov, 
                     Q, 
                     pre_enkf_params, 
                     ensemble.samples, 
                     outdir, 
                     control, 
                     block.index = NULL,
                     debias = list(cov.dir = NULL, 
                                   start.year = NULL, 
                                   t.start = NULL, 
                                   residual.lag = NULL, 
                                   fun = NULL),
                     prefix = "batch") {
  # read from settings.
  L <- length(settings)
  # grab info from settings.
  # if we aleady specified how many blocks to be running.
  if (!is.null(block.index)) {
    num.folder <- length(block.index)
  } else {
    num.folder <- as.numeric(settings$state.data.assimilation$batch.settings$general.job$folder.num)
  }
  cores <- as.numeric(settings$state.data.assimilation$batch.settings$general.job$cores)
  qsub.cmd <- settings$state.data.assimilation$batch.settings$qsub.cmd
  # initialize parallel.
  cl <- parallel::makeCluster(cores)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  doSNOW::registerDoSNOW(cl)
  num.per.folder <- ceiling(L/num.folder)
  if (is.null(outdir)) {
    outdir <- settings$outdir
  }
  # create folder for storing job outputs.
  batch.folder <- file.path(outdir, prefix)
  # delete the whole folder if it's not empty.
  if (file.exists(batch.folder)){
    PEcAn.logger::logger.info("Deleting batch folder!")
    f <- NULL
    foreach::foreach(f = list.files(batch.folder, full.names = T), 
                     .packages=c("Kendall")) %dopar% {
                       temp <- system(paste0("rm -rf ", f))
                     }
    unlink(batch.folder, recursive = T)
  } 
  dir.create(batch.folder)
  # loop over sub-folders.
  folder.paths <- job.ids <- rep(NA, num.folder)
  PEcAn.logger::logger.info(paste("Creating", num.folder, "jobs."))
  # setup progress bar.
  pb <- utils::txtProgressBar(min=1, max=num.folder, style=3)
  on.exit(close(pb), add = TRUE)
  progress <- function(n) utils::setTxtProgressBar(pb, n)
  opts <- list(progress=progress)
  i <- NULL
  temp <- foreach::foreach(i = 1:num.folder, 
                           .packages=c("Kendall", "purrr"), 
                           .options.snow=opts) %dopar% {
                             # create folder for each set of job runs.
                             # calculate start and end index for the current folder.
                             head.num <- (i-1)*num.per.folder + 1
                             if (i*num.per.folder > L) {
                               tail.num <- L
                             } else {
                               tail.num <- i*num.per.folder
                             }
                             if (!is.null(block.index)) {
                               block.site.inds <- block.index[[i]]
                             } else {
                               block.site.inds <- head.num:tail.num
                             }
                             # naming and creating folder by the folder index.
                             folder.name <- paste0("Job_", i)
                             folder.path <- file.path(batch.folder, folder.name)
                             folder.paths[i] <- folder.path
                             dir.create(folder.path)
                             # save corresponding block list to the folder.
                             temp.settings <- PEcAn.settings::write.settings(settings[block.site.inds], outputfile = "pecan.xml", outputdir = folder.path)
                             temp.obs.mean <- obs.mean %>% purrr::map(function(obs){
                               obs[block.site.inds]
                             })
                             temp.obs.cov <- obs.cov %>% purrr::map(function(obs){
                               obs[block.site.inds]
                             })
                             configs <- list(setting = temp.settings,
                                             obs.mean = temp.obs.mean,
                                             obs.cov = temp.obs.cov,
                                             Q = Q,
                                             pre_enkf_params = pre_enkf_params,
                                             ensemble.samples = ensemble.samples,
                                             outdir = folder.path, # outdir
                                             cores = cores,
                                             control = control,
                                             debias = debias,
                                             site.ids = block.site.inds)
                             saveRDS(configs, file = file.path(folder.path, "configs.rds"))
                             # create job file.
                             jobsh <- c("#!/bin/bash -l", 
                                        "module load R/4.1.2", 
                                        "echo \"require (PEcAnAssimSequential)", 
                                        "      require (PEcAn.uncertainty)",
                                        "      require (foreach)", 
                                        "      qsub_sda_batch('@FOLDER_PATH@')", 
                                        "    \" | R --no-save")
                             jobsh <- gsub("@FOLDER_PATH@", folder.path, jobsh)
                             writeLines(jobsh, con = file.path(folder.path, "job.sh"))
                           }
}

##' This function can help to execute sda function.
##' @title qsub_sda_batch
##' @param folder.path character: path where the `configs.rds` file is stored.
##' @author Dongchen Zhang.
##' @export
qsub_sda_batch <- function(folder.path) {
  configs <- readRDS(file.path(folder.path, "configs.rds"))
  setting <- PEcAn.settings::read.settings(configs$setting)
  sda.enkf_local(setting, 
                 configs$obs.mean, 
                 configs$obs.cov, 
                 configs$Q, 
                 configs$pre_enkf_params,
                 configs$ensemble.samples,
                 configs$outdir,
                 configs$control,
                 configs$debias)
}

##' This function can help to assemble sda outputs (analysis and forecasts) from each job execution.
##' @title sda_assemble
##' @param batch.folder character: path where the SDA batch jobs stored.
##' @param outdir character: path where we want to store the assembled analysis and forecasts.
##' @author Dongchen Zhang.
##' @export
sda_assemble <- function (batch.folder, outdir) {
  # find folder paths to each SDA job.
  folders <- list.files(batch.folder, full.names = T)
  fail.folders <- folders[!file.exists(file.path(folders, "sda.all.forecast.analysis.Rdata"))]
  # if we find any failed job.
  if (length(fail.folders) > 0) {
    PEcAn.logger::logger.info("Failed jobs found.")
    PEcAn.logger::logger.info(fail.folders)
    return(fail.folders)
  }
  # assemble SDA forecast and analysis.
  # order folder names.
  folder.inds <- folders %>% purrr::map(function(f){
    as.numeric(strsplit(basename(f), "_")[[1]][2])
  }) %>% unlist
  order.folders <- folders[order(folder.inds)]
  # stack analysis and forecast results.
  load(file.path(order.folders[1], "sda.all.forecast.analysis.Rdata"))
  times <- names(analysis.all)
  Analysis.all <- analysis.all
  Forecast.all <- forecast.all
  for (f in order.folders[2:length(order.folders)]) {
    load(file.path(f, "sda.all.forecast.analysis.Rdata"))
    for (t in seq_along(analysis.all)) {
      Analysis.all[[t]] <- cbind(Analysis.all[[t]], analysis.all[[t]])
      Forecast.all[[t]] <- cbind(Forecast.all[[t]], forecast.all[[t]])
    }
  }
  analysis.all <- Analysis.all
  forecast.all <- Forecast.all
  names(analysis.all) <- times
  names(forecast.all) <- times
  # save results.
  save(list = c("analysis.all", "forecast.all"), file = file.path(outdir, "sda.all.forecast.analysis.Rdata"))
}

##' This function can help to assemble sda outputs (analysis and forecasts) from each job execution.
##' @title sda_assemble
##' @param username character: username for the HPC.
##' @return list: number of jobs and vector of job ids.
##' @author Dongchen Zhang.
check.qsub.job.info <- function (username) {
  cmd <- paste("qstat", "-u", username)
  # job-info
  job_info <- system(cmd, intern = T)
  job_info <- job_info[-c(1:2)] # remove the top two lines.
  
  # grab the job number from the job name.
  job_num <- job_info %>% purrr::map(function(job) {
    temp <- strsplit(job, " ")[[1]][3]
    gsub("[^0-9]", "", temp)
  }) %>% unlist %>% as.numeric() %>% stats::na.omit() %>% sort
  
  list(tot.num = length(job_info), job.id = job_num)
}

##' This function can help to assemble sda outputs (analysis and forecasts) from each job execution.
##' @title sda_assemble
##' @param batch.folder character: path where the SDA batch jobs stored.
##' @param username character: username for the HPC.
##' @param outdir character: path where to stored the assembled results. Default is NULL.
##' @param past.job.ids vector: vector of the past submitted job ids. Default is NULL.
##' @param max.job numeric: maximum allowance for the number of running jobs on HPC.
##' @param prefix character: file name to be determined if a job is finished or not.
##' @param resources list: computation resources (time, memory, cores) when used to submit jobs.
##' @return vector or numeric: return -1 when all jobs are finished; 
##' return vector of submitted job ids when there is any job that is not finished.
##' @author Dongchen Zhang.
##' @export
sda.qsub.job.submission <- function (batch.folder, 
                                     username, 
                                     outdir = NULL, 
                                     past.job.ids = NULL, 
                                     max.job = 20, 
                                     prefix = "sda.all.forecast.analysis.Rdata", 
                                     resources = list(hour = 24, 
                                                      memory = "4G",
                                                      ncpu = 28)) {
  # check how many jobs are running.
  job_info <- check.qsub.job.info(username)
  # calculate the maximum number of jobs can be submitted.
  remaining.num <- max.job - job_info$tot.num
  # if we want to record the submitted job ids from the beginning.
  if (is.null(past.job.ids)) {
    past.job.ids <- job_info$job.id
  }
  # grab the total unfinished folders within the batch folder.
  folders <- list.files(batch.folder, full.names = T)
  fail.folders <- folders %>% purrr::map(function(f){
    if(!file.exists(file.path(f, prefix))) {
      return(f)
    }
  }) %>% unlist
  # if all jobs are completed.
  if (length(fail.folders) == 0) {
    PEcAn.logger::logger.info("All jobs are finished!")
    PEcAn.logger::logger.info("Assembling SDA results!")
    if (!is.null(outdir)) {
      rdata.file <- file.path(outdir, "sda.all.forecast.analysis.Rdata")
    } else {
      rdata.file <- file.path(batch.folder, "sda.all.forecast.analysis.Rdata")
    }
    PEcAn.logger::logger.info(paste("The results will be saved to", rdata.file))
    sda_assemble(batch.folder, outdir)
    # TODO: merge all NC files to the outdir.
    return(-1)
  }
  # find failed job ids.
  fail.job.ids <- gsub("[^0-9]", "", basename(fail.folders)) %>% 
    as.numeric() %>% stats::na.omit()
  # find folders that are not currently running.
  remaining.folders <- fail.folders[which(!fail.job.ids %in% job_info$job.id)]
  # if we haven't reach the max.job and still have jobs to be submitted.
  if (remaining.num > 0 & length(remaining.folders) > 0) {
    # if the available job submission number is greater 
    # than the number of jobs need to be submitted.
    if (remaining.num >= length(remaining.folders)) {
      qsub.folders <- remaining.folders
    } else {
      qsub.folders <- remaining.folders[seq_len(remaining.num)]
    }
    # submission.
    past.job.ids <- c(past.job.ids, gsub("[^0-9]", "", basename(qsub.folders))) %>% as.numeric() %>% sort
    out <- qsub.folders %>% furrr::future_map(function(f){
      # delete files if they exist.
      system(paste0("rm -rf ", file.path(f, "run")))
      system(paste0("rm -rf ", file.path(f, "out")))
      system(paste0("rm -rf ", file.path(f, "Extracted_met")))
      unlink(list.files(f, pattern = "sda.output*", full.names = T))
      unlink(list.files(f, pattern = "*.log", full.names = T))
      # register qsub command.
      qsub <- "qsub -l h_rt=@H@:00:00 -l mem_per_core=@M@ -l buyin -pe omp @CORES@ -V -N @NAME@ -o @STDOUT@ -e @STDERR@ -S /bin/bash"
      qsub <- gsub("@NAME@", basename(f), qsub)
      qsub <- gsub("@STDOUT@", file.path(f, "stdout.log"), qsub)
      qsub <- gsub("@STDERR@", file.path(f, "stderr.log"), qsub)
      qsub <- gsub("@H@", resources$hour, qsub)
      qsub <- gsub("@M@", resources$memory, qsub)
      qsub <- gsub("@CORES@", resources$ncpu, qsub)
      qsub <- strsplit(qsub, " (?=([^\"']*\"[^\"']*\")*[^\"']*$)", perl = TRUE)
      cmd <- qsub[[1]]
      system2(cmd, file.path(f, "job.sh"), stdout = TRUE, stderr = TRUE)
    })
    PEcAn.logger::logger.info(length(qsub.folders), "jobs submitted!")
    if (any(duplicated(past.job.ids))) {
      PEcAn.logger::logger.info("Jobs", sort(unique(past.job.ids[duplicated(past.job.ids)])), "were submitted more than once. Please check them!")
    }
    return(past.job.ids)
  } else if (remaining.num <= 0 & length(remaining.folders) > 0) {
    PEcAn.logger::logger.info("The current number of running jobs reaches the maximum!")
    PEcAn.logger::logger.info(paste("There are", length(remaining.folders), "jobs need to be running"))
    if (any(duplicated(past.job.ids))) {
      PEcAn.logger::logger.info("Jobs", sort(unique(past.job.ids[duplicated(past.job.ids)])), "were submitted more than once. Please check them!")
    }
    return(past.job.ids)
  } else if (length(job_info$job.id) > 0) {
    PEcAn.logger::logger.info("All",  length(job_info$job.id), "jobs are currently running!")
    if (any(duplicated(past.job.ids))) {
      PEcAn.logger::logger.info("Jobs", sort(unique(past.job.ids[duplicated(past.job.ids)])), "were submitted more than once. Please check them!")
    }
    return(past.job.ids)
  }
}
