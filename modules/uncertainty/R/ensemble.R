#' Reads output from model ensemble
#'
#' Reads output for an ensemble of length specified by \code{ensemble.size} and bounded by \code{start.year}
#' and \code{end.year}
#'
#' @param ensemble.size the number of ensemble members run
#' @param pecandir specifies where pecan writes its configuration files
#' @param outdir directory with model output to use in ensemble analysis
#' @param start.year first year to include in ensemble analysis
#' @param end.year last year to include in ensemble analysis
#' @param variable target variables for ensemble analysis
#' @param ens.run.ids Data frame with a \code{run_id} or legacy \code{id}
#'   column. If NULL, read IDs from \code{runs_manifest.csv} in
#'   \code{pecandir}.
#'
#' @return a list of ensemble model output, one value per member.
#'   A member with no requested output returns \code{NA_real_}. If some
#'   variables are available, the expression uses \code{NA_real_} for each
#'   missing variable.
#' @export
#' @author Ryan Kelly, David LeBauer, Rob Kooper, Gaurav Chaudhary
#--------------------------------------------------------------------------------------------------#
read.ensemble.output <- function(ensemble.size, pecandir, outdir, start.year, end.year,
                                 variable, ens.run.ids = NULL) {

  # load manifest
  if (is.null(ens.run.ids)) {
    manifest <- utils::read.csv(file.path(pecandir, "runs_manifest.csv"), stringsAsFactors = FALSE)
    ens.run.ids <- manifest[manifest$type == "Ensemble", ]
  }

  run_ids <- ens.run.ids$run_id %||% ens.run.ids$id
  if (!length(run_ids)) {
    return(list())
  }

  expr <- parse(text = variable$expression)
  variables <- unname(variable$variables)
  inputs <- variables %||% all.vars(expr)
  member <- new.env(parent = environment(read.ensemble.output))
  results <- rep(list(NA_real_), length(run_ids))

  for (i in seq_along(run_ids)) {
    run_id <- run_ids[i]

    output <- PEcAn.utils::read.output(
      runid = run_id,
      outdir = file.path(outdir, run_id),
      start.year = start.year,
      end.year = end.year,
      variables = variables
    )

    # read.output returns unnamed NAs when the run has no output files.
    if (is.null(names(output))) {
      next
    }
    # With no variable list, expose only the names discovered in this file.
    if (is.null(variables)) {
      rm(list = names(member), envir = member)
      list2env(output, envir = member)
    }
    for (var in inputs) {
      member[[var]] <- output[[var]] %||% NA_real_
    }
    value <- mean(eval(expr, envir = member), na.rm = TRUE)
    if (is.nan(value) && !all(inputs %in% names(output))) {
      value <- NA_real_
    }
    results[[i]] <- value
  }

  names(results) <- seq_along(run_ids)
  results
} # read.ensemble.output

#' Read ensemble time series output in EFI long format
#'
#' Reads each Ensemble run in \code{manifest} using
#' \code{\link[PEcAn.utils]{read.output}}, rolls each run up to
#' \code{timestep} as it is read, and returns an EFI long-format data frame.
#'
#' @param outdir Directory containing per-run output subdirectories
#'   (\code{<outdir>/<run_id>}).
#' @param manifest Path to \code{runs_manifest.csv}. Defaults to
#'   \code{file.path(outdir, "runs_manifest.csv")}.
#' @param variables Character vector of variable names to read.
#' @param start.date Start date or year (e.g. \code{"2005-01-01"} or \code{2005}).
#' @param end.date End date or year (e.g. \code{"2011-12-31"} or \code{2011}).
#' @param timestep Time aggregation level: \code{"native"}, \code{"day"},
#'   \code{"month"}, or \code{"year"}.
#'
#' @return A data frame with columns \code{datetime}, \code{site_id},
#'   \code{parameter}, \code{variable}, \code{variable_type}, and
#'   \code{prediction}.
#' @export
read.ensemble.ts.efi <- function(outdir,
                                 manifest = file.path(outdir, "runs_manifest.csv"),
                                 variables,
                                 start.date,
                                 end.date,
                                 timestep = c("native", "day", "month", "year")) {
  timestep <- match.arg(timestep)

  manifest_df <- utils::read.csv(manifest, stringsAsFactors = FALSE)
  manifest_df <- manifest_df[manifest_df$type == "Ensemble", , drop = FALSE]

  empty_res <- data.frame(
    datetime = as.POSIXct(character(), tz = "UTC"),
    site_id = character(),
    parameter = numeric(),
    variable = character(),
    variable_type = character(),
    prediction = numeric(),
    stringsAsFactors = FALSE
  )
  if (nrow(manifest_df) == 0) {
    return(empty_res)
  }

  to_year <- function(x) {
    if (is.numeric(x)) {
      return(as.integer(x))
    }
    as.integer(substr(as.character(x), 1, 4))
  }
  start_year <- to_year(start.date)
  end_year <- to_year(end.date)

  start_bound <- if (is.numeric(start.date) || grepl("^[0-9]{4}$", as.character(start.date))) {
    as.POSIXct(sprintf("%04d-01-01 00:00:00", start_year), tz = "UTC")
  } else {
    as.POSIXct(start.date, tz = "UTC")
  }
  end_bound <- if (is.numeric(end.date) || grepl("^[0-9]{4}$", as.character(end.date))) {
    as.POSIXct(sprintf("%04d-12-31 23:59:59", end_year), tz = "UTC")
  } else {
    as.POSIXct(end.date, tz = "UTC")
  }

  std_vars <- PEcAn.utils::standard_vars
  pool_vars <- std_vars$Variable.Name[grepl("pool", tolower(std_vars$Category))]
  flux_vars <- std_vars$Variable.Name[grepl("flux", tolower(std_vars$Category))]

  floor_posix <- function(x, unit) {
    fmt <- switch(
      unit,
      day = "%Y-%m-%d",
      month = "%Y-%m-01",
      year = "%Y-01-01"
    )
    as.POSIXct(format(x, fmt, tz = "UTC"), tz = "UTC")
  }

  run_rows <- vector("list", nrow(manifest_df))
  for (i in seq_len(nrow(manifest_df))) {
    row <- manifest_df[i, ]
    run_id <- row$run_id
    run_outdir <- file.path(outdir, run_id)
    if (!dir.exists(run_outdir)) {
      next
    }

    out <- PEcAn.utils::read.output(
      runid = run_id,
      outdir = run_outdir,
      start.year = start_year,
      end.year = end_year,
      variables = variables,
      dataframe = TRUE,
      verbose = FALSE
    )

    if (is.null(out) || nrow(out) == 0 || all(is.na(out$posix))) {
      next
    }

    keep <- !is.na(out$posix) & out$posix >= start_bound & out$posix <= end_bound
    out <- out[keep, , drop = FALSE]
    if (nrow(out) == 0) {
      next
    }

    present_vars <- intersect(variables, names(out))
    if (length(present_vars) == 0) {
      next
    }

    out$datetime <- if (timestep == "native") {
      as.POSIXct(out$posix, tz = "UTC")
    } else {
      floor_posix(out$posix, timestep)
    }

    if (timestep != "native") {
      out <- out |>
        dplyr::group_by(.data$datetime) |>
        dplyr::summarise(
          dplyr::across(dplyr::all_of(present_vars), ~ mean(.x, na.rm = TRUE)),
          .groups = "drop"
        )
    } else {
      out <- out[, c("datetime", present_vars), drop = FALSE]
    }

    out$site_id <- as.character(row$site_id)
    out$parameter <- as.numeric(row$ens_num)
    run_rows[[i]] <- out
  }

  combined <- dplyr::bind_rows(run_rows)
  if (nrow(combined) == 0) {
    return(empty_res)
  }

  present_all <- intersect(variables, names(combined))
  combined |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(present_all),
      names_to = "variable",
      values_to = "prediction"
    ) |>
    dplyr::mutate(
      variable_type = dplyr::case_when(
        .data$variable %in% pool_vars ~ "pool",
        .data$variable %in% flux_vars ~ "flux",
        TRUE ~ "unknown"
      )
    ) |>
    dplyr::arrange(.data$parameter, .data$site_id, .data$datetime, .data$variable) |>
    dplyr::select(
      "datetime",
      "site_id",
      "parameter",
      "variable",
      "variable_type",
      "prediction"
    ) |>
    as.data.frame()
}

#' Get parameter values used in ensemble
#'
#' Returns a matrix of randomly or quasi-randomly sampled parameter values
#' to be assigned to parameters over several model runs.
#' given the number of model runs and a list of sample distributions for parameters
#' The model run is indexed first by model run, then by parameter.
#'
#' @section Joint vs Independent Sampling:
#' By default, all parameters are sampled jointly by taking uniform random draws
#' from the row indices of the parameter matrix and using all the parameter
#' values from each selected row. This is probably what you want: It preserves
#' any existing correlations between parameters (e.g. in matrices built by MCMC
#' sampling), and still produces correctly uniform samples when the parameters
#' are uncorrelated.
#' Two arguments can change this behavior:
#' * To sample _some_ parameters of each PFT jointly but others independently,
#'   list the parameters to be sampled jointly in `param.names`.
#' * To completely ignore existing correlations and sample _every_ parameter
#'   independently in each PFT, set `independent = TRUE`. Only recommended if you
#'   need a non-uniform sample and are confident the columns of the parameter
#'   matrix were generated independently too (e.g. halton design when all params
#'   were drawn from marginal distributions).
#'
#' @section Sampling Methods: 
#' The `method` argument is used only for parameters sampled independently.
#' Joint sampling always uses "uniform".
#' Accepted fully random methods are "uniform" (or identically "random") and
#' "lhc" (latin hypercube permutation). Accepted quasi-random methods are
#' "halton" and  "sobol"; both give deviates that are deterministic but well
#' equidistributed.
#' For small ensemble size with relatively large parameter number (e.g ensemble
#' size < 5 and # of parameters > 5) use methods other than halton.
#'
#' @param ensemble.size number of runs in model ensemble
#' @param pft.samples list named by PFT of random samples from parameter distribution, e.g. from a MCMC chain
#' @param method the method used to generate the ensemble samples for any
#'  parameters that are sampled independently. See details.
#' @param param.names list named by PFT of the parameters to sample jointly.
#'  If NULL (default), treated as listing every parameter of each PFT.
#'  Ignored when \code{independent} is TRUE.
#' @param independent logical: Ignore correlations between parameters and sample
#'  independently from each parameter in each PFT? See details.
#' @param ... Other arguments passed on to the sampling method
#'
#' @return named list of data.frames with sampled indices as an attribute
#' @md
#' @export
#' @author David LeBauer, Istem Fer
get.ensemble.samples <- function( ensemble.size, pft.samples,
                                 method = "random", param.names = NULL, independent = FALSE, ...) {

  # Define supported methods
  supported_methods <- c("random", "uniform", "halton", "sobol", "torus", "lhc")
  if (!method %in% supported_methods) {
    stop("Invalid sampling method")
  }

  ## force as numeric for compatibility with Fortran code in halton()
  ensemble.size <- as.numeric(ensemble.size)
  if (ensemble.size <= 0) {
    ans <- NULL
  } else if (ensemble.size == 1) {
    ans <- PEcAn.utils::get.sa.sample.list(pft.samples, 0.5)
  } else {
    if (is.null(param.names)) param.names <- lapply(pft.samples, names)
    pft2col <- NULL
    for (i in seq_along(pft.samples)) {
      pft2col <- c(pft2col, rep(i, length(pft.samples[[i]])))
    }

    total.sample.num <- sum(lengths(pft.samples))
    random.samples <- NULL


    if (method == "halton") {
      PEcAn.logger::logger.info("Using ", method, "method for sampling")
      random.samples <- randtoolbox::halton(n = ensemble.size, dim = total.sample.num, ...)
      ## force as a matrix in case length(samples) = 1
      random.samples <- as.matrix(random.samples)
    } else if (method == "sobol") {
      PEcAn.logger::logger.info("Using ", method, "method for sampling")
      random.samples <- randtoolbox::sobol(n = ensemble.size, dim = total.sample.num, scrambling = 3, ...)
      ## force as a matrix in case length(samples) = 1
      random.samples <- as.matrix(random.samples)
    } else if (method == "torus") {
      PEcAn.logger::logger.info("Using ", method, "method for sampling")
      random.samples <- randtoolbox::torus(n = ensemble.size, dim = total.sample.num, ...)
      ## force as a matrix in case length(samples) = 1
      random.samples <- as.matrix(random.samples)
    } else if (method == "lhc") {
      PEcAn.logger::logger.info("Using ", method, "method for sampling")
      random.samples <- PEcAn.emulator::lhc(t(matrix(0:1, ncol = total.sample.num, nrow = 2)), ensemble.size)
    } else if (method == "uniform") {
      PEcAn.logger::logger.info("Using ", method, "random sampling")
      # uniform random
      random.samples <- matrix(stats::runif(ensemble.size * total.sample.num),
                               ensemble.size,
                               total.sample.num)
    } else {
      PEcAn.logger::logger.info("Method ", method, " has not been implemented yet, using uniform random sampling")
      # uniform random
      random.samples <- matrix(stats::runif(ensemble.size * total.sample.num),
                               ensemble.size,
                               total.sample.num)
    }


    ensemble.samples <- list()
    sampled.indices <- list()

    col.i <- 0
    for (pft.i in seq(pft.samples)) {
      ensemble.samples[[pft.i]] <- matrix(nrow = ensemble.size, ncol = length(pft.samples[[pft.i]]))
      sampled.indices[[pft.i]] <- matrix(nrow = ensemble.size, ncol = length(pft.samples[[pft.i]]))

      # TRUE for parameters sampled jointly: a member takes all of them from one row
      by.row <- !independent & names(pft.samples[[pft.i]]) %in% param.names[[names(pft.samples)[pft.i]]]
      if (any(by.row)) {
        n.rows <- unique(lengths(pft.samples[[pft.i]][by.row]))
        if (length(n.rows) > 1) {
          PEcAn.logger::logger.severe(
            "Parameters to sample jointly for PFT", names(pft.samples)[pft.i],
            "differ in length:", toString(n.rows)
          )
        }
        # draws whole rows, so a space-filling design over [0, 1] does not apply
        same.i <- sample.int(n.rows, ensemble.size, replace = TRUE)
      }

      for (param.i in seq(pft.samples[[pft.i]])) {
        col.i <- col.i + 1
        if (by.row[param.i]) {
          ensemble.samples[[pft.i]][, param.i] <- pft.samples[[pft.i]][[param.i]][same.i]
          sampled.indices[[pft.i]][, param.i] <- same.i
        } else {
          # Extract original parameter values
          param.values <- pft.samples[[pft.i]][[param.i]]
          sampled.values <- stats::quantile(param.values, random.samples[, col.i])

          ensemble.samples[[pft.i]][, param.i] <- stats::quantile(pft.samples[[pft.i]][[param.i]],
                                                                  random.samples[, col.i])
          sampled.indices[[pft.i]][, param.i] <- sapply(sampled.values,
                                                        function(val) {which.min(abs(param.values - val)) })
        }
      }
      ensemble.samples[[pft.i]] <- as.data.frame(ensemble.samples[[pft.i]])
      colnames(ensemble.samples[[pft.i]]) <- names(pft.samples[[pft.i]])

    }  #end pft
    names(ensemble.samples) <- names(pft.samples)
    names(sampled.indices) <- names(pft.samples)
    ans <- ensemble.samples
    attr(ans, "sampled.indices") <- sampled.indices
  }

  return(ans)
} # get.ensemble.samples


#' Write ensemble config files
#'
#' Writes config files for use in meta-analysis and returns a list of run ids.
#' Given a pft.xml object, a list of lists as supplied by get.sa.samples,
#' a name to distinguish the output files, and the directory to place the files.
#'
#' The restart functionality is developed using model specific functions by calling write_restart.modelname function.
#' First, you need to make sure that this function is already exist for your desired model.
#' See here \url{https://pecanproject.github.io/pecan-documentation/latest/pecan-models.html}.
#' new state is a dataframe with a different column for each state variable.
#' The number of the rows in this dataframe needs to be the same as the ensemble size.
#' The state variables that you can use for setting up initial conditions are model specific.
#' Check the documentation of the write_restart.<modelname> function for the model you are using.
#' The units for the state variables need to be in the PEcAn standard units which can be found in \link[PEcAn.utils]{standard_vars}.
#' new.params also has similar structure to ensemble.samples which is sent as an argument.
#'
#' @param input_design design matrix describing sampled inputs (see
#'   `run.write.configs()`). Columns named after `settings$run$inputs` tags give
#'   1-based indices into each input's `path` list and rows follow run order.
#'   Requires `nrow(input_design) >= ensemble.size`;
#'   extra rows are ignored.
#' @param ensemble.size size of ensemble
#' @param defaults pft
#' @param ensemble.samples list of lists supplied by \link{get.ensemble.samples}
#' @param settings list of PEcAn settings
#' @param model name of model to be run, e.g. "ED2" or "SIPNET"
#' @param clean remove old output first?
#' @param write.to.db logical: Record this run in BETY?
#' @param restart In case this is a continuation of an old simulation.
#'  Needs to be a list with name tags of runid, inputs, new.params (parameters),
#'  new.state (initial condition), ensemble.id (ensemble id), start.time and stop.time.
#'  See Details.
#' @param rename Decide if we want to rename previous output files, for example convert from sipnet.out to sipnet.2020-07-16.out.
#' @param run_descriptions optional data.frame, one row per design row, with
#'   \code{id}, \code{paramlist} and the \code{pft_name}, \code{trait},
#'   \code{quantile} and \code{type} the run manifest carries. Lets a caller that
#'   already knows what each run is describe them, instead of these being
#'   generated as ensemble members.
#' @param ensemble.id optional id for this set of runs, used instead of the one
#'   in \code{settings$ensemble$id}.
#' @return list, containing
#'  $runs = data frame of runids,
#'  $ensemble.id = the ensemble ID for these runs,
#'  and $samples with ids and samples used for each tag.
#'  Also writes sensitivity analysis configuration files as a side effect
#'
#' @importFrom dplyr %>%
#' @importFrom rlang .data %||%
#' @export
#' @author David LeBauer, Carl Davidson, Hamze Dokoohaki

write.ensemble.configs <- function(input_design , ensemble.size, defaults, ensemble.samples, settings, model,
                                   clean = FALSE, write.to.db = TRUE, restart = NULL, rename = FALSE,
                                   run_descriptions = NULL, ensemble.id = NULL) {

  # Check for required paths
  for (input_tag in names(settings$run$inputs)) {
    input <- settings$run$inputs[[input_tag]]
    input_paths <- input$path
    if (is.null(input_paths) || length(input_paths) == 0) {
      PEcAn.logger::logger.error("Input", sQuote(input_tag), "has no paths specified")
    }
    # Check for unsampled multi-path inputs
    # a design pins which path each run uses, so an input it covers is sampled
    # even when settings$ensemble is absent, as it is on the sensitivity path
    input_sampled <- input_tag %in% names(settings$ensemble$samplingspace) ||
      (!missing(input_design) && !is.null(input_design) &&
         input_tag %in% colnames(input_design))
    if (length(input_paths) > 1 && !input_sampled) {
      PEcAn.logger::logger.error(
        "Input", sQuote(input_tag), "has", length(input_paths),
        "paths but no sampling method.",
        "Add <samplingspace> for this input in pecan.xml"
      )
    }
  }

  con <- NULL
  my.write.config <- paste("write.config.", model, sep = "")
  my.write_restart <- paste0("write_restart.", model)

  if (is.null(ensemble.samples)) {
    return(list(runs = NULL, ensemble.id = NULL))
  }

  # See if we need to write to DB
  if (!is.null(settings$database$bety$write)) {
    # specifying `write` in settings overrides write.to.db in fn args
    write.to.db <- as.logical(settings$database$bety$write)
  }

  if (write.to.db) {
    # Open connection to database so we can store all run/ensemble information
    con <-
      try(PEcAn.DB::db.open(settings$database$bety))
    on.exit(try(PEcAn.DB::db.close(con), silent = TRUE), add = TRUE)

    # If we fail to connect to DB then we set to NULL
    if (inherits(con, "try-error"))  {
      con <- NULL
      PEcAn.logger::logger.warn("We were not able to successfully establish a connection with BETYdb ")
    }
  }

  manifest_df <- data.frame(
    run_id = character(),
    site_id = character(),
    pft_name = character(),
    trait = character(),
    quantile = character(),
    type = character(),
    stringsAsFactors = FALSE
  )

  # Get the workflow id
  # if workflow$id is null, set to -1
  # to avoid collision w/ database ids
  workflow.id <- settings$workflow$id %||% -1

  #------------------------------------------------- if this is a new fresh run------------------
  if (is.null(restart)) {
    # create an ensemble id
    # Note: this ignores any existing settings$ensemble$id
    if (!is.null(con) && write.to.db) {
      # write ensemble first
      ensemble.id <- PEcAn.DB::db.query(paste0(
        "INSERT INTO ensembles (runtype, workflow_id) ",
        "VALUES ('", if (!is.null(run_descriptions)) tolower(run_descriptions$type[1]) else "ensemble",
        "', ", format(workflow.id, scientific = FALSE), ")",
        "RETURNING id"), con = con)[['id']]

      for (pft in defaults) {
        PEcAn.DB::db.query(paste0(
          "INSERT INTO posteriors_ensembles (posterior_id, ensemble_id) ",
          "values (", pft$posteriorid, ", ", ensemble.id, ")"), con = con)
      }
    } else {
      # Use existing id if provided, or an arbitrary unique value if not
      # Note: Since write.ensemble.configs is called separately for each site,
      # a multisite run with no ID provided gives each site its own ensemble id!
      # a caller writing something other than an ensemble, such as a sensitivity
      # analysis, supplies the id its own settings carry
      ensemble.id <- ensemble.id %||% settings$ensemble$id %||% rlang::hash(settings)
    }
    #-------------------------generating met/param/soil/veg/... for all ensembles----
    if (!is.null(con)){
      #-- lets first find out what tags are required for this model
      required_tags <- dplyr::tbl(con, 'models') %>%
        dplyr::filter(.data$id == !!as.numeric(settings$model$id)) %>%
        dplyr::inner_join(dplyr::tbl(con, "modeltypes_formats"), by = c('modeltype_id')) %>%
        dplyr::collect() %>%
        dplyr::filter(.data$required == TRUE) %>%
        dplyr::pull("tag")
    } else {
      required_tags <- c("met","parameters")
    }

    #now looking into the xml
    samp <- settings$ensemble$samplingspace
    #performing the sampling
    samples <- list()
    input_tags <- names(settings$run$inputs)
    for (input_tag in input_tags) {
      if (input_tag %in% colnames(input_design)) {
        input_paths <- settings$run$inputs[[input_tag]]$path
        input_indices <- input_design[[input_tag]]

        samples[[input_tag]] <- list(
          samples = lapply(input_indices, function(idx) input_paths[[idx]])
        )
      }
    }
    # if there is a tag required by the model but it is not specified in the xml then I replicate n times the first element
    required_tags %>%
      purrr::walk(function(r_tag) {
        if (is.null(samples[[r_tag]]) && r_tag != "parameters") {
          samples[[r_tag]]$samples <<- rep(settings$run$inputs[[tolower(r_tag)]]$path[1], ensemble.size)
        }
      })

    # Reading the site.pft specific tags from xml
    site.pfts.vec <- settings$run$site$site.pft %>%
      unlist() %>%
      as.character()

    if (!is.null(site.pfts.vec)) {
      # find the name of pfts defined in the body of pecan.xml
      defined.pfts <- settings$pfts %>%
        purrr::map("name") %>%
        unlist() %>%
        as.character()
      # subset ensemble samples based on the pfts that are specified in the site and they are also sampled from.
      if (length(which(site.pfts.vec %in% defined.pfts)) > 0) {
        ensemble.samples <-
          ensemble.samples [site.pfts.vec[which(site.pfts.vec %in% defined.pfts)]]
      }
      # warn if there is a pft specified in the site but it's not defined in the pecan xml.
      if (length(which(!(site.pfts.vec %in% defined.pfts))) > 0) {
        PEcAn.logger::logger.warn(
          paste0(
            "The following pfts are specified for the siteid ",
            settings$run$site$id ,
            " but they are not defined as a pft in pecan.xml:",
            site.pfts.vec[which(!(site.pfts.vec %in% defined.pfts))],
            collapse = ","
          )
        )
      }
    }

    # if no ensemble piece was in the xml I replicate n times the first element in params
    if ( is.null(samp$parameters) && length(ensemble.samples) > 0 && nrow(ensemble.samples[[1]]) != ensemble.size ) {
      samples$parameters$samples <- ensemble.samples %>% purrr::map(~.x[rep(1, ensemble.size) , ])
    }
    # This where we handle the parameters - ensemble.samples is already generated in run.write.config and it's sent to this function as arg -
    if ( is.null(samples$parameters$samples) ) {
      samples$parameters$samples <- ensemble.samples
    }
    #------------------------End of generating ensembles-----------------------------------
    # find all inputs that have an id
    inputs <- names(settings$run$inputs)
    inputs <- inputs[grepl(".id$", inputs)]

    # write configuration for each run of the ensemble
    runs <- data.frame()
    for (i in seq_len(ensemble.size)) {
      if (!is.null(con) && write.to.db) {
        # a caller that knows what each run is, such as a sensitivity analysis,
        # supplies its own descriptions; otherwise the run is just ensemble i
        paramlist <- if (!is.null(run_descriptions)) {
          run_descriptions$paramlist[i]
        } else {
          paste("ensemble=", i, sep = "")
        }
        # inserting this into the table and getting an id back
        run.id <- PEcAn.DB::db.query(paste0(
          "INSERT INTO runs (model_id, site_id, start_time, finish_time, outdir, ensemble_id, parameter_list) ",
          "values ('",
          settings$model$id, "', '",
          settings$run$site$id, "', '",
          settings$run$start.date, "', '",
          settings$run$end.date, "', '",
          settings$run$outdir, "', ",
          ensemble.id, ", '",
          paramlist, "') ",
          "RETURNING id"), con = con)[['id']]
        # associate inputs with runs
        if (!is.null(inputs)) {
          for (x in inputs) {
            PEcAn.DB::db.query(paste0("INSERT INTO inputs_runs (input_id, run_id) ",
                                      "values (", settings$run$inputs[[x]], ", ", run.id, ")"),
                               con = con)
          }
        }

      } else {

        run.id <- if (!is.null(run_descriptions)) {
          run_descriptions$id[i]
        } else {
          PEcAn.utils::get.run.id("ENS", PEcAn.utils::left.pad.zeros(i, 5), site.id = settings$run$site$id)
        }

      }
      runs[i, "id"] <- run.id

      manifest_df <- rbind(manifest_df, data.frame(
        run_id = run.id,
        site_id = settings$run$site$id,
        ens_num = i,
        pft_name = if (!is.null(run_descriptions)) run_descriptions$pft_name[i] else "NA",
        trait    = if (!is.null(run_descriptions)) run_descriptions$trait[i] else "NA",
        quantile = if (!is.null(run_descriptions)) run_descriptions$quantile[i] else "NA",
        type     = if (!is.null(run_descriptions)) run_descriptions$type[i] else "Ensemble",
        stringsAsFactors = FALSE
      ))

      # create folders (cleaning up old ones if needed)
      if (clean) {
        unlink(file.path(settings$rundir, run.id))
        unlink(file.path(settings$modeloutdir, run.id))
      }
      dir.create(file.path(settings$rundir, run.id), recursive = TRUE)
      dir.create(file.path(settings$modeloutdir, run.id), recursive = TRUE)

      # build dynamic input info string
      input_info <- ""
      #changing the structure of input tag to what the models are expecting
      for (input_i in seq_along(settings$run$inputs)) {
        input_tag <- names(settings$run$inputs)[[input_i]]
        if (!is.null(samples[[input_tag]])) {
          settings$run$inputs[[input_tag]][["path"]] <-
            samples[[input_tag]][["samples"]][[i]]
          input_info <- paste0(input_info,format(input_tag, width = 12, justify = "left"), ": ",
                               samples[[input_tag]]$samples[[i]], "\n")
        }
      }

      # write run information to disk
      cat(paste0("runtype     : ",
                 if (!is.null(run_descriptions)) tolower(run_descriptions$type[1]) else "ensemble",
                 "\n"),
          "workflow id : ", format(workflow.id, scientific = FALSE), "\n",
          "ensemble id : ", format(ensemble.id, scientific = FALSE), "\n",
          "run         : ", i, "/", ensemble.size, "\n",
          "run id      : ", format(run.id, scientific = FALSE), "\n",
          "pft names   : ", as.character(lapply(settings$pfts, function(x) x[["name"]])), "\n",
          "model       : ", model, "\n",
          "model id    : ", format(settings$model$id, scientific = FALSE), "\n",
          "site        : ", settings$run$site$name, "\n",
          "site  id    : ", format(settings$run$site$id, scientific = FALSE), "\n",
          input_info,  #  dynamically generated input paths
          "start date  : ", settings$run$start.date, "\n",
          "end date    : ", settings$run$end.date, "\n",
          "hostname    : ", settings$host$name, "\n",
          "rundir      : ", file.path(settings$host$rundir, run.id), "\n",
          "outdir      : ", file.path(settings$host$outdir, run.id), "\n",
          file = file.path(settings$rundir, run.id, "README.txt")
      )



      #changing the structure of input tag to what the models are expecting
      for (input_i in seq_along(settings$run$inputs)) {
        input_tag <- names(settings$run$inputs)[[input_i]]
        input <- settings$run$inputs[[input_tag]]

        if (!input_tag %in% names(samples)) {
          # Use first path (already validated as single path)
          settings$run$inputs[[input_tag]]$path <- unlist(input$path[1])
        } else {
          # Use sampled path
          settings$run$inputs[[input_tag]]$path <- samples[[input_tag]][["samples"]][[i]]
        }
      }



      do.call(my.write.config,
              args = list(
                defaults = defaults,
                trait.values = lapply(samples$parameters$samples, # this is the params
                                      function(x, n) { x[n, , drop = FALSE] },
                                      n = i),
                settings = settings,
                run.id = run.id
              )
      )
      cat(format(run.id, scientific = FALSE), file = file.path(settings$rundir, "runs.txt"), sep = "\n", append = TRUE)

    }
    return(invisible(list(runs = runs, ensemble.id = ensemble.id, samples = samples, manifest = manifest_df)))
    #------------------------------------------------- if we already have everything ------------------
  } else {
    #reading restart inputs
    inputs <- restart$inputs
    run.id <- restart$runid
    new.params <- restart$new.params
    new.state <- restart$new.state
    ensemble.id <- restart$ensemble.id

    # Reading the site.pft specific tags from xml
    site.pfts.vec <- settings$run$site$site.pft %>%
      unlist() %>%
      as.character()

    if (!is.null(site.pfts.vec)) {
      # find the name of pfts defined in the body of pecan.xml
      defined.pfts <- settings$pfts %>% purrr::map('name') %>% unlist %>% as.character
      # subset ensemble samples based on the pfts that are specified in the site and they are also sampled from.
      if (length(which(site.pfts.vec %in% defined.pfts)) > 0 ) {
        new.params <- new.params %>% purrr::map(~list(.x[[which(site.pfts.vec %in% defined.pfts)]],restart = .x$restart))
      }
      # warn if there is a pft specified in the site but it's not defined in the pecan xml.
      if (length(which(!(site.pfts.vec %in% defined.pfts)))>0) {
        PEcAn.logger::logger.warn(
          "The following pfts are specified for the siteid ",
          settings$run$site$id ,
          " but they are not defined as a pft in pecan.xml:",
          site.pfts.vec[which(!(site.pfts.vec %in% defined.pfts))]
        )
      }
    }

    #if ensemble folders do not exist create them
    for (j in 1:length(run.id)) {
      if (!file.exists(file.path(settings$rundir, run.id[[j]]))) {
        dir.create(file.path(settings$rundir, run.id[[j]]))
      }
    }

    # stop and start time are required by bc we are writing them down into job.sh
    for (i in seq_len(ensemble.size)) {
      input_list <- list()
      for (input_tag in names(inputs)) {
        # if it's the parameter list, skip.
        if (input_tag == "parameters") next
        if (!is.null(inputs[[input_tag]]$samples[[i]])) {
          input_list[[input_tag]] <- list(path = inputs[[input_tag]]$samples[[i]])
        }
      }

      do.call(my.write_restart,
              args =  list(outdir = settings$host$outdir,
                           runid = run.id[[i]],
                           start.time = restart$start.time,
                           stop.time = restart$stop.time,
                           settings = settings,
                           new.state = new.state[i, ],
                           new.params = new.params[[i]], #new.params$`646`[[i]] for debugging
                           inputs = input_list,
                           RENAME = rename)#for restart from previous model runs, not sharing the same outdir
      )

      manifest_df <- rbind(manifest_df, data.frame(
        run_id = run.id[[i]],
        site_id = settings$run$site$id,
        ens_num = i,
        pft_name = if (!is.null(run_descriptions)) run_descriptions$pft_name[i] else "NA",
        trait    = if (!is.null(run_descriptions)) run_descriptions$trait[i] else "NA",
        quantile = if (!is.null(run_descriptions)) run_descriptions$quantile[i] else "NA",
        type     = if (!is.null(run_descriptions)) run_descriptions$type[i] else "Ensemble",
        stringsAsFactors = FALSE
      ))
    }
    params <- new.params
    return(invisible(
      list(runs = data.frame(id = run.id),
           ensemble.id = ensemble.id,
           samples = inputs,
           manifest = manifest_df)
    ))
  }

} # write.ensemble.configs



#' Generate an ensemble of samples from one input
#'
#' Given an input containing paths to multiple files, this function samples
#' from the given paths to make an ensemble of the requested size.
#' If method is `sampling` they are sampled with replacement from the full set;
#' if method is `looping` they are taken sequentially with the sequence
#' repeating as needed.
#'
#' If `parent_ids` is provided, it is used as the indices for the current input.
#' Use this when you have multiple inputs whose files should be sampled as a
#' coordinated set.
#' For example if your soil moisture files are matched to the rainfall amounts
#' in your weather files, generate the met ensemble first
#' (`met_ids <- input.ens.gen(..., input = "met", parent_ids = NULL)`)
#' and then pass those as parents to the soil moisture ensemble:
#' `input.ens.gen(..., input = "soilmoist", parent_ids = met_ids)`.
#'
#' If any indices in `parent_ids` are larger than the length of the input
#' being sampled (e.g. `53` when the input only has 25 paths),
#' the result is determined by `bad_parent_action`:
#' "error" stops execution and requests the user to fix their inputs,
#' "resample" uses the valid parents as-is and replaces the invalid parents
#' via method = "sampling".
#' Note that method "resample" is provided for backwards compatibility;
#' we strongly recommend validating parent-child alignment before calling
#' `input.ens.gen`, ideally in the same process that generates your parent ids.
#'
#' @param settings list of PEcAn settings
#' @param input name of input to sample, e.g. "met", "veg", "pss"
#' @param method Method for sampling - For now looping or sampling with replacement is implemented
#' @param parent_ids integer vector of indices to be used as-is
#' @param ensemble_size size of ensemble
#' @param bad_parent_action How to handle entries in `parent_id` that are not
#'  valid indices into the paths given for this input. See details
#'
#' @return A list with elements `id` showing the order of sampling
#'  and `samples` with the paths selected from those indices.
#' @export
#'
#' @examples
#' \dontrun{
#'   settings <- PEcAn.settings::read.settings("pecan.xml")
#'   input.ens.gen(
#'     settings,
#'     ensemble_size = 50,
#'     input = "met",
#'     method = "sampling"
#'   )
#' }
#'
input.ens.gen <- function(settings,
                          ensemble_size,
                          input,
                          method = "sampling",
                          parent_ids = NULL,
                          bad_parent_action = c("error", "resample")) {

  samples <- list()
  samples$ids <- c()

  if (is.null(method) && is.null(parent_ids)) return(NULL)

  # parameter is exceptional it needs to be handled spearatly
  if (input == "parameters") return(NULL)

  input_path <- settings$run$inputs[[tolower(input)]]$path
  if (is.null(input_path)) {
    PEcAn.logger::logger.error(
      "No paths found for input", sQuote(input), "in settings$run$inputs"
    )
  }

  if (!is.null(parent_ids)) {
    bad_parent_action <- match.arg(bad_parent_action)

    # Legacy support: versions through 1.9.0 expected parent_ids to be a list,
    # but only component `ids` was used
    if (is.list(parent_ids) && !is.null(parent_ids$ids)) {
      parent_ids <- parent_ids$ids
    }

    if (length(parent_ids) != ensemble_size || !is.numeric(parent_ids)) {
      PEcAn.logger::logger.error(
        "parent_ids must be an integer vector the same length as the ensemble")
    }

    out.of.sample <- !(parent_ids %in% seq_along(input_path))
    if (any(out.of.sample)) {
      if (bad_parent_action == "error") {
        PEcAn.logger::logger.error(
          "parent_ids must be valid indices for input paths. Bad values:",
          toString(parent_ids[out.of.sample])
        )
      } else if (bad_parent_action == "resample") {
        # sample for those that are outside the param size -
        # for example, parent id may send id number 200 but we have only 100 sample for param
        parent_ids[out.of.sample] <- sample(
          seq_along(input_path),
          sum(out.of.sample),
          replace = TRUE)
      }
    }
    samples$ids <- parent_ids
  } else if (tolower(method) == "sampling") {
    samples$ids <- sample(
      seq_along(input_path),
      ensemble_size,
      replace = TRUE)
  } else if (tolower(method) == "looping") {
    samples$ids <- rep_len(
      seq_along(input_path),
      length.out = ensemble_size)
  }
  #using the sample ids
  samples$samples <- input_path[samples$ids]

  return(samples)
}
