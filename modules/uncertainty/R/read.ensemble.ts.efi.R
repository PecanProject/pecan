#' Read ensemble output as an EFI long time series
#'
#' Reads the model output of each ensemble member at each site and returns it
#' in the Ecological Forecasting Initiative (EFI) long format, one row per time,
#' site, member and variable, the shape `PEcAn.benchmark::efi_long_to_array()`
#' reads. Unlike [read.ensemble.output()], which returns one mean value per
#' member, it keeps the time series.
#'
#' @param pecandir directory holding `runs_manifest.csv`
#' @param outdir directory with one folder of model output per run, named by
#'   its run ID
#' @param variables names of the output variables to read
#' @param start.date,end.date first and last day to keep, as `Date` or
#'   `"YYYY-MM-DD"`
#' @param timestep `"native"` keeps the model's own timestep. `"day"`,
#'   `"month"` and `"year"` average each run's values within each period,
#'   labelled by the period's start.
#' @param ens.run.ids data frame of the runs to read, with columns `run_id`,
#'   `site_id` and `ens_num`. If NULL, the ensemble runs listed in
#'   `runs_manifest.csv` in `pecandir`.
#'
#' @return data frame with columns `datetime` (POSIXct, UTC), `site_id`,
#'   `parameter` (the ensemble member number), `variable`, `variable_type`
#'   (`"pool"`, `"flux"` or `"unknown"`, from [PEcAn.utils::standard_vars]) and
#'   `prediction`. A run without output is left out and logged.
#' @export
read.ensemble.ts.efi <- function(pecandir, outdir, variables, start.date, end.date,
                                 timestep = c("native", "day", "month", "year"),
                                 ens.run.ids = NULL) {
  timestep <- match.arg(timestep)
  if (is.null(ens.run.ids)) {
    manifest <- utils::read.csv(
      file.path(pecandir, "runs_manifest.csv"), stringsAsFactors = FALSE
    )
    ens.run.ids <- manifest[manifest$type == "Ensemble", ]
  }
  start <- as.POSIXct(as.Date(start.date), tz = "UTC")
  # Through the whole of end.date, whatever the model's timestep.
  end <- as.POSIXct(as.Date(end.date) + 1, tz = "UTC")

  runs <- lapply(seq_len(nrow(ens.run.ids)), function(i) {
    run_id <- ens.run.ids$run_id[[i]]
    output <- PEcAn.utils::read.output(
      runid = run_id,
      outdir = file.path(outdir, run_id),
      start.year = as.numeric(format(start, "%Y")),
      end.year = as.numeric(format(end - 1, "%Y")),
      variables = variables,
      dataframe = TRUE,
      verbose = FALSE
    )
    # read.output returns one row of NAs for a run without output files.
    if (!inherits(output$posix, "POSIXct")) {
      PEcAn.logger::logger.warn("No output for run", run_id, "so it is left out")
      return(NULL)
    }
    output <- output[output$posix >= start & output$posix < end, , drop = FALSE]
    output$datetime <- floor_timestep(output$posix, timestep)
    # Rolled up per run while reading, so a large ensemble is never held at
    # its native timestep.
    output <- output |>
      dplyr::group_by(.data$datetime) |>
      dplyr::summarise(
        dplyr::across(tidyr::all_of(variables), ~ mean(.x, na.rm = TRUE)),
        .groups = "drop"
      )
    output$site_id <- as.character(ens.run.ids$site_id[[i]])
    output$parameter <- ens.run.ids$ens_num[[i]]
    output
  })

  categories <- PEcAn.utils::standard_vars$Category[
    match(variables, PEcAn.utils::standard_vars$Variable.Name)
  ]
  variable_types <- data.frame(
    variable = variables,
    variable_type = dplyr::case_when(
      grepl("pools", categories, ignore.case = TRUE) ~ "pool",
      grepl("fluxes", categories, ignore.case = TRUE) ~ "flux",
      TRUE ~ "unknown"
    )
  )

  dplyr::bind_rows(runs) |>
    tidyr::pivot_longer(
      tidyr::all_of(variables),
      names_to = "variable", values_to = "prediction"
    ) |>
    dplyr::left_join(variable_types, by = "variable") |>
    dplyr::arrange(.data$site_id, .data$parameter, .data$variable, .data$datetime) |>
    dplyr::select(
      "datetime", "site_id", "parameter", "variable", "variable_type", "prediction"
    ) |>
    as.data.frame()
}

floor_timestep <- function(posix, timestep) {
  format <- switch(timestep,
    native = return(posix),
    day = "%Y-%m-%d",
    month = "%Y-%m-01",
    year = "%Y-01-01"
  )
  as.POSIXct(format(posix, format, tz = "UTC"), tz = "UTC")
}
