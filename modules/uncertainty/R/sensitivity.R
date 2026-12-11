#' Reads output of sensitivity analysis runs
#'
#'
#' @return dataframe with one col per quantile analysed and one row per trait,
#'  each cell is a list of AGB over time
#' @param traits model parameters included in the sensitivity analysis
#' @param quantiles quantiles selected for sensitivity analysis
#' @param pecandir specifies where pecan writes its configuration files
#' @param outdir directory with model output to use in sensitivity analysis
#' @param pft.name name of PFT used in sensitivity analysis (Optional)
#' @param start.year first year to include in sensitivity analysis
#' @param end.year last year to include in sensitivity analysis
#' @param variable variables to be read from model output
#' @param per.pft flag to determine whether we want SA on pft-specific variables
#' @param sa.run.ids run ids of this site's sensitivity runs, as built by
#'   \code{\link{sa_run_id_table}}. Needed when several sites share
#'   `runs_manifest.csv`; if NULL, every run in the manifest is used
#' @export
#' @author Ryan Kelly, David LeBauer, Rob Kooper, Mike Dietze, Istem Fer, Akash B V
read.sa.output <- function(traits, quantiles, pecandir, outdir, pft.name = "",
                           start.year, end.year, variable, sa.run.ids = NULL,
                           per.pft = FALSE) {

  # Load Manifest
  manifest_file <- file.path(pecandir, "runs_manifest.csv")
  if (!file.exists(manifest_file)) {
    PEcAn.logger::logger.severe("runs_manifest.csv not found in ", pecandir)
  }
  manifest <- utils::read.csv(manifest_file, stringsAsFactors = FALSE)
  # a multisite run writes every site's runs to the same manifest
  if (!is.null(sa.run.ids)) {
    manifest <- manifest[manifest$run_id %in% unlist(sa.run.ids), ]
  }

  sa.output <- matrix(NA_real_, nrow = length(quantiles),
                      ncol = length(traits),
                      dimnames = list(quantiles, traits))

  expr <- parse(text = variable$expression)
  variables <- unname(variable$variables)
  inputs <- variables %||% all.vars(expr)
  member <- new.env(parent = environment(read.sa.output))

  for (trait in traits) {
    for (quantile in quantiles) {
      # We look for the row that matches the current pft, trait, and quantile.
      subset_df <- manifest[
        manifest$type == "Sensitivity" & 
        manifest$pft_name == pft.name &
        manifest$trait == trait &
        as.character(manifest$quantile) == as.character(quantile), 
      ]

      if (nrow(subset_df) == 1) {
         run.id <- subset_df$run_id
      } else if (nrow(subset_df) > 1) {
         PEcAn.logger::logger.warn("Multiple runs found for", trait, quantile, "- using the last one.")
         run.id <- utils::tail(subset_df$run_id, 1)
      } else {
         PEcAn.logger::logger.warn("No run found in manifest for", trait, quantile)
         next # Skip this quantile
      }

      if (is.null(run.id) || is.na(run.id)) {
         PEcAn.logger::logger.warn("Run ID invalid or missing for", trait, quantile)
         next
      }

      pass_pft <- if (isTRUE(per.pft)) pft.name else NULL

      # TODO: If adding time-based filtering, consider dataframe = TRUE
      # See benchmark module for usage example
      
      # Pass ALL variables at once to avoid repeated file opening. And call read.output once
      output <- PEcAn.utils::read.output(
        runid = run.id,
        outdir = file.path(outdir, run.id),
        start.year = start.year, end.year = end.year,
        variables = variables,
        pft.name = pass_pft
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
      sa.output[quantile, trait] <- value

    } ## end loop over quantiles
    PEcAn.logger::logger.info("reading sensitivity analysis output for model run at ", quantiles, "quantiles of trait", trait)
  } ## end loop over traits
  return(as.data.frame(sa.output))
} # read.sa.output

