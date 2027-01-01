#' Average a model output variable over a selected interval
#'
#' Select the time interval before calling this function. Each non-missing
#' value receives equal weight. The function raises an error if the variable
#' is absent, empty, or contains only missing values.
#'
#' @param ens A named list or data frame of model outputs for the interval.
#' @param v A character string naming the numeric variable to average.
#' @return A single numeric mean in the original units.
#' @export
#' @examples
#' ens <- list(GPP = c(2, NA, 4))
#' get_interval_mean(ens, "GPP")
get_interval_mean <- function(ens, v) {
  x <- ens[[v]]
  if (is.null(x)) {
    PEcAn.logger::logger.severe(paste0("Variable `", v, "` is missing from the model output."))
  }

  x <- as.numeric(x)
  if (!length(x) || all(is.na(x))) {
    PEcAn.logger::logger.severe(paste0("Variable `", v, "` has no valid values."))
  }

  mean(x, na.rm = TRUE)
}
