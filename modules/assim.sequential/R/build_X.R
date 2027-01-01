#' build_X
#' 
#' @name build_X
#' @author Alexis Helgeson
#' 
#' @description builds X matrix for SDA
#'
#' @param new.params object created from sda_matchparam, passed from sda.enkf_MultiSite
#' @param nens number of ensemble members i.e. runs
#' @param read_restart_times passed from sda.enkf_MultiSite
#' @param settings settings object, passed from sda.enkf_MultiSite
#' @param outdir location of previous run output folder containing .nc files
#' @param out.configs object created for build_X passed from sda.enkf_MultiSite
#' @param t Default t=1, for function to work within time loop
#' @param var.names list of state variables taken from settings object
#' @param my.read_restart Model restart reader or its name. Readers that
#'   declare \code{start.time} receive the start of the forecast interval.
#' @param restart_flag flag if it's a restart stage. Default is FALSE.
#'
#' @return X ready to be passed to SDA Analysis code
build_X <- function(out.configs, settings, new.params, nens, read_restart_times,
                    outdir, t = 1, var.names, my.read_restart, restart_flag = FALSE) {
  read_fun <- match.fun(my.read_restart)
  supports_interval <- "start.time" %in% names(formals(read_fun))
  use_previous_run <- t == 1 && restart_flag

  furrr::future_pmap(
    list(`class<-`(out.configs, "list"), settings, new.params),
    function(configs, my_settings, siteparams) {
      run_ids <- if (use_previous_run) my_settings$run$id else configs$runs$id
      lapply(seq_len(nens), function(i) {
        args <- list(
          outdir = outdir,
          runid = as.character(run_ids[i]),
          stop.time = read_restart_times[t + 1],
          settings = my_settings,
          var.names = var.names,
          params = siteparams[[i]]
        )
        if (supports_interval) {
          # Only the first interval includes the initial boundary.
          args$start.time <- read_restart_times[t] + as.integer(t > 1)
        }
        do.call(read_fun, args)
      })
    }
  )
}
