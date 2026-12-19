# extract the salinas socs ensemble to an EFI long-format CSV, the exact same
# shape 030_extract_sipnet_output.R writes for the statewide run
# (scenario,datetime,site_id,lat,lon,pft,parameter,variable,variable_type,prediction).
# the downscaling 030 is hardwired to the statewide output_<scenario> layout, so
# this lifts its read.output -> monthly roll-up -> long pivot logic and points it
# at the calibration run's itr/out/ENS-<ens>-<site> layout instead.
#
# usage:
#   Rscript extract_salinas_ensemble_output.R [salinas_dir]           # full: all members, 2005-2011
#   Rscript extract_salinas_ensemble_output.R [salinas_dir] --dry     # 2 members, year 2008 only

args <- commandArgs(trailingOnly = TRUE)
DRY <- "--dry" %in% args

pos_args <- args[!grepl("^--", args)]
salinas_dir <- if (length(pos_args) >= 1) {
  pos_args[1]
} else {
  Sys.getenv("SALINAS_DIR", "/projectnb/dietzelab/ccmmf/usr/akash/salinas_socs")
}

itr <- "itr2"
scenario <- "salinas_socs"                       # single scenario label
variables <- c("TotSoilCarb", "AGB")             # SOC pairs with white_salinas obs; AGB for context
out_csv <- file.path(salinas_dir,
                     if (DRY) "ensemble_output_DRY.csv" else "ensemble_output.csv")

PEcAn.logger::logger.info("salinas ensemble extraction, dry =", DRY)

# per-site lat/lon + pft
site_info <- readr::read_csv(file.path(salinas_dir, "site_info.csv"), show_col_types = FALSE)
stopifnot(all(c("id", "lat", "lon", "site.pft") %in% names(site_info)))

# same routing-pft map as 030 so the pft column matches the statewide csv
sipnet_to_routing_pft <- function(site_pft) {
  dplyr::case_when(
    site_pft %in% c("annual_crop", "grass") ~ "annual crop",
    site_pft == "temperate.deciduous" ~ "woody perennial crop",
    TRUE ~ NA_character_
  )
}

# the run registry: runs_manifest.csv holds run_id (ENS-<ens>-<site_id>) + site_id
manifest_path <- file.path(salinas_dir, "output", itr, "runs_manifest.csv")
ens_outdir <- file.path(salinas_dir, "output", itr, "out")
manifest <- readr::read_csv(manifest_path, show_col_types = FALSE) |>
  dplyr::filter(.data$type == "Ensemble") |>
  dplyr::mutate(dir = file.path(ens_outdir, .data$run_id))

# run window from the year files actually on disk (robust to settings.xml
# structure; every member shares the same 2005-2011 window)
yr_files <- list.files(manifest$dir[[1]], pattern = "^[0-9]{4}\\.nc$")
years <- as.integer(sub("\\.nc$", "", yr_files))
start_year <- min(years)
end_year <- max(years)

if (DRY) {
  manifest <- manifest |> dplyr::slice_head(n = 2)
  manifest_path <- tempfile(fileext = ".csv")
  readr::write_csv(manifest, manifest_path)
  start_year <- end_year <- 2008
}

# every run dir must exist, else fail loud rather than silently drop a member
missing_dirs <- manifest$dir[!dir.exists(manifest$dir)]
if (length(missing_dirs) > 0) {
  PEcAn.logger::logger.severe(length(missing_dirs), " run dirs missing, e.g. ",
                              paste(utils::head(basename(missing_dirs), 5), collapse = ", "))
}

PEcAn.logger::logger.info(nrow(manifest), " runs, years ", start_year, "-", end_year,
                          ", variables ", paste(variables, collapse = ", "))

# mute read.output's per-file logging for the duration of the read
logger_level <- PEcAn.logger::logger.setLevel("OFF")
ens_long <- PEcAn.uncertainty::read.ensemble.ts.efi(
  outdir = ens_outdir,
  manifest = manifest_path,
  variables = variables,
  start.date = start_year,
  end.date = end_year,
  timestep = "month"
)
PEcAn.logger::logger.setLevel(logger_level)

ens_results <- ens_long |>
  dplyr::left_join(
    site_info |> dplyr::transmute(site_id = as.character(id), lat, lon, sipnet_pft = site.pft),
    by = "site_id"
  ) |>
  dplyr::mutate(
    scenario = scenario,
    pft = sipnet_to_routing_pft(.data$sipnet_pft)
  ) |>
  dplyr::select(scenario, datetime, site_id, lat, lon, pft,
                parameter, variable, variable_type, prediction)

readr::write_csv(ens_results, out_csv)
PEcAn.logger::logger.info("done: ", nrow(ens_results), " rows, ",
                          dplyr::n_distinct(ens_results$parameter), " members, ",
                          dplyr::n_distinct(ens_results$site_id), " sites -> ", out_csv)
