# extract the salinas socs ensemble to an EFI long-format CSV, the exact same
# shape 030_extract_sipnet_output.R writes for the statewide run
# (scenario,datetime,site_id,lat,lon,pft,parameter,variable,variable_type,prediction).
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
scenario <- "salinas_socs"
variables <- c("TotSoilCarb", "AGB")
out_csv <- file.path(salinas_dir,
                     if (DRY) "ensemble_output_DRY.csv" else "ensemble_output.csv")

PEcAn.logger::logger.info("salinas ensemble extraction, dry =", DRY)

site_info <- readr::read_csv(file.path(salinas_dir, "site_info.csv"), show_col_types = FALSE)
stopifnot(all(c("id", "lat", "lon", "site.pft") %in% names(site_info)))

sipnet_to_routing_pft <- function(site_pft) {
  dplyr::case_when(
    site_pft %in% c("annual_crop", "grass") ~ "annual crop",
    site_pft == "temperate.deciduous" ~ "woody perennial crop",
    TRUE ~ NA_character_
  )
}

itr_dir <- file.path(salinas_dir, "output", itr)
manifest_path <- file.path(itr_dir, "runs_manifest.csv")
ens_outdir <- file.path(itr_dir, "out")

manifest <- readr::read_csv(manifest_path, show_col_types = FALSE) |>
  dplyr::filter(.data$type == "Ensemble")

yr_files <- list.files(file.path(ens_outdir, manifest$run_id[[1]]), pattern = "^[0-9]{4}\\.nc$")
years <- as.integer(sub("\\.nc$", "", yr_files))
start_year <- min(years)
end_year <- max(years)

if (DRY) {
  manifest <- manifest |> dplyr::slice_head(n = 2)
  manifest_path <- tempfile(fileext = ".csv")
  readr::write_csv(manifest, manifest_path)
  start_year <- end_year <- 2008
}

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