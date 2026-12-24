# Keep decimal IDs as text so they match the run directories on disk.
parse_run_ids <- function(run_id_list) {
  utils::strcapture(
    "^workflow ([0-9]+), run ([0-9]+)$", run_id_list,
    data.frame(wID = character(), runID = character())
  )
}

# Split README.txt at the first colon only. Timestamps also contain colons.
read_run_summary <- function(lines) {
  info <- utils::strcapture(
    "^([^:]+):(.*)$", lines,
    data.frame(field = character(), value = character())
  )
  info$field <- trimws(info$field)
  info$value <- trimws(info$value)
  info$field[info$field == "pft names"] <- "pft name"
  for (field in setdiff(c("trait", "quantile"), info$field)) {
    info <- rbind(info, data.frame(field = field, value = "-"))
  }
  info
}

##----------------------------------------------------------------------------##
# Allows to load actual data (different from model output) following the tutorial
# https://github.com/PecanProject/pecan/blob/develop/documentation/tutorials/AnalyzeOutput/modelVSdata.Rmd
# @params: bety,settings,File_path,File_format
# loadObservationData <- function(bety,settings,File_path,File_format){
loadObservationData <- function(bety,inputs_df){
  input_id <- inputs_df$input_id
  # File_format <- getFileFormat(bety,input_id)
  File_format <- PEcAn.DB::query.format.vars(bety = bety, input.id = input_id)
  start.year <- as.numeric(lubridate::year(inputs_df$start_date))
  end.year <- as.numeric(lubridate::year(inputs_df$end_date))
  File_path <- inputs_df$filePath
  # TODO There is an issue with the db where file names are not saved properly. 
  # To make it work with the VM, uncomment the line below
  # File_path <- paste0(inputs_df$filePath,'.csv')
  site.id <- inputs_df$site_id
  site <- PEcAn.DB::query.site(site.id, bety)
  observations <- PEcAn.benchmark::load_data(
    data.path = File_path, format = File_format, time.row = File_format$time.row,  
    site = site, start_year = start.year, end_year = end.year) 
  return(observations)
}

getSettingsFromWorkflowId <- function(bety,workflowID){
  basePath <- dplyr::tbl(bety, 'workflows') %>% 
    dplyr::filter(id %in% workflowID) %>% dplyr::pull(folder)
  configPath <- file.path(basePath, 'pecan.CONFIGS.xml')
  settings <- PEcAn.settings::read.settings(configPath)
  return(settings)
}

##----------------------------------------------------------------------------##
# Get input id from selected site id. Returns inputs_df which is used to load observation data
getInputs <- function(bety,site_Id){
  # Subsetting the input id list based on the current (VM) machine
  my_hostname <- PEcAn.remote::fqdn()
  my_machine_id <- dplyr::tbl(bety, 'machines') %>% 
    dplyr::filter(hostname == my_hostname) %>% dplyr::pull(id)
  # Inner join 'inputs' table with 'dbfiles' table
  # inputs_df would contain all the information about the site and input id required for
  # the tutorial mentioned above to compare model run with actual observations
  inputs_df <- dplyr::tbl(bety, 'dbfiles') %>% 
    dplyr::filter(container_type == 'Input', machine_id %in% my_machine_id) %>%
    dplyr::inner_join(tbl(bety, 'inputs') %>% dplyr::filter(site_id %in% site_Id), 
                      by = c('container_id' = 'id')) %>% dplyr::collect()
  # Order by container id (==input id)
  inputs_df <- inputs_df[order(inputs_df$container_id),]
  # Mutate column as (input id, name) to be shown to the user
  inputs_df <- inputs_df %>% 
    dplyr::mutate(input_selection_list = paste(inputs_df$container_id, inputs_df$name),
                  filePath = paste0(inputs_df$file_path,'/', inputs_df$file_name)) %>%
    dplyr::select(input_id = container_id, filePath, input_selection_list, 
                  start_date, end_date, site_id,name, machine_id, file_name, file_path, format_id)
  return(inputs_df)
}

##----------------------------------------------------------------------------##
