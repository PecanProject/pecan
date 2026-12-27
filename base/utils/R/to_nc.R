#' Make some values into an NCDF dimension variable
#'
#' Units and longnames are looked up from `var_map`.
#'
#' `var_map` must be a data frame with at least character columns
#' `Variable.Name`, `Long.name`, `Units`, `Category`, and optionally logical column
#' `dim_is_unlimited`.
#' Missing values are not allowed.
#' The value of `Category` for the variable of interest must be "Dimension".
#' \code{\link{standard_vars}} is used by default.
#'
#' @export
#'
#' @param dimname character vector, standard dimension name
#' @param vals values of dimension; can be single value or vector
#' @param var_map data frame specifying dimensions, units, and long names for variables. See details.
#'
#' @return ncdim defined according to standard_vars
#' @author Anne Thomas
to_ncdim <- function(dimname, vals, var_map = PEcAn.utils::standard_vars) {
  dim <- var_map[var_map$Variable.Name == dimname,]
  #check dim exists
  if (nrow(dim) == 0) {
    PEcAn.logger::logger.severe(paste("Dimension",dimname,"not in standard_vars"))
  }
  if(dim$Category != "Dimension"){
    PEcAn.logger::logger.severe(paste(dimname,"not a dimension or is deprecated"))
  }
  
  if(is.null(vals) || length(vals) == 0){
    PEcAn.logger::logger.severe(paste("Missing vals for dim",dimname,",please check input")) 
  } #not sure if this check is necessary
  
  units <- as.character(dim$Units) #if the units are a factor the function fails
  longname <- as.character(dim$Long.name)

  unlim <- FALSE
  if ("dim_is_unlimited" %in% colnames(dim)) {
    unlim <- as.logical(dim$dim_is_unlimited)
  }
  
  ncdf4::ncdim_def(
    name = dimname,
    vals = vals,
    units = units,
    longname = longname,
    unlim = unlim
  )
} #to_ncdim


#' Define an NCDF variable
#'
#' Creates a `ncdf4::ncvar4` object with short and long names, units,
#'' and dimensions taken from the mapping given in `var_map`.
#'
#' `var_map` should be a data frame with at least character columns
#' `Variable.Name`, `Long.name`, `Units`, `dim1`, `dim2`, `dim3`, `dim4`.
#' \code{\link{standard_vars}} is used by default.
#' Names and units must not be NA, dims may be.
#'
#' @export
#'
#' @param varname character vector, standard variable name (must be in PEcAn.utils::standard_vars)
#' @param dims list of previously defined ncdims (function will match subset of dims for this variable in standard_vars; can include other dims--enables lapply.)
#' @param var_map data frame specifying dimensions, units, and long names for variables. See details.
#'
#' @return ncvar defined according to standard_vars
#' @author Anne Thomas
to_ncvar <- function(varname, dims, var_map = PEcAn.utils::standard_vars) {
  nc_var <- var_map[var_map$Variable.Name == varname,]
  #check nc_var exists
  if (nrow(nc_var) == 0) {
    PEcAn.logger::logger.severe(paste("Variable",varname,"not in standard_vars"))
  }
  
  dimset <- nc_var[,c("dim1","dim2","dim3","dim4")]
  dim <- dims[which(names(dims) %in% dimset)] #subset list of all dims for this variable
  #check that dim isn't 0
  if(length(dim)==0 || is.null(dim)){
    PEcAn.logger::logger.severe(paste("No dimensions were loaded for",varname))
  }
  
  units = as.character(nc_var$Units) #if the units are a factor the function fails
  longname <- as.character(nc_var$Long.name)
  
  ncdf4::ncvar_def(
    name = varname,
    units = units,
    longname = longname,
    dim = dim,
    missval = -999,
    prec = "double"
  )
} #to_ncvar
