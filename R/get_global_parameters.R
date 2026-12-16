################################################################################

#' Get Parameters from YAML Configuration File
#'
#' Loads parameters from the default configuration
#'
#' @param parms_file directory and name of the file of parameters e.g., "./configs/parameters.yml"
#'
#' @return A list of parameters from the configuration file.
#' @export

################################################################################

get_global_parameters <- function(
  parms_file = "./configs/parameters.yml"
  ){ 
  
  parms_config <- "default"
  
  parms <- config::get(
    config = parms_config, 
    file = parms_file
    )
  
  return(parms)
}
