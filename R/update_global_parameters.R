################################################################################

#' Update and Validate Global Parameters
#'
#' This function updates a list of global parameters by converting date-related elements to class `Date`, 
#' validating and standardizing the `data_source` entry (ensuring it is either "original" or "randomized"), 
#' and selecting the appropriate input data directory based on the chosen data source.
#'
#' @param parms A named list of parameters (sourced from the yml files in ./configs)
#'
#' @return A named list of updated parameters, with date fields converted to `Date` objects, 
#'         a validated `data_source`, and the appropriate `data_directory_tp_visit` set.
#'
#' @details
#' - Date-related parameters (names containing "date" or "Date") are converted to `Date` class.
#' - The `data_source` field is converted to lower case and checked; if not "original" or "randomized", it defaults to "randomized".
#' - The `data_directory_tp_visit` field is set according to the selected `data_source`.
#'
#' update_global_parameters(parms)

################################################################################

update_global_parameters <- function(parms) {
  
  # Step 1. Identify parameter names that contain 'date' or 'Date', and convert corresponding variables from class character to Date
  date_ids <- grepl("date", tolower(names(parms)), ignore.case = TRUE)
  parms[date_ids] <- lapply(parms[date_ids], as.Date)
  
  # Step 2. Check if the data_source is one of the allowed entries: "original" or "randomized"
  #         Remove capital letters from entry
  #         Set data_source to "randomized" if incorrect entry is supplied.
  if (parms$data_source %>% tolower() == "original") {
    parms$data_source <- "original"
  } else if (parms$data_source %>% tolower() == "randomized") {
    parms$data_source <- "randomized"
  } else (
    parms$data_source <- "randomized"
  )
  
  # Step 3. Select the appropriate input data directory based on the data_source
  parms$data_directory_tp_visit <- ifelse(
    parms$data_source == "randomized", 
    parms$data_directory_tp_visit_randomized, 
    parms$data_directory_tp_visit_original)
  
  
  return(parms)
}
