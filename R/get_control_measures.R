#################################################################################

#' Retrieve control measures for household visits and work.
#' 
#' Filters the control measures data based on `measure_change_setting` and between `date_start_analysis` and `date_end_analysis` as specified in `parms`.
#'
#' @param data_directory Character string specifying the path to the control measures CSV file. Default is `"./data/control_measures.csv"`.
#' @param parms A list with elements \code{measure_change_setting}, \code{date_start_analysis}, and \code{date_end_analysis}.
#'
#' @return A tibble containing the filtered control measures, with columns as in the original data.
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Checks if the control measures data file exists.
#'   \item Verifies that \code{parms} contains the required elements.
#'   \item Loads the control measures data from the specified file.
#'   \item Filters the data for the specified \code{measure_change_setting}.
#'   \item Selects records with \code{measure_change_date} between \code{date_start_analysis} and \code{date_end_analysis}.
#'   \item Adds a unique number to each control measure
#' }
#'
#' @examples
#' parms <- list(
#'   measure_change_setting = "household_visits",
#'   date_start_analysis = "2021-01-01",
#'   date_end_analysis = "2021-12-31"
#' )
#' get_control_measures(parms data_directory = "./data/control_measures.csv")

#################################################################################

get_control_measures <- function(data_directory = "./data/control_measures.csv", 
                                 parms = parameters) {
  
  # Check existence of the file
  if (!file.exists(data_directory)){
    stop(paste0("CSV file for control measures data does not exist in directory. Directory: ",  data_directory))
  }
  
  # Check input `parms`
  if (!is.list(parms) || is.null(parms$measure_change_setting) || is.null(parms$date_start_analysis) || is.null(parms$date_end_analysis)) {
    stop("`parms` must be a list with element `measure_setting`, `date_start_analysis` and `date_end_analysis`.")
  }
  
  # Read the data from the specified directory
  contr_meas <- readr::read_csv2(
      data_directory, 
      show_col_types = FALSE, 
      progress = TRUE
    ) %>% 
    as_tibble()
  
  # Filter the control measures within the analysis window, and according to the analysis setting
  contr_meas <- contr_meas %>% 
    mutate(measure_change_date = as.Date(measure_change_date)) %>%
    mutate(period_start_date = as.Date(period_start_date)) %>% 
    mutate(period_end_date = as.Date(period_end_date)) %>% 
    filter(measure_change_date >= parms$date_start_analysis) %>% 
    filter(measure_change_date <= parms$date_end_analysis) %>% 
    filter(measure_change_setting == parms$measure_change_setting)
  
  # Add a unique number to each control measure change, and order columns more logically
  contr_meas <- contr_meas %>% 
    mutate(measure_change_number = seq(1, nrow(.), by = 1)) %>% 
    select(starts_with("measure"), starts_with("days"), max_visitors, curfew, description, contains("period"))
    
  return(contr_meas)
}
