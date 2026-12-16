#################################################################################

#' Get Daily COVID-19 Case Time Series for the Netherlands
#'
#' Retrieves a tibble with time series of daily COVID-19 case counts for the Netherlands.
#' Depending on whether the data are locally available, either loaded from a local file or downloaded
#' from the RIVM website (\url{https://data.rivm.nl/covid-19/}), processed, and saved.
#'
#' @param parms A named list of parameters. Must contain:
#'   \describe{
#'     \item{\code{data_directory_cases_covid19_daily}}{Character. Path to the local data file. }
#'     \item{\code{url_covid19_cases_rivm}}{Character. URL of the RIVM COVID-19 case data.}
#'     \item{\code{date_start_analysis}}{Date. Start date for the analysis window.}
#'     \item{\code{date_end_analysis}}{Date. End date for the analysis window.}
#'   }
#'
#' @return A tibble with columns: \code{date}, \code{n_covid}, \code{n_covid_diff}, \code{n_covid_7d_mean}, \code{n_covid_7d_mean_diff}, \code{n_covid_7d_mean_diff_resc}.
#'   Contains the daily counts of COVID-19 cases, seven-day rolling mean, and first-order differences of both time series, and 
#'   a rescaled time series of \code{n_covid_diff_7d_mean}.
#'
#' @details
#' If the local file exists, the function loads the time series data from a local CSV file.
#' Otherwise, the function downloads the data from the RIVM URL, processes it, and (optionally) writes it to the specified local file.
#'
#' @seealso
#' \code{\link{get_covid19_cases_from_url}},
#' \code{\link{process_covid19_cases_to_timeseries}}

#################################################################################


get_timeseries_covid19_cases <- function(parms = parameters) {
  
  # # Step 1: Check whether parms contains an element data_directory_cases_covid19_daily. 
  # if (is.null(parms$data_directory_cases_covid19_daily)) {
  #   stop("`parms` must be a list with element `data_directory_cases_covid19_daily`.")
  # }
  
  ## Step 2: Determine if the data are either stored locally, or should be downloaded and saved.
  # Case A. If the data are not stored locally, then it is downloaded, processed and saved 
  #         into the directory parms$data_directory_cases_covid19_daily.
  # Case B. Otherwise, the local file is loaded, and returned. 
  
  if (!file.exists(parms$data_directory_cases_covid19_daily)) {

    ts_covid19_cases <- get_covid19_cases_from_url(
      # Read the individual level covid cases from the url
      url = parms$url_covid19_cases_rivm
      ) %>% 
      # Process the individual COVID-19 cases data to daily time series
      #   Daily counts are based on the date of positive test, or symptom onset
      #   Time series are filtered within the analysis window
      #   First order differences of daily counts are computed
      #   Weekly average both time series are computed.
      process_covid19_cases_to_timeseries(.,
                                          parms = list(
                                            date_start_analysis = parms$date_start_analysis,
                                            date_end_analysis = parms$date_end_analysis
                                          )
      )  
    
    # Write the preprocessed data file into the directory: parms$data_directory_cases_covid19_daily
    write_csv(
      ts_covid19_cases, 
      parms$data_directory_cases_covid19_daily
      )
    
  } else {
    
    # Read the covid-19 timeseries data
    ts_covid19_cases <- readr::read_csv(
        parms$data_directory_cases_covid19_daily, 
        show_col_types = FALSE, 
        progress = TRUE
      ) %>% 
      as_tibble() %>% 
      # Ensure the right class
      mutate(date = as.Date(date))
    
  }
  
  return(ts_covid19_cases)
}

