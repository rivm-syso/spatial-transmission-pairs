#################################################################################

#' Process Dutch COVID-19 individual case data and compute daily counts and rolling averages.
#'
#' Creates a unified date column for each case based on the date of positive test and filters dates based on the analysis window. 
#' Aggregates daily case counts, filters for the analysis window, and computes rolling averages and daily differences.
#'
#' @param cases_covid19 A tibble containing Dutch COVID-19 individual-level case data as obtained from RIVM.
#' @param parms A list with elements \code{date_start_analysis} and \code{date_end_analysis}, specifying the analysis window.
#'
#' @return A tibble with daily COVID-19 case counts, seven-day rolling mean, daily difference, and seven-day rolling mean of the difference.
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Unifies date information for each case using either the date of positive test or the date of symptom onset plus 2 days.
#'   \item (2 days is the median value of date of positive test and symptom onset. ref. https://github.com/rivm-syso/estimation_R_COVID-19)
#'   \item Aggregates the number of cases per day.
#'   \item Filters the time series to include a window around the specified analysis dates.
#'   \item Calculates the daily difference in case counts and seven-day rolling averages for both the counts and the differences.
#' }
#'
#' @examples
#' parms <- list(
#'   date_start_analysis = as.Date("2021-01-01"),
#'   date_end_analysis = as.Date("2021-05-30")
#' )
#' indiv_cases <- get_cases_covid19_from_url()
#' timeseries <- process_covid19_cases_to_timeseries(indiv_cases, parms)
#' head(timeseries)

#################################################################################

process_covid19_cases_to_timeseries <- function(indiv_cases_covid19, 
                                                parms = list(
                                                  date_start_analysis = as.Date("2020-09-01"),
                                                  date_end_analysis = as.Date("2021-05-31")
                                                  )
                                                ) {
  
  ## STEP 1: Creating a unified `date` column based on date of positive test (when known), and date of symptom onset + 2 days otherwise.
    # We create a new column date, where we unify dates accross Date_statistics_type. The type is one of: 
       # DOO = Date of disease onset.
       # DPL = Date of first Positive Lab result
  
    # We estimate DPL = DOO + 2 days. (2 days is the median value of DPL - DOO. ref. https://github.com/rivm-syso/estimation_R_COVID-19)
    # As a measure for the perception of the severity of the pandemic situation, we are more interested in the date of positive lab result. 
    # This date aligns with the date on which the new case counts were published. 
  
    # Conclusion: date = DPL whenever known, date = DOO + 2 days otherwise.

  indiv_cases_covid19 <- indiv_cases_covid19 %>% 
    select("Date_statistics", "Date_statistics_type") %>% 
    mutate(Date_statistics = as.Date(Date_statistics)) %>% 
    mutate(date = as.Date(
      ifelse(Date_statistics_type == "DPL", 
             Date_statistics, 
             Date_statistics + 2), 
      origin = "1970-01-01")
      ) 
  
  ## STEP 2: Compute the daily counts of the number of COVID-19 cases
  timeseries_daily_covid19_cases <- indiv_cases_covid19 %>% 
    count(date, name = "n_covid") 
  
  ## STEP 3. Filter dates within analysis window. 
  
  # Check input `parms` and existence entries date_start_analysis and date_end_analysis
  if (!is.list(parms) || is.null(parms$date_start_analysis) || is.null(parms$date_end_analysis)) {
    stop("`parms` must be a list with element `date_start_analysis` and `date_end_analysis`.")
  }
  
  timeseries_daily_covid19_cases <- timeseries_daily_covid19_cases %>% 
    filter(date >= parms$date_start_analysis) %>% 
    filter(date <= parms$date_end_analysis)
  
  ## STEP 4: Compute the first order difference and seven day rolling mean of the time series of daily COVID-19 counts
  timeseries_daily_covid19_cases <- timeseries_daily_covid19_cases  %>%
    mutate(n_covid_7d_mean =           c(NA,NA,NA, zoo::rollmean(n_covid, k = 7, align = "center"), NA, NA, NA)) %>% 
    mutate(n_covid_diff =              c(NA,       base::diff(n_covid))) %>% 
    mutate(n_covid_diff_7d_mean =      c(NA,NA,NA, zoo::rollmean(n_covid_diff, k = 7, align = "center"), NA, NA, NA)) %>% 
    # Rescale n_covid_diff_7d_mean with its absolute maximal value so that the resulting time series is between -1 and 1.
    # The ifelse function ensures that NA values are set to 0, and hence not taken into account, when comupting the maximum
    mutate(n_covid_diff_7d_mean_resc = n_covid_diff_7d_mean / max(abs(ifelse(is.na(n_covid_diff_7d_mean), 0, n_covid_diff_7d_mean))))
  
  return(timeseries_daily_covid19_cases)
}






