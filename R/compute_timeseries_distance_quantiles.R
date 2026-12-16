################################################################################

#' Compute Rolling Window Quantiles of Transmission Pair Distances
#'
#' Calculates a time series of distance quantiles between transmission pairs 
#' using a rolling window of specified width centered around each date.
#'
#' For each unique date in `infector_SO_estim`, the function calculates 
#' the 5th to 95th percentiles (with 5% increases) of 
#' the `distance` variable for all transmission pairs within a rolling 
#' window of size `rm` days.
#'
#' @param transmission_pairs A data frame containing at least the columns 
#'   `infector_SO_estim` (date or numeric representation of date) and 
#'   `distance` (numeric, e.g. spatial distance).
#' @param rm Integer. Size of the rolling window (number of days). Must be odd.
#'
#' @return A tibble with one column \code{date} and 
#'   columns for the rolling window quantiles: 
#'   q05, q10, q15, ..., q90, and q95.
#'
#' @examples
#' # transmission_pairs should be a data frame with columns infector_SO_estim and distance
#' # compute_timeseries_distance_quantiles(tp_visit, rm = 7)
#'

################################################################################

compute_timeseries_distance_quantiles <- function(
   transmission_pairs, 
   rm = 7) {
  
  # 1. Checking input for window size rm; it should be an odd number
  if (rm %% 2 == 1) {
    rm_wind = round((rm - 1)/2)
  } else {
    stop("input for rm is not an odd number. rm is the windowsize for the rolling mean")
  }
  
  # 2. Selecting the dates that we want to compute the rolling mean of the quantiles for.
   ts <- tibble(date = seq(
    min(transmission_pairs$infector_SO_estim), 
    max(transmission_pairs$infector_SO_estim),
    by = "days")
    )
 
  # 3. Computing the time series of distance quantiles.
  ts_quantiles <- purrr::map(ts$date, function(center_date) {
    # get the distances in the right time window. We make a window of length rm, centered around the infector_SO_estim. 
    # We shorten this window when it goes out of the entire analysis window. 
    
    window_dates <- seq(
      max(min(transmission_pairs$infector_SO_estim), center_date - rm_wind), 
      min(max(transmission_pairs$infector_SO_estim), center_date + rm_wind), 
      by = "days")
    
    # If the window is not of full size (i.e., near the ends of the analysis period), then we set the rolling mean to NA.
    if (length(window_dates) < rm) {
      return(c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA))
    }
    
    # Select the transmission pairs in this window
    tp_in_window <- transmission_pairs %>%
      filter(infector_SO_estim >= min(window_dates), infector_SO_estim <= max(window_dates)) %>%
      pull(distance)
    
    # Computing the quantiles. 
    q05_7d_all <- quantile(tp_in_window, .05)
    q10_7d_all <- quantile(tp_in_window, .10)
    q15_7d_all <- quantile(tp_in_window, .15)
    q20_7d_all <- quantile(tp_in_window, .20)
    q25_7d_all <- quantile(tp_in_window, .25)
    q30_7d_all <- quantile(tp_in_window, .30)
    q35_7d_all <- quantile(tp_in_window, .35)
    q40_7d_all <- quantile(tp_in_window, .40)
    q45_7d_all <- quantile(tp_in_window, .45)
    q50_7d_all <- quantile(tp_in_window, .50) 
    q55_7d_all <- quantile(tp_in_window, .55)
    q60_7d_all <- quantile(tp_in_window, .60)
    q65_7d_all <- quantile(tp_in_window, .65)
    q70_7d_all <- quantile(tp_in_window, .70)
    q75_7d_all <- quantile(tp_in_window, .75) 
    q80_7d_all <- quantile(tp_in_window, .80) 
    q85_7d_all <- quantile(tp_in_window, .85) 
    q90_7d_all <- quantile(tp_in_window, .90) 
    q95_7d_all <- quantile(tp_in_window, .95) 
    
    return(c(
      q05_7d_all,
      q10_7d_all,
      q15_7d_all,
      q20_7d_all,
      q25_7d_all, 
      q30_7d_all,
      q35_7d_all, 
      q40_7d_all,
      q45_7d_all,
      q50_7d_all,
      q55_7d_all,
      q60_7d_all,
      q65_7d_all, 
      q70_7d_all,
      q75_7d_all,
      q80_7d_all, 
      q85_7d_all,
      q90_7d_all, 
      q95_7d_all
    ))
  })
  
  # 4. Combine all quantiles and provide column names. The 7d will be changed later to the actual value of rm. 
  ts_quantiles <- do.call(rbind, ts_quantiles)
  colnames(ts_quantiles) <- c(
    "q05_7d_mean", "q10_7d_mean", "q15_7d_mean", "q20_7d_mean", "q25_7d_mean", "q30_7d_mean",
    "q35_7d_mean", "q40_7d_mean", "q45_7d_mean", "q50_7d_mean", "q55_7d_mean", "q60_7d_mean", "q65_7d_mean", 
    "q70_7d_mean", "q75_7d_mean", "q80_7d_mean", "q85_7d_mean", "q90_7d_mean", "q95_7d_mean"
  )

  # 5. Combine dates with quantiles
  ts <- bind_cols(
    ts,
    as_tibble(ts_quantiles)
  )
  
  # 6. Changing the columns names with 7d (for the rolling mean) to the actual value of rm. 
  colnames(ts) <- gsub("7d", paste0(rm, "d"), colnames(ts))
  
  return(ts)
}




