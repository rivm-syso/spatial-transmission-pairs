###############################################################

#' # For a given date, this function computes the number of days until the next monday.
#'
#' @param datum, a date.
#'
#' @return An integer with the number of days until the next monday with respect to datum.
#'

#################################################################################

compute_days_until_next_monday <- function(datum) {
  
  # Compute the day if the week as an integer (sunday = 0, monday = 1, ...)
  weekday <- datum %>% 
    as.Date() %>% 
    format(., "%w") %>% 
    as.integer()
  
  # Hence, the number of days until the next monday is given by:
  days_until_next_monday <- (8 - weekday) %% 7
  
  return(days_until_next_monday)
}

# compute_days_until_next_monday("2020-09-01")


