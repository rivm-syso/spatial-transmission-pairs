################################################################################

#' This function computes the data inclusion periods for a given date of a measure change. 
#' Normally, data are included that fall within `period_length` days either before or after this date of measure change.
#' However, these periods are shortened if there is an overlapping prior/subsequent measure change 
#'
#' This function adds period_lengths and corresponding start/end dates relative to a measure change.  
#' before and after a measure change, adapting the lengths if they overlap with adjacent measure changes.
#'
#' @param sets_of_parameters A tibble containing measure change information, including the column \code{period_length_before}.
#'
#' @return The input tibble `sets_of_parameters` with added columns: 
#' \code{period_length_before}, 
#' \code{period_length_after}, 
#' \code{period_start_date}, 
#' \code{period_end_date}.
#' 
#' The relation between the variables is as follows. 
#' measure_change_date belong to the period after. It is the first day on which the new measures are in place.
#  period_start_date ------------------------------ day_measure_change --------------------------------- period_end_date
#  <------------- period_length_before ------------>  <----------------------- period_length_after -------------------->
#  [                           BEFORE               )[                                 AFTER                           ]
#' 

################################################################################

add_period_lengths_and_dates <- function(sets_of_parameters) {
  
  ## Step 1. Compute the number of days in the period before and after the measure changes. 
  #          Check that the period_length_before/after does not overlap with previous/subsequent measure changes, respectively. 
  #          To avoid overlap, we take the minimum of the period_length and the number 
  #          If so, we adapt the period length so that it starts/ends at the previous/subsequent measure change date, respectively.
  #          The '1' in the apply function ensures row-wise computation. 
  #          
  
  sets_of_parameters$period_length_before <- ifelse(
    sets_of_parameters$analysis == "sensitivity_period_lengths_14",
    sets_of_parameters$period_length,
    apply(sets_of_parameters[c("period_length", "days_since_previous_change")], 1, min)
  )
  
  sets_of_parameters$period_length_after <- ifelse(
    sets_of_parameters$analysis == "sensitivity_period_lengths_14",
    sets_of_parameters$period_length,
    apply(sets_of_parameters[c("period_length", "days_until_next_change")], 1, min)
  )
  
  ## Step 2. For the sensitivity analysis with only period_lengths of 14 days, we overwrite this 
  
  
  ## Step 3. Defining dates of period start and end:
  sets_of_parameters <- sets_of_parameters %>% 
    mutate(period_start_date = measure_change_date - lubridate::days(period_length_before),
           period_end_date   = measure_change_date + lubridate::days(period_length_after - 1)) 
  
  return(sets_of_parameters)

}
