################################################################################

#' For each set of parameters, it computes whether there are sufficient data.
#' 
#' Adds two Boolean columns indicating whether there are sufficient data points, 
#' (i.e., transmission pairs) before and after a control measure change to perform the analysis
#'
#' @param sets_of_parameters A tibble containing parameter sets, including columns: 
#' \code{n_tp_before}, 
#' \code{n_tp_after}, 
#' \code{model_size}, and 
#' \code{quantile}.
#' 
#' @param parms A named list with at least the element \code{n_tail_observations}: 
#'        the minimum required data points per model parameter.
#'
#' @return The input tibble with two new logical columns: 
#'        \code{sufficient_data_before} and \code{sufficient_data_after}.
#'
#' @examples
#' add_sufficient_data_boolean(sets_of_parameters, list(n_tail_observations = 10))

################################################################################

add_sufficient_data_boolean <- function(sets_of_parameters, parms) {
  
  sets_of_parameters <- sets_of_parameters %>% 
    # Compute the required number of transmission pairs to perform the analysis
    # based on the quantile and pre-defined number of observations needed in the tail.
    # Each model should have at length minimal_required_data_points transmission pairs both before and after the NPI change. 
    rowwise() %>% 
    mutate(
      quantile_factor = ceiling(parms$n_tail_observations*max(1/quantile, 1/(1-quantile))),
      minimal_required_data_points = quantile_factor * model_size) %>% 
    # Compute the least number of available transmission pairs over all stratified analyses
    mutate(      
      n_tp_before_min = min(c_across(starts_with("n_tp_before")), na.rm = TRUE),
      n_tp_after_min  = min(c_across(starts_with("n_tp_after")),  na.rm = TRUE)) %>% 
    # Compare required with actual number of transmission pairs
    mutate(
      sufficient_data_before = minimal_required_data_points <= n_tp_before_min,
      sufficient_data_after = minimal_required_data_points <= n_tp_after_min) %>% 
    ungroup() %>% 
    select(-quantile_factor)
    
  return(sets_of_parameters)
}


  
  