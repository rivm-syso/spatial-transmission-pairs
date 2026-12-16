################################################################################
#' 
#' This function adds a column `fit` to `parms_regression` with quantile regression fits
#' corresponding to the set of parameters in the respective row.
#'
#' @param parms_regression A tibble where each row is a set of regression parameters. 
#' See \code{generate_regression_parameters}.
#' @param transmission_pairs A data frame or tibble containing the 
#' transmission pairs data used in the regression.
#' 
#' @return A tibble identical to \code{parms_regression}, with an added column \code{fit} 
#' containing the regression results for each parameter set.
#'
#' @details
#' The function transforms the parameter tibble into a list of named lists, applies 
#' \code{compute_quantile_regression_fit} to each, and 
#' combines the results back into the original tibble.
#'
################################################################################

add_quantile_regression_fit <- function(
    parms_regression,
    transmission_pairs) {
  
  # We add a column `fit` to parms_regression with a quantile regression fit for
  #   the set of parameters in the corresponding row. The fit is computed using the 
  #   function `compute_quantile_regression_fit`. The tibble `parms_regression` is
  #   first transformed to a named list of lists. 
  parms_regression$fit <- purrr::map(
    .x = parms_regression %>% 
      transform_tibble_to_named_lists(), 
    .f = compute_quantile_regression_fit, 
    transmission_pairs = transmission_pairs,
    .progress = TRUE
    ) 

  return(parms_regression)
}



