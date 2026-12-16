################################################################################

#' This function adds columns to the regression results, with summary details 
#' (coefficients, standard errors and p-values) from the quantile regression fits. 
#' Also adds columns indicating whether each coefficient is significant
#' at a specified significance level, and includes the sample size used for each fit.
#'
#' @param regr_res_with_fit A tibble containing a column \code{fit} with quantreg model fits.
#' @param parms A list containing the elements \code{bootstrapping_replications} and \code{alpha}, 
#'   the number of bootstrap replications and the significance level, respectively.
#'
#' @return The input tibble with additional summary columns.

################################################################################


add_quantile_regression_summary <- function(
  regr_res_with_fit, 
  parms) {
  
  # Step 1: Message what this function does. 
  paste0("Determine the coefficients, standard errors and p-values for ", nrow(regr_res_with_fit) %>% as.character(), " sets of parameters of the best model. \n",
         "The standard errors and P-values are computed using bootstrapping with ", parms$bootstrapping_resamples %>% as.character(), " replications.") %>% 
    message()
  
  regr_res_with_fit <- regr_res_with_fit %>%  
  # Step 2. Adding a named list into the column summary_list, with 
  #     1. Coefficients from the fit, 
  #     2. Bootstrapped standard errors,
  #     3. Bootstrapped p-values.
  #   Elements in summary_list have names in the format "coef_variable", "se_variable", and "p_val_variable". 
    mutate(summary_list = purrr::map(
      .x = fit, 
      .f = compute_quantile_regression_summary, 
      parms = parameters,
      .progress = TRUE)) %>% 
  # Step 3. Add a separate column for each element in summary_list, by unnesting summary_list
    unnest_wider(summary_list) %>%
  # Step 4. Add columns in the format "significant_variable" which indicate whether a coefficient is significant at level alpha. 
    mutate(across(
      starts_with("p_val"),
      ~ .x < parms$alpha,
      .names = "significant_{.col}"
    )) %>% 
  # Step 5: Add column with the sample size
    mutate(sample_size = purrr::map_int(fit, ~ nrow(.x$x)))
  
  return(regr_res_with_fit)
}
