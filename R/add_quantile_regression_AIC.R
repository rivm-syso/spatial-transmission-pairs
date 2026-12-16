#' Add AIC to Quantile Regression Results
#'
#' This function augments a dataframe of quantile regression model results with AIC..
#' This function computes a model fit immediately applies the AIC function without saving the fit.
#' In this way, the memory usage is limited.
#'
#' @param regr_results A dataframe containing quantile regression results. Must include columns:
#'   \itemize{
#'     \item \code{model_size} (number of parameters in the model),
#'     \item \code{n_tp_tot} (total number of timepoints or observations),
#'     \item \code{measure_change_date} (identifier for measure change),
#'     \item \code{model_number} (identifier for each model).
#'   }
#' @param transmission_pairs A data frame or tibble containing the 
#' transmission pairs data used to fit the regression model.
#'
#' @return A dataframe similar to \code{regr_results}, with additional columns:
#'   \itemize{
#'     \item \code{AIC} (Akaike Information Criterion for each model),
#'   }

add_quantile_regression_AIC <- function(
    regr_results,
    transmission_pairs
    ) {
  
  # Step 1. Add AIC scores for each single model and measure change. 
  #         We first compute the model fit and directly afterwards the AIC.
  #         By avoiding to store the model fit, we limit memory storage. 
  
  regr_results$AIC <- purrr::map_dbl(
    .x = regr_results %>% 
      transform_tibble_to_named_lists(), 
    .f = function(parms, transmission_pairs) {
      AIC_output <- compute_quantile_regression_fit(parms, transmission_pairs) %>% AIC()
      # The actual value of the AIC is stored in the first element of the list.
      AIC_value <- AIC_output[[1]]
      return(AIC_output)
      }, 
    transmission_pairs = transmission_pairs,
    .progress = TRUE
  ) 
  
  # Step 2. Add corrected AIC, AICc.
  #         AICc is better in case of a limited sample size compared to model parameters. k/n < 40.
  #         This corrected AIC is not used.
  # regr_results <- regr_results %>%
  #   mutate(AICc = AIC + (2*model_size*(model_size+1))/(n_tp_tot-model_size-1))
  
  return(regr_results)
}
