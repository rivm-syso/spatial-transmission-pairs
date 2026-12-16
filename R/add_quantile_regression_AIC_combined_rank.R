#' Add Combined AIC Scores and Ranks to Quantile Regression Results
#'
#' This function augments a dataframe of quantile regression model results with combined AIC scores.
#' It computes ranks for each model per measure change, and calculates a combined AIC score across all measure changes.
#' It also ranks models based on their combined AIC scores.
#'
#' @param regr_results A dataframe containing quantile regression results. Must include columns:
#'   \itemize{
#'     \item \code{AIC} (Akaike Information Criterion for each model),
#'     \item \code{model_size} (number of parameters in the model),
#'     \item \code{n_tp_tot} (total number of timepoints or observations),
#'     \item \code{measure_change_date} (identifier for measure change),
#'     \item \code{model_number} (identifier for each model).
#'   }
#'
#' @return A dataframe similar to \code{regr_results}, with additional columns:
#'   \itemize{
#'     \item \code{AIC_rank} (rank of the model AIC within each measure change),
#'     \item \code{AIC_combined} (combined AIC score across all measure changes for each model),
#'     \item \code{AIC_rank_combined} (rank of the combined AIC score across all models),
#'     \item \code{AIC_combined_diff_to_best} (Difference in combined AIC score in comparison to the best model, i.e., lowest AIC combined).
#'   }

add_quantile_regression_AIC_combined_rank <- function(
    regr_results 
) {
  
  # Step 1. Preprocessing
  #         Compute the number of control measures under consideration:
  N_control_measures <- regr_results %>% 
    pull(measure_change_date) %>% 
    unique() %>% 
    length()
  
  # Step 2. Add a combined AIC score. This is computed by summing the individual log likelihoods 
  #         and computing the AIC of the combined log likelihood. 
  # Remark: Given the independence of each event/control measure, the overall log likelihood 
  #         of the intersection equals the sum of the log-likelihoods of the individual events. 
  regr_results <- regr_results %>%
    # Add a combined AIC score for each model (sum of AIC over all measure changes)
    group_by(model_number) %>%
    summarise(AIC_combined = sum(AIC)) %>%
    ungroup() %>% 
    right_join(.,
               regr_results,
               by = "model_number"
    ) %>%
    # We want to sum the log likelihoods and then compute AIC, instead of summing the AIC's. 
    # So we overestimated by 2*(# control measures - 1)*model_size when computing the sum of the AIC of all models. 
    mutate(AIC_combined = AIC_combined - 2*(N_control_measures - 1)*model_size)
  
  # Step 3. Rank each model based on the combined AIC score from step 2. Rank 1 is best.
  regr_results <- regr_results %>% 
    arrange(AIC_combined) %>% 
    distinct(model_number) %>% 
    mutate(AIC_rank_combined = 1:nrow(.)) %>%
    right_join(.,
               regr_results,
               by = "model_number"
    ) 
  
  # Step 4: Add a column with the difference combined AIC to the best model. 
  best_AIC <- regr_results$AIC_combined %>% min()
  regr_results <- regr_results %>% 
    mutate(AIC_combined_diff_to_best = AIC_combined - best_AIC)
  
  
  return(regr_results)
}
