################################################################################

#'  ## Analysis script for the quantile regression analysis (Part 5/5 of main script): 
#' 
#'  ## Prior scripts need to be ran before running this script.
#'     
#'  This script simultaneously executes all analyses (main and sensitivity)   
#'  This script consists of the following steps:
#'   1. Computes quantile regression fits for all models, measure changes, and analyses.
#'      For each fit, an AIC is computed and the fit is removed to limit storage.
#'   2. For each analysis (main, sensitivity) separately, the models are ranked using 
#'      a combined AIC. The combined AIC is computed by summing the log likelihoods over the measure changes. 
#'   3. For each analysis, the model rankings are added to models_quantile_regression 
#'      with one column per analysis. 
#'   4. Compute and report on the best quantile regression model (lowest combined AIC.)
#'   5. Select only the best model and compute the fit again (since it was not stored previously).
#'      Next, add summary details such as coefficients, standard errors, p-values, significance and sample size.
#'   6. Add columns with coefficients and standard errors formatted as strings: '2.31 (1.52)' 
#'      to facilitate printing. Save the results in `./manuscript/table/copies'
#'   7. Save model performance in terms of AIC in `./manuscript/table/copies'

################################################################################

# Step 0. Report on what is being done by this script
message("Running script 5/5 of the main analysis: Perform quantile regression analysis \n", 
        "This entire script takes around 45 minutes to run in several stages.")

# Step 1. Compute a quantile regression fit for all sets of parameters, and 
#         compute an AIC for each fit. The fit is not stored to limit memory usage
#         This step takes ~30 minutes to run.
regression_results <- parameters_regression %>%
  as_tibble() %>% 
  # For each set of parameters (i.e., row) compute a fit and AIC. 
  # Add only the AIC as a column.
  add_quantile_regression_AIC(transmission_pairs = tp_visit)

# Step 2. Add columns with a ranking of the models based on the AIC score.
#         To compare models we compute a combined AIC score over the different measure change dates.
#         This is done separately for each analysis (and thus we use group_split).
#         For the combined AIC score, we sum the log likelihoods of fits with the same model, and
#         compute the AIC of the summed log likelihoods.
regression_results <- regression_results %>% 
  group_split(analysis) %>% 
  map(~add_quantile_regression_AIC_combined_rank(.x)) %>% 
  list_rbind() %>%  
  ungroup() %>% 
  # Order columns alphabetically
  order_columns_alphabetically()
  

# Step 3: Add AIC ranking for each analysis to model_quantile_regression
models_quantile_regression <- models_quantile_regression %>% 
  # Remove AIC related columns if they are already present. 
  # This overwrites previous results, in case the code is ran multiple times. 
  select(-starts_with("AIC")) %>% 
  # Add AIC ranking
  left_join(., 
  regression_results %>%  
    select(analysis, AIC_rank_combined, model_number) %>% 
    distinct() %>% 
    pivot_wider(
      names_from = "analysis", 
      values_from = AIC_rank_combined,
      names_glue = "AIC_rank_comb_{analysis}"), 
  by = "model_number") %>% 
  # Add the difference in AIC to the best model. 
  left_join(., 
    regression_results %>%  
      select(analysis, AIC_combined_diff_to_best, model_number) %>% 
      distinct() %>% 
      pivot_wider(
        names_from = "analysis", 
        values_from = AIC_combined_diff_to_best,
        names_glue = "AIC_comb_diff_{analysis}"), 
    by = "model_number")


# Step 4. Compute and report best quantile regression model
# Create a list with information on the best model (lowest combined AIC) based on the main analysis.
best_model <- models_quantile_regression %>% 
  filter(AIC_rank_comb_main == 1) %>% 
  as.list()

# Report on the best model
paste0("The best (lowest combined AIC) quantile regression model for the main analysis is given by: \n", best_model$model_name, 
       "\nThe performance of this model (1 is best, 90 is worst) across sensititivity analyses is given by:\n"
       ) %>% 
  message()

for (nm in names(best_model)) {
  if (startsWith(nm, "AIC_rank_comb_")) {
    # Remove "AIC" from the name (and possible underscore)
    label <- sub("^AIC_rank_comb_?", "", nm)
    message(label, ": ", best_model[[nm]], sep = "")
  }
}

# Step 5. Select the regression results of the best model and add summary details.
#         Set seed for reproducible bootstrapping results. 
#         This step takes ~ 15 minutes to run.
set.seed(parameters$seed)

regression_results_best_models <- regression_results %>%
  # Select only the best model from the main analysis. 
  filter(model_number == best_model$model_number) %>% 
  # Compute again the fit, now only for the best model. 
  add_quantile_regression_fit(., tp_visit) %>% 
  # Add summary details of the models fits. In particular:
  #   1. Add separate columns for the coefficients of the model fits.
  #   2. Add standard errors to the coefficients computed using bootstrapping
  #   3. Add p-values 
  #   4. Add significance at level parameters$alpha 
  #   5. Add sample size
  add_quantile_regression_summary(., parms = parameters)

# Step 6. Format and save the regression results in ./manuscript/tables
regression_results_best_models %>% 
  # Adding columns with coefficients and standard errors formatted as strings: '2.31 (1.52)'
  add_formatted_regression_results() %>% 
  # Deselect the column fit, since it cannot be saved well into csv.
  select(-fit) %>% 
  # Save in ./manuscript/tables/copies
  readr::write_csv(., 
    file.path("./manuscript/tables/tables_copies", 
              ifelse(parameters$data_source == "original", 
                "regression_results_best_models.csv",
                "regression_results_best_models_randomized.csv"))) 

# Step 7. Save the results on model performance / combined AIC per model. 
models_quantile_regression %>%
  # Save in ./manuscript/tables/copies
  readr::write_csv(., 
    file.path("./manuscript/tables/tables_copies", 
              ifelse(parameters$data_source == "original", 
                "model_AIC_performance.csv",
                "model_AIC_performance_randomized.csv"))) 

message("Script 5/5 has been completed.")
