## This is a test script to run a single quantile regression model fit. 

## Set parameters for the regression model

analyze_quantile_regression_single <- function(
    transmission_pairs,
    parameters_regression_single = list(
      tau = 0.85,
      setting = "Visit",
      measure_change_date = as.Date("2020-09-29"),
      period_length_before = 14,
      period_length_after = 14,
      model_formula = "distance ~ group + infectee_age_group*infector_age_group + infector_pc5_density + urbanicity_absdiff_pc5 + n_covid_public_diff_7d_mean_norm" %>% as.formula()
    )) {
  
  transmission_pairs_single <- transmission_pairs %>% 
    # Filter out transmission pairs with NA values for age, urbanicity, distance. Moreover, remove zero distance transmission pairs (home transmissions)
    clean_transmission_pairs_for_quantile_regression() %>% 
    # Filter based on setting of transmission pairs
    filter(infectee_setting == parameters_regression_single$setting) %>% 
    # Use only transmission pairs in the period around the measure change. Implicit assumption: transmission has taken place day of symptom onset of the infector.
    filter(infector_SO_estim >= parameters_regression_single$measure_change_date - parameters_regression_single$period_length_before) %>% 
    filter(infector_SO_estim <= parameters_regression_single$measure_change_date + parameters_regression_single$period_length_after) %>% 
    mutate(
      group = -1, # initialization
      group = case_when(infector_SO_estim <  parameters_regression_single$measure_change_date ~ 0,
                        infector_SO_estim >= parameters_regression_single$measure_change_date ~ 1)
    )
  
  qr_result_single <- quantreg::rq(
    formula = parameters_regression_single$model_formula %>% as.formula(), 
    data = transmission_pairs_single, 
    tau = 0.85
  ) 
  
  return(qr_result_single)
}


#test_single_quantile_regression(tp) %>% 
#  summary()
