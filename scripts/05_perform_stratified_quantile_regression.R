# Step 0. Report on what is being done by this script
message("Running script 5/5 of the main analysis: Performing stratified quantile regression analysis \n", 
        "This entire script takes several hours to run in multiple stages.")

start_time <- Sys.time()
set.seed(parameters$seed_stratified_regression)   # for reproducibility

# Step 1. Quantile regression analyses 
# We perform an unstratified analysis, and stratified by age groups, urbanicity levels and urbanicity difference

regression_results_unstratified <- parameters_regression %>%
# Step 1a. Unstratified analysis 
  add_quantile_regression_fit(transmission_pairs = tp_visit) %>% 
  expand_results(., parms = parameters, name = "unstratified")

  
message("Running script 5/5: Performed the unstratified regression analysis.") 

# Step 1b. Stratified by age infectee
regression_results_age_infectee <- regression_results_unstratified %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infectee_age_group == "[0,18)")) %>% 
              expand_results(., parms = parameters, name = "age_infee_0_18"),
            by = c("measure_change_date", "analysis")) %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infectee_age_group == "[18,35)")) %>% 
             expand_results(., parms = parameters, name = "age_infee_18_35"),
            by = c("measure_change_date", "analysis")) %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infectee_age_group == "[35,60)")) %>% 
             expand_results(., parms = parameters, name = "age_infee_35_60"),
            by = c("measure_change_date", "analysis")) %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infectee_age_group == "[60,inf)")) %>% 
             expand_results(., parms = parameters, name = "age_infee_60_inf"),
            by = c("measure_change_date", "analysis")) 

message("Running script 5/5: Performed the regression analysis stratified by age of the infectee.")

# Step 1c. Stratified by age infector
regression_results_age_infector <- regression_results_unstratified %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infector_age_group == "[0,18)")) %>% 
             expand_results(., parms = parameters, name = "age_infor_0_18"),
            by = c("measure_change_date", "analysis")) %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infector_age_group == "[18,35)")) %>% 
             expand_results(., parms = parameters, name = "age_infor_18_35"),
            by = c("measure_change_date", "analysis")) %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infector_age_group == "[35,60)")) %>% 
             expand_results(., parms = parameters, name = "age_infor_35_60"),
            by = c("measure_change_date", "analysis")) %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infector_age_group == "[60,inf)")) %>% 
             expand_results(., parms = parameters, name = "age_infor_60_inf"),
            by = c("measure_change_date", "analysis"))

message("Running script 5/5: Performed the regression analysis stratified by age of the infector.")

# Step 1d. Stratified by urbanicity level infectee
regression_results_urbanicity_infectee <- regression_results_unstratified %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infectee_pc5_urbanicity <= 2)) %>% 
             expand_results(., parms = parameters, name = "urb_infee_12"),
            by = c("measure_change_date", "analysis")) %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infectee_pc5_urbanicity >= 3)) %>% 
             expand_results(., parms = parameters, name = "urb_infee_345"),
            by = c("measure_change_date", "analysis")) 

message("Running script 5/5: Performed the regression analysis stratified by urbanicity level of the infectee.")

# Step 1e. Stratified by urbanicity level infector
regression_results_urbanicity_infector <- regression_results_unstratified %>% 
  left_join(.,
          add_quantile_regression_fit(parameters_regression, 
                                      transmission_pairs = tp_visit %>% 
                                        filter(infector_pc5_urbanicity <= 2)) %>% 
           expand_results(., parms = parameters, name = "urb_infor_12"),
          by = c("measure_change_date", "analysis")) %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(infector_pc5_urbanicity >= 3)) %>% 
             expand_results(., parms = parameters, name = "urb_infor_345"),
            by = c("measure_change_date", "analysis"))

message("Running script 5/5: Performed the regression analysis stratified by urbanicity level of the infector.")

# Step 1f. Stratified by absolute difference in urbanicity level
regression_results_urbanicity_difference <- regression_results_unstratified %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(urbanicity_absdiff_pc5 <= 0)) %>% 
             expand_results(., parms = parameters, name = "urb_absdiff_0"),
            by = c("measure_change_date", "analysis")) %>% 
  left_join(.,
            add_quantile_regression_fit(parameters_regression, 
                                        transmission_pairs = tp_visit %>% 
                                          filter(urbanicity_absdiff_pc5 >= 1)) %>% 
             expand_results(., parms = parameters, name = "urb_absdiff_1234"),
            by = c("measure_change_date", "analysis"))

message("Running script 5/5: Performed the last regression analysis stratified by absolute difference in urbanicity levels.")

# Combine regression results. 

regression_results <- parameters_regression %>% 
  left_join(., regression_results_unstratified, by = c("measure_change_date", "analysis")) %>% 
  left_join(., regression_results_age_infectee, by = c("measure_change_date", "analysis", "p_unstratified", "coef_unstratified")) %>% 
  left_join(., regression_results_age_infector, by = c("measure_change_date", "analysis", "p_unstratified", "coef_unstratified")) %>% 
  left_join(., regression_results_urbanicity_infectee, by = c("measure_change_date", "analysis", "p_unstratified", "coef_unstratified")) %>% 
  left_join(., regression_results_urbanicity_infector, by = c("measure_change_date", "analysis", "p_unstratified", "coef_unstratified")) %>% 
  left_join(., regression_results_urbanicity_difference, by = c("measure_change_date", "analysis", "p_unstratified", "coef_unstratified"))

rm(regression_results_unstratified)
rm(regression_results_age_infectee)
rm(regression_results_age_infector)
rm(regression_results_urbanicity_infectee)
rm(regression_results_urbanicity_infector)
rm(regression_results_urbanicity_difference)

end_time <- Sys.time()
time_taken <- as.numeric(difftime(end_time, start_time, units = "mins")) %>% round(digits = 1)

message(paste0("Script 5/5 performing the regression analyses has finished in: ", time_taken, " minutes."))
rm(end_time) 
rm(start_time)
rm(time_taken)

ifelse(parameters$data_source == "original",
       write_csv2(regression_results, "./manuscript/tables/tables_copies/regression_results_stratified.csv"),
       write_csv2(regression_results, "./manuscript/tables/tables_copies/regression_results_stratified_randomized.csv"))

