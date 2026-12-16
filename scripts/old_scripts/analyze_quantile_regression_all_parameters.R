## In this analysis script, we do the following. 
#    1. Creating a set of relevant parameters (models, quantiles, measure changes etc.)
#    2. We fit models for each relevant measure change of household visits
#    3. Perform a model selection based on (combined) AIC scores.
#    4. Perform bootstrapping to compute significance of all parameters in this 'best' model.

# 1-3. Stored version:
regression_results_AIC <- get_quantile_regression_results(parameters)

# 1. Select the main set of parameters for quantile regression
parameters_regression_short <- parameters_regression %>%
  # We select only measure related to household visits.
  filter(measure_change_setting == "Visit") %>% 
  # We take tau = 0.85 as a base value.
  filter(quantile == 0.85) %>% 
  # We consider only the measure changes where we have sufficient transmission pairs to perform a model fit.
  filter(isTRUE(sufficient_data_before)) %>% 
  filter(isTRUE(sufficient_data_after)) %>% 
  # Considering a period length of 14. More precisely, one period should be precisely 14, and the other should be at least 14.
  filter((period_length_before == 14 & period_length_after <= 14) |  
           (period_length_before <= 14 & period_length_after == 14) |
           (period_length_before == 9 & period_length_after == 3)) %>%   
  # It turns out that before this data, there is not enough data for almost all models. So we omit these measure changes from analysis
  filter(measure_change_date > as.Date("2020-08-19")) %>% 
  filter(model_number == 75)


# 2. Perform quantile regression for the sets of parameters. Take ~30 minutes
regression_results <- parameters_regression_short %>% 
  # Add a column with a fit.  
  add_quantile_regression_fit(tp, .) 

# 3. Add AIC related columns in order to perform model selection
regression_results_AIC <- regression_results %>% 
  add_quantile_regression_AIC()

# 4. Based on model selection analysis below, we select model number 75
regression_results_best_model <- regression_results_AIC %>% 
  add_quantile_regression_summary(parameters, .)
  

# 5. Adding columns for printing results in a flextable. For each variable a column with coef (s.e.)
regression_results_best_model <- regression_results_best_model %>% 
  mutate(measure_change_number = seq(1,9, by = 1)) %>% 
  mutate(group     = sprintf("%.2f (%.2f)", coefficients_group, se_group)) %>%
  mutate(infee_age18 = sprintf("%.2f (%.2f)", `coefficients_infectee_age_group[18,60)`, `se_infectee_age_group[18,60)`)) %>%
  mutate(infor_age18 = sprintf("%.2f (%.2f)", `coefficients_infector_age_group[18,60)`, `se_infector_age_group[18,60)`)) %>%
  mutate(infee_age60 = sprintf("%.2f (%.2f)", `coefficients_infectee_age_group[60,Inf]`, `se_infectee_age_group[60,Inf]`)) %>%
  mutate(infor_age60 = sprintf("%.2f (%.2f)", `coefficients_infector_age_group[60,Inf]`, `se_infector_age_group[60,Inf]`)) %>%
  mutate(infee_age18_infor_age18 = sprintf("%.2f (%.2f)", `coefficients_infectee_age_group[18,60):infector_age_group[18,60)`, `se_infectee_age_group[18,60):infector_age_group[18,60)`)) %>%
  mutate(infee_age60_infor_age18 = sprintf("%.2f (%.2f)", `coefficients_infectee_age_group[60,Inf]:infector_age_group[18,60)`, `se_infectee_age_group[60,Inf]:infector_age_group[18,60)`)) %>%
  mutate(infee_age18_infor_age60 = sprintf("%.2f (%.2f)", `coefficients_infectee_age_group[18,60):infector_age_group[60,Inf]`, `se_infectee_age_group[18,60):infector_age_group[60,Inf]`)) %>%
  mutate(infee_age60_infor_age60 = sprintf("%.2f (%.2f)", `coefficients_infectee_age_group[60,Inf]:infector_age_group[60,Inf]`, `se_infectee_age_group[60,Inf]:infector_age_group[60,Inf]`)) %>%
  mutate(infee_urb = sprintf("%.2f (%.2f)", coefficients_infectee_pc5_urbanicity, se_infectee_pc5_urbanicity)) %>%
  mutate(abs_urb   = sprintf("%.2f (%.2f)", coefficients_urbanicity_absdiff_pc5, se_urbanicity_absdiff_pc5)) %>%
  mutate(infee_abs_urb = sprintf("%.2f (%.2f)", `coefficients_infectee_pc5_urbanicity:urbanicity_absdiff_pc5`, `se_infectee_pc5_urbanicity:urbanicity_absdiff_pc5`)) %>%
  mutate(n_covid   = sprintf("%.2f (%.2f)", coefficients_n_covid_public_diff_7d_mean_norm, se_n_covid_public_diff_7d_mean_norm))


## 6. Save the results (first remove some unneccesary colums)

regression_results_best_model %>% 
  select(-fit) %>% 
  readr::write_csv(., file.path(parameters$dir_output_data, "regression_results_best_model.csv"))



#### Analysis for model selection

## 3a. Print ranking of the models based on AIC combined over all measure changes. Model 75 is best:
#      distance ~ group + infectee_age_group * infector_age_group + infectee_pc5_urbanicity * urbanicity_absdiff_pc5 + n_covid_public_diff_7d_mean_norm
regression_results_AIC %>% 
  select(model_number, model_name, AIC_rank_combined) %>% 
  distinct() %>% 
  arrange(model_name) %>% 
  print(n = 90)





## 3b. Plot of the consistency of model performance. 
regression_results_AIC$highlight <- ifelse(
  regression_results_AIC$model_number == 75, "1st best",
  ifelse(regression_results_AIC$model_number == 35, "2nd best",
         ifelse(regression_results_AIC$model_number == 74, "3rd best",
                ifelse(regression_results_AIC$model_number == 34, "4th best", "Other")
         )
  )
)
ranking_plot <- regression_results_AIC %>% 
ggplot(aes(x = factor(measure_change_date), 
           y = AIC_rank,
           group = model_number,
           color = highlight)) +
  geom_line(alpha = 1, 
            linewidth = 0.25, 
            show.legend = TRUE) +
  theme_minimal() +
  labs(
    x = "Date of measure change",
    y = "Model Rank (AIC, lower is better)",
    title = "Model AIC Ranking Over Time",
    color = "Model"
  ) +
  scale_y_continuous(
    breaks = seq(0, 90, by = 10)
  ) +
  scale_color_manual(
    values = c(
      "1st best" = "green",
      "2nd best" = "orange",
      "3rd best" = "purple",
      "4th best" = "red",
      "Other" = "blue"
    )
  )

ranking_plot %>% save_plot("qr_model_ranking", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = FALSE)



## 3C. Model performance (combined rank AIC) in relation to the number of parameters of the model. 
#      The shift around rank 55 is due to the 'urbanicity_absdiff_pc5' term. Inclusion thereof strongly improves model fits. 
  
model_size_plot <- regression_results_AIC %>% 
  select(model_number, model_name, model_size, measure_change_date, AIC, AIC_combined, AIC_rank, AIC_rank_combined) %>% 
#  arrange(desc(AIC_combined)) %>%
#  filter(measure_change_date == "2020-09-29" %>% as.Date()) %>% 
  ggplot(aes(x = AIC_rank_combined, y = model_size)) +
    geom_point() +
  scale_y_continuous(
    breaks = seq(0, 15, by = 1)
  ) +   
  scale_x_continuous(
    breaks = seq(0, 90, by = 10)
  ) +
  xlab("Model rank based on combined AIC") +
  ylab("Model size") +
  theme_minimal()
  
model_size_plot %>% save_plot("qr_model_sizes_plot", 
                          path = parameters$dir_output_plots, 
                          extension = "png", 
                          do_not_save = TRUE)

