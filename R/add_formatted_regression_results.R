################################################################################

#' This function formats the coefficient and standard errors into character strings 
#' which can be presented in the table in the manuscript. 
#'
#' For each variable in the regression model, this function constructs an additional column that contains
#' the coefficient followed by its standard error in brackets (e.g., "1.23 (0.45)"). 
#' This facilitates easy presentation of regression results in a tabular format.
#' 
#' The function is hard-coded, and should be adapted for other models or parameters.
#'
#' @param regr_res_best_model A data frame containing regression coefficients and standard errors, with 
#'   columns named according to the variables in the model (e.g., \code{coefficients_group}, \code{se_group}, etc.).
#'
#' @return A data frame identical to \code{regr_res_best_model}, but with additional columns for each 
#'   variable, containing a formatted string with the coefficient and standard error.

################################################################################

add_formatted_regression_results <- function(
    regr_res_best_model
  ) {

  # For each variable in the model, an additional column is constructed with the coefficient followed by the standard error in brackets
  regr_res_best_model <- regr_res_best_model %>% 
    mutate(group       = sprintf("%.2f (%.2f)", coef_group, se_group)) %>%
    mutate(infee_age18 = sprintf("%.2f (%.2f)", `coef_infectee_age_group[18,60)`, `se_infectee_age_group[18,60)`)) %>%
    mutate(infor_age18 = sprintf("%.2f (%.2f)", `coef_infector_age_group[18,60)`, `se_infector_age_group[18,60)`)) %>%
    mutate(infee_age60 = sprintf("%.2f (%.2f)", `coef_infectee_age_group[60,inf)`, `se_infectee_age_group[60,inf)`)) %>%
    mutate(infor_age60 = sprintf("%.2f (%.2f)", `coef_infector_age_group[60,inf)`, `se_infector_age_group[60,inf)`)) %>%
    mutate(infee_age18_infor_age18 = sprintf("%.2f (%.2f)", `coef_infectee_age_group[18,60):infector_age_group[18,60)`, `se_infectee_age_group[18,60):infector_age_group[18,60)`)) %>%
    mutate(infee_age60_infor_age18 = sprintf("%.2f (%.2f)", `coef_infectee_age_group[60,inf):infector_age_group[18,60)`, `se_infectee_age_group[60,inf):infector_age_group[18,60)`)) %>%
    mutate(infee_age18_infor_age60 = sprintf("%.2f (%.2f)", `coef_infectee_age_group[18,60):infector_age_group[60,inf)`, `se_infectee_age_group[18,60):infector_age_group[60,inf)`)) %>%
    mutate(infee_age60_infor_age60 = sprintf("%.2f (%.2f)", `coef_infectee_age_group[60,inf):infector_age_group[60,inf)`, `se_infectee_age_group[60,inf):infector_age_group[60,inf)`)) %>%
    mutate(infee_urb = sprintf("%.2f (%.2f)", coef_infectee_pc5_urbanicity, se_infectee_pc5_urbanicity)) %>%
    mutate(abs_urb   = sprintf("%.2f (%.2f)", coef_urbanicity_absdiff_pc5, se_urbanicity_absdiff_pc5)) %>%
    mutate(infee_abs_urb = sprintf("%.2f (%.2f)", `coef_infectee_pc5_urbanicity:urbanicity_absdiff_pc5`, `se_infectee_pc5_urbanicity:urbanicity_absdiff_pc5`)) %>%
    mutate(n_covid   = sprintf("%.2f (%.2f)", coef_n_covid_diff_7d_mean_resc, se_n_covid_diff_7d_mean_resc))

  return(regr_res_best_model)
}
