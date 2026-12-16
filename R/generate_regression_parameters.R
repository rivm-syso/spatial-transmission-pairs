################################################################################

#' Generate Parameter Sets for Quantile Regression
#'
#' Constructs a tibble of all parameter combinations required for running quantile regression analyses (main and sensitivity).
#' Each row in the resulting tibble represents a unique combination of measure change, period length, quantile, and regression model.
#' Each row is enriched with additional information about:
#'   - Model: model_size, model_number, model_name
#'   - Control measure: date, type, setting,
#'   - quantile regression: quantile, alpha
#'   - period length: start_date, end_date, etc. 
#'   - analysis: main, sensitivity_quantiles_..., sensitivity_period_lengths_...
#'
#' The function ensures that the specified periods before and after a measure change do not overlap with other changes of the same setting (visit / work / ...), and adjusts period lengths if necessary.
#'
#' @param parms A named list containing:
#'   \itemize{
#'     \item{\code{measure_change_date}}{ Vector of dates when measures changed.}
#'     \item{\code{measure_change_type}}{ Vector of character strings indicating type of change (e.g., "Tightening", "Relaxation").}
#'     \item{\code{measure_change_setting}}{ Vector of character strings indicating the setting of each measure (e.g., "visit", "work").}
#'     \item{\code{period_lengths}}{ Numeric vector of possible period lengths (in days) before/after each measure change.}
#'     \item{\code{quantiles}}{ Numeric vector of quantiles to consider in regression (e.g., 0.25, 0.5, 0.75).}
#'     \item{\code{alpha}}{ Numeric value indicating the significance level (e.g., 0.05).}
#'   }
#'
#' @return
#' A tibble where each row corresponds to a unique parameter set for quantile regression, with columns including:
#'   \itemize{
#'     \item{\code{measure_change_date}}{ Date of measure change.}
#'     \item{\code{measure_change_type}}{ Type of measure change (e.g., "Tightening", "Relaxation").}
#'     \item{\code{measure_change_setting}}{ Setting of the measure change.}
#'     \item{\code{period_length_before}}{ Numer of days in the period before the measure change, adjusted for overlaps.}
#'     \item{\code{period_length_after}}{ Numer of days in the period after the measure change, adjusted for overlaps.}
#'     \item{\code{quantile}}{ The quantile for regression.}
#'     \item{\code{model_number}}{ Index of the regression model.}
#'     \item{\code{model}}{ The quantile regression model object.}
#'     \item{\code{model_string}}{ String representation of the model.}
#'     \item{\code{alpha}}{ The significance level.}
#'     \item{\code{period_before_start_date}}{ Start date of the period before the measure change.}
#'     \item{\code{period_after_end_date}}{ End date of the period after the measure change.}
#'   }
#'
#' @details
#' This function joins relevant metadata from \code{compute_measure_change_information()} to enrich each parameter set.
#'
#' @seealso \code{\link{compute_measure_change_information}}

################################################################################

generate_regression_parameters <- function(
    control_meas = control_measures_visit,
    tp_vis       = tp_visit,
    parms = parameters
  ) {
  
  ## Step 1. We create the sets of parameters for which the main analysis, and two sensitivity analyses need to be carried out. 
  
  ## Step 1a. Main analysis
  #          This set consists of all combinations of measure changes. 
  #          Moreover, it takes the quantile and period_length for the main analysis
  
  sets_of_parms_main <- expand.grid(
    # Expand.grid makes a grid of all possible combinations of the input vectors. 
    measure_change_number = control_meas$measure_change_number,
    quantile              = parms$quantile_main,
    period_length         = parms$period_length_main,
    analysis              = "main",
    stringsAsFactors      = FALSE
  ) %>% 
    as_tibble() 
  
  ## Step 1b. Sensitivity analysis with the quantiles
  #          This set consists of all combinations of measure changes and quantiles. 
  #          Moreover, it takes the period_length of the main analysis

  sets_of_parms_sens_1 <- expand.grid(
    measure_change_number = control_meas$measure_change_number,
    quantile              = parms$quantiles_sens,
    period_length         = parms$period_length_main,
    stringsAsFactors      = FALSE
    ) %>% 
    as_tibble() %>% 
    # Adding the analysis name
    mutate(analysis = paste0("sensitivity_quantiles_", as.character(quantile*100)))
  
  ## Step 1c. Sensitivity analysis with the period lengths
  #          This set consists of all combinations of measure changes and period lengths. 
  #          Moreover, it takes the quantile of the main analysis
  sets_of_parms_sens_2 <- expand.grid(
    measure_change_number = control_meas$measure_change_number,
    quantile              = parms$quantile_main,
    period_length         = parms$period_lengths_sens,
    stringsAsFactors      = FALSE
    ) %>% 
    as_tibble() %>% 
    # Adding the analysis name
    mutate(analysis = paste0("sensitivity_period_lengths_", as.character(period_length)))
  
  
  ## Step 2: bind the three tibbles into one tibble.
  sets_of_parameters <- rbind(
    sets_of_parms_main,
    sets_of_parms_sens_1,
    sets_of_parms_sens_2
  )
  
  ## Step 3. Adding additional information to each set of parameters
  sets_of_parameters <- sets_of_parameters %>% 
  #  step 3a. For each measure change, add its measure_change_type (tightening/relaxing), 
  #           measure_change_setting (visit/work/...), measure_change_date (date of implementation), 
  #           and days until/since the next/previous measure change of the same setting, respectively.
    left_join(.,
      control_meas %>% 
        select(starts_with("measure"), starts_with("days")),
      by = "measure_change_number"
    ) %>%
  # Step 3b. Add model_name, model_size, and model_number.
    mutate(
      model_name = "distance ~ stringency_indicator",
      model_number = 1,              # Can be changed if we include more than one model (e.g., with covariates)
      model_size = 2
    ) %>% 
  # Step 3c. Add a column with the significance level alpha (equal for each set of parameters)
    mutate(alpha = parms$alpha) %>% 
  # Step 3d. Add columns: 
  #           1. period_length_before. Normally, equal to period_length, but it is shortened if the period overlaps with the previous measure change implementations. 
  #           2. period_length_after. Analogous
  #           3. period_start_date. The date which is period_length_before days before measure_change_date
  #           4. period_end_date. Analogous
    add_period_lengths_and_dates(.) %>% 
  # Step 3e. Add the sample size (i.e., number of transmission pairs) corresponding to the measure_change_setting and periods.
    add_sample_size(., tp_vis) %>% 
    mutate(n_tp = n_tp_before + n_tp_after) %>% 
  # Step 3f. Add two boolean columns indicating whether the sample size before and after is sufficient to fit a model.
    add_sufficient_data_boolean(., parms)
  

  ## Step 4. Deselect irrelevant columns, arrange order, ensure uniqueness by row.
  sets_of_parameters <- sets_of_parameters %>%
    arrange(analysis, measure_change_date) %>%
    select(-days_since_previous_change, -days_until_next_change) %>%
    order_columns_alphabetically() %>% 
    distinct()
  
  return(sets_of_parameters)
}


