################################################################################

#' This function computes a quantile regression fit based on the provided input parameters
#' and transmission pairs. The function checks the input parameters, it filters and prepares the data, 
#' and it creates the primary explanatory indicator variable `group` based on measure change. 
#' It fits the specified quantile regression model using the \code{quantreg::rq} function.
#'
#' @param parms_quantile_regression A list containing parameters for the quantile regression. 
#'   Must include the following named elements:
#'   \itemize{
#'     \item \code{measure_change_date}: Date of the measure change.
#'     \item \code{period_start_date}: Start date for analysis period.
#'     \item \code{period_end_date}: End date for analysis period.
#'     \item \code{measure_change_setting}: Setting of the measure change (e.g., "Visit").
#'     \item \code{measure_change_type}: Type of measure change ("Tightening" or "Relaxing").
#'     \item \code{quantile}: Numeric vector of quantiles to fit (e.g., \code{seq(0.1, 0.95, 0.1)}).
#'     \item \code{model_name}: A regression formula (e.g., \code{as.formula("distance ~ group")}).
#'   }
#'   
#' @param transmission_pairs A data.frame or tibble containing transmission pair data with required 
#'   columns, including \code{distance}, \code{infector_SO_estim}, and others used in filtering.
#'   
#' @return A fitted quantile regression object as returned by \code{quantreg::rq}.

################################################################################

compute_quantile_regression_fit <- function(
    parms_quantile_regression = list(
      measure_change_date = as.Date("2020-09-29"),
      period_start_date = as.Date("2020-09-15"),
      period_end_date = as.Date("2020-10-12"),
      measure_change_setting = "Visit",
      measure_change_type = "Tightening",
      quantile = 0.85,
      model_name = as.formula("distance ~ stringency_indicator")
    ),
    transmission_pairs
) {
  
  # Step 1: Raise an error if parms_quantile_regression is not of class list or 
  #         if it does not contain the necessary elements. 
  check_parameters_quantile_regression(parms_quantile_regression)
  
  # Step 2: Filter relevant transmission pairs.
  #   Filter out transmission pairs with NA values for age, urbanicity, distance. 
  #   Remove zero distance transmission pairs 
  #   Use only transmission pairs with an estimated symptom onset in the period around the measure change.
  tp_selection <- transmission_pairs %>% 
    clean_transmission_pairs_for_quantile_regression() %>% 
    filter(infector_SO_estim >= parms_quantile_regression$period_start_date) %>% 
    filter(infector_SO_estim <= parms_quantile_regression$period_end_date)
  
  # Step 3: Add the primary explanatory indicator variable of the quantile regression model.
    # Add 0-1 variable called stringency_indicator. 1 corresponds to the period with tight measures, and 0 with loose measures.
    #   First, divide transmission pairs in two groups 'Before' and 'After', based on their timing with respect to the change in control measures.
    #         Transmission pairs with an estimated infector_SO strictly before measure_change_date go to group 'Before'. 
    #         Pairs with an estimated infector_SO on or after the date of the measure change go to group 'After'.
    #   Second, we map before/after to 0-1. 
    #         For relaxing measures, before -> 1 and after -> 0. 
    #         For tightening measures, before -> 0 and after -> 1.
  tp_selection <- tp_selection %>% 
    mutate(
      stringency_indicator = -1, # initialization
      stringency_indicator = case_when(
        infector_SO_estim <  parms_quantile_regression$measure_change_date & parms_quantile_regression$measure_change_type == "Tightening" ~ 0,
        infector_SO_estim >= parms_quantile_regression$measure_change_date & parms_quantile_regression$measure_change_type == "Tightening" ~ 1,
        infector_SO_estim <  parms_quantile_regression$measure_change_date & parms_quantile_regression$measure_change_type == "Loosening" ~ 1,
        infector_SO_estim >= parms_quantile_regression$measure_change_date & parms_quantile_regression$measure_change_type == "Loosening" ~ 0)
      )
  
  # Step 4. Test if all -1 values have been removed. 
  number_of_below_zeros <- tp_selection %>% 
    count(stringency_indicator) %>% 
    filter(stringency_indicator < 0) %>% 
    nrow()
  
  if (number_of_below_zeros > 0 ) {
    message("Error in assiging stringency indicator in compute_quantile_regression_fit")
  }
  
  # Step 5: Perform quantile regression with the quantreg::rq function.
  #         Temporarily turning off warning: 
  #         "In rq.fit.br(x, y, tau = tau, ...) : Solution may be nonunique."
  old_warning <- getOption("warn")
  options(warn = -1)
  
  quantile_regr_fit <- quantreg::rq(
    formula = as.formula(parms_quantile_regression$model_name), 
    data = tp_selection, 
    tau = parms_quantile_regression$quantile, 
    method = "fn" )
  # Available methods for quantreg::rq :
  # "br" (Barrodale and Roberts Simplex Algorithm), This is a modified version of the classic linear programming simplex algorithm. When to use: Small datasets (\(n\) is small).
  # "fn" (Frisch-Newton Interior Point) Instead of walking along the outside vertices of the dataset like the Simplex method, this uses an interior point method, When to use: Medium to large datasets (e.g., \(5,000 < n < 100,000\)).
  # "pfn" (Preconditioned Frisch-Newton) An extension of the "fn" method that incorporates a preprocessing and down-sampling step. It takes a clever random subsample of the data, computes a preliminary fit, and uses that to drastically reduce the problem size before running the full optimization. When to use: Extremely large datasets (\(n > 100,000\), up to millions of rows), slightly less accurate.
  
  options(warn = old_warning)
  
  return(quantile_regr_fit)

}



