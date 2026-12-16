################################################################################

#' This function checks whether the input list for quantile regression contains all required elements.
#' If any element is missing or the input is not a list, the function raises an error.
#'
#' @param parms_quantile_regression A list containing parameters for quantile regression. 
#'   The list must include the following named elements: 
#'   \itemize{
#'     \item \code{measure_change_date}
#'     \item \code{period_start_date}
#'     \item \code{period_end_date}
#'     \item \code{measure_change_setting}
#'     \item \code{measure_change_type}
#'     \item \code{quantile}
#'     \item \code{model_name}
#'   }
#' @return None. The function is called for its side effect of validating the input.
#'   If validation fails, an error is thrown.

################################################################################

check_parameters_quantile_regression <- function(parms_quantile_regression) {
  
  # Raise an error if parms_quantile_regression is not of class list or if 
  #   it does not contain the necessary elements. 
  
  if (!is.list(parms_quantile_regression) || 
      is.null(parms_quantile_regression$measure_change_date) || 
      is.null(parms_quantile_regression$period_start_date) ||
      is.null(parms_quantile_regression$period_end_date) || 
      is.null(parms_quantile_regression$measure_change_setting) || 
      is.null(parms_quantile_regression$measure_change_type) || 
      is.null(parms_quantile_regression$quantile) || 
      is.null(parms_quantile_regression$model_name)) {
    stop("`parms_quantile_regression` must be a list with elements `day_measure_change`, 
          `day_start_period_before`, `day_end_period_after`, 
         `setting`, `measure_type`, `quantile` and `model_name`.")
  }
}
