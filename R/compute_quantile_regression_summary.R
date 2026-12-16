################################################################################

#' This function computes regression coefficients, standard errors and p-values based on a 
#' a quantile regression fit from the quantreg::rq function. 
#' 
#' Standard errors and P-values are computed using bootstrapping.
#'
#' The resulting list has names in the format "coef_variable", "se_variable", and "p_val_variable",
#' corresponding to the coefficient, standard error, and p-value for each predictor.
#'
#' @param parms A list containing a named element \code{bootstrapping_resamples} indicating the number of bootstrap resamples.
#' @param rq_fit An object returned by \code{quantreg::rq()} representing the fitted quantile regression model.
#'
#' @return A named list of coefficients, standard errors, and p-values for each predictor (excluding the intercept).

################################################################################

compute_quantile_regression_summary <- function(
    rq_fit,
    parms = list(
      bootstrapping_resamples = 100
    )
  ) {
  
  # Step 1. Compute summary of the fit with bootstrapped standard errors, p-values and corresponding coefficients. 
  #         Takes relatively long.
  summary_fit <- summary(rq_fit, se = "boot", R = parms$bootstrapping_resamples) 
  
  # Step 2. Extract the coefficients table from the fit. 
  coefficients_table <- summary_fit$coefficients
  
  # Step 3: Remove the intercept row. Keep coefficients, standard errors and p-values colunms. Remove the t value column.
  coefficients_table_restricted <- coefficients_table[rownames(coefficients_table) != "(Intercept)", c("Value", "Std. Error", "Pr(>|t|)")]
  
  # Step 5: Rename columns
  colnames(coefficients_table_restricted) <- c("coef", "se", "p_val")
  
  # Step 6: Convert the table to a named list with names as: row_column.,
  names_list <- setNames(
    as.list(as.vector(t(coefficients_table_restricted))),
    as.vector(outer(colnames(coefficients_table_restricted), rownames(coefficients_table_restricted), paste, sep = "_"))
  )
  
  return(names_list)
}



