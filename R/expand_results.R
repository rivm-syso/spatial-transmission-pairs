expand_results <- function(
    regr_res, 
    parms = list(
      bootstrapping_resamples = 500
      ), 
    name = "") {
  
  # This function takes a tibble with a column of quantile regression first. 
  # It adds three columns by computing the summary of each fit and extracting
  # P value, coefficient and standard error corresponding to the stringency indicator variable.
  regr_res <- regr_res %>% 
    mutate(
      fit_summary = purrr::map(
        regr_res$fit, 
        ~ summary(
            .x, 
            se = "boot",
            R = parms$bootstrapping_resamples, 
            bsmethod = "xy"
          ),
        .progress = TRUE),
      coef  = map_chr(fit_summary, ~ format_coefficients(.x)),
      p     = map_dbl(fit_summary, ~ extract_p_value(.x))
    ) %>% 
    select(measure_change_date, analysis, coef, p) 
  
  names(regr_res) <- c("measure_change_date", "analysis", paste0("coef_", name), paste0("p_", name) )
  
  return(regr_res)
}
