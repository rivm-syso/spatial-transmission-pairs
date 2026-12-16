################################################################################

#'  #### Script for preprocessing raw data into usable formats with transmission pairs (Part 3/6 of main script) ####
#'  
#'  ## Prior scripts need to be ran before running this script.
#'     
#'  ##  Transforming and merging the raw data sets into three data sets which form the basis of the analysis. 
#'      These three preprocessed data sets are:   
#'   1. \code{timeseries}. Compute the time series of the seven-day rolling mean of the daily transmission
#'       distance quantiles based on \code{tp_visit}, and add the result to existing version of \code{timeseries}.
#'   2. \code{tp_visit}. Add the time series to existing version of \code{tp_visit}. 
#'       More specifically, add time series regarding daily number of COVID-19 cases, 
#'       their seven-day rolling mean, and first differences from \code{timeseries}.
#'   3. \code{parameters_regression}. Create a new data set with the parameters for which
#'       the quantile regression analyses should be carried out. For the main analysis, 
#'       and two sensitivity analysis we consider all relevant combinations of control measures, 
#'       quantiles, period lengths and model formulas. One combination per row. 
#'   4. \code{control_measures_visit}. Add number of transmission pairs per control measure change. 

################################################################################

## Report on what is being done by this script ##
message("Running script 3/5 of main analysis: Preprocessing raw data into three data sets which are used in the analysis.")

## Preform preprocessing with the original transmission pair data ##

# 1. Add the time series of seven-day rolling mean of quantiles of transmission pair distances. 
#    Columns are named qXX_7d_mean where XX denotes the quantile in multiples of 5 percent. 
timeseries <- timeseries %>%
  # Remove columns, if already present, to avoid duplication. 
  select(-starts_with("q")) %>% 
  left_join(., 
            compute_timeseries_distance_quantiles(
              tp_visit, 
              rm = parameters$rolling_mean_width),
            join_by("date")
  )

# 2. Add the number of COVID-19 cases (and derived quantities) to each transmission pair 
#    on the estimated date of symptom onset of the infector.
#    Columns are named n_covid_...
tp_visit <- tp_visit %>%
  # Remove columns, if already present, to avoid duplication.
  select(-starts_with("n_covid")) %>% 
  left_join(., 
            timeseries %>% 
              select("date", starts_with("n_covid")),
            join_by("infector_SO_estim" == "date")
  )

# 3. Create a data set with all the parameters for which the regression analysis should be carried out. 
#    Each row corresponds to a single set of parameters. 
parameters_regression <- generate_regression_parameters(
  control_meas = control_measures_visit,
  tp_vis = tp_visit,
  parms = parameters
)

# 4. Add number of transmission pairs per control measure change
control_measures_visit <- control_measures_visit %>% 
  left_join(., 
            parameters_regression %>% 
              filter(analysis == "main") %>% 
              select(measure_change_date, n_tp, n_tp_before, n_tp_after) %>% 
              distinct(),
            by = "measure_change_date")



message("Script 3/5 has been completed.")
