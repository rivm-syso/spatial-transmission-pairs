################################################################################

#' #### Script for Loading global parameters and raw data of control measures, time series 
#' of COVID-19 cases and transmission pairs. (Part 2/5 of main script) ####
#'
#' ## Prior scripts need to be ran before running this script.
#' 
#'   1. \code{parameters}. List of global parameters.  
#'   2. \code{control_measures_visit}. Date of the implementation of the measure change, 
#'       measure change type (i.e., relaxing / tightening), description etc. 
#'       of the control measure changes regarding household visits. 
#'   3. \code{timeseries}. Daily time series of the number of COVID-19 cases 
#'       in the Netherlands, its difference and their seven-day rolling means
#'   4. \code{tp_visit}. Transmission pairs with a household visit setting, 
#'       estimated date of transmission, distance, as well as the age and urbanicity 
#'       of the infectee and infector.
#'   5. \code{behavior}. Survey data on adherence to NPIs on household visits. 

################################################################################

## Report on what is being done by this script ##
message("Running script 2/5 of main analysis: Loading global parameters and raw data of control measures, time series of COVID-19 cases and transmission pairs.")


# 1. Get global parameters from yml file, and check and update parameters.
#    1a. Set class of dates from characters to date.
#    1b. Check validity of the input `data_source` (original / randomized) for the transmission pairs, 
#    1c. Update the data directories that need to be used accordingly.

if (!exists("parameters")) {
  parameters <- get_global_parameters(
    parms_file = "./configs/parameters.yml"
  ) %>% 
    update_global_parameters()
} 

# 2. Get information about NPI changes on household visits
if (!exists("control_measures_visit")) {
  control_measures_visit <- get_control_measures(
    data_directory = "./data/control_measures.csv",
    parms = parameters
  )
}

# 3. Get time series data on daily numbers of COVID-19 cases and derived time series. 
if (!exists("timeseries")) {
  timeseries <- get_timeseries_covid19_cases(
    parms = parameters
  )
}

# 4. Get transmission pairs regarding household visits
if (!exists("tp_visit")) {
  tp_visit <- get_transmission_pairs(
    parms = parameters)
}

# 5. Get behavior data on adherence to NPIs on household visits
if (!exists("behavior")) {
  behavior <- get_behavior_data(
    parms = parameters)
}


message("The parameters and data that are currently loaded, use ", parameters$data_source %>% toupper(), " transmission pair data.")

message("Script 2/5 has been completed.")
