################################################################################

#'  #### Script for creating figures (Part 4/5 of main script) ####
#'  
#'  ## Prior scripts need to be ran before running this script.
#'     
#'  ## Creating five figures and saving the results in the "manuscript/figures/figures_copies" directory.
#'   1. \code{plt_timeseries_data_inclusion}. Time series plot of the data inclusion 
#'      periods for each of the control measure changes.
#'   2. \code{plt_timeseries_ncovid}. Time series of the number of COVID-19 cases 
#'      in the Netherlands, and the seven-day rolling mean.
#'   3. \code{plt_timeseries_distance_quantiles_absolute}. Time series of the 
#'      (seven day rolling mean of the) daily transmission distance quantiles.
#'   4. \code{plt_timeseries_distance_quantiles_change}. Time series of the change in 
#'      (seven day rolling mean of the) daily transmission distance quantiles 
#'      compared to the mean of the respective quantile over the entire period.
#'   5. \code{plt_combined_timeseries} A plot of the prior four plots stacked vertically.
#'   6. \code{plt_combined_urbanicity_matrices} A plot on urbanicity matrices
#'   7. \code{plt_adherence_support} Time series of adherence and support for NPI on household visits

################################################################################

## Report on what is being done by this script ##
message("Running script 4/5 of main analysis: Create timeseries plots, and save the results in './manuscript/figures/figures_copies'.")


## Plot 1. Data inclusion periods for each of the control measure changes. (if not yet created)
if (!exists("plt_timeseries_data_inclusion")) {
  plt_timeseries_NPI_changes <- plot_NPI_changes(
    control_measures_visit,
    parameters
  ) %>% 
    save_plot(
      ## The function save_plot acts as a wrapper for ggsave, and also returns the original plot.
      plt = .,
      plot_name = "timeseries_NPI_changes",
      path = parameters$figure_path,
      extension = parameters$figure_extension,
      dpi = parameters$figure_dpi,
      width = 7,
      height = 3 
    )
}

## Plot 2. Time series of the number of COVID-19 cases in the Netherlands, and the seven-day rolling mean. (if not yet created)
if (!exists("plt_timeseries_ncovid")) {
  plt_timeseries_ncovid <- plot_number_of_covid_cases(
    timeseries, 
    parameters
  ) %>% 
    save_plot(
      plt = .,
      plot_name = "timeseries_number_of_covid19_cases",
      path = parameters$figure_path,
      extension = parameters$figure_extension,
      dpi = parameters$figure_dpi, 
      width = 7,
      height = 3   
    )
}
## Plot 3. Time series of the (seven day rolling mean of the) daily transmission distance quantiles.
plt_timeseries_distance_quantiles_absolute <- plot_transmission_distance_quantiles_absolute(
  timeseries, 
  parameters
) %>% 
  save_plot(
    plt = .,
    plot_name = ifelse(parameters$data_source == "original",
                       "timeseries_distance_quantiles_absolute",
                       "timeseries_distance_quantiles_absolute_randomized"),
    path = parameters$figure_path,
    extension = parameters$figure_extension,
    dpi = parameters$figure_dpi,
    width = 7,
    height = 3 
  )

## Plot 4. Time series of the change in (seven day rolling mean of the) daily transmission
#          distance quantiles compared to the mean of the respective quantile over the entire period.
plt_timeseries_distance_quantiles_change <- plot_transmission_distance_quantiles_change(
  timeseries, 
  parameters
) %>% 
  save_plot(
    plt = .,
    plot_name = ifelse(parameters$data_source == "original",
                       "timeseries_distance_quantiles_change",
                       "timeseries_distance_quantiles_change_randomized"),
    path = parameters$figure_path,
    extension = parameters$figure_extension,
    dpi = parameters$figure_dpi,
    width = 7,
    height = 3 
  )

# Plot 5: The prior four time series plots stacked vertically. 
plt_combined_timeseries <- combine_plots_time_series(
  plt_1 = plt_timeseries_ncovid, 
  plt_2 = plt_timeseries_NPI_changes,
  plt_3 = plt_timeseries_distance_quantiles_absolute,
  plt_4 = plt_timeseries_distance_quantiles_change,
  title = "Time series data"
) %>% 
  save_plot(
    plt = .,
    plot_name = ifelse(parameters$data_source == "original",
                       "combined_timeseries_plots",
                       "combined_timeseries_plots_randomized"),
    path = parameters$figure_path,
    extension = parameters$figure_extension,
    dpi = 750,
    width = 7,
    height = 7          
  )


# Plot 6: A combined plot of six urbanicity matrices

plt_combined_urbanicity_matrices <- combine_plots_urbanicity_matrices(
  tp_visit
) %>% 
  save_plot(
    plt = .,
    plot_name = ifelse(parameters$data_source == "original",
                       "combined_urbanicity_matrices",
                       "combined_urbanicity_matrices_randomized"),
    path = parameters$figure_path,
    extension = parameters$figure_extension,
    dpi = 750,
    width = 9.7,
    height = 7          
  )

# Plot 7: Adherence to NPIs regarding household visits. 
plt_adherence_support <- plot_behavior_over_time(
  behavior = behavior, 
  parms = parameters
) %>%   
  save_plot(
    plt = .,
    plot_name = "timeseries_adherence_support",
    path = parameters$figure_path,
    extension = parameters$figure_extension,
    dpi = 750,
    width = 8,
    height = 3          
)

message("Script 4/5 has been completed.")



