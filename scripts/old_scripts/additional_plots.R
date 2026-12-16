######## Transmission pairs and covid cases over time

# number of transmission pairs over time
plot_number_of_transmission_pairs(
  tp %>% 
    filter(infectee_testpos >= as.Date("2021-06-01")) %>% 
    filter(infectee_testpos <= as.Date("2021-07-01")),
  parameters, 
  byweek = FALSE) %>% 
  save_plot("number_of_transmission_pairs", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

# number of transmission pairs and covid cases over time
plot_number_of_infections_and_transmission_pairs(tp, covid, parameters, byweek = FALSE) %>% 
  save_plot("number_of_covid_cases_and_transmission_pairs_absolute", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

# fraction of transmission pairs relative to the total number of covid cases
plot_number_of_transmission_pairs_relative(tp, covid, parameters, byweek = FALSE) %>% 
  save_plot("number_of_covid_cases_and_transmission_pairs_relative", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

# Number of transmission pairs by setting over time, absolute and relative
plot_setting_over_time(tp %>% 
                         filter(infectee_testpos >= as.Date("2020-09-01")) %>% 
                         filter(infectee_testpos <= as.Date("2021-07-01")), 
                       parameters, 
                       abs_rel = "abs") +
  ylim(0, 400) %>% 
  save_plot("number_of_transmission_pairs_per_setting_absolute_after_setting_change", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

plot_number_of_transmission_pairs_per_setting(tp %>% 
  filter(infectee_testpos <= as.Date("2020-08-10")))

######## Indices over time ############

# Oxford Stringency index over time 
plot_oxford_stringency_index(oxford_stringency, parameters) %>% 
  save_plot("oxford_stringency_index_over_time", 
            path = parameters$dir_output_plots,
            extension = "png", 
            do_not_save = TRUE)

# Normalcy index over time 
plot_normalcy_index(normalcy_index, parameters) %>% 
  save_plot("normalcy_index_over_time", 
            path = parameters$dir_output_plots, 
            extension = "png",
            do_not_save = TRUE)

# Reproduction number over time
plot_reproduction_number(
  reproduction_number %>% 
    filter(date >= as.Date("2020-08-01")) %>% 
    filter(date <= as.Date("2021-05-31"))
    ) %>%   
  save_plot("reproduction_number_over_time_short", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            dpi = 500,
            do_not_save = TRUE)


######## Distance over time #########

# Daily mean distance with 7 day mean
plot_distance_mean(
            tp %>% 
              filter(infectee_testpos >= as.Date("2020-08-01")) %>% 
              filter(infectee_testpos <= as.Date("2021-06-30")), 
            mean_type = "mean") %>%
  save_plot("distance_mean_short", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

# Contributions to the 7 day rolling mean
plot_distance_mean_contributions(
            tp %>%
              filter(infectee_testpos >= as.Date("2020-08-01")) %>% 
              filter(infectee_testpos <= as.Date("2021-07-01")), # %>% 
             # filter(infectee_setting == "Work"),
            thresholds = c(1, 2.5, 10, 25, 50), 
            rm = 7, 
            mean_type = "mean") %>%
  save_plot("distance_rmsd_contributions", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

# Number of transmission pairs by distance bracket
plot_number_of_transmission_pairs_by_distance_range(
  tp %>%
    filter(infectee_testpos >= as.Date("2020-08-01")) %>% 
    filter(infectee_testpos <= as.Date("2021-07-01")), 
  thresholds = c(1, 2.5, 10, 25, 50), 
  rm = 7) %>%
  save_plot("number_of_transmission_pairs_by_distance_range", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)





# Monthly boxplots over the distance  
plot_distance_boxplots(tp, parameters) %>% 
  save_plot("distance_boxplots", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

# Plot the ratio between number of tp long distances to all tp
plot_number_of_long_distances(
            tp %>% 
              filter(infectee_testpos >= as.Date("2020-09-01")) %>% 
              filter(infectee_testpos <= as.Date("2021-06-30")) %>% 
              filter(infectee_setting == "Work"),
            thresholds = c(5,10,20,40),
            rm = 7)


######## Distance distribution #########

## Statistics (no plot, just function call)
compute_tp_distance_statistics(tp, covid)

## Barplot with distance_zero, i.e., two bars with the number of zero and nonzero distances 
plot_histogram_household(tp) %>%
  save_plot("distance_household_barplot", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

## Barplot with distance_zero and setting, i.e., two bars with the number of zero and nonzero distances 
plot_distance_setting_barplot(tp) %>%
  save_plot("setting_distance_barplot", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

## Distribution of distance
plot_distance_histogram(tp, include_means = TRUE) %>%
  save_plot("distance_distribution_histogram", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

######## Nationaal verplaatsings panel #########


plot_nvp_number_of_trips(nvp_trips)

plot_nvp_number_of_trips_change(nvp_trips)

plot_nvp_number_of_trips_change_by_distance_range(nvp_dist_range) %>%
  save_plot("nvp_number_of_trips_change_by_distance_range",
            path = parameters$dir_output_plots, 
            extension = "png", 
            dpi = 500,
            do_not_save = TRUE)

plot_nvp_total_distance(nvp_trips) 

plot_nvp_total_distance_change(
  nvp_trips %>% 
    filter(date >= as.Date("2019-07-29")) %>%     # Use 2019 as that is what you compare to
    filter(date <= as.Date("2021-06-01"))) %>%
  save_plot("nvp_total_distance_change_to_previous_year",
            path = parameters$dir_output_plots, 
            extension = "png", 
            dpi = 500,
            do_not_save = TRUE)





######## Distance distribution fitting #########

## Notes the histogram and summary statistiscs
# Both suggest a strongly skewed distribution with a tail to the right, as expected. 
# We observe a drop-off around 150 km. This is expected given the size of NL.
# Very few occurrences close to zero, because distance between pc6 is used, not distances between addresses.
# Therefore, it would make sense to fit a bi-truncated distribution on the values between 250 meters, and 300 kilometers. 

## Some notes
#  Most neighbouring pc6 areas are 0-150 meter away. 
#  Hence, from ~ 250 meter, pc6 can be a reasonable proxy for the address
#  By fitting a truncated distribution for > 0.25 km, we ignore ~5 procent of the data.
#  Similarly, if we truncate so that distance < 150 km, we ignore ~ 1 procent of the data.

tibble(lower_km = c(0, 0.250, 150), upper_km = c(0.25, 150, 1000)) %>% 
  rowwise() %>% 
  mutate(
    Count_tp = tp %>% 
      filter(distance > lower_km & distance <= upper_km) %>% 
      count() %>% 
      pull(n)
  ) %>% 
  ungroup() %>% 
  mutate(Relative_count = Count_tp / sum(Count_tp))


distance_fits <- compute_distance_fits(tp, lower = 0.25, upper = 150)
distance_fits$exponential %>% summary()
distance_fits$lognormal %>% summary()
distance_fits$gamma %>% summary()
distance_fits$pareto %>% summary()

plot_fits(distance_fits, lower = 0.25, upper = 150)



######## Geodata ###########

plot_nearest_zipcodes <- pc %>% 
  compute_nearest_zipcode() %>% 
  plot_nearest_zipcodes_histogram() 
plot_nearest_zipcodes


netflow_maps <- plot_netflow_map(tp, pc, sf, parameters, region = "corop_plus") %>% 
  plot_netflow_map_grid(., "Transmission between corop plus regions")


con_mat <- generate_region_matrix(tp, pc, parameters, region = "provincie")


######## Heatmaps ###########

## Heatmaps infector agegroup vs infectee agegroups 
plot_heatmap_agegroups(tp) %>% 
  save_plot("heatmap_agegroups", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)

## Heatmaps infector pc5 urbanicity vs infectee pc5 urbanicity
plot_heatmap_urbanicity(tp) %>% 
  save_plot("heatmap_urbanicity", 
            path = parameters$dir_output_plots, 
            extension = "png", 
            do_not_save = TRUE)
