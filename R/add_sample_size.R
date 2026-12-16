################################################################################

## Computing the sample sizes for each set of parameters. That is, the number of transmission pairs
## with the appropriate setting (visit/work) and within period_start_date and period_end_date.

################################################################################

add_sample_size <- function(sets_of_parameters, 
                            tp_vis) {
  
  # Step 1: select needed columns and remove duplicate rows for faster computation. 
  #         Then compute the number of transmission pairs per setting and period.
  sets_of_parameters_restricted <- sets_of_parameters %>% 
    select(period_end_date, period_start_date, measure_change_date) %>% 
    distinct() %>% 
    # computing the number of transmission pairs in the period BEFORE measure change
    mutate(n_tp_before_list = purrr::pmap(
      list(period_start_date, measure_change_date - 1),
      compute_number_of_transmission_pairs,
      transmission_pairs = tp_vis
    )) %>% 
    unnest_wider(n_tp_before_list, names_sep = "_") %>% 
    rename_with(~ c("n_tp_before", 
                    "n_tp_before_age_infectee_0_17", "n_tp_before_age_infectee_18_34", "n_tp_before_age_infectee_35_59", "n_tp_before_age_infectee_60_inf",
                    "n_tp_before_age_infector_0_17", "n_tp_before_age_infector_18_34", "n_tp_before_age_infector_35_59", "n_tp_before_age_infector_60_inf",
                    "n_tp_before_urb_infectee_3_5", "n_tp_before_urb_infectee_1_2",
                    "n_tp_before_urb_infector_3_5", "n_tp_before_urb_infector_1_2",
                    "n_tp_before_urb_absdiff_1_4", "n_tp_before_urb_absdiff_0"
                    ), 
                .cols = starts_with("n_tp_before_")) %>% 
    # computing the number of transmission pairs  in the period AFTER measure change
    mutate(n_tp_after_list = purrr::pmap(
      list(measure_change_date, period_end_date),
      compute_number_of_transmission_pairs,
      transmission_pairs = tp_vis
    )) %>% 
    unnest_wider(n_tp_after_list, names_sep = "_") %>% 
    rename_with(~ c("n_tp_after", 
                    "n_tp_after_age_infectee_0_17", "n_tp_after_age_infectee_18_34", "n_tp_after_age_infectee_35_59", "n_tp_after_age_infectee_60_inf",
                    "n_tp_after_age_infector_0_17", "n_tp_after_age_infector_18_34", "n_tp_after_age_infector_35_59", "n_tp_after_age_infector_60_inf",
                    "n_tp_after_urb_infectee_3_5", "n_tp_after_urb_infectee_1_2",
                    "n_tp_after_urb_infector_3_5", "n_tp_after_urb_infector_1_2",
                    "n_tp_after_urb_absdiff_1_4", "n_tp_after_urb_absdiff_0"
    ), 
    .cols = starts_with("n_tp_after_")) %>% 
    mutate(n_tp_tot = n_tp_after + n_tp_before)
    
  
  # Step 2: Merge the number of transmission pairs in the restricted set, back into sets_of_parameters.  
  sets_of_parameters <- left_join(
    sets_of_parameters, 
    sets_of_parameters_restricted, 
    by = c(
      "period_end_date",
      "period_start_date",
      "measure_change_date"
    )
  )
  
  return(sets_of_parameters)
}



