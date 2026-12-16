###########################################################################

#' This function computes the number of transmission pairs in a given period
#' Input is a tibble `transmission_pairs`, and input values `start_date` and `end_date`.
#  Output is a of class vector.

###########################################################################

compute_number_of_transmission_pairs <- function(transmission_pairs,
                                         start_date = as.Date("2020-09-01"), 
                                         end_date   = as.Date("2021-05-31")
                                         ) {
  # filter the data based on input
  transmission_pairs_shortened <- transmission_pairs %>%
    filter(!is.na(infectee_pc5_urbanicity)) %>% 
    filter(!is.na(infector_pc5_urbanicity)) %>% 
    filter(!is.na(infectee_age_group)) %>% 
    filter(!is.na(infector_age_group)) %>% 
    filter(
      infector_SO_estim >= start_date,
      infector_SO_estim <= end_date
    ) 
  
  n_tp_total <- transmission_pairs_shortened %>% 
    nrow(.)

  # Counting the number of tp per age group  
  n_tp_age_infectee <- transmission_pairs_shortened %>%
    count(infectee_age_group) %>% 
    pull(n)
  
  n_tp_age_infector <- transmission_pairs_shortened %>%
    count(infector_age_group) %>% 
    pull(n)
  
  # Counting the number of tp with urbanicity level 1-2 or 3-5
  n_tp_urb_infectee <- transmission_pairs_shortened %>%
    count(infectee_pc5_urbanicity, name = "n") %>% 
    mutate(urbanicity = c("urban", "urban", "rural", "rural", "rural")) %>% 
    group_by(urbanicity) %>% 
    summarise(n_combined = sum(n)) %>% 
    pull(n_combined)
  
  n_tp_urb_infector <- transmission_pairs_shortened %>%
    count(infector_pc5_urbanicity, name = "n") %>% 
    mutate(urbanicity = c("urban", "urban", "rural", "rural", "rural")) %>% 
    group_by(urbanicity) %>% 
    summarise(n_combined = sum(n)) %>% 
    pull(n_combined)
  
  # Counting the number of tp with absdiff =0 and >0
  n_tp_absdiff_urb <- transmission_pairs_shortened %>%
    count(urbanicity_absdiff_pc5, name = "n") %>% 
    mutate(urbanicity = c("equal", "different", "different", "different", "different")) %>% 
    group_by(urbanicity) %>% 
    summarise(n_combined = sum(n)) %>% 
    pull(n_combined)
  
  return(c(n_tp_total, n_tp_age_infectee, n_tp_age_infector, n_tp_urb_infectee, n_tp_urb_infector, n_tp_absdiff_urb) %>% as.list())

}
