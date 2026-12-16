################################################################################

#' Get transmission pairs data with derived variables
#'
#' Loads and processes transmission pair data, either original or randomized based on data_source in parameters, 
#' updates column types, adds age group labels and group numbers, and computes 
#' urbanicity level differences and other derived variables.
#'
#' @param parameters Set of parameters. 
#'
#' @return A data.frame (tibble) of processed transmission pairs with additional variables.

################################################################################

get_transmission_pairs <- function(
  parms = parameters
) {
  
  # Step 1. Load the transmission pairs
  transmission_pairs <- readr::read_csv(
    parms$data_directory_tp_visit,
    show_col_types = FALSE, 
    progress = TRUE)
  
  # Step 2. Update types of columns, and add derived columns.  
  transmission_pairs <- transmission_pairs %>% 
    as_tibble() %>% 
    mutate(distance = as.numeric(distance)) %>% 
    mutate(infector_SO_estim = as.Date(infector_SO_estim)) %>% 
    mutate(infectee_age_group_num = as.numeric(infectee_age_group_num)) %>% 
    # Convert numeric age group to character. 
    mutate(infectee_age_group = 
             ifelse(
               infectee_age_group_num == 1, "[0,18)",  
               ifelse(
                 infectee_age_group_num == 2, "[18,35)",  
                 ifelse(
                   infectee_age_group_num == 3, "[35,60)", 
                   "[60,inf)")))
    ) %>% 
    mutate(infector_age_group_num = as.numeric(infector_age_group_num)) %>% 
    # Convert numeric age group to character. 
    mutate(infector_age_group = 
             ifelse(
               infector_age_group_num == 1, "[0,18)",  
               ifelse(
                 infector_age_group_num == 2, "[18,35)",  
                 ifelse(
                   infector_age_group_num == 3, "[35,60)", 
                   "[60,inf)")))
    ) %>% 
    # remove the numeric age groups
    select(-infector_age_group_num, -infectee_age_group_num) %>% 
    # Compute the absolute difference between the urbanicity levels of the infector and infectee. 
    mutate(infectee_pc5_urbanicity = as.numeric(infectee_pc5_urbanicity)) %>% 
    mutate(infector_pc5_urbanicity = as.numeric(infector_pc5_urbanicity)) %>% 
    mutate(urbanicity_absdiff_pc5 = abs(infectee_pc5_urbanicity - infector_pc5_urbanicity)) 
  
  return(transmission_pairs)
}

