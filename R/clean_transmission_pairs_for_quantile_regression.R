################################################################################

#' Clean Transmission Pairs for Quantile Regression
#'
#' Filters a transmission pairs dataset to include only rows with valid and complete information 
#' necessary for quantile regression analysis. The function removes pairs with missing or invalid
#' distance, age group, urbanicity scores, and COVID difference metrics.
#'
#' @param transmission_pairs A tibble containing transmission pair data with at least 
#'   the following columns: 
#'   \code{distance}, 
#'   \code{infectee_age_group}, 
#'   \code{infector_age_group}, 
#'   \code{infectee_pc5_urbanicity}, 
#'   \code{infector_pc5_urbanicity}, 
#'   \code{urbanicity_absdiff_pc5}.
#'   
#' @return A cleaned tibble with only rows that have complete and valid values for all
#'   required columns.

################################################################################

clean_transmission_pairs_for_quantile_regression <- function(transmission_pairs) {
  
  transmission_pairs_cleaned <- transmission_pairs %>% 
    # Use only known distances.
    filter(!is.na(distance)) %>% 
    # Use only existing age groups
    filter(!is.na(infectee_age_group)) %>% 
    filter(!is.na(infector_age_group)) %>% 
    # Use only existing pc5 urbanicity scores
    filter(!is.na(infectee_pc5_urbanicity)) %>% 
    filter(!is.na(infector_pc5_urbanicity)) %>% 
    filter(!is.na(urbanicity_absdiff_pc5)) %>% 
  
  return(transmission_pairs_cleaned)
}

