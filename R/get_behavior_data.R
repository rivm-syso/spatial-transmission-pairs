#################################################################################
# Get vaccination coverage
# https://data.rivm.nl/covid-19/

#################################################################################

# library('rjson')
# library('purrr')
# library('readODS')

get_behavior_data <- function(
    parms = 
      list(
        url_behavior = "https://data.rivm.nl/covid-19/COVID-19_gedrag.csv",
        date_start_analysis = as.Date("2020-09-01"),
        date_end_analysis = as.Date("2021-05-31")
      )) {
  
  # Check input
  if (!is.list(parms) || is.null(parms$url_behavior)) {
    stop("`parms` must be a list with element `url_behavior'.")
  }
  
  # Loading behavior data
  behavior_long <- readr::read_delim(parms$url_behavior, 
                              #sep = ";",
                              show_col_types = FALSE, 
                              progress = TRUE) %>%
    as_tibble()
  
  behavior_short <- behavior_long %>% 
    filter(Indicator == "Ontvang_max_bezoekers_thuis") %>% 
    filter(Region_code == "NL00") %>% 
    filter(Indicator_category %in% c("Naleving", "Draagvlak")) %>% 
    # Translate to english
    mutate(Indicator_category = ifelse(Indicator_category == "Draagvlak", "Support", "Adherence")) %>% 
    mutate(date = as.Date(Date_of_measurement, format = "%d-%m-%Y")) %>% 
    filter(date >= parms$date_start_analysis) %>% 
    filter(date <= parms$date_end_analysis) %>% 
    filter(Subgroup_category %in% c("Alle", "Leeftijd")) %>%
    # Translate to english
    mutate(Subgroup_category = ifelse(Subgroup_category == "Alle", "All", "Age")) %>% 
    select(date, Subgroup, Subgroup_category, Indicator_category, Sample_size, Value, Lower_limit, Upper_limit)
    
  return(behavior_short)
}




