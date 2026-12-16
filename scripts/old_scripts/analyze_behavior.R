behavior <- get_behavior_data(parameters) 
  
behavior %>%   
  mutate(date = Date_of_measurement %>% as.Date(tryFormats = c("%d-%m-%Y"))) %>% 
  select(date) %>% 
  distinct() %>% 
  arrange(date) %>% 
  print(n = 15)



behavior %>% 
  mutate(date = Date_of_measurement %>% as.Date(tryFormats = c("%d-%m-%Y"))) %>% 
  filter(Indicator == "Ontvang_max_bezoekers_thuis") %>% 
  arrange(date) %>% 
  filter(Region_code == "NL00") %>% 
  filter(Subgroup == "Totaal") %>% 
  filter(Indicator_category == "Naleving") %>% 
  select(date, Indicator, Value, Lower_limit, Upper_limit) %>% 
  print(n = 100)

behavior %>% 
  select(Indicator_category) %>% 
  distinct()

parameters_regression_short %>% 
  select(measure_change_date) %>% 
  distinct()
