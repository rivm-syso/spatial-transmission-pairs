visit_quest <- tp %>% 
  filter(!is.na(distance)) %>% 
  filter(infectee_setting_detailed == "Visit_from_questionnaire") %>% 
  group_by(infector_SO_estim) %>% 
  summarise(Daily_mean_questionnare = mean(distance)) %>% 
  ungroup()
  
visit_home <- tp %>% 
  filter(!is.na(distance)) %>% 
  filter(infectee_setting_detailed == "Visit_from_home_setting_and_unequal_PC6") %>% 
  group_by(infector_SO_estim) %>% 
  summarise(Daily_mean_home_unequal_pc6 = mean(distance)) %>% 
  ungroup()

left_join(visit_home, visit_quest) %>% 
  pivot_longer(cols = c("Daily_mean_home_unequal_pc6", "Daily_mean_questionnare"), names_to = "type") %>% 
  ggplot(aes(x = infector_SO_estim, y = value, color = type)) +
  geom_line() +
  ylim(c(0,25)) + 
  scale_x_date(
    date_breaks = "1 month",              # Set breaks every two months
    labels = scales::label_date("%b '%y") # Format labels as e.g., Apr '20
  ) +
  labs(
    x = "Date",
    y = "Distance (km)"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    legend.position = "right"
  ) 
  

left_join(
tp %>% 
  filter(!is.na(distance)) %>% 
  filter(!is.na(infectee_age)) %>% 
  filter(infectee_setting_detailed == "Visit_from_home_setting_and_unequal_PC6") %>% 
  filter(infectee_testpos >= as.Date("2020-11-01")) %>% 
  count(infectee_age10Y) %>% 
  arrange(infectee_age10Y) %>% 
  mutate(percentage_home = 100*n / 47822) %>% 
  select(-n),

tp %>% 
  filter(!is.na(distance)) %>% 
  filter(!is.na(infectee_age)) %>% 
  filter(infectee_testpos >= as.Date("2020-11-01")) %>% 
  count(infectee_age10Y) %>% 
  arrange(infectee_age10Y) %>% 
  mutate(percentage_all = 100*n / 678384) %>% 
  select(-n))


left_join(
tp %>% 
  filter(!is.na(distance)) %>% 
  filter(!is.na(infectee_age)) %>% 
  filter(infectee_setting_detailed == "Visit_from_home_setting_and_unequal_PC6") %>% 
  filter(infectee_testpos >= as.Date("2020-11-01")) %>% 
  group_by(infectee_age10Y) %>% 
  summarise(mean_dist_home_unequal_pc6 = mean(distance)),

tp %>% 
  filter(!is.na(distance)) %>% 
  filter(!is.na(infectee_age)) %>% 
  filter(infectee_setting_detailed == "Visit_from_questionnaire") %>% 
  filter(infectee_testpos >= as.Date("2020-11-01")) %>% 
  group_by(infectee_age10Y) %>% 
  summarise(mean_dist_questionnaire = mean(distance))) %>% 
  mutate(ratio = mean_dist_home_unequal_pc6 / mean_dist_questionnaire)
