compute_distance_mean(tp %>% filter(infectee_setting == "Visit"), rm = 1)

dates_of_visit_measures <- 
  tibble(date = parameters$measure_change_date,
         type = parameters$measure_change_type) %>% 
  mutate(type_01 = ifelse(type == "Tightening", 1, 0)) %>% 
  filter(date >= as.Date("2020-07-15")) %>% 
  filter(date <= as.Date("2021-06-01"))

daily_statistics %>% 
#  select(date, n_dist_visit, n_dist_visit_quest, n_dist_visit_unequal) %>% 
#  select(date, n_dist_7d_visit, n_dist_7d_visit_quest, n_dist_7d_visit_unequal) %>% 
#  select(date, mean_dist_7d_visit, mean_dist_7d_visit_quest, mean_dist_7d_visit_unequal) %>% 
#  select(date, q75_dist_7d_visit, q75_dist_7d_visit_quest, q75_dist_7d_visit_unequal) %>% 
#  select(date, q90_dist_7d_visit, q90_dist_7d_visit_quest, q90_dist_7d_visit_unequal) %>% 
#  select(date, q75_dist_7d_visit, q80_dist_7d_visit, q85_dist_7d_visit, q90_dist_7d_visit, q95_dist_7d_visit) %>% 
#  select(date, q75_dist_7d_visit_unequal, q80_dist_7d_visit_unequal, q85_dist_7d_visit_unequal, q90_dist_7d_visit_unequal, q95_dist_7d_visit_unequal) %>% 
  select(date, q75_dist_7d_visit_quest,   q80_dist_7d_visit_quest,   q85_dist_7d_visit_quest,   q90_dist_7d_visit_quest,   q95_dist_7d_visit_quest) %>% 
  filter(date >= as.Date("2020-07-15")) %>% 
  filter(date <= as.Date("2021-06-01")) %>%
  pivot_longer(cols = -date, names_to = "type") %>% 
  filter(!is.na(value)) %>%
  ggplot(aes(x = date, y = value, color = type)) +
  geom_line(linewidth = 0.2) + 
  geom_point(mapping = aes(x = date, y = type_01), data = dates_of_visit_measures) +
  scale_x_date(
    date_breaks = "1 month",              # Set breaks every two months
    labels = scales::label_date("%b '%y") # Format labels as e.g., Apr '20
  ) +
  labs(
    x = "Date",
    y = "Distance (km)"
  ) +
#  ylim(c(0,100)) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    legend.position = "right"
  ) +
  theme_bw()


         