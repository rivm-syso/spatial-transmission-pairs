tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infectee_pc5_urbanicity)) %>% 
  filter(!is.na(infectee_age_group)) %>% 
  group_by(infectee_pc5_urbanicity, infectee_age_group) %>% 
  summarise(
    q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  print() %>% 
  ggplot(aes(infectee_age_group, infectee_pc5_urbanicity, fill = q85)) + 
  geom_tile()  + 
  geom_text(aes(label = round(q85, 2))) +
  scale_fill_gradient(low = "white", high = "#69b3a2") +
  theme_minimal()
