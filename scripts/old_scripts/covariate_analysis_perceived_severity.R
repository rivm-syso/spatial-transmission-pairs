# Step 1: univariate relationships. 
#         The next two plots show that there is no linear relationship between urbanicity scores and mean distance.
#         Not shown, but considering other distance measures such are the 90% quantiles gives the same result
# 1A: mean distance per infectee urbanicity score
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(n_covid_public_diff_7d_mean_norm)) %>% 
  group_by(infectee_testpos) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  print() %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = infectee_testpos, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("urbanicity score infectee [1-urban, 5-rural]") +
  ylab("Distance [km]")


tp %>% 
  select(n_covid_public_diff_7d_mean) %>% 
  mutate(norm = normalize_vector(n_covid_public_diff_7d_mean))
         
