# In this script we explore the relation between distance and infector / infectee age

tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infectee_age)) %>% 
  filter(infectee_age < 100) %>% 
  pull(infectee_age) %>% 
  quantile(.,  probs = seq(0, 1, by= 0.1))
  mutate(infectee_age10Y = 10 * floor(infectee_age / 10) + 5) %>% 
  count(infectee_age)


# Step 1: univariate relationships. 
#         The next two plots show that there is no linear relationship between infectee_age/infector_age and mean distance.
# 1A: Infectee age versus distance 
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infectee_age)) %>% 
  filter(infectee_age < 100) %>% 
  mutate(infectee_age10Y = 10 * floor(infectee_age / 10) + 5) %>% 
  group_by(infectee_age) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  print(n = 100) %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = infectee_age, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("Age infectee [years]") +
  ylab("Distance [km]")

# 1B: infector age versus distance
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_age)) %>% 
  filter(infector_age < 100) %>% 
  mutate(infector_age10Y = 10 * floor(infector_age / 10) + 5) %>% 
  group_by(infector_age) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  print() %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = infector_age, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("Age infector [years]") +
  ylab("Distance [km]")

## Step 2: Investigate whether combined scores make sense. 
# 2A: distance per for each the 25 combinations of infector and infectee urbanicity scores
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_age)) %>% 
  filter(!is.na(infectee_age)) %>% 
  filter(infector_age < 90) %>% 
  filter(infectee_age < 90) %>% 
  mutate(infectee_age10Y = 10 * floor(infectee_age / 10) + 5) %>% 
  mutate(infector_age10Y = 10 * floor(infector_age / 10) + 5) %>% 
  select(infectee_age10Y, infector_age10Y, distance) %>% 
  group_by(infectee_age10Y, infector_age10Y) %>% 
  summarise(mean_distance = mean(distance), 
            q85_distance = quantile(distance, 0.8), 
            cnt = n()) %>% 
  ungroup() %>% 
  filter(cnt > 100) %>% 
  print(n = 100) %>% 
  ggplot(aes(infectee_age10Y, infector_age10Y, fill = q85_distance)) + 
  geom_tile()  + 
  geom_text(aes(label = round(q85_distance, 1))) +
  scale_x_continuous(breaks = seq(0, 200, by = 10 )) + 
  scale_y_continuous(breaks = seq(0, 200, by = 10 )) + 
  scale_fill_gradient(low = "white", high = "#69b3a2") +
  xlab("Age infectee [10 years]") +
  ylab("Age infector [10 years]") +
  theme_minimal()

# 2B: counts for each the 100 combinations of infector and infectee 10-year age groups
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_age)) %>% 
  filter(!is.na(infectee_age)) %>% 
  mutate(infectee_age10Y = 10 * floor(infectee_age / 10) + 5) %>% 
  mutate(infector_age10Y = 10 * floor(infector_age / 10) + 5) %>% 
  count(infectee_age10Y, infector_age10Y, name = "count") %>% 
  ggplot(aes(infectee_age10Y, infector_age10Y, fill = count)) + 
  geom_tile()  + 
  geom_text(aes(label = count)) +
  scale_x_continuous(breaks = seq(0, 200, by = 10 )) + 
  scale_y_continuous(breaks = seq(0, 200, by = 10 )) + 
  scale_fill_gradient(low = "white", high = "#69b3a2") +
  xlab("Age infectee [10 years]") +
  ylab("Age infector [10 years]") +
  theme_minimal()

# 2C: distance vs absolute age difference
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_age)) %>% 
  mutate(abs_diff = 5 * round(abs(infector_age - infectee_age)/5)) %>% 
  filter(abs_diff < 80) %>%
  group_by(abs_diff) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  print() %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = abs_diff, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("Absolute age difference [years]") +
  ylab("Distance [km]")

# 2D: distance versus average age.
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_age)) %>% 
  mutate(average = 5 * round((infector_age + infectee_age)/10)) %>% 
  filter(average < 80) %>%
  group_by(average) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  print() %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = average, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("Average age infector and infectee [years]") +
  ylab("Distance [km]")

# 2E: Distance versus product of ages.
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_age)) %>% 
  mutate(average = 5*round(sqrt(infector_age * infectee_age)/5)) %>% 
  group_by(average) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  print() %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = average, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("Geometric mean of infectee age and infector age: sqrt(Ai*Aj) [years]") +
  ylab("Distance [km]")

#### Using a natural spline of 6 degrees of freedom to match the curve. 

tib <- tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infectee_age)) %>% 
  #  filter(infector_SO_estim <= as.Date("2021-01-01")) %>% 
  #  filter(infector_SO_estim <= as.Date("2020-10-01")) %>% 
  filter(infectee_age < 100) %>% 
  select(infectee_age, distance) 

spline_model <- quantreg::rq(distance ~ splines::ns(infectee_age, knots = c(16, 24, 35, 55)), tau = 0.85, data = tib)  
age_grid <- tibble(
  infectee_age = seq(min(tib$infectee_age), max(tib$infectee_age), by = 1)
)
age_grid$predict85 <- predict(spline_model, newdata = age_grid)

ggplot(df, aes(x = infectee_age, y = distance)) +
  geom_point(alpha = 0.3, size = 0.4, color = "grey15") +
  geom_line(data = age_grid, aes(x = infectee_age, y = predict85), color = "blue", size = 1.2) +
  labs(
    title = "Quantile Regression (tau = 0.8) with Natural Spline",
    x = "Age infectee",
    y = "Distance"
  ) +
  scale_y_continuous(
    limits = c(0, 50), 
    breaks = seq(0, 50, by =10)
  ) +
  scale_x_continuous(
    limits = c(0, 100), 
    breaks = seq(0, 100, by =10)
  ) +
  theme_minimal()

