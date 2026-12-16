# In this script we explore the relation between distance and infector / infectee urbanicity levels.
# urbanicity levels are measures 1 (urban) - 5 (rural)

#

tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infectee_pc5_density)) %>% 
  select(infectee_pc5_density, infectee_pc5_urbanicity, distance) %>% 
  mutate(density = 100*round(infectee_pc5_density / 100)) %>% 
  ggplot(aes(x = density)) +
  geom_histogram(binwidth = 100, fill="#69b3a2", color="forestgreen", alpha=0.9) +
  scale_x_continuous(breaks = seq(0, 15000, by = 1000))+
  xlab("density (addresses per 1km^2)") +
  ylab("Number of infectees") +
  theme_bw() 


tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infectee_pc5_density)) %>%
  pull(infectee_pc5_density) %>% 
  quantile(., seq(0, 1, by = 0.1))
  




# Step 1: univariate relationships. 
#         The next two plots show that there is no linear relationship between urbanicity scores and mean distance.
#         Not shown, but considering other distance measures such are the 90% quantiles gives the same result
# 1A: mean distance per infectee urbanicity score
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infectee_pc5_urbanicity)) %>% 
  group_by(infectee_pc5_urbanicity) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  print() %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = infectee_pc5_urbanicity, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("urbanicity score infectee [1-urban, 5-rural]") +
  ylab("Distance [km]")

# 1B: mean distance per infector urbanicity score
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_pc5_urbanicity)) %>% 
  group_by(infector_pc5_urbanicity) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = infector_pc5_urbanicity, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("urbanicity score infector [1-urban, 5-rural]") +
  ylab("Distance [km]")

## Step 2: Investigate whether combined scores make sense. 
# 2A: distance per for each the 25 combinations of infector and infectee urbanicity scores
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_pc5_urbanicity)) %>% 
  filter(!is.na(infectee_pc5_urbanicity)) %>% 
  select(infectee_pc5_urbanicity, infector_pc5_urbanicity, distance) %>% 
  group_by(infectee_pc5_urbanicity, infector_pc5_urbanicity) %>% 
  summarise(mean_distance = mean(distance), 
            q85_distance = quantile(distance, 0.8)) %>% 
  ungroup() %>% 
  print(n = 25) %>% 
  ggplot(aes(infectee_pc5_urbanicity, infector_pc5_urbanicity, fill = q85_distance)) + 
  geom_tile()  + 
  geom_text(aes(label = round(q85_distance, 2))) +
  scale_fill_gradient(low = "white", high = "#69b3a2") +
  theme_minimal()

# 2B: counts for each the 25 combinations of infector and infectee urbanicity scores
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_pc5_urbanicity)) %>% 
  filter(!is.na(infectee_pc5_urbanicity)) %>% 
  count(infectee_pc5_urbanicity, infector_pc5_urbanicity, name = "count") %>% 
  ggplot(aes(infectee_pc5_urbanicity, infector_pc5_urbanicity, fill = count)) + 
  geom_tile()  + 
  geom_text(aes(label = count)) +
  scale_fill_gradient(low = "white", high = "#69b3a2")

# 2C: mean distance per combined urbanicity score (average).
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_pc5_urbanicity)) %>% 
  mutate(urbanicity = (infectee_pc5_urbanicity + infector_pc5_urbanicity)/2) %>% 
  group_by(urbanicity) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = urbanicity, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("Combined urbanicity score (average scores infectee and infector) [1-urban, 5-rural]") +
  ylab("Distance [km]")

# 2D: Distance per combined urbanicity score (absolute difference).
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_pc5_urbanicity)) %>% 
  mutate(urbanicity = abs(infectee_pc5_urbanicity - infector_pc5_urbanicity)) %>% 
  group_by(urbanicity) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = urbanicity, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("Absolute difference in infectee and infector urbanicity scores) [1-urban, 5-rural]") +
  ylab("Distance [km]")

# 2D: Distance per combined urbanicity score (absolute difference).
tp %>% 
  filter(distance > 0) %>% 
  filter(infectee_setting == "Visit") %>% 
  filter(!is.na(infector_pc5_urbanicity)) %>% 
  mutate(urbanicity = infectee_pc5_urbanicity * infector_pc5_urbanicity) %>% 
  group_by(urbanicity) %>% 
  summarise(mean = mean(distance), 
            q70 = quantile(distance, 0.70),
            q85 = quantile(distance, 0.85)) %>% 
  ungroup() %>% 
  pivot_longer(cols = c("mean", "q70", "q85"), names_to = "type") %>% 
  ggplot(aes(x = urbanicity, y = value, color = type)) + 
  geom_point(size = 1)  + 
  geom_line(linewidth = 0.5)  + 
  theme_bw() +
  xlab("Product of infectee and infector urbanicity scores) ") +
  ylab("Distance [km]")





##### Next we compute the distances between all pairs of existing pc5. Then we see if this distribution changes based on the absolute difference in urbanicitylevels

pc_short <- pc %>% 
  select(pc6, pc5, pc6_x, pc6_y, pc5_urbanicity) %>% 
  group_by(pc5) %>% 
  summarise(
    pc5_x = mean(pc6_x),
    pc5_y = mean(pc6_y)
  ) %>% 
  ungroup() %>% 
  inner_join(
    ., 
    y = pc %>% select(pc5, pc5_urbanicity), 
    by = "pc5"
  ) %>% 
  distinct() %>% 
  mutate(num = seq(1, nrow(.), by = 1))


summary_stats <- pc_short %>%
  filter(num%%20 == 1) %>% 
  rename_with(~ paste0(.x, "_1")) %>%
  tidyr::crossing(pc_short %>%   
                    filter(num%%20 == 5) %>% 
                    rename_with(~ paste0(.x, "_2"))) %>%
  filter(pc5_1 != pc5_2) %>%
  mutate(
    eucl_dist = (1/1000)* sqrt((pc5_x_1 - pc5_x_2)^2 + (pc5_y_1 - pc5_y_2)^2),
    urb_diff = abs(pc5_urbanicity_1 - pc5_urbanicity_2)
  ) %>% 
  select(eucl_dist, urb_diff) %>% 
  filter(!is.na(urb_diff)) %>%
  group_by(urb_diff) %>%
  summarise(
    mean_dist = mean(eucl_dist, na.rm = TRUE),
    median_dist = median(eucl_dist, na.rm = TRUE)
  )

# Dan je plot:
pc_short %>%
  filter(num%%20 == 1) %>% 
  rename_with(~ paste0(.x, "_1")) %>%
  tidyr::crossing(pc_short %>%   
                    filter(num%%20 == 5) %>% 
                    rename_with(~ paste0(.x, "_2"))) %>%
  filter(pc5_1 != pc5_2) %>%
  mutate(
    eucl_dist = (1/1000)* sqrt((pc5_x_1 - pc5_x_2)^2 + (pc5_y_1 - pc5_y_2)^2),
    urb_diff = abs(pc5_urbanicity_1 - pc5_urbanicity_2)
  ) %>% 
  select(eucl_dist, urb_diff) %>% 
  filter(!is.na(urb_diff)) %>% 
  ggplot(aes(x = eucl_dist)) +
  geom_histogram(bins = 1000) +
  facet_wrap(~ urb_diff, scales = "free_y", nrow = 5) +
  geom_vline(
    data = summary_stats,
    aes(xintercept = mean_dist),
    color = "red",
    linetype = "dashed",
    size = 1
  ) +
  geom_vline(
    data = summary_stats,
    aes(xintercept = median_dist),
    color = "blue",
    linetype = "solid",
    size = 1
  ) +
  scale_x_continuous(
    breaks = seq(0, 300, by = 20), 
    limits = c(0, 300)
  ) +
  labs(
    title = "Distribution of distances between pc5 areas by absolute difference in urbanicity",
    x = "Distance [km]",
    y = "Count"
  )


