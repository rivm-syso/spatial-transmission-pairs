pc %>% 
  group_by(pc4) %>% 
  count(pc4_cars_per_person) %>% 
  filter(!is.na(pc4_cars_per_person)) %>% 
  mutate(pc4_cars_per_person = round(pc4_cars_per_person, digits = 3)) %>% 
  ggplot(aes(x = pc4_cars_per_person)) +
  geom_histogram(binwidth = 0.01, fill="#69b3a2", color="forestgreen", alpha=0.9) +
  xlab("Average number of cars per person in a PC4") +
  ylab("Count of PC4s") +
  theme_bw() 

pc %>% 
  group_by(pc4) %>% 
  count(pc4_cars_per_person) %>% 
  filter(!is.na(pc4_cars_per_person)) %>% 
  mutate(pc4_cars_per_person = round(pc4_cars_per_person, digits = 3)) %>% 
  pull(pc4_cars_per_person) %>% 
  sd()


