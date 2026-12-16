
plot_urbanicity_matrix <- function(transmission_pairs) {
  
  num <- transmission_pairs %>% pull(num) %>% first()  
  
  # Prepare summarized data per cell
  urbanicity_counts <- transmission_pairs %>%
    mutate(long_distance = ifelse(distance > 10, TRUE, FALSE)) %>% 
    filter(infectee_pc5_urbanicity > 0, 
           infector_pc5_urbanicity > 0) %>%
    count(infectee_pc5_urbanicity, 
          infector_pc5_urbanicity, 
          long_distance, 
          name, 
          name = "n")
  
  # Spread long_distance to wide format for horizontal bars
  bar_data <- urbanicity_counts %>%
    pivot_wider(
      names_from = long_distance,
      values_from = n,
      values_fill = 0,
      names_prefix = "ld_"
    ) %>%
    mutate(
      total = ld_FALSE + ld_TRUE,
      frac_short = ifelse(total > 0, ld_FALSE / total, 0),
      frac_long  = ifelse(total > 0, ld_TRUE / total, 0)
    )
  
  # Get total counts per cell
  total_counts <- urbanicity_counts %>%
    group_by(infectee_pc5_urbanicity, infector_pc5_urbanicity, name) %>%
    summarise(n_total = sum(n), .groups = "drop")
  
  # Merge and calculate normalized value
  plot_data <- bar_data %>%
    left_join(total_counts, by = c("infectee_pc5_urbanicity", "infector_pc5_urbanicity", "name")) %>%
    mutate(
      value = n_total / sum(n_total),
      label = scales::percent(value, accuracy = 0.1)
    )
  
  plt_tilemap <- ggplot(plot_data, aes(x = infectee_pc5_urbanicity, y = infector_pc5_urbanicity)) +
    geom_tile(aes(fill = value), color = "white") +
    # Percentage label at top of tile
    geom_text(
      aes(
        label = label, 
        y = infector_pc5_urbanicity, 
        color = ifelse(value < 0.20, "black", "white"),
      ), 
      size = 3, 
      #fontface = "bold",  
      vjust = 0
    ) +
    scale_color_identity() +
    # Horizontal bar for <10km (left, light blue)
    geom_rect(
      aes(
        xmin = infectee_pc5_urbanicity - 0.4, 
        xmax = infectee_pc5_urbanicity - 0.4 + frac_short * 0.8,
        ymin = infector_pc5_urbanicity - 0.4, 
        ymax = infector_pc5_urbanicity - 0.3
      ),
      fill = "pink", color = NA
    ) +
    # Horizontal bar for >=10km (right, dark blue)
    geom_rect(
      aes(
        xmin = infectee_pc5_urbanicity - 0.4 + frac_short * 0.8, 
        xmax = infectee_pc5_urbanicity + 0.4,
        ymin = infector_pc5_urbanicity - 0.4, 
        ymax = infector_pc5_urbanicity - 0.3
      ),
      fill = "darkred", color = NA
    ) +
    scale_fill_gradient(
      low = "lightblue",
      high = "darkblue",
      name = "Percentage of\ntransmission \npairs",
      limits = c(0, 0.35),
      labels = scales::percent_format(accuracy = 1)
    ) +
    scale_x_continuous(
      position = ifelse(num %% 2 == 0, "bottom", "bottom"),
      breaks = 1:5,
      limits = c(0.5, 5.5)
    ) +
    xlab("Infectee urbanicity") +
    ylab("Infector urbanicity") +
    ggtitle("Transmission pairs per urbanicity level \n(1 = urban, 5 = rural)") +
    theme_bw() +
    expand_limits(x = 9) + 
    coord_cartesian(clip = "off") +
    theme(
      aspect.ratio = 1,
      legend.justification = "bottom",
      plot.title = element_text(hjust = 0.5),
      plot.margin = margin(t = 0, r = 0, b = 0, l = 0)
      #plot.margin = margin(t = 30, r = 5, b = 5, l = 5)
    ) + 
    facet_wrap(
      vars(name), 
      nrow = 3, 
      scales = "free_y", 
      strip.position = ifelse(num %% 2 == 0, "top", "top"))
  
  return(plt_tilemap)
}
