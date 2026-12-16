

plot_behavior_over_time <- function(
    behavior,
    parms) {
  
  # Define minor breaks (e.g., every week on monday) for vertical lines indicating each week
  minor_breaks <- seq(
    parms$date_start_analysis + compute_days_until_next_monday(parms$date_start_analysis),   
    parms$date_end_analysis + compute_days_until_next_monday(parms$date_end_analysis) - 7, 
    by = "1 week"
  )
  
  # Define labels for the minor breaks
  minor_labels <- tibble(
    date  = minor_breaks,
    y     = 0.05, # Place labels just below min y value
    label = format(minor_breaks, "%d")  # Day of month
  )
  
  # Split data
  behavior_support   <- behavior %>%
    filter(Subgroup_category == "Age",
           Indicator_category == "Support")
  
  behavior_adherence <- behavior %>%
    filter(Subgroup_category == "Age",
           Indicator_category == "Adherence")
  
  plt_behavior <- ggplot() +  
    # ggplot(aes(x = date, y = Value, color = Subgroup)) +
    # geom_point() +
    # geom_line() +
    
    # Adherence: red scale
    geom_point(
      data = behavior_adherence,
      aes(x = date, y = Value, color = Subgroup)
    ) +
    geom_line(
      data = behavior_adherence,
      aes(x = date, y = Value, color = Subgroup)
    ) +
    scale_color_manual(
      name   = "Adherence",
      values = c(
        "16-24" = "#67000D",
        "25-39" = "#A50F15",
        "40-54" = "#CB181D",
        "55-69" = "#FB6A4A",
        "70+"   = "#FCBBA1"
      )
    ) +
    # Allow a new color scale for adherence
    ggnewscale::new_scale_color() +
    # Support: blue scale
    geom_point(
      data = behavior_support,
      aes(x = date, y = Value, color = Subgroup)
    ) +
    geom_line(
      data = behavior_support,
      aes(x = date, y = Value, color = Subgroup)
    ) +
    scale_color_manual(
      name   = "Support",
      values = c(
        "16-24" = "#08306B",
        "25-39" = "#08519C",
        "40-54" = "#6BAED6",
        "55-69" = "#9ECAE1",
        "70+"   = "#C6DBEF"
      )
    ) +
    
    # Adding day numbers once per week on the x-axis.
    geom_text(
      data = minor_labels,
      aes(x = date, 
          y = y, 
          label = label),
      inherit.aes = FALSE,
      size = 1.5,
      vjust = 2.2,
      color = "gray30"
    ) +
    scale_x_date(
      date_breaks = "1 month",               # Set breaks every two months
      labels = scales::label_date("%b '%y"), # Format labels as e.g., Apr '20
      date_minor_breaks = "1 week",
      expand = c(0, 0)
    ) +
    # Specifying y axis
    scale_y_continuous(
      limits = c(0, 100),          
      breaks = seq(0, 100, by = 20),
      expand = c(0, 0),
      labels = scales::label_percent(scale = 1)) +
    # Adding axis labels
    labs(
      x = "Date",
      y = "Percentage adherence and support \nfor NPIs on household visits",
      color = "Age group"
    ) +
    # Setting the theme, text sizes, aspect ratio etc.
    theme_bw() +
    theme(
      axis.text.x = element_text(angle = 35, 
                                 hjust = 0.9, 
                                 vjust = 0.7, 
                                 size = 8),
      axis.text.y = element_text(size = 8),
      axis.title.x = element_text(size = 9),
      axis.title.y = element_text(size = 9),
      legend.position = "right",
      legend.text = element_text(size = 7),
      legend.title = element_text(size = 8),
      legend.spacing.y = unit(0, 'cm'),
      legend.key.size = unit(0.3, "cm"),
      legend.margin = margin(t = 0.5, r = 0, b = 0.5, l = 0),
      aspect.ratio = 0.3,
    ) + 
    coord_cartesian(clip = "off")  
  
  return(plt_behavior) 
}


