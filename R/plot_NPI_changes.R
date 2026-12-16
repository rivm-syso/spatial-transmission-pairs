plot_NPI_changes <- function(
    control_measures,
    parms, 
    letter = "B"
    ) {
  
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
    
    
  control_measures_long <- left_join(
    tibble(Date = seq(as.Date("2020-09-01"), as.Date("2021-05-31"))),
    tibble(
      Date = c(as.Date("2020-09-01"), control_measures$measure_change_date),
      curfew = c(0, 0, 0, 0, 0, 0, 0, 1, 2, 0), # Phases of the curfew
      max_visitors = c(6, 3, 2, 3, 2, 3, 2, 1, 1, 2)
      ),
    by = "Date"
    ) %>% 
    fill(curfew, max_visitors, .direction = "down") 
  
  
  plt <- control_measures_long %>% 
    ggplot(., aes(x = Date)) +
    # Curfew rectangles
    annotate(
      geom = "rect", 
      xmin = as.Date("2021-01-20"), 
      xmax = as.Date("2021-03-30"), 
      ymin = 0, 
      ymax = 6.3,  
      alpha = 0.3, 
      fill = "blue"
    ) +
    annotate(
      geom = "rect", 
      xmin = as.Date("2021-03-30"), 
      xmax = as.Date("2021-04-28"), 
      ymin = 0, 
      ymax = 6.3,  
      alpha = 0.15, 
      fill = "blue"
    ) +
    # Curfew text
    annotate(
      geom = "text",
      x = as.Date("2021-02-23"), 
      y = 4.5, 
      label = "curfew: \n21:00 - 4:30",
      color = "grey25",
      size = 2.2, 
      fontface = 0.7
    ) +
    annotate(
      geom = "text",
      x = as.Date("2021-04-14"), 
      y = 4.5, 
      label = "curfew: \n22:00 - 4:30",
      color = "grey25",
      size = 2.2, 
      fontface = 0.5
    ) +
    # maximum visitor lines
    geom_point(
      aes(y = max_visitors, 
          colour = "Maximum allowed \nnumber of visitors \nto a household"), 
      size = 0.4,
    ) +
    # Adding day numbers once per week on the x-axis.
    geom_text(
      data = minor_labels,
      aes(x = date, 
          y = y, 
          label = label),
      inherit.aes = FALSE,
      size = 1.5,
      vjust = 2.4,
      color = "gray30"
    ) +
    scale_colour_manual(
      name   = paste0("            (", letter, ")\n\n"),
      values = c("Maximum allowed \nnumber of visitors \nto a household" = "darkblue")
    ) +
    # Specifying x axis
    scale_x_date(
      date_breaks = "1 month",               # Set breaks every two months
      limits = c(as.Date("2020-09-01"), as.Date("2021-05-31")),
      labels = scales::label_date("%b '%y"), # Format labels as e.g., Apr '20
      date_minor_breaks = "1 week",
      expand = c(0, 0.2)
    ) +
    # Specifying y axis
    scale_y_continuous(         
      breaks = seq(0, 6.3, by = 1), 
      expand = 0
    ) +
    # Adding axis labels
    labs(
      x = "Date",
      y = "Maximum allowed \nnumber of visitors \nto a household\n"
    ) +
    theme_bw() +
    theme(
      axis.text.x = element_text(angle = 40, 
                                 hjust = 0.9, 
                                 vjust = 0.7, 
                                 size = 8),
      plot.margin = margin(r = 60),
      axis.text.y = element_text(size = 8),
      axis.title.x = element_text(size = 9),
      axis.title.y = element_text(size = 9, 
                                  vjust = 4.5),
      legend.position = "right",
      legend.text = element_text(size = 7),
      legend.title = element_text(size = 8),
      aspect.ratio = 0.3,
    ) + 
    coord_cartesian(clip = "off") # Ensuring that the day numbers can be plot outside of the plot range. 
    
  return(plt)
   
}

# 
# plot_NPI_changes(control_measures_visit, parameters) %>%
#   save_plot(
#     plt = .,
#     plot_name = "control_measures_visit",
#     path = ".",
#     extension = "png",
#     dpi = 500,
#     width = 7,
#     height = 3
#   )



