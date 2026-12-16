################################################################################

#' Plot Relative Change in Transmission Distance Quantiles Over Time
#'
#' This function generates a ggplot showing the relative change in transmission distance quantiles (25%, 50%, 75%, 85%, 95%) over time. 
#' The changes are computed as deviations from the overall mean, smoothed with a 7-day rolling mean, and visualized with color-coded lines. 
#' Minor x-axis labels for days of the month and customized theming are included for clarity.
#'
#' @param ts A data frame containing daily transmission distance quantiles. 
#'        Must include columns: \code{date}, \code{q25_1d_mean}, \code{q50_1d_mean}, \code{q75_1d_mean}, \code{q85_1d_mean}, \code{q95_1d_mean}.
#' @param parms A list containing parameters for plotting, including \code{date_start_analysis} and \code{date_end_analysis} (both Date objects).
#' @param letter A character containing a single letter that that will be in the top right corner. 
#'
#' @return A ggplot object visualizing the relative change in transmission distance quantiles over time.
#'
#' @examples
#' # Example usage:
#' # plt <- plot_transmission_distance_quantiles_change(timseries, parameters)

################################################################################

plot_transmission_distance_quantiles_change <- function(
    ts, 
    parms, 
    letter = "D") { 
  
  # The quantiles that should be included in the plot
  quantiles_ts <- parms$quantiles_timeseries  
  # Format the quantile 0.05 as q05
  column_names_short <- sprintf("q%02d", as.integer(quantiles_ts * 100)) 
  # Format the quantile 0.05 as q05_7d_mean (in accordance with column names in ts)
  column_names_long <- column_names_short %>% 
    paste0(., "_", parms$rolling_mean_width, "d_mean")
  # Construct label names 0.05 as 5%
  label_names <- as.character(as.integer(quantiles_ts * 100)) %>% 
    paste0(., "%")
  
  # Define color scheme
  n_quantiles   <- length(quantiles_ts)
  palette_blues <- colorRampPalette(c("lightblue", "darkblue"))(n_quantiles)  
  
  # Select daily quantiles
  plot_data <- ts %>% 
    select(date, all_of(column_names_long)) %>% 
    set_names(c("date",  column_names_short)) %>%  
    # Compute the difference of the daily quantiles to the overall mean over the entire period.
    mutate(across(where(is.numeric), ~ .x / mean(.x, na.rm = TRUE))) %>%
    mutate(across(where(is.numeric), ~ (.x -1))) %>%
    pivot_longer(!date, names_to = "quantiles", values_to = "ratio") 
  
  # Define minor breaks (e.g., every week)
  minor_breaks <- seq(
    parms$date_start_analysis + compute_days_until_next_monday(parms$date_start_analysis),   
    parms$date_end_analysis + compute_days_until_next_monday(parms$date_end_analysis) - 7, 
    by = "1 week"
  )
  
  minor_labels <- tibble(
    date  = minor_breaks,
    y     = 0.05, # Place labels just below min y value
    label = format(minor_breaks, "%d")  # Day of month
  )
  
  # Create the plot
  plt_quant_rel <- plot_data %>% 
    ggplot(.) +
    geom_line(
      mapping = aes(x = date, 
                    y = ratio,
                    color = quantiles), 
      linewidth = 0.3) +
    # Adding minor labels of days in the month on the x-axis
    geom_text(
      data = minor_labels,
      aes(x = date, 
          y = -0.61, 
          label = label),
      inherit.aes = FALSE,
      size = 1.5,
      vjust = 2.4,
      color = "gray30"
    ) +
    # Adding legend
    scale_color_manual(
      name = paste0("    (", letter, ")\n \n Quantiles"),
      values = palette_blues,
      labels = label_names
    ) +
    # Specifying y axis
    scale_y_continuous(
      limits = c(-0.61, 0.9),
      breaks = seq(-0.8, 0.8, by = 0.2),
      labels = scales::label_percent(),
      minor_breaks = 0, 
      expand = c(0, 0.02)
    ) +
    # Specifying x axis
    scale_x_date(
      date_breaks = "1 month",               # Set breaks every two months
      labels = scales::label_date("%b '%y"), # Format labels as e.g., Apr '20
      date_minor_breaks = "1 week",
      expand = c(0, 0)
    ) +
    # Setting axis titles
    labs(
      x = "Date",
      y = "Relative difference in \ntransmission distance\n"
    ) +
    # Setting theme, text sizes, aspect ratio etc.
    theme_bw() +
    theme(
      axis.text.x = element_text(angle = 40, 
                                 hjust = 0.9, 
                                 vjust = 0.7, 
                                 size = 8),
      axis.text.y = element_text(size = 8),
      axis.title.x = element_text(size = 9),
      axis.title.y = element_text(size = 9),
      plot.title = element_text(hjust = 0.5, 
                                size = 9),
      legend.text = element_text(size = 7),
      legend.title = element_text(size = 8),
      legend.position = "right",    
      legend.key.size = unit(0.5, "cm"),
      aspect.ratio = 0.3,
     # panel.grid.major.y = element_blank(), 
     # panel.grid.minor.y = element_line(
     #  linetype = 5, 
     #   linewidth = 0.5),
      plot.margin = margin(2, 2, 2, 2) # top, right, bottom, left (in 'pt')
    ) + 
    coord_cartesian(clip = "off")

  return(plt_quant_rel)
}

# plot_transmission_distance_quantiles_change(timeseries, parameters) 
# save_plot("distance_quantiles_change", 
#           path = parameters$dir_output_plots, 
#           extension = "png", 
#           dpi = 1000,
#           do_not_save = FALSE)

  
  
  
  
  
