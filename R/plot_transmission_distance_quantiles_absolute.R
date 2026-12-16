###############################################################################

#' Plot Transmission Distance Quantiles (Absolute)
#'
#' This function creates a time series line plot showing the evolution of different quantiles (25%, 50%, 75%, 85%, 95%) of transmission distances over time. 
#' It uses a color gradient for quantile lines and annotates the x-axis with minor date labels for improved readability.
#'
#' @param ts A data frame containing at least the following columns: `date`, `q25_1d_mean`, `q50_1d_mean`, `q75_1d_mean`, `q85_1d_mean`, and `q95_1d_mean`. 
#'        The `date` column should be of class `Date`.
#' @parms parms A list containing at least `date_start_analysis` and `date_end_analysis`
#' @param letter A character containing a single letter that that will be in the top right corner. 
#'
#' @return A ggplot2 object showing transmission distance quantiles over time.
#'
#' @details
#' The function reshapes the input data to long format, applies custom color schemes to quantile lines, 
#' and adds minor x-axis labels showing the day of the month for each week. 
#' The y-axis displays transmission distances in kilometers, and the x-axis is formatted by month and year.
#'
#' @examples
#' \dontrun{
#' plot_transmission_distance_quantiles_absolute(timeseries, parameters)
#' }

###############################################################################

plot_transmission_distance_quantiles_absolute <- function(
    ts, 
    parms, 
    letter = "C") { 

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
  
  # Create plot
  plt_quant_abs <- plot_data %>% 
    ggplot(.) +
    # Adding time series plots colored by quantile
    geom_line(
      mapping = aes(x = date, 
                    y = ratio,
                    color = quantiles), 
      linewidth = 0.3) +
    # Adding minor labels of days in the month on the x-axis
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
    # Setting color scheme and legend
    scale_color_manual(
      name = paste0("    (", letter, ")\n \n Quantiles"),
      values = palette_blues,
      labels = label_names 
    ) +
    # Adding y axis 
    scale_y_continuous(
      limits = c(0, 105),
      breaks = seq(0, 100, by = 20), 
      expand = c(0,0)
    ) +
    # Adding x axis
    scale_x_date(
      date_breaks = "1 month",               # Set breaks every two months
      labels = scales::label_date("%b '%y"), # Format labels as e.g., Apr '20
      date_minor_breaks = "1 week",
      expand = c(0, 0) # <-- add this
    ) +
    # Setting plot title and axis titles.
    labs(
      x = "Date",
      y = "Transmission \ndistance [km]\n"
    ) +
    # Setting theme, text sizes, and aspect ratio
    theme_bw() + 
    theme(
      axis.text.x = element_text(angle = 40, 
                                 hjust = 0.9, 
                                 vjust = 0.7, 
                                 size  = 8),
      axis.text.y = element_text(size = 8),
      axis.title.x = element_text(size = 9),
      axis.title.y = element_text(size = 9),
      legend.text = element_text(size = 7),
      legend.title = element_text(size = 8),
      legend.key.size = unit(0.5, "cm"),
      legend.position = "right",
      aspect.ratio = 0.3,
      plot.margin = margin(2, 2, 2, 2) # top, right, bottom, left (in 'pt')
    ) + 
    coord_cartesian(clip = "off")
  
  return(plt_quant_abs)
  
}

# plot_transmission_distance_quantiles_absolute(timeseries, parameters)
#   save_plot("distance_quantiles_absolute", 
#             path = parameters$dir_output_plots, 
#             extension = "tiff", 
#             dpi = 100,
#             do_not_save = FALSE)
