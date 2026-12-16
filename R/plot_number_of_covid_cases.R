#####################################################################################

#' Plot Daily Number of COVID-19 Cases
#'
#' Creates a time series plot of daily COVID-19 cases and their 7-day rolling mean.
#' Weekly vertical lines and day numbers are shown for context. The plot displays
#' both the raw daily case counts and the smoothed trend, with custom axis labels,
#' legend, and styling.
#'
#' @param ts_n_covid A data frame containing at least the columns `date`, `n_covid`, and `n_covid_7d_mean`.
#' @param parms A list or environment with `date_start_analysis` and `date_end_analysis` specifying the analysis window.
#' @param letter A character containing a single letter that that will be in the top right corner. 
#'
#' @return A ggplot2 plot object visualizing the COVID-19 case time series.
#'
#' @examples
#' # plot_number_of_covid_cases(timeseries, parameters)
#'
#' @export

#####################################################################################


plot_number_of_covid_cases <- function(
    ts_n_covid,
    parms, 
    letter = "A") {
  
  # Selecting the time series data within the analysis window
  ts_n_covid <- ts_n_covid %>% 
    filter(date >= parms$date_start_analysis) %>% 
    filter(date <= parms$date_end_analysis)    
  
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
  
  # Create the plot with the time series of the daily covid-19 incidence
  plt_covid_cases <- ts_n_covid %>% 
    ggplot(., aes(x = date)) +
    # Time series of the covid case data
    geom_point(
      aes(
        y = n_covid,
        color = "Cases"),
      size = 0.3
    ) + 
    # geom_line(
    #   aes(
    #     y = n_covid,
    #     color = "Cases"),
    #   linewidth = 0.15
    # ) + 
    geom_line(
      aes(
        y = n_covid_7d_mean,
        color = "7-day mean"),
      linewidth = 0.4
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
    # Annotating waves
    annotate(
      geom = "text", 
      x = as.Date("2020-10-19"),
      y = 2500,
      label = "Wave 2", 
      size = 3
    ) +
    annotate(
      geom = "text", 
      x = as.Date("2020-12-17"),
      y = 2500,
      label = "Wave 3", 
      size = 3
    ) +
    annotate(
      geom = "text", 
      x = as.Date("2021-04-10"),
      y = 2500,
      label = "Wave 4", 
      size = 3
    ) +
    # Adding a legend
    scale_color_manual(
      name = paste0("         (", letter, ")\n \n COVID-19 cases"), 
      values = c("Cases" = "#56B1F7", "7-day mean" = "darkblue"),
      labels = c("Seven day \nrolling mean", "Daily count")
    ) +
    # Specifying x axis
    scale_x_date(
      date_breaks = "1 month",               # Set breaks every two months
      labels = scales::label_date("%b '%y"), # Format labels as e.g., Apr '20
      date_minor_breaks = "1 week",
      expand = c(0, 0) # <-- add this
    ) +
    # Specifying y axis
    scale_y_continuous(
      limits = c(0, 13000),          
      breaks = seq(0, 12000, by = 2000),
      expand = c(0, 0) # <-- add this
    ) +
    # Adding axis labels
    labs(
      x = "Date",
      y = "Daily number of \nCOVID-19 cases"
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
      aspect.ratio = 0.3,
    ) + 
    coord_cartesian(clip = "off")
    
  return(plt_covid_cases)
}

