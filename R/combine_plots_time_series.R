###########################################################################

#' Combine four time series plots into a single vertical layout using the patchwork package.
#' The function removes the x-axis labels from 
#'
#' @param plt_1 The first plot from the top.
#' @param plt_2 The second plot from the top.
#' @param plt_3 The third plot from the top.
#' @param plt_4 The fourth plot from the top.
#'
#' @return A combined ggplot object with the four plots stacked vertically and separated by spacers.

###########################################################################

combine_plots_time_series <- function(
    plt_1,
    plt_2,
    plt_3,
    plt_4, 
    title = ""
) {
  
  # Remove the x-axis labels from all except for the last plot.
  # Add a title to the first plot
  plt_1 <- plt_1 +
    labs(title = title) +
    theme(axis.title.x=element_blank(),
          axis.text.x=element_blank(), 
          plot.title = element_text(
            hjust = 0.5, 
            vjust = 2, 
            size = 12
          ), 
          plot.margin = margin(0, 0, 0, 0),
          panel.spacing = unit(0.1, "lines")) 
  
  plt_2 <- plt_2 +
    theme(axis.title.x=element_blank(),
          axis.text.x=element_blank(), 
          plot.margin = margin(0, 0, 0, 0),
          panel.spacing = unit(0.1, "lines"))
  
  plt_3 <- plt_3 +
    theme(axis.title.x=element_blank(),
          axis.text.x=element_blank(), 
          plot.margin = margin(0, 0, 0, 0),
          panel.spacing = unit(0.1, "lines"))
  
  plt_4 <- plt_4 +
    theme(
      plot.margin = margin(0, 0, 0, 0),
      panel.spacing = unit(0.1, "lines"),
      axis.title.x = element_text(vjust=-0.5)
    )
  
  # Combine the four plots vertically
  combined_plt <- (plt_1 + 
                     patchwork::plot_spacer() + 
                     plt_2 + 
                     patchwork::plot_spacer() + 
                     plt_3 + 
                     patchwork::plot_spacer() + 
                     plt_4) +   
    plot_layout(
      nrow   = 7,
      ncol   = 1,
      heights = c(1, 0.05, 1, 0.05, 1, 0.1, 1)
    ) 
  
  return(combined_plt)
}

