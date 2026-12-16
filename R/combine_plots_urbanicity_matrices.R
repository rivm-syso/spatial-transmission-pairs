

combine_plots_urbanicity_matrices <- function(
    transmission_pairs_visit,
    title = "Urbanicity matrices"
) {
  
  # Define the waves (peaks and troughs)
  wave_dates <- c("2020-09-11", "2020-10-12", "2020-11-18", "2020-12-18", "2021-02-11", "2021-04-18") %>% as.Date()
  wave_type <- c("Valley", "Peak", "Valley", "Peak", "Valley", "Peak")  # peak or valley of the extrema
  wave_type_num <- c(1, 1, 2, 2, 3, 3)
  wave_length <- 21 # days
  wave_size <- c(1180, 4279, 9206, 22076, 8151, 15416)  # number of transmission pairs in the wave.
  wave_names <- sprintf(
    "%s - %s. \nN = %s",
    format(wave_dates - floor(wave_length / 2), "%B %d"),
    format(wave_dates + floor(wave_length / 2), "%d, %Y"),
    wave_size
  )
  
  surrounding_dates <- function(date, number_of_days = 7) {
    # number_of_days should be odd. 
    # compute the sequence of 'number_of_days' days centered around date. 
    date <- date %>% as.Date()
    seq(date - days(floor(number_of_days / 2)), date + days(floor(number_of_days / 2)), by = 'day')
  }
  
  # Add a column with with extrema (peak/valley) each transmission pair belong (NA if it does not belong to any)
  transmission_pairs_visit_extra <- transmission_pairs_visit %>% 
    left_join(., 
              tibble(
                type = rep(wave_type, each = wave_length),
                num = rep(1:length(wave_type), each = wave_length),
                name = rep(wave_names, each = wave_length),
                size = rep(wave_size, each = wave_length),
                date = map(wave_dates, surrounding_dates, number_of_days = wave_length) %>%
                  unlist() %>%
                  as.Date()
              ), 
              by = join_by(infector_SO_estim == date)) %>% 
    filter(!is.na(num))
  
  
  # remove outer margins on each plot
  shrink_margins <- function(p) {
    p + theme(
      plot.margin = margin(0.5, 0.5, 0.5, 0.5), # from top clockwise
      panel.spacing = unit(1, "lines")  # spacing between facets (if any)
    )
  }
  
  plt_1 <- transmission_pairs_visit_extra %>%
    filter(num == 1) %>% 
    plot_urbanicity_matrix() %>% 
    shrink_margins()
  plt_2 <- transmission_pairs_visit_extra %>%
    filter(num == 2) %>% 
    plot_urbanicity_matrix() %>% 
    shrink_margins()
  plt_3 <- transmission_pairs_visit_extra %>%
    filter(num == 3) %>% 
    plot_urbanicity_matrix() %>% 
    shrink_margins()
  plt_4 <- transmission_pairs_visit_extra %>%
    filter(num == 4) %>% 
    plot_urbanicity_matrix() %>% 
    shrink_margins()
  plt_5 <- transmission_pairs_visit_extra %>%
    filter(num == 5) %>% 
    plot_urbanicity_matrix() %>% 
    shrink_margins()
  plt_6 <- transmission_pairs_visit_extra %>%
    filter(num == 6) %>% 
    plot_urbanicity_matrix() %>% 
    shrink_margins()
  
  
  # 1. Extract legend as a grob
  leg_grob <- cowplot::get_legend(plt_1)
  legend_1 <- ggplot() +
    theme_void() +
    annotation_custom(
      grob = leg_grob,
      xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
    )
  
  # Title on first plot, no x‑axis labels on top row
  plt_1 <- plt_1 +
    labs(title = "") +
    theme(
      #axis.title.x  = element_blank(),
      #axis.text.x   = element_blank(),
      #axis.ticks.x  = element_blank(),
      legend.position = "none"
      #plot.title    = element_text(hjust = 0.5, vjust = 2, size = 12)
    ) +
    annotation_custom(
     grob = grid::grobTree(
       grid::textGrob(
         "Troughs", x = -0.03, y = 1.07, just = "right",
         gp = grid::gpar(cex = 0.9)
       )
     ),
     xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
    )

  plt_3 <- plt_3 +
    labs(title = "") +
    theme(
      #axis.title.x  = element_blank(),
      axis.title.y  = element_blank(),
      #axis.text.x   = element_blank(),
      axis.text.y   = element_blank(),
      #axis.ticks.x  = element_blank(),
      axis.ticks.y  = element_blank(),
      legend.position = "none",
      plot.title    = element_text(hjust = 0.5, vjust = 2, size = 12)
    ) 
  
  plt_5 <- plt_5 +
    labs(title = "") +
    theme(
      axis.title.y  = element_blank(),
      axis.text.y   = element_blank(),
      axis.ticks.y  = element_blank()
    ) 
  
  plt_2 <- plt_2 +
    labs(title = "") +
    theme(
      legend.position = "none"
    )  +
    annotation_custom(
      grob = grid::grobTree(
        grid::textGrob(
          "Peaks", x = -0.03, y = 1.07, just = "right",
          gp = grid::gpar(cex = 0.9)
        )
      ),
      xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
    )
  
  plt_4 <- plt_4 +
    labs(title = "") +
    theme(
      axis.title.y  = element_blank(),
      axis.text.y   = element_blank(),
      axis.ticks.y  = element_blank(),
      legend.position = "none"
    )
  
  plt_6 <- plt_6 +
    labs(title = "") +
    theme(
      axis.title.y  = element_blank(),
      axis.text.y  = element_blank(),
      axis.ticks.y  = element_blank(), 
      legend.position = "none"
    ) +
    annotation_custom(
      grob = grid::grobTree(
        grid::rectGrob(
          x = 1.05, y = 0.75, width = 0.28, height = 0.04,
          just = "left", gp = grid::gpar(fill = "pink", col = NA)
        ),
        grid::rectGrob(
          x = 1.33, y = 0.75, width = 0.28, height = 0.04,
          just = "left", gp = grid::gpar(fill = "darkred", col = NA)
        ),
        grid::textGrob(
          "<10km", x = 1.05, y = 0.82, just = "left",
          gp = grid::gpar(cex = 0.8)
        ),
        grid::textGrob(
          "≥10km", x = 1.61, y = 0.82, just = "right",
          gp = grid::gpar(cex = 0.8)
        )
      ),
      xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
    )
  
  # legend_2 <- ggplot() +
  #   theme_void() +                    # no axes, background, etc.
  #   coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
  #   annotation_custom(
  #     grob = grid::grobTree(
  #       grid::rectGrob(
  #         x = 0.05, y = 0.05, width = 0.45, height = 0.1,
  #         just = "left", gp = grid::gpar(fill = "pink", col = NA)
  #       ),
  #       grid::rectGrob(
  #         x = 0.50, y = 0.05, width = 0.45, height = 0.1,
  #         just = "left", gp = grid::gpar(fill = "darkred", col = NA)
  #       ),
  #       grid::textGrob(
  #         "<10km", x = 0.05, y = 0.20, just = "left",
  #         gp = grid::gpar(cex = 0.8)
  #       ),
  #       grid::textGrob(
  #         "≥10km", x = 0.95, y = 0.20, just = "right",
  #         gp = grid::gpar(cex = 0.8)
  #       )
  #     ),
  #     xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
  #   )
  
  # 
  # # Build dummy plot (blank, no margins)
  # dummy_1 <- ggplot() +
  #   theme_void() +
  #   theme(
  #     plot.margin = margin(0.0, 0.0, 0.0, 0.0)
  #   )
  # 
  # dummy_2 <- ggplot() +
  #   theme_void() +
  #   theme(
  #     plot.margin = margin(0.0, 0.0, 0.0, 0.0)
  #   )
  # 
  # layout <- c(    
  #   area(t = 1, l = 1, b = 3, r = 2),
  #   area(t = 1, l = 3, b = 3, r = 4),
  #   area(t = 1, l = 5, b = 3, r = 6),
  #   area(t = 1, l = 7, b = 3, r = 8),
  #   area(t = 4, l = 1, b = 6, r = 1),
  #   area(t = 4, l = 2, b = 6, r = 3),
  #   area(t = 4, l = 4, b = 6, r = 5),
  #   area(t = 4, l = 6, b = 6, r = 7), 
  #   area(t = 4, l = 8, b = 5, r = 8), 
  #   area(t = 6, l = 8, b = 6, r = 8) 
  # )
  # 
  # # layout <- c(    
  # #   area(t = 1, l = 1, b = 2, r = 2),
  # #   area(t = 1, l = 3, b = 2, r = 4),
  # #   area(t = 1, l = 5, b = 2, r = 6),
  # #   area(t = 1, l = 7, b = 2, r = 8),
  # #   area(t = 3, l = 1, b = 4, r = 1),
  # #   area(t = 3, l = 2, b = 4, r = 3),
  # #   area(t = 3, l = 4, b = 4, r = 5),
  # #   area(t = 3, l = 6, b = 4, r = 7), 
  # #   area(t = 3, l = 8, b = 3, r = 8), 
  # #   area(t = 4, l = 8, b = 4, r = 8) 
  # # )
  # 
  # # plot(layout) # to show where each plot will end up.
  # 
  # combined_plt <- dummy_1 + plt_2 + plt_4 + plt_6 + dummy_2 + plt_1 + plt_3 + plt_5 + legend_1 + legend_2 +
  #   plot_layout(design = layout) &
  #   theme(plot.margin = margin(0.2, 2.0, 0.2, 0.2),
  #         panel.spacing = unit(0.5, "lines"))
  
  # Build grid: 2 rows × 3 columns
  combined_plt  <- (
     plt_1 | plt_3 | plt_5
  ) /
    (
     plt_2 | plt_4 | plt_6
    ) +
    theme(
      plot.margin = margin(0.5, 0.5, 0.5, 3.5), # extra room on the left and right to include extra titles/legends.
    )
  

  combined_plt
} 

#combine_plots_urbanicity_matrices(tp_visit)

