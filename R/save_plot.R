#################################################################

#' Save a ggplot Object to File
#'
#' This function saves a ggplot object to disk with a specified file name, path, and extension. 
#' It checks for valid file extensions and avoids saving if `do_not_save` is set to `TRUE`.
#'
#' @param plt A ggplot object to be saved.
#' @param plot_name The name of the plot file (character string). Extension is added if not present.
#' @param path The directory path where the plot will be saved.
#' @param extension File extension for the saved plot (e.g., "png", "pdf"). Defaults to "png".
#' @param dpi Dpi resolution of the plot.
#' @param width Width of the plot.
#' @param height Height of the plot.
#' @param do_not_save Logical. If `TRUE`, the plot is not saved. Defaults to `FALSE`.
#'
#' @return The input ggplot object (invisibly).
#' @export
#' 
#################################################################


save_plot <- function(
  plt, 
  plot_name, 
  path, 
  extension = "png", 
  dpi = 300,   
  width = NA,
  height = NA,
  do_not_save = FALSE
  ) {
  
  # remove dot in front of extension, if present
  if (substr(extension, 1, 1) == ".") {
    extensions <- substr(extension, 2, length(extension))
  } 
  
  # save plot if do_not_save == FALSE, else do nothing
  if (isFALSE(do_not_save)) {
    # test if plot_name contains an extension
    extensions <- c("pdf", "jpeg", "tiff", "png")
    for (ext in extensions) {
      # add a . in front of the extension
      ext <- paste0(".", ext)   
      # length of plot name
      nn <- length(plot_name)
      # if plot_string ends with the extension, then break
      if (ext == substr(plot_name, nn - length(ext) + 1, nn)) {
        file_name = plot_name
        break
      } else {
        file_name = paste0(plot_name, ".", extension)
      }
    }
    
    filename = paste
    ggsave(plot = plt, 
           filename = file_name, 
           path = path, 
           dpi = dpi,   
           width = width,
           height = height)
    
  }
  
  # return unaltered plot
  return(plt)
  
}
  
