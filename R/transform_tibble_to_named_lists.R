########################################################################################
#' Convert Tibble Rows to Named Lists
#'
#' This function takes a tibble and converts each row into a named list, where the names correspond to the column names.
#' The values are the row values. The result is a list of length equal to the number of rows in the original tibble.
#'
#' @param tbl A tibble or data.frame to convert.
#' @return A list of named lists, each representing a row of the input tibble.
#' @examples
#' 
#' library(tibble)
#' my_tbl <- tibble(a = 1:3, b = 4:6, c = 7:9)
#' row_list <- transform_tibble_to_named_lists(my_tbl)
#' print(row_list)
#' 
########################################################################################

transform_tibble_to_named_lists <- function(tbl) {
  # For each row, create a named list with column names as names
  lapply(seq_len(nrow(tbl)), function(i) {
    as.list(tbl[i, , drop = FALSE]) # Extract row as list, keep names
  })
}