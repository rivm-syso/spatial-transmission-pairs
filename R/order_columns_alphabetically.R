###########################################################
#'
#' @param tib A tibble
#'
#' @return
#' The same tibble with all columns from the input \code{tib} ordered alphabetically.}
#' }
#'
###########################################################

order_columns_alphabetically <- function(tib) {
  # order columns alphabetically
  tib <- tib[, order(colnames(tib))]
  
  return(tib)
}