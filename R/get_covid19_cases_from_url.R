#################################################################################
#' Download Dutch COVID-19 individual-level case data from a specified URL.
#'
#' Reads and returns data published by the Dutch RIVM (Rijksinstituut voor Volksgezondheid en Milieu).
#'
#' @param url Character string specifying the URL to the RIVM COVID-19 case data CSV file. Default is \code{"https://data.rivm.nl/covid-19/COVID-19_casus_landelijk_tm_03102021.csv"}.
#'
#' @return A tibble containing the individual-level COVID-19 case data.
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Downloads the CSV file from the specified URL.
#'   \item Reads the data using a semicolon (\code{;}) as delimiter.
#'   \item Converts the data to a tibble for easier handling in R.
#' }
#'
#' @examples
#' indiv_cases <- get_covid19_cases_from_url()
#' head(cases)
#################################################################################

get_covid19_cases_from_url <- function(
    url = "https://data.rivm.nl/covid-19/COVID-19_casus_landelijk_tm_03102021.csv"
    ) {

  # Report on progress
  message("Downloading an open-source data set with Dutch individual-level COVID-19 cases from: ", url)
  
  # Reading the data from the RIVM website.
  individual_cases_covid19 <- readr::read_delim(
    url, 
    delim = ";", 
    show_col_types = FALSE, 
    progress = TRUE) %>% 
  as_tibble() 
  
  return(individual_cases_covid19)
}



