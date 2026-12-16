

format_coefficients <- function(smry) {
  # get the coefficients from the summary of a quantreg fit object 
  cf <- coefficients(smry)
  # select the row with stringency indicator
  x  <- cf["stringency_indicator",]
  # format as a character: coef (std error)
  sprintf("%.2f (%.2f)", x["Value"], x["Std. Error"])
  
}