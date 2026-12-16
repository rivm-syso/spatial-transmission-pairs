
extract_p_value <- function(smry) {
  # Extract the P value from the summary of a quantreg fit object 
  cf <- coefficients(smry)
  x  <- cf["stringency_indicator",]
  P_Value <- x["Pr(>|t|)"] %>% 
    as.numeric() %>% 
    # rouding so that it prints it properly. Not using e- notation. Seven digits is more than sufficient. 
    round(digits = 7)
  
  return(P_Value)
}