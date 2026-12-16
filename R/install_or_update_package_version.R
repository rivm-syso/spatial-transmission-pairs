################################################################################

#' Load and Manage a Specific Version of an R Package
#'
#' The function compares locally installed versions to versions used in the repository.
#' Loads a specified version of an R package, prompting the user to upgrade, downgrade, or install the package as needed.
#' The function uses the `remotes` package to handle version installation from CRAN.
#' This function requires packages to be consistent in their version formats, of the form "package_version", e.g., "dplyr_1.0.7".
#'
#' @param package_version A string specifying the package and version in the format "package_version", e.g., "dplyr_1.0.7".
#'
#' @details
#' - If the required package is not installed, the user is prompted to install it.
#' - If the installed version is older than required, the user is prompted to upgrade.
#' - If the installed version is newer than required, the user is prompted to downgrade.
#' - If the installed version matches, the package is loaded.
#'
#' @return No return value. The function loads the specified package version into the session.
#'
#' @examples
#' \dontrun{
#' load_package_version("dplyr_1.0.7")
#' }
#'

################################################################################

install_or_update_package_version <- function(package_version) {
  
  # Split the package_version into a package and a version on "_"
  package <- unlist(strsplit(package_version, split = "_"))[1]
  required_version <- unlist(strsplit(package_version, split = "_"))[2]
  # Define total sum to compare versions (higher number is newer version). "
  required_digits <- as.integer(strsplit(required_version, "[-.]")[[1]])
  # Fix vector to length of 3
  required_digits <- c(required_digits, rep(0, 3-length(required_digits)))
  required_version_total <- sum(rev(100^(0:2))*required_digits)
  
  if(package %in% installed.packages()) {
    
    installed_version <- packageVersion(package) 
    installed_digits <- unlist(installed_version)
    # fix vector to length of 3
    installed_digits <- c(installed_digits, rep(0, 3-length(installed_digits)))
    installed_version_total <- sum(rev(100^(0:2))*installed_digits)
    
    if(installed_version_total < required_version_total)
      
      if (menu(c("Yes", "No"),
               title= paste0("Installed version of ", package, " is ", installed_version,", older than version ", required_version, " used in repository. Do you want to upgrade?")) == "1") {
        require(remotes)
        install_version(package, version = required_version, repos = "http://cran.us.r-project.org")
      } else {
        print(paste0("Using older version of ", package))
      }
    
    if(installed_version_total > required_version_total)
      
      if (menu(c("Yes", "No"),
               title= paste0("Installed version of ", package, " is ", installed_version,", newer than version ", required_version, " used in repository. Do you want to downgrade?")) == "1") {
        require(remotes)
        install_version(package, version = required_version, repos = "http://cran.us.r-project.org")
      } else {
        print(paste0("Using newer version of ", package))
      }
    
   # library(package, character.only = TRUE)
    
  } else {
    
    if (menu(c("Yes", "No"),
             title= paste0("Package ", package, " is not installed. Do you want to install?")) == "1") {
      require(remotes)
      install_version(package, version = required_version, repos = "http://cran.us.r-project.org")
    } else {
      print(paste0("Cancelling installation of ", package, ". Some code in repository will not work."))
      }
    
  }
  
}
