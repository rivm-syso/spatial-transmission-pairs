################################################################################

#' #### Script for initialization (Part 1/5 of main script) ####
#' 
#' ## This script:
#'    1. Loads all functions in the R directory
#'    2. Installs and loads specified versions of R packages. 
#'       Necessary packages are installed (if not yet installed) and loaded.
#'       Suggested packages are only installed, and not loaded. 
#'    3. Declares conflict preferences. It uses select and filter from dplyr

################################################################################

## Step 0. Report on what is being done by this script ##
message("Running script 1/5 of the main analysis: Initializing project by loading functions and packages.")

## Step 1. Loading all required functions
for (fil in list.files("./R", recursive = FALSE)) {
  # Source all files that end in .R in the R directory, and ignore subfolders)
  if (substr(fil, nchar(fil)-1, nchar(fil)) == ".R") {
    source(paste0(getwd(), "/R/", fil ))      # recursive = TRUE, ensures that all sub directories are searched as well.
  } 
}

# remove last file from memory. 
rm(fil)


## Step 2. Install and/or loading specified versions of R packages.

# 2a. Defining packages and versions. 

#     The necessary packages are both installed and loaded, because they are needed
#     for data preprocessing and analysis scripts.
necessary_packages <- c(  
  'conflicted_1.2.0',         # For dealing with conflicting packages
  'patchwork_1.3.2',          # For combining and arranging multi-plots
  'cowplot_1.2.0',            # For extracting legends from plots 
  'quantreg_6.1',             # For performing quantile regression
  'ggnewscale_0.5.2',         # For color scales while plotting
  'SparseM_1.84-2',           # Required for quantreg
  'stats_4.5.1',              # Required for zoo package
  'tidyverse_2.0.0',          # For the tidyverse with ggplot2, tidyr, dplyr etc.
  'zoo_1.8.15'                # For computing rolling mean
  )

#    The suggested packages are only installed, and not loaded, because they 
#    are only needed for specific tasks. They will be loaded when required. 
suggested_packages <- c(
  # Suggested packages. Only needed for specific tasks.
  'config_0.3.2',             # For working with config and yaml files
  'flextable_0.9.10',         # For formatting tables
  'fst_0.9.8',                # For working with fst files
  'knitr_1.51',               # For (re)creating the manuscript using R markdown
  'officer_0.7.5'             # For editing Word files from R
)

# 2b. Installing R packages, prompting the user to upgrade, downgrade, or install the package as needed. 
necessary_packages |> 
  sapply(install_or_update_package_version) |> 
  invisible()

suggested_packages |> 
  sapply(install_or_update_package_version) |> 
  invisible()

# 2c. Loading only necessary packages. (First remove the version number from the strings.)
sub("_.*", "", necessary_packages ) |>
  lapply(library, character.only = TRUE) |>
  invisible()

# 2d. Remove necessary_packages and suggested_packages from global environment
rm(necessary_packages)
rm(suggested_packages)

## 3. Declare conflict preferences
conflicted::conflicts_prefer(dplyr::select)
conflicted::conflicts_prefer(dplyr::filter)

message("Script 1/5 has been completed.")
