# Run scripts to load and preprocess data, and perform the analysis (create tables, figures)

source("scripts/01_initialize.R")
source("scripts/02_load_data.R")
source("scripts/03_preprocess_data.R")
source("scripts/04_create_figures.R")
source("scripts/05_perform_stratified_quantile_regression.R")

# Script 06_create_original_and_randomized_transmission_pairs is not part of the main analysis. It functions independently to (re)construct transmission pair data
