# Spatial patterns of COVID-19 transmission in the Netherlands: associations with restrictions on household visits

This README describes the contents and working of this repository. This repository contains the code developed for the study of the spatial patterns of COVID-19 transmission pairs in the Netherlands, as described in ["Spatial patterns of COVID-19 transmission in the Netherlands: associations with restrictions on household visits"](https://nolink), by [Ward J.P. Spee](mailto:ward.spee@rivm.nl), Jantien A. Backer, and Jacco Wallinga. 
Due to GDPR restrictions the original transmission data used in this project is undisclosed, but we have included randomized data to be able to repeat the analyses (See, Data). 

## Repository contents

-   `scripts`. This folder contains scripts for carrying out the analysis (1-5), and constructing transmission pairs (6). Scripts 1 to 5 should be ran in order. Scripts 6 can be ran independently, and is not needed for carrying out the analysis. Therefore, it is not included in script 0. A description of the scripts:

    0.  Running the analyses. This script runs scripts 1-5.
    1.  Project initialization. This script loads functions, installs packages if necessary, and sets preferences.
    2.  Data loading. This script reads transmission pair data, COVID-19 cases time series and control measures information.
    3.  Data preprocessing. This script combines the datasets from the previous script.
    4.  Figure creation. This script creates various time series plots that are stored in `manuscript\figures\figures_copies`. Premade versions of these figures are stored in `manuscript\figures`.
    5.  Quantile regression analyses. This script carries out the  quantile regression analysis and sensitivity analyses simultaneously. The results are stored in tables in `manuscript\tables\tables_copies`. Premade versions of these tables are stored in `manuscript\tables`. Running this script takes roughly three hours.

-   `manuscript`. This folder contains an R-markdown files and related files and folders to recreate the manuscript.

    -   `manuscript_v2.Rmd`. An R markdown file to recreate the manuscript by knitting.
    -   `figures`. This folder contains the premade figures from the manuscript based on both the original and randomized transmission pairs. Moreover, it contains a subfolder `figures_copies` where identical copies of these figures are stored that are created by running script 4.
    -   `tables`. This folder contains the premade data files that form the basis for the tables in the manuscript. Moreover, this folder contains a subfolder `tables_copies` where identical copies are stored that are created by running analysis script 5.
    -   `references.bib`. This file contains the references of the manuscript.

-   `R`. This folder contains the R functions used in the scripts. 

-   `data`. This folder contains the datasets in .csv format (see also, Data). The datasets are loaded in script 2 and processed and combined in script 3.

    -   `tp_visit_randomized.csv`. This file contains 139.595 randomized transmission pairs which likely happened during a household visit. Each transmission pair contains information about age group and urbanicity level information from both the infectee and infector. Moreover, it contains the estimated date of transmission and the Euclidian distance between the residences of the infector and infectee. Both the transmission distance and date of transmission have been randomized. Some transmission pairs have been removed, because the randomization caused them to fall outside of the analysis window.
    -   `control_measures.csv`. This file contains relevant information regarding control measures, such as date of implementation, type (relaxing / tightening) and a description.
    -   `timeseries_covid19_cases.csv`. This file contains daily timeseries of the number of COVID-19 cases in the Netherlands, including various derived time series such as weekly rolling mean and first order differences.

-   `configs`. This folder contains the config files for this project.

    -   `parameters.yml`. This config file contains the global parameters for this project. The parameters are loaded in script 2.

-   `citations.cff`. TO BE FINISHED AT THE MOMENT OF PUBLISHING. This file contains the necessary information for citing this repository.

-   `license.md`. This file contains the license for this repository.

All code has been written in the programming language [R](https://www.r-project.org/about.html); see Requirements for detailed specification.

## Data

The following datasets are used in this repository and the manuscript.

-   COVID-19 transmission pairs in the Netherlands from September 2020 to May 2021 which likely happened during a household visit. There are two analogous versions of this dataset.

    1.  Undisclosed original transmission pairs. These were constructed using undisclosed COVID-19 case data. The original transmission pairs are not included in this repository for GDPR reasons. Instead, randomized transmission pairs are included in the `data` folder.
    2.  Openly available randomized transmission pairs. These were constructed using the original transmission pairs using random perturbation methods, while maintaining relations between variables. 

    See `Usage` on how to select which data set is used. 

-   Open data on control measures regarding households visits from the start of COVID-19 in the Netherlands until June 2021. These data were collected and summarized based on the [timeline](https://www.rijksoverheid.nl/onderwerpen/coronavirus-tijdlijn) of control measures by the Dutch government.

-   Open data on individual COVID-19 cases by the [RIVM](https://data.rivm.nl/covid-19/), in order to construct time series of the daily number of COVID-19 test positive cases. In script 2, the preprocessed time series are loaded from the data folder. In case this file is not present, then the individual case data is downloaded from the RIVM website, preprocessed, and saved in the data folder.

-   Open data on urbanicity levels (1 urban - 5 rural) by postal code from the Dutch [Central Bureau of Statistics](https://www.cbs.nl/). These urbanicity levels were added to the transmission pairs based on the postal codes of the infectors and infectees.

The raw data with detailed individual level case data (used to construct the transmission pairs) are not publicly available due to GDPR restrictions.

## Usage

By running script 0, the data are loaded, the analyses are repeated and the results (tables and figures) are stored. This takes roughly three hours. Note that the results (figures, regression and sensitivity analyses) generated by this script are based on the randomized transmission pairs. Therefore, they will be different from the results in the manuscript. In case the analyses are repeated for different parameters, it is advisable to remove previous data and values to ensure that the used datasets and parameters are matching correctly. 

The manuscript and supplementary material can be recreated by knitting the R markdown in the manuscript folder. 

## Requirements {#requirements}

The code has been developed and runs under the RIVM R-Studio servers.

```         
R version 4.5.2 (2025-10-31) [Not] Part in a Rumble 
Platform: x86_64-redhat-linux-gnu (64-bit)
Running under: Red Hat Cloud Infrastructure
```

Next to the R base packages, the following packages(\_versions) are used in this repo:

```         
- 'conflicted_1.2.0'         # for dealing with conflicting packages
- 'config_0.3.2'             # for working with config and yaml files
- 'flextable_0.9.10'         # for tabular reporting in markdown
- 'ggnewscale_0.5.2',        # for color scales while plotting
- 'fst_0.9.8'                # for working with fst files 
- 'knitr_1.51',              # for (re)creating the manuscript using R markdown
- 'officer_0.7.5'            # for editing Word files from R
- 'patchwork_1.3.0'          # for combining and arranging multi plots
- 'quantreg_6.1'             # for performing quantile regression
- 'SparseM_1.84-2'           # required for quantreg
- 'stats_4.5.0'              # required for zoo package
- 'tidyverse_2.0.0'          # for the tidyverse with ggplot2, tidyr, dplyr etc.
- 'zoo_1.8-15'               # for computing rolling mean
```

## Funding

This study was funded by the Ministry of Health, Welfare and Sport (VWS) in the Netherlands.

## Feedback

If you encounter a clear bug, please file an issue with a minimal reproducible example on GitLab.
