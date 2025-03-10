# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) 

# target objects computed by the main pipeline that are needed here
b3_ecke_raum <- tar_read(b3_ecke_raum, store = "main")
shp_growth_area <- tar_read(shp_growth_area, store = "main")

tar_option_set(
  # Packages that your targets need for their tasks.
  packages = c("tibble", 
               "fitdistrplus", 
               "tidyverse", 
               "RColorBrewer", 
               "caTools",
               "terra",
               "dplyr",
               "plyr",
               "sf",
               "magrittr")
)

# packages = c("tibble", 
#              "tidyverse", 
#              "RColorBrewer", 
#              "terra",
#              "dplyr",
#              "plyr",
#              "sf",
#              "sp",
#              "MASS",
#              "pscl")


# R source code.
tar_source("R/fit_glm_wuchsgebiet.R")
tar_source("R/maps_conversion.R")

# Target list.
tar_plan(
  #################
  ### Figure 5 ####
  #################
  
  #simdat = get_simdat(),
  #wehamdata = get_weham(),
  #dwdall = get_dwdall_2023(),
  #climdwd_df = get_climdwd_df(),
  
  #run anova script and make figure and such,
  maps_conversion = make_maps_conversion(), 
)









