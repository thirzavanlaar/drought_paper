# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) 

# target objects computed by the main pipeline that are needed here
b3_ecke_raum <- tar_read(b3_ecke_raum, store = "main")
threshold_2018 <- tar_read(threshold_2018, store = "main")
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
               "sp")
)

# R source code.
tar_source("R/return_period_maps.R")
tar_source("R/data_preprocessing.R")

# Target list.
tar_plan(
  #################
  ### Figure 4 ####
  #################
  map_hist = compute_data_for_map_rp(
    scenario="hist",
    b3_ecke_raum=b3_ecke_raum, 
    threshold_2018=threshold_2018,
    shp_growth_area=shp_growth_area, 
    store_data=TRUE,
    filename="plot_input/map_rp_hist.rds"
    ),
  map_ssp126 = compute_data_for_map_rp(
    scenario="ssp126",
    b3_ecke_raum=b3_ecke_raum, 
    threshold_2018=threshold_2018,
    shp_growth_area=shp_growth_area, 
    store_data=TRUE,
    filename="plot_input/map_rp_ssp126.rds"
  ),
  map_ssp245 = compute_data_for_map_rp(
    scenario="ssp245",
    b3_ecke_raum=b3_ecke_raum, 
    threshold_2018=threshold_2018,
    shp_growth_area=shp_growth_area, 
    store_data=TRUE,
    filename="plot_input/map_rp_ssp245.rds"
  ),
  map_ssp370 = compute_data_for_map_rp(
    scenario="ssp370",
    b3_ecke_raum=b3_ecke_raum, 
    threshold_2018=threshold_2018,
    shp_growth_area=shp_growth_area, 
    store_data=TRUE,
    filename="plot_input/map_rp_ssp370.rds"
  ),
  map_ssp585 = compute_data_for_map_rp(
    scenario="ssp585",
    b3_ecke_raum=b3_ecke_raum, 
    threshold_2018=threshold_2018,
    shp_growth_area=shp_growth_area, 
    store_data=TRUE,
    filename="plot_input/map_rp_ssp585.rds"
  ),
  ############################################################
  # maps for difference because of conversion
  map_conversion_hist = compute_data_for_map_rp_conversion(
    scenario="hist",
    scenario_conversion="fast_pinespruce",
    b3_ecke_raum=b3_ecke_raum, 
    shp_growth_area=shp_growth_area, 
    store_data=TRUE,
    filename="plot_input/map_rp_diff_hist_fastpinespruce.rds"
  ),
  map_conversion_ssp126 = compute_data_for_map_rp_conversion(
    scenario="ssp126",
    scenario_conversion="fast_pinespruce",
    b3_ecke_raum=b3_ecke_raum, 
    shp_growth_area=shp_growth_area, 
    store_data=TRUE,
    filename="plot_input/map_rp_diff_ssp126_fastpinespruce.rds"
  ),
  map_conversion_ssp245 = compute_data_for_map_rp_conversion(
    scenario="ssp245",
    scenario_conversion="fast_pinespruce",
    b3_ecke_raum=b3_ecke_raum, 
    shp_growth_area=shp_growth_area, 
    store_data=TRUE,
    filename="plot_input/map_rp_diff_ssp245_fastpinespruce.rds"
  ),
  map_conversion_ssp370 = compute_data_for_map_rp_conversion(
    scenario="ssp370",
    scenario_conversion="fast_pinespruce",
    b3_ecke_raum=b3_ecke_raum, 
    shp_growth_area=shp_growth_area, 
    store_data=TRUE,
    filename="plot_input/map_rp_diff_ssp370_fastpinespruce.rds"
  ),
  map_conversion_ssp585 = compute_data_for_map_rp_conversion(
    scenario="ssp585",
    scenario_conversion="fast_pinespruce",
    b3_ecke_raum=b3_ecke_raum, 
    shp_growth_area=shp_growth_area, 
    store_data=TRUE,
    filename="plot_input/map_rp_diff_ssp585_fastpinespruce.rds"
  ),

  
  
  # now run Plot_fig4.R separately
)









