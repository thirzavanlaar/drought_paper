# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) # Load other packages as needed.

b3_ecke_raum <- tar_read(b3_ecke_raum, store = "store_a")
threshold_2018 <- tar_read(threshold_2018, store = "store_a")
shp_growth_area <- tar_read(shp_growth_area, store = "store_a")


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

# Target list.
tar_plan(
  
  # Create maps out of dataframes
  #b3_ecke_raum = calculate_b3_ecke_raum(),
  #shp_growth_area = get_shp_growth_area(),
 
 
  #################
  ### Figure 4 ####
  #################
  
  # Put all of these in a loop?
  
  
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
  )
  # now run Plot_fig4.R separately
)









