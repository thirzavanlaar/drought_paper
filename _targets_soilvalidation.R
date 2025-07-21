# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) 

# target objects computed by the main pipeline that are needed here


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
               "sp",
               "ncdf4",
               "raster",
               "fields")
)

# R source code.
tar_source("R/soil_moisture_validation.R")

# Target list.
tar_plan(
  ################################
  ### Soil moisture validation ###
  ################################
  climsoil = get_climsoil(),
  gerpolyWGS = get_gerpoly(),
  
  list_grace = read_grace(),
  list_somo = read_somo(),
  list_4c = read_4c_soilmoisture(climsoil),
  date_axes = date_axes_grace(),
  plot_yearly = plot_yearly_zmin(list_grace[[2]], list_4c[[1]], list_somo[[1]], date_axes[[1]], date_axes[[2]], date_axes[[6]]),
  plot_daily = plot_daily_zmin(list_grace[[2]], list_somo[[1]], list_4c[[1]], date_axes[[6]], date_axes[[4]]),
  
  map_somo = make_map_somo(list_somo[[2]], gerpolyWGS),
  map_grace = make_map_grace(date_axes[[4]], list_grace[[1]], date_axes[[5]]),
  map_4c = make_map_4c(climsoil),
  
  # Make correlation maps
  ts_somo_4c_empty = make_empty_4c_somo(date_axes[[6]]),
  ts_grace_4c_empty = make_empty_4c_grace(date_axes[[4]], date_axes[[5]]),
  ts_grace_somo_empty = make_empty_somo_grace(date_axes[[4]], date_axes[[5]]),
  dis.4c = get_dis4c(climsoil),
  dis.4c.grace = get_dis4c_grace(climsoil),
  dis.somo = get_dis_somo(),
  
  tssomo = make_tssomo(ts_somo_4c_empty),
  ts4c = make_ts4c(list_4c[[2]], ts_somo_4c_empty, dis.4c),
  tsgrace = make_tsgrace(ts_grace_4c_empty, list_grace[[1]], date_axes[[5]]),
  ts_4c_grace = make_ts_4c_grace(ts_grace_4c_empty, list_grace[[1]], list_4c[[2]], dis.4c.grace, date_axes[[6]], date_axes[[4]], date_axes[[5]]),
  ts_somo_grace = make_ts_somo_grace(date_axes[[6]], date_axes[[4]], ts_grace_somo_empty, tssomo, dis.somo, date_axes[[5]]),
  
  reg4csomo = make_regsomo4c(ts4c, tssomo, ts_somo_4c_empty),
  reggrace4c = make_reggrace4c(tsgrace, ts_4c_grace),
  reggracesomo = make_reggracesomo(tsgrace, ts_somo_grace),
)
