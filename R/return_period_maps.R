source("R/historical_return_periods.R")

compute_data_for_map_hist <- function() {  
  hist_gfdl <- get_data("data/hist_gfdl/","outlist_day40_", spatial_average = FALSE)
  hist_ipsl <- get_data("data/hist_ipsl/","outlist_day40_", spatial_average = FALSE)
  hist_mri <- get_data("data/hist_mri/","outlist_day40_", spatial_average = FALSE)
  hist_mpi <- get_data("data/hist_mpi/","outlist_day40_", spatial_average = FALSE)
  hist_uke <- get_data("data/hist_uke/","outlist_day40_", spatial_average = FALSE)
  
  # Average for every plot over the 5 datasets
  ### Change everything to average instead of median??? ###
  
  # Apply gamma distribution to every plot -> try to call function from historical_return_periods.R
  
  # Select the return period for return level of 2018 -> return_periods[149]
  
  
}