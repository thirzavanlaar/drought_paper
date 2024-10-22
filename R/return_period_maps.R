source("R/historical_return_periods.R")

compute_data_for_map_hist <- function() {  
  hist_gfdl <- get_data("data/hist_gfdl/","outlist_day40_", spatial_average = FALSE)
  hist_ipsl <- get_data("data/hist_ipsl/","outlist_day40_", spatial_average = FALSE)
  hist_mri <- get_data("data/hist_mri/","outlist_day40_", spatial_average = FALSE)
  hist_mpi <- get_data("data/hist_mpi/","outlist_day40_", spatial_average = FALSE)
  hist_uke <- get_data("data/hist_uke/","outlist_day40_", spatial_average = FALSE)
  all_hist <- list(hist_gfdl, hist_ipsl, hist_mri, hist_mpi, hist_uke)
  
  # Average for every plot over the 5 datasets
  array_3D <- array(unlist(all_hist), c(114, 48503, 5))
  hist_avg <- apply(array_3D, 1:2, median)
  
  # Apply gamma distribution to every plot -> call function from historical_return_periods.R
  hist_avg <- as.data.frame(hist_avg)
  # commented out because takes a long time:
  
  #return_periods <- calculate_return_periods_map(hist_avg)
  
  # But the result is that more than half (24916 out of 48503 plots) can't be solved. Giving starting parameters
  # only reduces this with 8 plots. 
  
  
  
  # Select the return period for return level of 2018 -> return_periods[149]
  
  return(hist_avg)
}