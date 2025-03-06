
source("R/fit_glm_wuchsgebiet.R")

maps_conversion <- function() {
  simdat <- get_simdat()
  wehamdata <- get_weham()
  dwdall <- get_dwdall_2023()
  climdwd_df <- get_climdwd_df()
  
  inalldf <- data_wuchsgebiet(wg, simdat, wehamdata, dwdall, climdwd_df)

}