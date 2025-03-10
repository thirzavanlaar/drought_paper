library(dplyr)
source("R/fit_glm_wuchsgebiet.R")

make_maps_conversion <- function() {
  simdat <- get_simdat()
  wehamdata <- get_weham()
  dwdall <- get_dwdall_2023()
  climdwd_df <- get_climdwd_df()
  
  #all_wg <- seq(1,88) #TODO change this by using nr of wuchsgebiete
  all_wg <- seq(12,20) 
  conversion_2018 <- data.frame(
    wg=all_wg, 
    dr_n=0,
    dr_l=0)
  
  
  # start loop:
  for (wg in all_wg) {
    print(wg)
    #wg <- 12
    inalldf <- data_wuchsgebiet(wg, simdat, wehamdata, dwdall, climdwd_df)
    glm_n <- get_glm_n(inalldf)
    glm_l <- get_glm_l(inalldf)
  
    # Predict dr for conversion
    inalldf_2018 <- inalldf[inalldf$year==2018,]
    
    #inalldf_2018$prop_lb[which(inalldf_2018$prop_nb==1.0)] <- 0.0
    #inalldf_2018$prop_nb[which(inalldf_2018$prop_lb==1.0)] <- 0.0
    
    inalldf_2018$age_nb[which(is.na(inalldf_2018$age_nb))] <- inalldf_2018$age_lb[which(is.na(inalldf_2018$age_nb))]
    inalldf_2018$age_lb[which(is.na(inalldf_2018$age_lb))] <- inalldf_2018$age_nb[which(is.na(inalldf_2018$age_lb))]
    
    
    covars_n <- c('age_nb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
    input_data_n <- as.data.frame(scale(dplyr::select(inalldf_2018, covars_n)))
    input_data_n$prop_nb <- 1.0
    inalldf_2018$dr_pred <- exp(predict(glm_n,input_data_n))
    dr_n_wg <- mean(inalldf_2018$dr_pred)
    
    
    
    covars_l <- c('age_lb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
    input_data_l <- as.data.frame(scale(dplyr::select(inalldf_2018, covars_l)))
    input_data_l$prop_lb <- 1.0 #is this correct now?
    inalldf_2018$dr_pred <- exp(predict(glm_l,input_data_l))
    dr_l_wg <- mean(inalldf_2018$dr_pred)
    
    conversion_2018[conversion_2018$wg==wg, 'dr_n'] <- dr_n_wg
    conversion_2018[conversion_2018$wg==wg, 'dr_l'] <- dr_l_wg

  }
  return(conversion_2018)
}


do_something_random <- function() {
  print('hello')
}
