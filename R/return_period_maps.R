source("R/data_preprocessing.R")

compute_data_for_map_rp <- function(scenario, b3_ecke_raum, threshold_2018, shp_growth_area, store_data=FALSE, filename="") {  
  data_gfdl <- get_data(paste0("data/",scenario,"_gfdl/"),"outlist_day40_", spatial_average = FALSE)
  data_ipsl <- get_data(paste0("data/",scenario,"_ipsl/"),"outlist_day40_", spatial_average = FALSE)
  data_mri <- get_data(paste0("data/",scenario,"_mri/"),"outlist_day40_", spatial_average = FALSE)
  data_mpi <- get_data(paste0("data/",scenario,"_mpi/"),"outlist_day40_", spatial_average = FALSE)
  data_uke <- get_data(paste0("data/",scenario,"_uke/"),"outlist_day40_", spatial_average = FALSE)
  all_data <- list(data_gfdl, data_ipsl, data_mri, data_mpi, data_uke)
  
  # Median for every plot over the 5 datasets
  array_3D <- array(unlist(all_data), c(length(data_gfdl[,1]), 48503, 5))
  data_avg <- apply(array_3D, 1:2, median)
  data_avg <- as.data.frame(data_avg)
  
  # Average per Wuchsgebiet
  repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
  standid_wb_repha <- merge(repha, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
  all_wb <- sort(unique(standid_wb_repha$Wb))
  
  wb_means <- vector(mode='list', length=length(all_wb))
  for (i in 1:length(all_wb)) {
    # which plots belong to this wb
    idx_wb <- standid_wb_repha$standid_bwi[standid_wb_repha$Wb==all_wb[i]]
    # weighted averaged timeseries for this wb
    weimean <- apply(
      data_avg[ , idx_wb] * matrix(rep(standid_wb_repha$repha[idx_wb], length(data_avg[ , idx_wb])),
                                   nrow = length(data_avg[ , idx_wb]), byrow = T),
      1,
      sum,
      na.rm = T) / sum(standid_wb_repha$repha[idx_wb])
    wb_means[[i]] <- weimean
  }  
  
  # Apply gamma distribution to every Wuchsgebiet
  did_not_work_mle <- 0
  did_not_work_mme <- 0
  return_levels <- seq(1, 365)
  rp_2018 <-c()
  for (j in 1:length(wb_means)) {
    fit_params <- try(fitdist(as.vector(na.omit(wb_means[[j]])), 'gamma', start=list(shape=2, rate=0.05),method="mle"))
    if (class(fit_params)!="try-error") {
      return_periods <-
        1 / (1 - pgamma(return_levels,
                        shape=fit_params$estimate[['shape']],
                        rate=fit_params$estimate[['rate']]))
      rp_2018 <- c(rp_2018, return_periods[round(threshold_2018)]) 
    } else {
      did_not_work_mle <- did_not_work_mle + 1
      fit_params <- try(fitdist(as.vector(na.omit(wb_means[[j]])), 'gamma', start=list(shape=2, rate=0.05),method="mme"))
      if (class(fit_params)!="try-error") {
        return_periods <-
          1 / (1 - pgamma(return_levels,
                          shape=fit_params$estimate[['shape']],
                          rate=fit_params$estimate[['rate']]))
        rp_2018 <- c(rp_2018, return_periods[round(threshold_2018)]) 
      } else {
        did_not_work_mme <- did_not_work_mme + 1
        rp_2018 <- c(rp_2018, NA)
      }
    }
  }
  #rp_2018[is.infinite(rp_2018)] <- NA
  rp_2018 <- as.data.frame(rp_2018)
  rp_2018$Wb <- all_wb
  
  shp_growth_area_merged <- terra::merge(shp_growth_area, rp_2018, by.x = "wg_bu", by.y = "Wb")
  shp_growth_area_mergeddata <- sf::st_as_sf(shp_growth_area_merged)
  
  if (store_data) {
    saveRDS(shp_growth_area_mergeddata, filename)
  }
  
  print(paste0('did not work with method mle: ', did_not_work_mle))
  print(paste0('did not work with method mme: ', did_not_work_mme))
  
  #pb <- ggplot(shp_growth_area_mergeddata) +
  #  geom_sf(aes(fill = rp_2018)) +
  #  scale_fill_stepsn(colours = colours_for_plot,
  #                    limits = c(0, 10000),
  #                    n.breaks = 5 )
  
  return(rp_2018)
}


compute_data_for_map_rp_conversion <- function(scenario, scenario_conversion, b3_ecke_raum, shp_growth_area, store_data=FALSE, filename="") {  
  shp_conversion <- readRDS(paste0("plot_input/map_valuesconversion_",scenario_conversion,".rds"))
  dpaw_conversion <- select(shp_conversion, c(wg_bu, dpaw)) # average dpaw per wuchsgebiet for 2018
  
  shp_dwd <- readRDS("plot_input/map_dwd.rds")
  dpaw_dwd <- select(shp_dwd, c(wg_bu, mean_Dpaw40)) # average dpaw per wuchsgebiet for 2018
  
  # data ssp scenario
  data_gfdl <- get_data(paste0("data/",scenario,"_gfdl/"),"outlist_day40_", spatial_average = FALSE)
  data_ipsl <- get_data(paste0("data/",scenario,"_ipsl/"),"outlist_day40_", spatial_average = FALSE)
  data_mri <- get_data(paste0("data/",scenario,"_mri/"),"outlist_day40_", spatial_average = FALSE)
  data_mpi <- get_data(paste0("data/",scenario,"_mpi/"),"outlist_day40_", spatial_average = FALSE)
  data_uke <- get_data(paste0("data/",scenario,"_uke/"),"outlist_day40_", spatial_average = FALSE)
  all_data <- list(data_gfdl, data_ipsl, data_mri, data_mpi, data_uke)
  
  # Median for every plot over the 5 datasets
  array_3D <- array(unlist(all_data), c(length(data_gfdl[,1]), 48503, 5))
  data_avg <- apply(array_3D, 1:2, median)
  data_avg <- as.data.frame(data_avg)
  
  # Average per Wuchsgebiet
  repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
  standid_wb_repha <- merge(repha, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
  all_wb <- sort(unique(standid_wb_repha$Wb))
  
  wb_means <- vector(mode='list', length=length(all_wb))
  #for (i in 1:length(all_wb)) {
  for (i in all_wb) {
    # which plots belong to this wb
    idx_wb <- standid_wb_repha$standid_bwi[standid_wb_repha$Wb==all_wb[i]]
    # weighted averaged timeseries for this wb
    # weimean <- apply(
    #   data_avg[ , idx_wb] * matrix(rep(standid_wb_repha$repha[idx_wb], length(data_avg[ , idx_wb])),
    #                                nrow = length(data_avg[ , idx_wb]), byrow = T),
    #   1,
    #   sum,
    #   na.rm = T) / sum(standid_wb_repha$repha[idx_wb])
    weimean <- apply(data_avg[ , idx_wb], 1, custom_weighted_mean_wuchsgebiet, idx_wb=idx_wb)
    wb_means[[i]] <- weimean
  }  
  
  # Apply gamma distribution to every Wuchsgebiet
  did_not_work_mle <- 0
  did_not_work_mme <- 0
  return_levels <- seq(1, 365)
  rp_dwd <-c()
  rp_conversion <-c()
  for (j in all_wb) {
    # return levels 2018 dwd and conversion
    dpaw_dwd_2018 <- dpaw_dwd$mean_Dpaw40[dpaw_dwd$wg_bu==j]
    dpaw_conversion_2018 <- dpaw_conversion$dpaw[dpaw_conversion$wg_bu==j]
    
    # fit gamma on ssp data
    fit_params <- try(fitdist(as.vector(na.omit(wb_means[[j]])), 'gamma', start=list(shape=2, rate=0.05),method="mle"))
    if (class(fit_params)!="try-error") {
      return_periods <-
        1 / (1 - pgamma(return_levels,
                        shape=fit_params$estimate[['shape']],
                        rate=fit_params$estimate[['rate']]))
      
      # return period for levels dwd and conversion
      rp_dwd <- c(rp_dwd, return_periods[round(dpaw_dwd_2018)]) 
      rp_conversion <- c(rp_conversion, return_periods[round(dpaw_conversion_2018)]) 
    } else {
      did_not_work_mle <- did_not_work_mle + 1
      fit_params <- try(fitdist(as.vector(na.omit(wb_means[[j]])), 'gamma', start=list(shape=2, rate=0.05),method="mme"))
      if (class(fit_params)!="try-error") {
        return_periods <-
          1 / (1 - pgamma(return_levels,
                          shape=fit_params$estimate[['shape']],
                          rate=fit_params$estimate[['rate']]))
        rp_dwd <- c(rp_dwd, return_periods[round(dpaw_dwd_2018)]) 
        rp_conversion <- c(rp_conversion, return_periods[round(dpaw_conversion_2018)]) 
      } else {
        did_not_work_mme <- did_not_work_mme + 1
        rp_dwd <- c(rp_dwd, NA) 
        rp_conversion <- c(rp_conversion, NA) 
      }
    }
  }
  #rp_2018[is.infinite(rp_2018)] <- NA
  rp_all <- data.frame(
    wg_bu = all_wb,
    rp_dwd = rp_dwd,
    rp_conversion = rp_conversion,
    rp_diff = rp_dwd - rp_conversion
  )
  
  shp_growth_area_merged <- terra::merge(shp_growth_area, rp_all, by.x = "wg_bu", by.y = "wg_bu")
  shp_growth_area_mergeddata <- sf::st_as_sf(shp_growth_area_merged)
  
  if (store_data) {
    saveRDS(shp_growth_area_mergeddata, filename)
  }
  
  print(paste0('did not work with method mle: ', did_not_work_mle))
  print(paste0('did not work with method mme: ', did_not_work_mme))
  
  #pb <- ggplot(shp_growth_area_mergeddata) +
  #  geom_sf(aes(fill = rp_2018)) +
  #  scale_fill_stepsn(colours = colours_for_plot,
  #                    limits = c(0, 10000),
  #                    n.breaks = 5 )
  
  return(rp_all)
}

