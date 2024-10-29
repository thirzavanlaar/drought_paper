source("R/historical_return_periods.R")

compute_data_for_map_hist <- function(b3_ecke_raum) {  
  hist_gfdl <- get_data("data/hist_gfdl/","outlist_day40_", spatial_average = FALSE)
  hist_ipsl <- get_data("data/hist_ipsl/","outlist_day40_", spatial_average = FALSE)
  hist_mri <- get_data("data/hist_mri/","outlist_day40_", spatial_average = FALSE)
  hist_mpi <- get_data("data/hist_mpi/","outlist_day40_", spatial_average = FALSE)
  hist_uke <- get_data("data/hist_uke/","outlist_day40_", spatial_average = FALSE)
  all_hist <- list(hist_gfdl, hist_ipsl, hist_mri, hist_mpi, hist_uke)
  
  # Median for every plot over the 5 datasets
  array_3D <- array(unlist(all_hist), c(114, 48503, 5))
  hist_avg <- apply(array_3D, 1:2, median)
  hist_avg <- as.data.frame(hist_avg)
  
  # Average per Wuchsgebiet

  standid_wb_repha <- merge(repha, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
  all_wb <- sort(unique(standid_wb_repha$Wb))
  
  wb_means <- vector(mode='list', length=length(all_wb))
  for (i in 1:length(all_wb)) {
    # which plots belong to this wb
    idx_wb <- standid_wb_repha$standid_bwi[standid_wb_repha$Wb==all_wb[i]]
    # weighted averaged timeseries for this wb
    weimean <- apply(
      hist_avg[ , idx_wb] * matrix(rep(standid_wb_repha$repha[idx_wb], length(hist_avg[ , idx_wb])),
                                   nrow = length(hist_avg[ , idx_wb]), byrow = T),
      1,
      sum,
      na.rm = T) / sum(standid_wb_repha$repha[idx_wb])
    wb_means[[i]] <- weimean
  }  
  
  # Apply gamma distribution to every Wuchsgebiet -> call function from historical_return_periods.R
  #fit_params <- function(timeseries) {
  #  return_levels <- seq(1, 365)
  #  fit_params <- fitdist(as.vector(na.omit(timeseries)), 'gamma', start=list(shape=2, rate=0.05))
  #  return_periods <-
  #    1 / (1 - pgamma(return_levels,
  #                    shape=fit_params$estimate[['shape']],
  #                    rate=fit_params$estimate[['rate']]))
  #  return(return_periods)
  #}
  #return_periods <- lapply(wb_means, fit_params)

  ################################################
  did_not_work <- 0
  return_levels <- seq(1, 365)
  rp_2018 <-c()
  for (j in 1:length(wb_means)) {
    print(j)
    fit_params <- try(fitdist(as.vector(na.omit(wb_means[[j]])), 'gamma', start=list(shape=2, rate=0.05)))
    if (class(fit_params)!="try-error") {
      fit_params <- fitdist(as.vector(na.omit(wb_means[[j]])), 'gamma', start=list(shape=2, rate=0.05))
      return_periods <-
        1 / (1 - pgamma(return_levels,
                        shape=fit_params$estimate[['shape']],
                        rate=fit_params$estimate[['rate']]))
      rp_2018 <- c(rp_2018, return_periods[149]) #TODO dont hardcode this value
    } else {
      did_not_work <- did_not_work + 1
      rp_2018 <- c(rp_2018, NA)
    }
  }
  
  rp_2018[is.infinite(rp_2018)] <- 1 #just to test
  rp_2018[is.na(rp_2018)] <- 1 #just to test
  rp_2018 <- as.data.frame(rp_2018)
  rp_2018$Wb <- all_wb
  
  shp_growth_area <- raster::shapefile("data/wgwb_wuchsbezirke_2011.shp")
  
  
  shp_growth_area_merged <- terra::merge(shp_growth_area, rp_2018, by.x = "wg_bu", by.y = "Wb")
  shp_growth_area_mergeddata <- sf::st_as_sf(shp_growth_area_merged)
  
  
  colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
  
  pb <- ggplot(shp_growth_area_mergeddata) +
    geom_sf(aes(fill = rp_2018)) +
    scale_fill_stepsn(colours = colours_for_plot,
                      limits = c(0, 10000),
                      n.breaks = 5 )
  
  
  
  
  return(hist_avg)
}