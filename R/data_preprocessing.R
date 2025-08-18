custom_weighted_mean <- function(row) {
  repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
  result <- weighted.mean(row, repha$repha, na.rm=T)
}



get_data <- function(folder, file_start, spatial_average=TRUE, only2018=FALSE) {
  repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
  file_endings <- c("1_7000.rds","7001_14000.rds","14001_21000.rds","21001_28000.rds","28001_35000.rds","35001_42000.rds","42001_48503.rds")
  
  data_all = c()
  for (ending in file_endings){
    data <- readRDS(paste0(folder, file_start, ending))
    data_all <- cbind(data_all, data)
  }
  
  if (only2018) {
    return(data_all[58,]) # value for 2018
  } else if (spatial_average) {
    mean_of_plots <- apply(data_all, 1, custom_weighted_mean) # this can probably be solved easier
    #mean_of_plots <- apply(data_all*matrix(rep(repha$repha,length(data_all[,1])),nrow = length(data_all[,1]),byrow = T),1,sum,na.rm=T)/sum(repha$repha)
    return(mean_of_plots)
  } else {
      return(data_all)
    }
}

calculate_wmean_counterfactuals <- function() {
  
  simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
  simdat <- simdat[order(simdat$id2), ]
  
  # loading weighted trota days (number days below 40% NFK)
  # 4 counterfactuals
  cf1 <- readRDS("data/counterclim20CRv3-ERA5_2023/outlist_day40_1_7000.rds")
  cf2 <- readRDS("data/counterclim20CRv3-ERA5_2023/outlist_day40_7001_14000.rds")
  cf3 <- readRDS("data/counterclim20CRv3-ERA5_2023/outlist_day40_14001_21000.rds")
  cf4 <- readRDS("data/counterclim20CRv3-ERA5_2023/outlist_day40_21001_28000.rds")
  cf5 <- readRDS("data/counterclim20CRv3-ERA5_2023/outlist_day40_28001_35000.rds")
  cf6 <- readRDS("data/counterclim20CRv3-ERA5_2023/outlist_day40_35001_42000.rds")
  cf7 <- readRDS("data/counterclim20CRv3-ERA5_2023/outlist_day40_42001_48503.rds")
  cfall <- cbind(cf1, cf2, cf3, cf4, cf5, cf6, cf7)
  
  #cfallweimean <- apply(
  #  cfall * matrix(rep(simdat$repha, length(cfall[, 1])),
  #                 nrow = length(cfall[, 1]), byrow = T),
  #  1,
  #  sum,
  #  na.rm = T) / sum(simdat$repha)
  cfallweimean <- apply(cfall, 1, custom_weighted_mean)
  
  cfCRv3_W5E5_1 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_1_7000.rds")
  cfCRv3_W5E5_2 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
  cfCRv3_W5E5_3 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
  cfCRv3_W5E5_4 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
  cfCRv3_W5E5_5 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
  cfCRv3_W5E5_6 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
  cfCRv3_W5E5_7 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
  cfallCRv3_W5E5 <- cbind(cfCRv3_W5E5_1, cfCRv3_W5E5_2, cfCRv3_W5E5_3, cfCRv3_W5E5_4, cfCRv3_W5E5_5, cfCRv3_W5E5_6, cfCRv3_W5E5_7)
  #cfweimeanCRv3_W5E5 <- apply(
  #  cfallCRv3_W5E5 * matrix(rep(simdat$repha, length(cfallCRv3_W5E5[, 1])),
  #                          nrow = length(cfallCRv3_W5E5[, 1]), byrow = T),
  #  1,
  #  sum,
  #  na.rm = T) / sum(simdat$repha)
  cfweimeanCRv3_W5E5 <- apply(cfallCRv3_W5E5, 1, custom_weighted_mean)
  
  
  cfCRv3_1 <- readRDS("data/counterclim20CRv3/outlist_day40_1_7000.rds")
  cfCRv3_2 <- readRDS("data/counterclim20CRv3/outlist_day40_7001_14000.rds")
  cfCRv3_3 <- readRDS("data/counterclim20CRv3/outlist_day40_14001_21000.rds")
  cfCRv3_4 <- readRDS("data/counterclim20CRv3/outlist_day40_21001_28000.rds")
  cfCRv3_5 <- readRDS("data/counterclim20CRv3/outlist_day40_28001_35000.rds")
  cfCRv3_6 <- readRDS("data/counterclim20CRv3/outlist_day40_35001_42000.rds")
  cfCRv3_7 <- readRDS("data/counterclim20CRv3/outlist_day40_42001_48503.rds")
  cfallCRv3 <- cbind(cfCRv3_1, cfCRv3_2, cfCRv3_3, cfCRv3_4, cfCRv3_5, cfCRv3_6, cfCRv3_7)
  #cfweimeanCRv3 <- apply(
  #  cfallCRv3 * matrix(rep(simdat$repha, length(cfallCRv3[, 1])),
  #                     nrow = length(cfallCRv3[, 1]), byrow = T),
  #  1,
  #  sum,
  #  na.rm = T) / sum(simdat$repha)
  cfweimeanCRv3 <- apply(cfallCRv3, 1, custom_weighted_mean)
  
  cfGSWP3_W5E5_1 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_1_7000.rds")
  cfGSWP3_W5E5_2 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
  cfGSWP3_W5E5_3 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
  cfGSWP3_W5E5_4 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
  cfGSWP3_W5E5_5 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
  cfGSWP3_W5E5_6 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
  cfGSWP3_W5E5_7 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
  cfallGSWP3_W5E5 <- cbind(cfGSWP3_W5E5_1, cfGSWP3_W5E5_2, cfGSWP3_W5E5_3, cfGSWP3_W5E5_4, cfGSWP3_W5E5_5, cfGSWP3_W5E5_6, cfGSWP3_W5E5_7)
  #cfweimeanGSWP3_W5E5 <- apply(
  #  cfallGSWP3_W5E5 * matrix(rep(simdat$repha, length(cfallGSWP3_W5E5[, 1])),
  #                           nrow = length(cfallGSWP3_W5E5[, 1]), byrow = T),
  #  1,
  #  sum,
  #  na.rm = T) / sum(simdat$repha)
  cfweimeanGSWP3_W5E5 <- apply(cfallGSWP3_W5E5, 1, custom_weighted_mean) 
  
  cfweimean <- data.frame(
    era5 = cfallweimean,
    CRv3_W5E5 = c(cfweimeanCRv3_W5E5, NA, NA, NA, NA),
    CRv3 = c(cfweimeanCRv3, NA, NA, NA, NA, NA, NA, NA, NA),
    GSWP3_W5E5 = c(cfweimeanGSWP3_W5E5, NA, NA, NA, NA)
  )
  
  return (cfweimean)
  
}


calculate_wmean_observed <- function() {
  
  simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
  simdat <- simdat[order(simdat$id2), ]
  
  # 4 obsclim
  obs1 <- readRDS("data/obsclim20CRv3-ERA5_2023/outlist_day40_1_7000.rds")
  obs2 <- readRDS("data/obsclim20CRv3-ERA5_2023/outlist_day40_7001_14000.rds")
  obs3 <- readRDS("data/obsclim20CRv3-ERA5_2023/outlist_day40_14001_21000.rds")
  obs4 <- readRDS("data/obsclim20CRv3-ERA5_2023/outlist_day40_21001_28000.rds")
  obs5 <- readRDS("data/obsclim20CRv3-ERA5_2023/outlist_day40_28001_35000.rds")
  obs6 <- readRDS("data/obsclim20CRv3-ERA5_2023/outlist_day40_35001_42000.rds")
  obs7 <- readRDS("data/obsclim20CRv3-ERA5_2023/outlist_day40_42001_48503.rds")
  obsall <- cbind(obs1, obs2, obs3, obs4, obs5, obs6, obs7)
  #obsallweimean <- apply(
  #  obsall * matrix(rep(simdat$repha, length(obsall[, 1])),
  #                  nrow = length(obsall[, 1]), byrow = T),
  #  1,
  #  sum,
  #  na.rm = T) / sum(simdat$repha)
  obsallweimean <- apply(obsall, 1, custom_weighted_mean)
  
  
  obsCRv3_W5E5_1 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_1_7000.rds")
  obsCRv3_W5E5_2 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
  obsCRv3_W5E5_3 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
  obsCRv3_W5E5_4 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
  obsCRv3_W5E5_5 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
  obsCRv3_W5E5_6 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
  obsCRv3_W5E5_7 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
  obsallCRv3_W5E5 <- cbind(obsCRv3_W5E5_1, obsCRv3_W5E5_2, obsCRv3_W5E5_3, obsCRv3_W5E5_4, obsCRv3_W5E5_5, obsCRv3_W5E5_6, obsCRv3_W5E5_7)
  #obsweimeanCRv3_W5E5 <- apply(
  #  obsallCRv3_W5E5 * matrix(rep(simdat$repha, length(obsallCRv3_W5E5[, 1])),
  #                           nrow = length(obsallCRv3_W5E5[, 1]), byrow = T),
  #  1,
  #  sum,
  #  na.rm = T) / sum(simdat$repha)
  obsweimeanCRv3_W5E5 <- apply(obsallCRv3_W5E5, 1, custom_weighted_mean)
  
  
  obsCRv3_1 <- readRDS("data/obsclim20CRv3/outlist_day40_1_7000.rds")
  obsCRv3_2 <- readRDS("data/obsclim20CRv3/outlist_day40_7001_14000.rds")
  obsCRv3_3 <- readRDS("data/obsclim20CRv3/outlist_day40_14001_21000.rds")
  obsCRv3_4 <- readRDS("data/obsclim20CRv3/outlist_day40_21001_28000.rds")
  obsCRv3_5 <- readRDS("data/obsclim20CRv3/outlist_day40_28001_35000.rds")
  obsCRv3_6 <- readRDS("data/obsclim20CRv3/outlist_day40_35001_42000.rds")
  obsCRv3_7 <- readRDS("data/obsclim20CRv3/outlist_day40_42001_48503.rds")
  obsallCRv3 <- cbind(obsCRv3_1, obsCRv3_2, obsCRv3_3, obsCRv3_4, obsCRv3_5, obsCRv3_6, obsCRv3_7)
  #obsweimeanCRv3 <- apply(
  #  obsallCRv3 * matrix(rep(simdat$repha, length(obsallCRv3[, 1])),
  #                      nrow = length(obsallCRv3[, 1]), byrow = T),
  #  1,
  #  sum,
  #  na.rm = T) / sum(simdat$repha)
  obsweimeanCRv3 <- apply(obsallCRv3, 1, custom_weighted_mean)
  
  obsGSWP3_W5E5_1 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_1_7000.rds")
  obsGSWP3_W5E5_2 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
  obsGSWP3_W5E5_3 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
  obsGSWP3_W5E5_4 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
  obsGSWP3_W5E5_5 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
  obsGSWP3_W5E5_6 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
  obsGSWP3_W5E5_7 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
  obsallGSWP3_W5E5 <- cbind(obsGSWP3_W5E5_1, obsGSWP3_W5E5_2, obsGSWP3_W5E5_3, obsGSWP3_W5E5_4, obsGSWP3_W5E5_5, obsGSWP3_W5E5_6, obsGSWP3_W5E5_7)
  #obsweimeanGSWP3_W5E5 <- apply(
  #  obsallGSWP3_W5E5 * matrix(rep(simdat$repha, length(obsallGSWP3_W5E5[, 1])),
  #                            nrow = length(obsallGSWP3_W5E5[, 1]), byrow = T),
  #  1,
  #  sum,
  #  na.rm = T) / sum(simdat$repha)
  obsweimeanGSWP3_W5E5 <- apply(obsallGSWP3_W5E5, 1, custom_weighted_mean)
  
  obsweimean <- data.frame(
    era5 = obsallweimean,
    CRv3_W5E5 = c(obsweimeanCRv3_W5E5, NA, NA, NA, NA),
    CRv3 = c(obsweimeanCRv3, NA, NA, NA, NA, NA, NA, NA, NA),
    GSWP3_W5E5 = c(obsweimeanGSWP3_W5E5, NA, NA, NA, NA)
  )
  
  return (obsweimean)
}

calculate_wmean_dwd <- function() {
  
  simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
  simdat <- simdat[order(simdat$id2), ]
  
  # loading DWD days (number days below 40% NFK)bwi3run/outlist_dwd6122_day40_",quv[i],".rds"
  dwd1 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_1_7000.rds")
  dwd2 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_7001_14000.rds")
  dwd3 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_14001_21000.rds")
  dwd4 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_21001_28000.rds")
  dwd5 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_28001_35000.rds")
  dwd6 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_35001_42000.rds")
  dwd7 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_42001_48503.rds")
  dwdall <- cbind(dwd1, dwd2, dwd3, dwd4, dwd5, dwd6, dwd7)
  
  #weimean <- apply(
  #  dwdall * matrix(rep(simdat$repha, length(dwdall[, 1])),
  #                  nrow = length(dwdall[, 1]), byrow = T),
  #  1,
  #  sum,
  #  na.rm = T) / sum(simdat$repha)
  weimean <- apply(dwdall, 1, custom_weighted_mean)
  
  
  dwdweimean <- data.frame(value=weimean)
  
  return (dwdweimean)
  
}

calculate_wmean_attribution <- function(obsweimean, cfweimean) {
  attribution_wmean <- obsweimean - cfweimean
  attribution_wmean <- subset(attribution_wmean, select = -c(maximum, minimum))
  attribution_wmean$maximum <- apply(attribution_wmean, 1, max, na.rm=TRUE)
  attribution_wmean$minimum <- apply(attribution_wmean, 1, min, na.rm=TRUE)
  attribution_wmean$avg <- apply(attribution_wmean, 1, mean, na.rm=TRUE)
  
  attribution_wmean$max_runmean <- runmean(attribution_wmean$maximum, 5, align='right')
  attribution_wmean$min_runmean <- runmean(attribution_wmean$minimum, 5, align='right')
  attribution_wmean$runmean <- runmean(attribution_wmean$avg, 5, align='right')
  attribution_wmean$runmean_era5 <- runmean(attribution_wmean$era5, 5, align='right')
  
  return(attribution_wmean) 
}

add_min_max <- function(dataset) {
  dataset$maximum <- apply(dataset, 1, max, na.rm=TRUE)
  dataset$minimum <- apply(dataset, 1, min, na.rm=TRUE)
  
  return(dataset)
}

write_to_rds <- function(obs, cf, dwd, attribution) {
  saveRDS(obs, "plot_input/obs_min_max.rds")
  saveRDS(cf, "plot_input/cf_min_max.rds")
  saveRDS(dwd, "plot_input/dwd_weighted_mean.rds")
  saveRDS(attribution, "plot_input/attribution_weighted_mean.rds")
}

read_ssp_data <- function(conversion=FALSE) {
  models <- c("gfdl", "ipsl", "mpi", "mri", "uke")
  # SSP126
  print('new')
  ssp126_data <- data.frame(matrix(ncol=5,nrow=85, dimnames=list(NULL, models)))
  for (model in models) {
    if (conversion) {
      path <- paste0("data/conversion_scenarios/ssp126_",model,"/")
    } else {
      path <- paste0("data/ssp126_",model,"/")
    }
    data <- get_data(path, "outlist_day40_")
    ssp126_data[[model]] <- data
  }
  
  # SSP245
  ssp245_data <- data.frame(matrix(ncol=5,nrow=85, dimnames=list(NULL, models)))
  for (model in models) {
    if (conversion) {
      path <- paste0("data/conversion_scenarios/ssp245_",model,"/")
    } else {
      path <- paste0("data/ssp245_",model,"/")
    }
    data <- get_data(path, "outlist_day40_")
    ssp245_data[[model]] <- data
  }

  # SSP370
  ssp370_data <- data.frame(matrix(ncol=5,nrow=85, dimnames=list(NULL, models)))
  for (model in models) {
    if (conversion) {
      path <- paste0("data/conversion_scenarios/ssp370_",model,"/")
    } else {
      path <- paste0("data/ssp370_",model,"/")
    }
    data <- get_data(path, "outlist_day40_")
    ssp370_data[[model]] <- data
  }
  
  # SSP585
  ssp585_data <- data.frame(matrix(ncol=5,nrow=85, dimnames=list(NULL, models)))
  for (model in models) {
    if (conversion) {
      path <- paste0("data/conversion_scenarios/ssp585_",model,"/")
    } else {
      path <- paste0("data/ssp585_",model,"/")
    }
    data <- get_data(path, "outlist_day40_")
    ssp585_data[[model]] <- data
  }
  
  ssp_data <- list("ssp126"=ssp126_data,
                   "ssp245"=ssp245_data,
                   "ssp370"=ssp370_data,
                   "ssp585"=ssp585_data)
  return(ssp_data)
}


read_hist <- function(conversion=FALSE) {
  print('also new')
  if (conversion) {
    hist_gfdl <- get_data("data/conversion_scenarios/historical_gfdl/","outlist_day40_")
    hist_ipsl <- get_data("data/conversion_scenarios/historical_ipsl/","outlist_day40_")
    hist_mri <- get_data("data/conversion_scenarios/historical_mri/","outlist_day40_")
    hist_mpi <- get_data("data/conversion_scenarios/historical_mpi/","outlist_day40_")
    hist_uke <- get_data("data/conversion_scenarios/historical_uke/","outlist_day40_")
  } else {
    hist_gfdl <- get_data("data/hist_gfdl/","outlist_day40_")
    hist_ipsl <- get_data("data/hist_ipsl/","outlist_day40_")
    hist_mri <- get_data("data/hist_mri/","outlist_day40_")
    hist_mpi <- get_data("data/hist_mpi/","outlist_day40_")
    hist_uke <- get_data("data/hist_uke/","outlist_day40_")
  }
  
  
  # make df with timeseries
  hist_data <- data.frame(hist_gfdl, hist_ipsl, hist_mpi, hist_mri, hist_uke)
  colnames(hist_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
  hist_data$maximum <- apply(hist_data, 1, max, na.rm=TRUE)
  hist_data$minimum <- apply(hist_data, 1, min, na.rm=TRUE)
  
  return(hist_data)
}

make_new_wscenday <- function(hist_data, ssp_data) {
  all_data <- hist_data[,1:5]
  nr_of_nans <- length(hist_data[[1]])-length(ssp_data[[1]][[1]])
  
  extension <- rep(NA,nr_of_nans)
  
  for (i in seq(1, length(ssp_data))) {
    ssp_data_long <- lapply(ssp_data[[i]], c, extension)
    all_data <- cbind(all_data,ssp_data_long)
  }
  
  return(t(all_data))
}


make_new_wscenday_conversion <- function(hist_data, ssp_data) {
  
  # all_data <- c()
  # 
  # for (i in seq(1, length(ssp_data))) {
  #   all_data <- cbind(all_data,ssp_data[[i]])
  # }
  
  all_data <- cbind(ssp_data[[1]], ssp_data[[2]], ssp_data[[3]], ssp_data[[4]])
  
  
  return(t(all_data))
}


find_driest_years <- function(dwdall) {
  maxes <- matrix(NA, nrow = ncol(dwdall), ncol = 2)
  maxes[,1] <- seq_len(length(dwdall[1,]))
  for (j in 1:ncol(dwdall)) {
    maxes[j,2]  <- ifelse(!all(is.na(dwdall[,j])), which.max(dwdall[,j]), NA)
  }
  maxes[,2] <- maxes[,2] + 1960
  colnames(maxes) <- c("traeck", "max_year_Dpaw40")
  
  return(maxes)
}

