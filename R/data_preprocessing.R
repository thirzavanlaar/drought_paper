
get_data <- function(folder, file_start) {
  simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
  simdat <- simdat[order(simdat$id2), ]
  file_endings = c("1_7000.rds","7001_14000.rds","14001_21000.rds","21001_28000.rds","28001_35000.rds","35001_42000.rds","42001_48503.rds")
  
  
  data_all = c()
  for (ending in file_endings){
    data = readRDS(paste0(folder, file_start, ending))
    data_all = cbind(data_all, data)
  }
  mean_of_plots = apply(data_all*matrix(rep(simdat$repha,length(data_all[,1])),nrow = length(data_all[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)
}

calculate_wmean_counterfactuals <- function() {
  
  simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
  simdat <- simdat[order(simdat$id2), ]
  
  # loading weighted trota days (number days below 40% NFK)
  # 4 counterfactuals
  cf1 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_1_7000.rds")
  cf2 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_7001_14000.rds")
  cf3 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_14001_21000.rds")
  cf4 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_21001_28000.rds")
  cf5 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_28001_35000.rds")
  cf6 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_35001_42000.rds")
  cf7 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_42001_48503.rds")
  cfall <- cbind(cf1, cf2, cf3, cf4, cf5, cf6, cf7)
  
  cfallweimean <- apply(
    cfall * matrix(rep(simdat$repha, length(cfall[, 1])),
                   nrow = length(cfall[, 1]), byrow = T),
    1,
    sum,
    na.rm = T) / sum(simdat$repha)
  
  cfCRv3_W5E5_1 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_1_7000.rds")
  cfCRv3_W5E5_2 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
  cfCRv3_W5E5_3 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
  cfCRv3_W5E5_4 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
  cfCRv3_W5E5_5 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
  cfCRv3_W5E5_6 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
  cfCRv3_W5E5_7 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
  cfallCRv3_W5E5 <- cbind(cfCRv3_W5E5_1, cfCRv3_W5E5_2, cfCRv3_W5E5_3, cfCRv3_W5E5_4, cfCRv3_W5E5_5, cfCRv3_W5E5_6, cfCRv3_W5E5_7)
  cfweimeanCRv3_W5E5 <- apply(
    cfallCRv3_W5E5 * matrix(rep(simdat$repha, length(cfallCRv3_W5E5[, 1])),
                            nrow = length(cfallCRv3_W5E5[, 1]), byrow = T),
    1,
    sum,
    na.rm = T) / sum(simdat$repha)
  
  cfCRv3_1 <- readRDS("data/counterclim20CRv3/outlist_day40_1_7000.rds")
  cfCRv3_2 <- readRDS("data/counterclim20CRv3/outlist_day40_7001_14000.rds")
  cfCRv3_3 <- readRDS("data/counterclim20CRv3/outlist_day40_14001_21000.rds")
  cfCRv3_4 <- readRDS("data/counterclim20CRv3/outlist_day40_21001_28000.rds")
  cfCRv3_5 <- readRDS("data/counterclim20CRv3/outlist_day40_28001_35000.rds")
  cfCRv3_6 <- readRDS("data/counterclim20CRv3/outlist_day40_35001_42000.rds")
  cfCRv3_7 <- readRDS("data/counterclim20CRv3/outlist_day40_42001_48503.rds")
  cfallCRv3 <- cbind(cfCRv3_1, cfCRv3_2, cfCRv3_3, cfCRv3_4, cfCRv3_5, cfCRv3_6, cfCRv3_7)
  cfweimeanCRv3 <- apply(
    cfallCRv3 * matrix(rep(simdat$repha, length(cfallCRv3[, 1])),
                       nrow = length(cfallCRv3[, 1]), byrow = T),
    1,
    sum,
    na.rm = T) / sum(simdat$repha)
  
  cfGSWP3_W5E5_1 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_1_7000.rds")
  cfGSWP3_W5E5_2 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
  cfGSWP3_W5E5_3 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
  cfGSWP3_W5E5_4 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
  cfGSWP3_W5E5_5 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
  cfGSWP3_W5E5_6 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
  cfGSWP3_W5E5_7 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
  cfallGSWP3_W5E5 <- cbind(cfGSWP3_W5E5_1, cfGSWP3_W5E5_2, cfGSWP3_W5E5_3, cfGSWP3_W5E5_4, cfGSWP3_W5E5_5, cfGSWP3_W5E5_6, cfGSWP3_W5E5_7)
  cfweimeanGSWP3_W5E5 <- apply(
    cfallGSWP3_W5E5 * matrix(rep(simdat$repha, length(cfallGSWP3_W5E5[, 1])),
                             nrow = length(cfallGSWP3_W5E5[, 1]), byrow = T),
    1,
    sum,
    na.rm = T) / sum(simdat$repha)
  
  cfweimean <- data.frame(
    era5 = cfallweimean,
    CRv3_W5E5 = c(cfweimeanCRv3_W5E5, NA, NA),
    CRv3 = c(cfweimeanCRv3, NA, NA, NA, NA, NA, NA),
    GSWP3_W5E5 = c(cfweimeanGSWP3_W5E5, NA, NA)
  )
  
  return (cfweimean)
  
}

calculate_wmean_observed <- function() {
  
  simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
  simdat <- simdat[order(simdat$id2), ]
  
  # 4 obsclim
  obs1 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_1_7000.rds")
  obs2 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_7001_14000.rds")
  obs3 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_14001_21000.rds")
  obs4 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_21001_28000.rds")
  obs5 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_28001_35000.rds")
  obs6 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_35001_42000.rds")
  obs7 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_42001_48503.rds")
  obsall <- cbind(obs1, obs2, obs3, obs4, obs5, obs6, obs7)
  obsallweimean <- apply(
    obsall * matrix(rep(simdat$repha, length(obsall[, 1])),
                    nrow = length(obsall[, 1]), byrow = T),
    1,
    sum,
    na.rm = T) / sum(simdat$repha)
  
  obsCRv3_W5E5_1 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_1_7000.rds")
  obsCRv3_W5E5_2 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
  obsCRv3_W5E5_3 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
  obsCRv3_W5E5_4 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
  obsCRv3_W5E5_5 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
  obsCRv3_W5E5_6 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
  obsCRv3_W5E5_7 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
  obsallCRv3_W5E5 <- cbind(obsCRv3_W5E5_1, obsCRv3_W5E5_2, obsCRv3_W5E5_3, obsCRv3_W5E5_4, obsCRv3_W5E5_5, obsCRv3_W5E5_6, obsCRv3_W5E5_7)
  obsweimeanCRv3_W5E5 <- apply(
    obsallCRv3_W5E5 * matrix(rep(simdat$repha, length(obsallCRv3_W5E5[, 1])),
                             nrow = length(obsallCRv3_W5E5[, 1]), byrow = T),
    1,
    sum,
    na.rm = T) / sum(simdat$repha)
  
  obsCRv3_1 <- readRDS("data/obsclim20CRv3/outlist_day40_1_7000.rds")
  obsCRv3_2 <- readRDS("data/obsclim20CRv3/outlist_day40_7001_14000.rds")
  obsCRv3_3 <- readRDS("data/obsclim20CRv3/outlist_day40_14001_21000.rds")
  obsCRv3_4 <- readRDS("data/obsclim20CRv3/outlist_day40_21001_28000.rds")
  obsCRv3_5 <- readRDS("data/obsclim20CRv3/outlist_day40_28001_35000.rds")
  obsCRv3_6 <- readRDS("data/obsclim20CRv3/outlist_day40_35001_42000.rds")
  obsCRv3_7 <- readRDS("data/obsclim20CRv3/outlist_day40_42001_48503.rds")
  obsallCRv3 <- cbind(obsCRv3_1, obsCRv3_2, obsCRv3_3, obsCRv3_4, obsCRv3_5, obsCRv3_6, obsCRv3_7)
  obsweimeanCRv3 <- apply(
    obsallCRv3 * matrix(rep(simdat$repha, length(obsallCRv3[, 1])),
                        nrow = length(obsallCRv3[, 1]), byrow = T),
    1,
    sum,
    na.rm = T) / sum(simdat$repha)
  
  obsGSWP3_W5E5_1 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_1_7000.rds")
  obsGSWP3_W5E5_2 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
  obsGSWP3_W5E5_3 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
  obsGSWP3_W5E5_4 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
  obsGSWP3_W5E5_5 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
  obsGSWP3_W5E5_6 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
  obsGSWP3_W5E5_7 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
  obsallGSWP3_W5E5 <- cbind(obsGSWP3_W5E5_1, obsGSWP3_W5E5_2, obsGSWP3_W5E5_3, obsGSWP3_W5E5_4, obsGSWP3_W5E5_5, obsGSWP3_W5E5_6, obsGSWP3_W5E5_7)
  obsweimeanGSWP3_W5E5 <- apply(
    obsallGSWP3_W5E5 * matrix(rep(simdat$repha, length(obsallGSWP3_W5E5[, 1])),
                              nrow = length(obsallGSWP3_W5E5[, 1]), byrow = T),
    1,
    sum,
    na.rm = T) / sum(simdat$repha)
  
  obsweimean <- data.frame(
    era5 = obsallweimean,
    CRv3_W5E5 = c(obsweimeanCRv3_W5E5, NA, NA),
    CRv3 = c(obsweimeanCRv3, NA, NA, NA, NA, NA, NA),
    GSWP3_W5E5 = c(obsweimeanGSWP3_W5E5, NA, NA)
  )
  
  return (obsweimean)
  
}

calculate_wmean_dwd <- function() {
  
  simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
  simdat <- simdat[order(simdat$id2), ]
  
  # loading DWD days (number days below 40% NFK)bwi3run/outlist_dwd6122_day40_",quv[i],".rds"
  dwd1 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_1_7000.rds")
  dwd2 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_7001_14000.rds")
  dwd3 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_14001_21000.rds")
  dwd4 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_21001_28000.rds")
  dwd5 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_28001_35000.rds")
  dwd6 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_35001_42000.rds")
  dwd7 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_42001_48503.rds")
  dwdall <- cbind(dwd1, dwd2, dwd3, dwd4, dwd5, dwd6, dwd7)
  
  weimean <- apply(
    dwdall * matrix(rep(simdat$repha, length(dwdall[, 1])),
                    nrow = length(dwdall[, 1]), byrow = T),
    1,
    sum,
    na.rm = T) / sum(simdat$repha)
  
  dwdweimean <- data.frame(value=weimean)
  
  return (dwdweimean)
  
}


read_ssp_data <- function() {
  models <- c("gfdl", "ipsl", "mpi", "mri", "uke")
  
  # SSP126
  ssp126_data <- data.frame(matrix(ncol=5,nrow=85, dimnames=list(NULL, models)))
  for (model in models) {
    path <- paste0("data/ssp126_",model,"/")
    data <- get_data(path, "outlist_day40_")
    ssp126_data[[model]] <- data
  }
  
  # SSP245
  ssp245_data <- data.frame(matrix(ncol=5,nrow=85, dimnames=list(NULL, models)))
  for (model in models) {
    path <- paste0("data/ssp245_",model,"/")
    data <- get_data(path, "outlist_day40_")
    ssp245_data[[model]] <- data
  }
  
  # SSP370
  ssp370_data <- data.frame(matrix(ncol=5,nrow=85, dimnames=list(NULL, models)))
  for (model in models) {
    path <- paste0("data/ssp370_",model,"/")
    data <- get_data(path, "outlist_day40_")
    ssp370_data[[model]] <- data
  }
  
  # SSP585
  ssp585_data <- data.frame(matrix(ncol=5,nrow=85, dimnames=list(NULL, models)))
  for (model in models) {
    path <- paste0("data/ssp585_",model,"/")
    data <- get_data(path, "outlist_day40_")
    ssp585_data[[model]] <- data
  }
  
  ssp_data <- list("ssp126"=ssp126_data, 
                   "ssp245"=ssp245_data,
                   "ssp370"=ssp370_data,
                   "ssp585"=ssp585_data)
  return(ssp_data)
}




read_ssp126 <- function() {
  ssp126_gfdl <- get_data("data/ssp126_gfdl/","outlist_day40_")
  ssp126_ipsl <- get_data("data/ssp126_ipsl/","outlist_day40_")
  ssp126_mri <- get_data("data/ssp126_mri/","outlist_day40_")
  ssp126_mpi <- get_data("data/ssp126_mpi/","outlist_day40_")
  ssp126_uke <- get_data("data/ssp126_uke/","outlist_day40_")
  
  # make df with timeseries
  ssp126_data <- data.frame(ssp126_gfdl, ssp126_ipsl, ssp126_mpi, ssp126_mri, ssp126_uke)
  colnames(ssp126_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
  ssp126_data$maximum <- apply(ssp126_data, 1, max, na.rm=TRUE)
  ssp126_data$minimum <- apply(ssp126_data, 1, min, na.rm=TRUE)
  
  return(ssp126_data)
}

read_ssp245 <- function() {
  ssp245_gfdl <- get_data("data/ssp245_gfdl/","outlist_day40_")
  ssp245_ipsl <- get_data("data/ssp245_ipsl/","outlist_day40_")
  ssp245_mri <- get_data("data/ssp245_mri/","outlist_day40_")
  ssp245_mpi <- get_data("data/ssp245_mpi/","outlist_day40_")
  ssp245_uke <- get_data("data/ssp245_uke/","outlist_day40_")
  
  # make df with timeseries
  ssp245_data <- data.frame(ssp245_gfdl, ssp245_ipsl, ssp245_mpi, ssp245_mri, ssp245_uke)
  colnames(ssp245_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
  ssp245_data$maximum <- apply(ssp245_data, 1, max, na.rm=TRUE)
  ssp245_data$minimum <- apply(ssp245_data, 1, min, na.rm=TRUE)
  
  return(ssp245_data)
}
  
read_ssp370 <- function() {
  ssp370_gfdl <- get_data("data/ssp370_gfdl/","outlist_day40_")
  ssp370_ipsl <- get_data("data/ssp370_ipsl/","outlist_day40_")
  ssp370_mri <- get_data("data/ssp370_mri/","outlist_day40_")
  ssp370_mpi <- get_data("data/ssp370_mpi/","outlist_day40_")
  ssp370_uke <- get_data("data/ssp370_uke/","outlist_day40_")
  
  # make df with timeseries
  ssp370_data <- data.frame(ssp370_gfdl, ssp370_ipsl, ssp370_mpi, ssp370_mri, ssp370_uke)
  colnames(ssp370_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
  ssp370_data$maximum <- apply(ssp370_data, 1, max, na.rm=TRUE)
  ssp370_data$minimum <- apply(ssp370_data, 1, min, na.rm=TRUE)
  
  return(ssp370_data)
}

read_ssp585 <- function() {
  ssp585_gfdl <- get_data("data/ssp585_gfdl/","outlist_day40_")
  ssp585_ipsl <- get_data("data/ssp585_ipsl/","outlist_day40_")
  ssp585_mri <- get_data("data/ssp585_mri/","outlist_day40_")
  ssp585_mpi <- get_data("data/ssp585_mpi/","outlist_day40_")
  ssp585_uke <- get_data("data/ssp585_uke/","outlist_day40_")
  
  # make df with timeseries
  ssp585_data <- data.frame(ssp585_gfdl, ssp585_ipsl, ssp585_mpi, ssp585_mri, ssp585_uke)
  colnames(ssp585_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
  ssp585_data$maximum <- apply(ssp585_data, 1, max, na.rm=TRUE)
  ssp585_data$minimum <- apply(ssp585_data, 1, min, na.rm=TRUE)
  
  return(ssp585_data)
}

read_hist <- function() {
  hist_gfdl <- get_data("data/hist_gfdl/","outlist_day40_")
  hist_ipsl <- get_data("data/hist_ipsl/","outlist_day40_")
  hist_mri <- get_data("data/hist_mri/","outlist_day40_")
  hist_mpi <- get_data("data/hist_mpi/","outlist_day40_")
  hist_uke <- get_data("data/hist_uke/","outlist_day40_")
  
  # make df with timeseries
  hist_data <- data.frame(hist_gfdl, hist_ipsl, hist_mpi, hist_mri, hist_uke)
  colnames(hist_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
  hist_data$maximum <- apply(hist_data, 1, max, na.rm=TRUE)
  hist_data$minimum <- apply(hist_data, 1, min, na.rm=TRUE)
  
  return(hist_data)
}


