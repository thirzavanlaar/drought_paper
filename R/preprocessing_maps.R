
create_map_dwd <- function() {
  
  filelist <- list.files("data/dwd6123_bwi3_corrected", full.names =TRUE)
  filelist <- str_sort(filelist, numeric = TRUE)
  
  files.list <- list()
  print(filelist)
  for (i in 1:length(filelist)) {
    raw <- readRDS(filelist[i])
    raw <- as.data.frame(raw)
    colnames(raw) <- seq(1+7000*(i-1),length(raw)+7000*(i-1),1)
    #raw <- raw[55:59,] #average over 2018-2022 (?) TODO this is wrong!?
    #indeces_period <- which(1961:2021 %in% c(2018, 2019, 2020, 2021, 2022))
    indeces_only2018 <- which(1961:2021 %in% c(2018))
    raw <- raw[indeces_only2018,] #average over 2018-2022 (?) (was 55:59)
    means <- matrix(NA, nrow = ncol(raw), ncol = 2)
    means[,1] <- colnames(raw)
    means[,2]  <- colMeans(raw, na.rm = TRUE)
    files.list[[i]] <- means
  }
  
  files.list <- ldply(files.list)
  colnames(files.list) <- c("traeck", "mean_Dpaw40")
  
  return(files.list)
}


create_map_obsclim <- function() {
  #models <- c("20CRv3", "20CRv3-ERA5", "20CRv3-W5E5", "GSWP3-W5E5")
  models <- c("20CRv3-ERA5_2023")
  
  
  #obsclim 
  obsclim_data <- list()
  
  for (m in 1:length(models)) {
    
    obsclim_list <- list.files(paste0("data/obsclim", models[m]), full.names =TRUE)
    obsclim_list <- str_sort(obsclim_list, numeric = TRUE)
    
    files.list <- list()
    
    for (i in 1:length(obsclim_list)) {
      raw <- as.data.frame(readRDS(obsclim_list[i]))
      indeces_only2018 <- which(1901:2023 %in% c(2018))
      subset_raw <- raw[indeces_only2018,] # to get average over 2015-2019 (was 118:122)
      subset_raw_num <- subset_raw[sapply(subset_raw, is.numeric)]
      raw <- as.data.frame(colMeans(subset_raw_num, na.rm=TRUE))
      raw <- t(raw)
      colnames(raw) <- seq(1+7000*(i-1),length(raw)+7000*(i-1),1)
      raw <- t(raw)
      raw <- data.frame(names = row.names(raw), raw)
      colnames(raw) <- c("names", "X118")
      files.list[[i]] <-raw
    }
    
    files.list <- ldply(files.list)
    files.list$model <- models[m]
    obsclim_data[[m]] <- files.list
  }
  obsclim_data <- ldply(obsclim_data)
  obsclim_mean <- obsclim_data %>% 
    group_by(names) %>% 
    dplyr::summarise(mean_Dpaw = mean(X118, na.rm = TRUE))
  
  return(obsclim_mean)
}


create_map_counterclim <- function() {
  #models <- c("20CRv3", "20CRv3-ERA5", "20CRv3-W5E5", "GSWP3-W5E5")
  models <- c("20CRv3-ERA5_2023")
  counterclim_data <- list()
  for (m in 1:length(models)) {
    counterclim_list <- list.files(paste0("data/counterclim", models[m]), full.names =TRUE)
    counterclim_list <- str_sort(counterclim_list, numeric = TRUE)
    print(counterclim_list)
    files.list <- list()
    for (i in 1:length(counterclim_list)) {
      raw <- as.data.frame(readRDS(counterclim_list[i]))
      indeces_only2018 <- which(1901:2023 %in% c(2018))
      subset_raw <- raw[indeces_only2018,] # to get average over 2018-2022 (was 118:122)
      raw <- as.data.frame(colMeans(subset_raw[sapply(subset_raw, is.numeric)]))
      raw <- t(raw)
      colnames(raw) <- seq(1+7000*(i-1),length(raw)+7000*(i-1),1)
      raw <- t(raw)
      raw <- data.frame(names = row.names(raw), raw)
      colnames(raw) <- c("names", "X118")
      files.list[[i]] <-raw
    }
    
    files.list <- ldply(files.list)
    files.list$model <- models[m]
    counterclim_data[[m]] <- files.list
  }
  
  counterclim_data <- ldply(counterclim_data)
  counterclim_mean <- counterclim_data %>% 
    group_by(names) %>% 
    dplyr::summarise(mean_Dpaw = mean(X118, na.rm = TRUE))
  
  return(counterclim_mean)
  #return(counterclim_data)
}

create_map_attribution <- function(obsclim_mean, counterclim_mean) {
  obscount_data <- merge(obsclim_mean, counterclim_mean, by = "names")
  colnames(obscount_data) <- c("names", 'obsclim','countclim')
  obscount_data$diff <- obscount_data$obsclim - obscount_data$countclim
  
  return(obscount_data)
}


