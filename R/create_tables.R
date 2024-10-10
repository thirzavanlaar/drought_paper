
make_ssp_short <- function(dataset) {
  data <- subset(dataset, select = -c(maximum, minimum))
  data <- tail(data, n=62) # last 62 rows -> #TODO update for longer length of dwd
  return(data)
}

make_hist_short <- function(dataset) {
  data <- subset(dataset, select = -c(maximum, minimum))
  data <- data[1:62,] # first 62 rows -> #TODO update for longer length of dwd
  return(data)
}


get_nr_days <- function(year, dwd_data) {
  nr_years <- length(dwd_data)
  dwd_data$year <- seq(1961, length(dwd_data[[1]])+1961-1)
  nr_days <- dwd_data$value[dwd_data$year==year]
  return(nr_days)
}

create_avg_table1 <- function(hist_data, ssp126, ssp245, ssp370, ssp585) {
  # empty df to fill:
  df_avg <- data.frame(matrix(ncol=3,nrow=0, dimnames=list(NULL, c("Scenario", "min_mean", "max_mean"))))
  
  #Hist
  hist_means <- colMeans(hist_data)
  df_avg[nrow(df_avg) + 1,] = c("Hist", min(hist_means), max(hist_means))
  #SSP126
  ssp126_means <- colMeans(ssp126)
  df_avg[nrow(df_avg) + 1,] = c("SSP126", min(ssp126_means), max(ssp126_means))
  #SSP245
  ssp245_means <- colMeans(ssp245)
  df_avg[nrow(df_avg) + 1,] = c("SSP245", min(ssp245_means), max(ssp245_means))
  #SSP370
  ssp370_means <- colMeans(ssp370)
  df_avg[nrow(df_avg) + 1,] = c("SSP370", min(ssp370_means), max(ssp370_means))
  #SSP585
  ssp585_means <- colMeans(ssp585)
  df_avg[nrow(df_avg) + 1,] = c("SSP585", min(ssp585_means), max(ssp585_means))
  
  return(df_avg)
}


create_std_table1 <- function(hist_data, ssp126, ssp245, ssp370, ssp585) {
  # empty df to fill:
  df_std <- data.frame(matrix(ncol=3,nrow=0, dimnames=list(NULL, c("Scenario", "min_sd", "max_sd"))))
  
  #Hist
  hist_std <- apply(hist_data, 2, sd, na.rm=TRUE)
  df_std[nrow(df_std) + 1,] = c("Hist", min(hist_std), max(hist_std))
  #SSP126
  ssp126_std <- apply(ssp126, 2, sd, na.rm=TRUE)
  df_std[nrow(df_std) + 1,] = c("SSP126", min(ssp126_std), max(ssp126_std))
  #SSP245
  ssp245_std <- apply(ssp245, 2, sd, na.rm=TRUE)
  df_std[nrow(df_std) + 1,] = c("SSP245", min(ssp245_std), max(ssp245_std))
  #SSP370
  ssp370_std <- apply(ssp370, 2, sd, na.rm=TRUE)
  df_std[nrow(df_std) + 1,] = c("SSP370", min(ssp370_std), max(ssp370_std))
  #SSP585
  ssp585_std <- apply(ssp585, 2, sd, na.rm=TRUE)
  df_std[nrow(df_std) + 1,] = c("SSP585", min(ssp585_std), max(ssp585_std))
  
  return(df_std)
}

create_max_table1 <- function(hist_data, ssp126, ssp245, ssp370, ssp585) {
  # empty df to fill:
  df_max <- data.frame(matrix(ncol=3,nrow=0, dimnames=list(NULL, c("Scenario", "min_max", "max_max"))))
  
  #Hist
  hist_max <- apply(hist_data, 2, max, na.rm=TRUE)
  df_max[nrow(df_max) + 1,] = c("Hist", min(hist_max), max(hist_max))
  #SSP126
  ssp126_max <- apply(ssp126, 2, max, na.rm=TRUE)
  df_max[nrow(df_max) + 1,] = c("SSP126", min(ssp126_max), max(ssp126_max))
  #SSP245
  ssp245_max <- apply(ssp245, 2, max, na.rm=TRUE)
  df_max[nrow(df_max) + 1,] = c("SSP245", min(ssp245_max), max(ssp245_max))
  #SSP370
  ssp370_max <- apply(ssp370, 2, max, na.rm=TRUE)
  df_max[nrow(df_max) + 1,] = c("SSP370", min(ssp370_max), max(ssp370_max))
  #SSP585
  ssp585_max <- apply(ssp585, 2, max, na.rm=TRUE)
  df_max[nrow(df_max) + 1,] = c("SSP585", min(ssp585_max), max(ssp585_max))
  
  return(df_max)
}

create_gt18_table1 <- function(hist_data, ssp126, ssp245, ssp370, ssp585, threshold) {
  
  #Hist
  hist_data[hist_data < threshold] <- 0
  hist_data[hist_data >= threshold] <- 1
  hist_summary <- apply(hist_data, 2, sum) #count gt18 per model
  hist_summary <- as.data.frame(t(hist_summary))
  hist_summary$nr_models <- length(which(hist_summary>0)) #nr of models with gt18>0
  
  #SSP126
  ssp126[ssp126 < threshold] <- 0
  ssp126[ssp126 >= threshold] <- 1
  ssp126_summary <- apply(ssp126, 2, sum) #count gt18 per model
  ssp126_summary <- as.data.frame(t(ssp126_summary))
  ssp126_summary$nr_models <- length(which(ssp126_summary>0)) #nr of models with gt18>0
  
  #SSP245
  ssp245[ssp245 < threshold] <- 0
  ssp245[ssp245 >= threshold] <- 1
  ssp245_summary <- apply(ssp245, 2, sum) #count gt18 per model
  ssp245_summary <- as.data.frame(t(ssp245_summary))
  ssp245_summary$nr_models <- length(which(ssp245_summary>0)) #nr of models with gt18>0
  
  #SSP370
  ssp370[ssp370 < threshold] <- 0
  ssp370[ssp370 >= threshold] <- 1
  ssp370_summary <- apply(ssp370, 2, sum) #count gt18 per model
  ssp370_summary <- as.data.frame(t(ssp370_summary))
  ssp370_summary$nr_models <- length(which(ssp370_summary>0)) #nr of models with gt18>0
  
  #SSP585
  ssp585[ssp585 < threshold] <- 0
  ssp585[ssp585 >= threshold] <- 1
  ssp585_summary <- apply(ssp585, 2, sum) #count gt18 per model
  ssp585_summary <- as.data.frame(t(ssp585_summary))
  ssp585_summary$nr_models <- length(which(ssp585_summary>0)) #nr of models with gt18>0
  
  gt18 <- data.frame(matrix(ncol=6,nrow=0, dimnames=list(NULL, names(ssp126_summary))))
  gt18[1,] <- ssp126_summary
  gt18[2,] <- ssp245_summary
  gt18[3,] <- ssp370_summary
  gt18[4,] <- ssp585_summary
  gt18[5,] <- hist_summary
  gt18$scenario <- c("SSP126","SSP245","SSP370","SSP585","Hist")
  
  return(gt18)
}

create_dwd_values <- function(dwd_data, threshold) {
  dwd_data <- as.numeric(unlist(dwd_data))
  
  dwd_avg <- mean(dwd_data)
  dwd_std <- sd(dwd_data)
  dwd_max <- max(dwd_data)
  dwd_gt18 <- length(which(dwd_data>=threshold))
  
  dwd_values <- data.frame(average=dwd_avg,
                           std=dwd_std,
                           max_value=dwd_max,
                           gt18=dwd_gt18)
  
  return(dwd_values)
}


print_table1 <- function(table1_avgs, table1_stds, table1_maxs, table1_gt18, all_dwd_values) {
  
  options(digits=0)
  #print(table1_stds)
  print(table1_avgs, digits=0)
  print(table1_stds, digits=0)
  print(table1_maxs, digits=0)
  print(table1_gt18, digits=0)
  print(all_dwd_values)
  #print(round(table1_stds, digits=0))
  #print(mydf, digits = 0)
}


create_table2_rp <- function(datasets) {
  #  #TODO for now, should be inputvar:
  benchmark_rl <- 149 #drought days
  
  df_rp <- data.frame(matrix(ncol=6,nrow=0, dimnames=list(NULL, c("Scenario", "one", "two", "three", "four", "five"))))
  for (i in seq(1, length(datasets))){
    scenario_name <- names(datasets)[i]
    scenario_list <- c()
    dataset <- datasets[[i]]
    for (j in seq(1,length(dataset)-1)) {
      rl <- dataset[[j]][benchmark_rl]
      scenario_list[length(scenario_list)+1] <- rl
    }
    df_rp[nrow(df_rp) + 1,] <- c(scenario_name, scenario_list)
  }
  return(df_rp)
}

create_table2_rl <- function(datasets) {
  # #TODO for now, should be inputvars:
  benchmark_rp <- 276 #years
  
  df_rl <- data.frame(matrix(ncol=6,nrow=0, dimnames=list(NULL, c("Scenario", "one", "two", "three", "four", "five"))))
  
  for (i in seq(1, length(datasets))){
    scenario_name <- names(datasets)[i]
    scenario_list <- c()
    dataset <- datasets[[i]]
    for (j in seq(1,length(dataset)-1)) {
      target.index <- which(abs(dataset[[j]] - benchmark_rp) == min(abs(dataset[[j]] - benchmark_rp)))
      #return_periods_hist[[i]][target.index]
      scenario_list[length(scenario_list)+1] <- target.index
    }
    df_rl[nrow(df_rl) + 1,] <- c(scenario_name, scenario_list)
  }
  return(df_rl)
}
