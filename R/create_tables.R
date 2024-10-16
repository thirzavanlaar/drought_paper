
make_ssp_short <- function(dataset) {
  data <- subset(dataset, select = -c(maximum, minimum))
  data <- tail(data, n=62) # last 63 rows 
  return(data)
}

make_ssp_short_new <- function(ssp_data) {
  for (i in seq(1:length(ssp_data))) {
    print(i)
    ssp_data[[i]] <- tail(ssp_data[[i]], n=63)
  }
  return(ssp_data)
}




make_hist_short <- function(dataset) {
  data <- subset(dataset, select = -c(maximum, minimum))
  data <- data[1:62,] # first 63 rows 
  return(data)
}


get_nr_days <- function(year, dwd_data) {
  nr_years <- length(dwd_data)
  dwd_data$year <- seq(1961, length(dwd_data[[1]])+1961-1)
  nr_days <- dwd_data$value[dwd_data$year==year]
  return(nr_days)
}

create_avg_table1 <- function(hist_data, ssp_data_short) {
  # empty df to fill:
  df_avg <- data.frame(matrix(ncol=3,nrow=0, dimnames=list(NULL, c("Scenario", "min_mean", "max_mean"))))
  
  #Hist
  hist_means <- colMeans(hist_data)
  df_avg[nrow(df_avg) + 1,] = c("Hist", min(hist_means), max(hist_means))
  #SSPs
  for (i in seq(1, length(ssp_data_short))) {
    mean_values <- colMeans(ssp_data_short[[i]])
    scenario_name <- names(ssp_data_short)[i]
    df_avg[nrow(df_avg) + 1,] = c(scenario_name, min(mean_values), max(mean_values))
  }
  
  #SSP126
  #ssp126_means <- colMeans(ssp126)
  #df_avg[nrow(df_avg) + 1,] = c("SSP126", min(ssp126_means), max(ssp126_means))
  
  return(df_avg)
}


create_std_table1 <- function(hist_data, ssp_data_short) {
  # empty df to fill:
  df_std <- data.frame(matrix(ncol=3,nrow=0, dimnames=list(NULL, c("Scenario", "min_sd", "max_sd"))))
  
  #Hist
  hist_std <- apply(hist_data, 2, sd, na.rm=TRUE)
  df_std[nrow(df_std) + 1,] = c("Hist", min(hist_std), max(hist_std))
  #SSPs
  for (i in seq(1, length(ssp_data_short))) {
    std_values <- apply(ssp_data_short[[i]], 2, sd, na.rm=TRUE)
    scenario_name <- names(ssp_data_short)[i]
    df_std[nrow(df_std) + 1,] = c(scenario_name, min(std_values), max(std_values))
  }
  
  return(df_std)
}

create_max_table1 <- function(hist_data, ssp_data_short) {
  # empty df to fill:
  df_max <- data.frame(matrix(ncol=3,nrow=0, dimnames=list(NULL, c("Scenario", "min_max", "max_max"))))
  
  #Hist
  hist_max <- apply(hist_data, 2, max, na.rm=TRUE)
  df_max[nrow(df_max) + 1,] = c("Hist", min(hist_max), max(hist_max))
  #SSPs
  for (i in seq(1, length(ssp_data_short))) {
    max_values <- apply(ssp_data_short[[i]], 2, max, na.rm=TRUE)
    scenario_name <- names(ssp_data_short)[i]
    df_max[nrow(df_max) + 1,] = c(scenario_name, min(max_values), max(max_values))
  }
  
  return(df_max)
}

create_gt18_table1 <- function(hist_data, ssp_data_short, threshold) {
  column_names <- c("gfdl", "ipsl", "mpi", "mri", "uke", "nr_models")
  gt18 <- data.frame(matrix(ncol=6,nrow=0, dimnames=list(NULL, column_names)))
  
  for (i in seq(1, length(ssp_data_short))) {
    ssp_data_short[[i]][ssp_data_short[[i]] < threshold] <- 0
    ssp_data_short[[i]][ssp_data_short[[i]] >= threshold] <- 1
    summary_values <- apply(ssp_data_short[[i]], 2, sum)
    summary_values <- as.data.frame(t(summary_values))
    summary_values$nr_models <- length(which(summary_values>0))
    gt18[i,] <- summary_values
  }
  
  #Hist
  hist_data[hist_data < threshold] <- 0
  hist_data[hist_data >= threshold] <- 1
  hist_summary <- apply(hist_data, 2, sum) #count gt18 per model
  hist_summary <- as.data.frame(t(hist_summary))
  hist_summary$nr_models <- length(which(hist_summary>0)) #nr of models with gt18>0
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


create_table2_rp <- function(datasets, reference_rl) {
  df_rp <- data.frame(matrix(ncol=7,nrow=0, dimnames=list(NULL, c("Scenario", "one", "two", "three", "four", "five","median"))))
  for (i in seq(1, length(datasets))){
    scenario_name <- names(datasets)[i]
    scenario_list <- c()
    dataset <- datasets[[i]]
    for (j in seq(1,length(dataset)-1)) {
      rp <- as.numeric(dataset[[j]][reference_rl])
      scenario_list[length(scenario_list)+1] <- rp
    }
    median_value <- median(scenario_list)
    df_rp[nrow(df_rp) + 1,] <- c(scenario_name, scenario_list, median_value)
  }
  return(df_rp)
}

create_table2_rl <- function(datasets, reference_rp) {
  df_rl <- data.frame(matrix(ncol=7,nrow=0, dimnames=list(NULL, c("Scenario", "one", "two", "three", "four", "five","median"))))
  
  for (i in seq(1, length(datasets))){
    scenario_name <- names(datasets)[i]
    scenario_list <- c()
    dataset <- datasets[[i]]
    for (j in seq(1,length(dataset)-1)) {
      target.index <- which(abs(dataset[[j]] - reference_rp) == min(abs(dataset[[j]] - reference_rp)))
      #return_periods_hist[[i]][target.index]
      scenario_list[length(scenario_list)+1] <- target.index
    }
    median_value <- median(scenario_list)
    df_rl[nrow(df_rl) + 1,] <- c(scenario_name, scenario_list, median_value)
  }
  
  #df_rl$row_median <- apply(df_rl, 1, median, na.rm=TRUE)
  return(df_rl)
}



