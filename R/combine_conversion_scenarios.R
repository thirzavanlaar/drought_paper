

combine_scenarios <- function(pine, spruce, df_conversion_spruce, df_conversion_pine, simdat){
  
  df_spruce <- data.frame(
    plot=seq(1,48503),
    dpaw = spruce
  )
  
  df_pine <- data.frame(
    plot=seq(1,48503),
    dpaw = pine
  )
  
  #dwd data
  original1 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_1_7000.rds")
  original2 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_7001_14000.rds")
  original3 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_14001_21000.rds")
  original4 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_21001_28000.rds")
  original5 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_28001_35000.rds")
  original6 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_35001_42000.rds")
  original7 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_42001_48503.rds")
  original_all <- cbind(original1, original2, original3, original4, original5, original6, original7)
  
  original_2018 <- original_all[58,]
  rm(original2, original3, original4, original5, original6, original7, original_all)
  
  df_dwd <- data.frame(
    plot=seq(1,48503),
    dpaw = original_2018
  )
  
  # combine everything
  df_combined <- df_dwd
  df_combined$dpaw_new <- df_combined$dpaw
  
  df_combined[df_conversion_pine$plot_to_convert, "dpaw_new"] <- df_pine[df_conversion_pine$plot_to_convert, "dpaw"]
  df_combined[df_conversion_spruce$plot_to_convert, "dpaw_new"] <- df_spruce[df_conversion_spruce$plot_to_convert, "dpaw"]
  
  return(df_combined)
}

custom_weighted_mean <- function(row) {
  repha <- read.csv("data/repha_new.csv")
  result <- weighted.mean(row, repha$repha, na.rm=T)
}


make_timeseries_combination <- function(combination_1, combination_2, combination_3, combination_4) {
  
  avg_1 <- custom_weighted_mean(combination_1$dpaw_new)
  avg_2 <- custom_weighted_mean(combination_2$dpaw_new)
  avg_3 <- custom_weighted_mean(combination_3$dpaw_new)
  avg_4 <- custom_weighted_mean(combination_4$dpaw_new)
  
  timeseries <- c(avg_1, avg_2, avg_3, avg_4)
  return(timeseries)
}

make_timeseries <- function(timestep_1, timestep_2, timestep_3, timestep_4) {
  
  avg_1 <- custom_weighted_mean(timestep_1)
  avg_2 <- custom_weighted_mean(timestep_2)
  avg_3 <- custom_weighted_mean(timestep_3)
  avg_4 <- custom_weighted_mean(timestep_4)
  
  timeseries <- c(avg_1, avg_2, avg_3, avg_4)
  return(timeseries)
}

make_overview_results <- function(combination_fast, combination_slow) {
  time_axis <- c(15, 20, 25, 30)
  results_combination <- data.frame(
    year = time_axis,
    combination_fast = combination_fast,
    combination_slow = combination_slow
  )
  write.csv(results_combination, "data/results_combination_conversion.csv")
}

make_map_attribution_offset <- function(conversed, attribution, dwd) {
  difference <- as.numeric(dwd$mean_Dpaw40) - as.numeric(conversed)
  contribution <- difference/attribution$diff
  contribution[contribution==Inf] <- 0.0001
  contribution[is.infinite(contribution)] <- 0.0001
  
  df_difference <- data.frame(
    conversion_gain = difference,
    contribution = contribution,
    plot = seq(1,48503)
  )
  
  return(df_difference)
}


