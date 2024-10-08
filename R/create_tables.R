
create_avg_table1 <- function(ssp126_data, ssp245_data, ssp370_data, ssp585_data) {
  # Recreate table 1 from manuscript
  
  # empty df to fill:
  df_avg <- data.frame(matrix(ncol=3,nrow=0, dimnames=list(NULL, c("Scenario", "min_mean", "max_mean"))))
  
  #SSP126
  ssp126 <- subset(ssp126_data, select = -c(maximum, minimum))
  ssp126 <- tail(ssp126, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp126_means <- colMeans(ssp126)
  df_avg[nrow(df_avg) + 1,] = c("SSP126", min(ssp126_means), max(ssp126_means))
  
  #SSP245
  ssp245 <- subset(ssp245_data, select = -c(maximum, minimum))
  ssp245 <- tail(ssp245, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp245_means <- colMeans(ssp245)
  df_avg[nrow(df_avg) + 1,] = c("SSP245", min(ssp245_means), max(ssp245_means))
  
  #SSP370
  ssp370 <- subset(ssp370_data, select = -c(maximum, minimum))
  ssp370 <- tail(ssp370, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp370_means <- colMeans(ssp370)
  df_avg[nrow(df_avg) + 1,] = c("SSP370", min(ssp370_means), max(ssp370_means))
  
  #SSP585
  ssp585 <- subset(ssp585_data, select = -c(maximum, minimum))
  ssp585 <- tail(ssp585, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp585_means <- colMeans(ssp585)
  df_avg[nrow(df_avg) + 1,] = c("SSP585", min(ssp585_means), max(ssp585_means))
  
  
  return(df_avg)
}


create_std_table1 <- function(ssp126_data, ssp245_data, ssp370_data, ssp585_data) {
  # Recreate table 1 from manuscript
  
  # empty df to fill:
  df_std <- data.frame(matrix(ncol=3,nrow=0, dimnames=list(NULL, c("Scenario", "min_sd", "max_sd"))))
  
  #SSP126
  ssp126 <- subset(ssp126_data, select = -c(maximum, minimum))
  ssp126 <- tail(ssp126, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp126_std <- apply(ssp126_data, 2, sd, na.rm=TRUE)
  df_std[nrow(df_std) + 1,] = c("SSP126", min(ssp126_std), max(ssp126_std))
  
  #SSP245
  ssp245 <- subset(ssp245_data, select = -c(maximum, minimum))
  ssp245 <- tail(ssp245, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp245_std <- apply(ssp126_data, 2, sd, na.rm=TRUE)
  df_std[nrow(df_std) + 1,] = c("SSP245", min(ssp245_std), max(ssp245_std))
  
  #SSP370
  ssp370 <- subset(ssp370_data, select = -c(maximum, minimum))
  ssp370 <- tail(ssp370, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp370_std <- apply(ssp126_data, 2, sd, na.rm=TRUE)
  df_std[nrow(df_std) + 1,] = c("SSP370", min(ssp370_std), max(ssp370_std))
  
  #SSP585
  ssp585 <- subset(ssp585_data, select = -c(maximum, minimum))
  ssp585 <- tail(ssp585, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp585_std <- apply(ssp126_data, 2, sd, na.rm=TRUE)
  df_std[nrow(df_std) + 1,] = c("SSP585", min(ssp585_std), max(ssp585_std))
  
  
  return(df_std)
}

create_max_table1 <- function(ssp126_data, ssp245_data, ssp370_data, ssp585_data) {
  # Recreate table 1 from manuscript
  
  # empty df to fill:
  df_max <- data.frame(matrix(ncol=3,nrow=0, dimnames=list(NULL, c("Scenario", "min_max", "max_max"))))
  
  #SSP126
  ssp126 <- subset(ssp126_data, select = -c(maximum, minimum))
  ssp126 <- tail(ssp126, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp126_max <- apply(ssp126_data, 2, max, na.rm=TRUE)
  df_max[nrow(df_max) + 1,] = c("SSP126", min(ssp126_max), max(ssp126_max))
  
  #SSP245
  ssp245 <- subset(ssp245_data, select = -c(maximum, minimum))
  ssp245 <- tail(ssp245, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp245_max <- apply(ssp245_data, 2, max, na.rm=TRUE)
  df_max[nrow(df_max) + 1,] = c("SSP245", min(ssp245_max), max(ssp245_max))
  
  #SSP370
  ssp370 <- subset(ssp370_data, select = -c(maximum, minimum))
  ssp370 <- tail(ssp370, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp370_max <- apply(ssp370_data, 2, max, na.rm=TRUE)
  df_max[nrow(df_max) + 1,] = c("SSP370", min(ssp370_max), max(ssp370_max))
  
  #SSP585
  ssp585 <- subset(ssp585_data, select = -c(maximum, minimum))
  ssp585 <- tail(ssp585, n=62) # last 62 rows -> #TODO check if this is indeed the length of dwd
  ssp585_max <- apply(ssp585_data, 2, max, na.rm=TRUE)
  df_max[nrow(df_max) + 1,] = c("SSP585", min(ssp585_max), max(ssp585_max))
  
  
  return(df_max)
}




create_table_2 <- function() {
  # Recreate table 2 from manuscript
}