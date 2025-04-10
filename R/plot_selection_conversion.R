
library(dplyr)


rm(list=ls())



get_simdat <- function() {
  climsoil<-read.table("data/climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
  climsoil<-climsoil[order(climsoil$id2),]
  
  return(climsoil)
}

get_weham <- function() {
  weham <- readRDS("data/WEHAM_KNOW_b23_baeume_plus_vereinigung.rds")
  weham$id <- paste(weham$TNR, weham$ENR, sep = "x")
  
  return(weham)
}

get_dwdall_2023 <- function() {
  dwd1 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_1_7000.rds")
  dwd2 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_7001_14000.rds")
  dwd3 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_14001_21000.rds")
  dwd4 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_21001_28000.rds")
  dwd5 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_28001_35000.rds")
  dwd6 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_35001_42000.rds")
  dwd7 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_42001_48503.rds")
  dwdall <- cbind(dwd1, dwd2, dwd3, dwd4, dwd5, dwd6, dwd7)
  
  return(dwdall)
}

#########################################################################
# load data with info per plot about the wuchsgebiet it belongs to and which climate station
simdat <- get_simdat()
# remove climate stations that were based on the data till 2022
simdat <- subset(simdat, select = -c(WSTAT, WLAT, WLON, WHEIGHT, pdis, HEIDIFF))
# load and add climate station data for simulations till 2023
map_plot_to_climatestation <- read.table("data/zuordn_drought_dwd6123_4180_bwi3.txt", sep=";", header=TRUE)
simdat <- merge(simdat, map_plot_to_climatestation, by.x = "id2", by.y = "plot")

# Load simulation output, aka number of drought days
dwdall <- get_dwdall_2023()

#########################################################################
# Load tree data
wehamdata <- get_weham()
wehamdata <- wehamdata[!is.na(wehamdata$Ba3),] # get rid of plots without data BWI3

# basal area all
gfAL <-  wehamdata %>% group_by(id) %>%
  summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
# basal area needle 
gf_nadel <- wehamdata %>% filter(Ba3 < 100) %>% group_by(id) %>%
  summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))

# basal area spruce -> which code is spruce? 10-19
gf_spruce <- wehamdata %>% filter(Ba3<20 & Ba3>=10) %>% group_by(id) %>%
  summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))

# make one df
gf_new <- left_join(gfAL  %>% rename(area_total=area) , gf_nadel %>% rename(area_nadel=area), join_by(id))
gf_new <- left_join(gf_new, gf_spruce %>% rename(area_spruce=area), join_by(id))
gf_new$area_nadel[is.na(gf_new$area_nadel)] <- 0.0
gf_new$area_spruce[is.na(gf_new$area_spruce)] <- 0.0
gf_new$proportion_nadel <- gf_new$area_nadel / gf_new$area_total
gf_new$proportion_spruce <- gf_new$area_spruce / gf_new$area_total

ageAl <- wehamdata %>% group_by(id) %>%
  summarise(age = mean(Al_ba3, na.rm=T))
gf_new <- left_join(gf_new, ageAl, join_by(id))



# add elevation
all_plots <- unique(wehamdata$id)
idx_plots <- match(all_plots,wehamdata$id) # first occurrence
elevation <- wehamdata$Hoehe3[idx_plots]
elevation_df <- data.frame(plot_id=all_plots, elevation=elevation)

df_for_selection <- left_join(gf_new, elevation_df, join_by(id==plot_id))

####################################################################
# add dpaw40 to simdat and combine everything

all_years <- seq(1961, 2023)
idx_2018 <- which(all_years==2018)

df_dpaw <- data.frame(
  plot_id2 = rep(seq(1, length(simdat$id2))),
  dpaw40 = dwdall[idx_2018,]
)

simdat$dpaw <- dwdall[idx_2018,]
simdat_relevant <- select(simdat, c(id, id2, dpaw, repha, wgeb, rootNFK))


df_for_selection <- left_join(simdat_relevant, df_for_selection, join_by(id==id))
df_for_selection <- df_for_selection[!is.na(df_for_selection$id2),]

#####################
# now do the sorting, first select Fichte plots under 600 m -> how many ha?
# then sort in the order: Age, Dpaw40, Fichte Anteil

df_spruce_selection <- df_for_selection[df_for_selection$elevation<=600,]
df_spruce_selection <- df_spruce_selection[df_spruce_selection$proportion_spruce>0.5,]
df_spruce_selection <- df_spruce_selection[df_spruce_selection$rootNFK>90,] # is nfk the same as maximal nutzbare Bodenwasserspeicherkapazität?
df_spruce_selection <- df_spruce_selection[!is.na(df_spruce_selection$repha),]

# which order do I use?
df_spruce_ordered <- df_spruce_selection[order(-df_spruce_selection$age, -df_spruce_selection$dpaw, -df_spruce_selection$proportion_spruce), ]
total_area_spruce_plots <- sum(df_spruce_selection$repha, na.rm=TRUE) 

####################################
# select spruce plots at a certain rate
rate <- total_area_spruce_plots/30
#rate <- 200

df_spruce_ordered$cumsum <- cumsum(df_spruce_ordered$repha)

conversion_df <- data.frame(matrix(ncol=3, nrow=0))
names(conversion_df) <- c("plot_to_convert", "start_year")


years_for_loop <- seq(15, 30, 5)
max_idx_previous <- c() 
for (year in years_for_loop) {
  print(year)
  total_area <- year*rate
  print(total_area)
  max_idx_all <- df_spruce_ordered$id2[df_spruce_ordered$cumsum<total_area]
  
  if (length(max_idx_previous)>0) {
    max_idx_new <- max_idx_all[!(max_idx_all %in% max_idx_previous)]
  } else {
    max_idx_new <- max_idx_all
  }
  max_idx_previous <- max_idx_all
  
  df_new <- data.frame(
    plot_to_convert = max_idx_new,
    start_year = year)
  conversion_df <- rbind(conversion_df, df_new)
}

####################################

nadel_cutoff <- 0.25
df_all_laub <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
nr_plots_laub <- length(df_all_laub[,1])

df_conversion1 <- conversion_df[conversion_df$start_year==15,]

for (plot in df_conversion1[,1]) {
  #print(plot)
  plot_age <- df_for_selection$age[plot]
  plot_wg <- df_for_selection$wgeb[plot]
  plot_nfk <- df_for_selection$rootNFK[plot]
  
  df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
  if (nrow(df_for_plot)==0) {
    df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
  }
  
  df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
  df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
  
  df_ranked <- data.frame(
    id2 = df_for_plot$id2)
  
  df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
  df_age_rank$age_rank <- 1:nrow(df_age_rank)
  
  df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
  df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
  
  df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
  df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
  df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
  df_ranked <- df_ranked[order(df_ranked$avg_rank),]
  
  df_conversion1$convert_to[df_conversion1$plot_to_convert==plot] <- df_ranked$id2[1]
}

#write.csv(df_conversion1, "data/df_conversion1.csv")
nr_unique_conversion1 <- length(unique(df_conversion1$convert_to))
proportion_chosen_conversion1 <- nr_unique_conversion1 / nr_plots_laub
####################################

df_conversion2 <- conversion_df[conversion_df$start_year<=20,]

for (plot in df_conversion2[,1]) {
  print(plot)
  plot_age <- df_for_selection$age[plot]
  plot_wg <- df_for_selection$wgeb[plot]
  plot_nfk <- df_for_selection$rootNFK[plot]
  
  df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
  if (nrow(df_for_plot)==0) {
    df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
  }
  
  if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
    year_to_plant <- 20
  } else {
    year_to_plant <- 15 
  }
  df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
  df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
  
  
  df_ranked <- data.frame(
    id2 = df_for_plot$id2)
  
  df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
  df_age_rank$age_rank <- 1:nrow(df_age_rank)
  
  df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
  df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
  
  df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
  df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
  df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
  df_ranked <- df_ranked[order(df_ranked$avg_rank),]
  
  df_conversion2$convert_to[df_conversion2$plot_to_convert==plot] <- df_ranked$id2[1]
}
#write.csv(df_conversion2, "data/df_conversion2.csv")
nr_unique_conversion2 <- length(unique(df_conversion2$convert_to))
proportion_chosen_conversion2 <- nr_unique_conversion2 / nr_plots_laub
####################################

df_conversion3 <- conversion_df[conversion_df$start_year<=25,]

for (plot in df_conversion3[,1]) {
  print(plot)
  plot_age <- df_for_selection$age[plot]
  plot_wg <- df_for_selection$wgeb[plot]
  plot_nfk <- df_for_selection$rootNFK[plot]
  
  df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
  if (nrow(df_for_plot)==0) {
    df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
  }
  
  if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
    year_to_plant <- 25
  } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
    year_to_plant <- 20 
  } else {
    year_to_plant <- 15
  }
  
  df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
  df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
  
  
  df_ranked <- data.frame(
    id2 = df_for_plot$id2)
  
  df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
  df_age_rank$age_rank <- 1:nrow(df_age_rank)
  
  df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
  df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
  
  df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
  df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
  df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
  df_ranked <- df_ranked[order(df_ranked$avg_rank),]
  
  df_conversion3$convert_to[df_conversion3$plot_to_convert==plot] <- df_ranked$id2[1]
}
#write.csv(df_conversion3, "data/df_conversion3.csv")
nr_unique_conversion3 <- length(unique(df_conversion3$convert_to))
proportion_chosen_conversion3 <- nr_unique_conversion3 / nr_plots_laub
####################################

df_conversion4 <- conversion_df[conversion_df$start_year<=30,]

for (plot in df_conversion4[,1]) {
  print(plot)
  plot_age <- df_for_selection$age[plot]
  plot_wg <- df_for_selection$wgeb[plot]
  plot_nfk <- df_for_selection$rootNFK[plot]
  
  df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
  if (nrow(df_for_plot)==0) {
    df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
  }
  
  if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
    year_to_plant <- 30
  } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
    year_to_plant <- 25 
  } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==25) {
    year_to_plant <- 20 
  } else {
    year_to_plant <- 15
  }
  
  df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
  df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
  
  
  df_ranked <- data.frame(
    id2 = df_for_plot$id2)
  
  df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
  df_age_rank$age_rank <- 1:nrow(df_age_rank)
  
  df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
  df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
  
  df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
  df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
  df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
  df_ranked <- df_ranked[order(df_ranked$avg_rank),]
  
  df_conversion4$convert_to[df_conversion4$plot_to_convert==plot] <- df_ranked$id2[1]
}

#write.csv(df_conversion4, "data/df_conversion4.csv")
nr_unique_conversion4 <- length(unique(df_conversion4$convert_to))
proportion_chosen_conversion4 <- nr_unique_conversion4 / nr_plots_laub


###########################################
#### select spruce plots at a slow rate ###
###########################################
rate <- 22000
#rate <- 200

df_spruce_ordered$cumsum <- cumsum(df_spruce_ordered$repha)

conversion_df <- data.frame(matrix(ncol=3, nrow=0))
names(conversion_df) <- c("plot_to_convert", "start_year")


years_for_loop <- seq(15, 30, 5)
max_idx_previous <- c() 
for (year in years_for_loop) {
  print(year)
  total_area <- year*rate
  print(total_area)
  max_idx_all <- df_spruce_ordered$id2[df_spruce_ordered$cumsum<total_area]
  
  if (length(max_idx_previous)>0) {
    max_idx_new <- max_idx_all[!(max_idx_all %in% max_idx_previous)]
  } else {
    max_idx_new <- max_idx_all
  }
  max_idx_previous <- max_idx_all
  
  df_new <- data.frame(
    plot_to_convert = max_idx_new,
    start_year = year)
  conversion_df <- rbind(conversion_df, df_new)
}

####################################

df_conversion1_slow <- conversion_df[conversion_df$start_year==15,]

for (plot in df_conversion1_slow[,1]) {
  print(plot)
  plot_age <- df_for_selection$age[plot]
  plot_wg <- df_for_selection$wgeb[plot]
  plot_nfk <- df_for_selection$rootNFK[plot]
  
  df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
  if (nrow(df_for_plot)==0) {
    df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
  }
  
  #df_for_plot$age_difference <- abs(df_for_plot$age - year)
  df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
  df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
  #df_for_plot$area_difference <- abs(df_for_plot$area_total - plot_area)
  
  df_ranked <- data.frame(
    id2 = df_for_plot$id2)
  
  df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
  df_age_rank$age_rank <- 1:nrow(df_age_rank)
  
  df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
  df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
  
  df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
  df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
  df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
  df_ranked <- df_ranked[order(df_ranked$avg_rank),]
  
  df_conversion1_slow$convert_to[df_conversion1_slow$plot_to_convert==plot] <- df_ranked$id2[1]
}

#write.csv(df_conversion1_slow, "data/df_conversion1_slow.csv")
nr_unique_conversion1_slow <- length(unique(df_conversion1_slow$convert_to))
proportion_chosen_conversion1_slow <- nr_unique_conversion1_slow / nr_plots_laub
####################################

df_conversion2_slow <- conversion_df[conversion_df$start_year<=20,]

for (plot in df_conversion2_slow[,1]) {
  print(plot)
  plot_age <- df_for_selection$age[plot]
  plot_wg <- df_for_selection$wgeb[plot]
  plot_nfk <- df_for_selection$rootNFK[plot]
  
  df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
  if (nrow(df_for_plot)==0) {
    df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
  }
  
  if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
    year_to_plant <- 20
  } else {
    year_to_plant <- 15 
  }
  df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
  df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
  
  
  df_ranked <- data.frame(
    id2 = df_for_plot$id2)
  
  df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
  df_age_rank$age_rank <- 1:nrow(df_age_rank)
  
  df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
  df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
  
  df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
  df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
  df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
  df_ranked <- df_ranked[order(df_ranked$avg_rank),]
  
  df_conversion2_slow$convert_to[df_conversion2_slow$plot_to_convert==plot] <- df_ranked$id2[1]
}
#write.csv(df_conversion2_slow, "data/df_conversion2_slow.csv")
nr_unique_conversion2_slow <- length(unique(df_conversion2_slow$convert_to))
proportion_chosen_conversion2_slow <- nr_unique_conversion2_slow / nr_plots_laub
####################################

df_conversion3_slow <- conversion_df[conversion_df$start_year<=25,]

for (plot in df_conversion3_slow[,1]) {
  print(plot)
  plot_age <- df_for_selection$age[plot]
  plot_wg <- df_for_selection$wgeb[plot]
  plot_nfk <- df_for_selection$rootNFK[plot]
  
  df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
  if (nrow(df_for_plot)==0) {
    df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
  }
  
  if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
    year_to_plant <- 25
  } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
    year_to_plant <- 20 
  } else {
    year_to_plant <- 15
  }
  
  df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
  df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
  
  
  df_ranked <- data.frame(
    id2 = df_for_plot$id2)
  
  df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
  df_age_rank$age_rank <- 1:nrow(df_age_rank)
  
  df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
  df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
  
  df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
  df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
  df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
  df_ranked <- df_ranked[order(df_ranked$avg_rank),]
  
  df_conversion3_slow$convert_to[df_conversion3_slow$plot_to_convert==plot] <- df_ranked$id2[1]
}
#write.csv(df_conversion3_slow, "data/df_conversion3_slow.csv")
nr_unique_conversion3_slow <- length(unique(df_conversion3_slow$convert_to))
proportion_chosen_conversion3_slow <- nr_unique_conversion3_slow / nr_plots_laub
####################################

df_conversion4_slow <- conversion_df[conversion_df$start_year<=30,]

for (plot in df_conversion4_slow[,1]) {
  print(plot)
  plot_age <- df_for_selection$age[plot]
  plot_wg <- df_for_selection$wgeb[plot]
  plot_nfk <- df_for_selection$rootNFK[plot]
  
  df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
  if (nrow(df_for_plot)==0) {
    df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
  }
  
  if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
    year_to_plant <- 30
  } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
    year_to_plant <- 25 
  } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==25) {
    year_to_plant <- 20 
  } else {
    year_to_plant <- 15
  }
  
  df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
  df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
  
  
  df_ranked <- data.frame(
    id2 = df_for_plot$id2)
  
  df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
  df_age_rank$age_rank <- 1:nrow(df_age_rank)
  
  df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
  df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
  
  df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
  df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
  df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
  df_ranked <- df_ranked[order(df_ranked$avg_rank),]
  
  df_conversion4_slow$convert_to[df_conversion4_slow$plot_to_convert==plot] <- df_ranked$id2[1]
}

#write.csv(df_conversion4_slow, "data/df_conversion4_slow.csv")
nr_unique_conversion4_slow <- length(unique(df_conversion4_slow$convert_to))
proportion_chosen_conversion4_slow <- nr_unique_conversion4_slow / nr_plots_laub



############################################################################
# Very random conversion scenario. Apply fast rate on any plot that has more than 50% nadel

df_all_nadel <- df_for_selection[df_for_selection$proportion_nadel>0.5,]
df_all_nadel <- df_all_nadel[sample(nrow(df_all_nadel)),] #shuffle the rows around
df_all_nadel <- df_all_nadel[!is.na(df_all_nadel$id2),]
df_all_nadel$cumsum <- cumsum(df_all_nadel$repha)


rate <- total_area_spruce_plots/30
#rate <- 200

conversion_df_random <- data.frame(matrix(ncol=3, nrow=0))
names(conversion_df_random) <- c("plot_to_convert", "start_year")

years_for_loop <- seq(15, 30, 5)
max_idx_previous <- c() 
for (year in years_for_loop) {
  print(year)
  total_area <- year*rate
  print(total_area)
  max_idx_all <- df_all_nadel$id2[df_all_nadel$cumsum<total_area]
  
  if (length(max_idx_previous)>0) {
    max_idx_new <- max_idx_all[!(max_idx_all %in% max_idx_previous)]
  } else {
    max_idx_new <- max_idx_all
  }
  max_idx_previous <- max_idx_all
  
  df_new <- data.frame(
    plot_to_convert = max_idx_new,
    start_year = year)
  conversion_df_random <- rbind(conversion_df_random, df_new)
}

nadel_cutoff <- 0.25
max_age_difference <- 2.0
df_all_laub <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]

nr_plots_laub <- length(df_all_laub[,1])


######
df_conversion1_random <- conversion_df_random[conversion_df_random$start_year==15,]

df_for_plot <- df_all_laub
df_for_plot$age_difference <- abs(df_for_plot$age - 15)
df_for_plot <- df_for_plot[df_for_plot$age_difference <=max_age_difference, ]
df_for_plot <- df_for_plot[!is.na(df_for_plot$id2),]

plots_needed <- length(df_conversion1_random[,1])
df_selected_plots <- df_for_plot[sample(plots_needed),]

df_conversion1_random$convert_to <- df_selected_plots$id2

write.csv(df_conversion1_random, "data/df_conversion1_random.csv")
nr_unique_conversion1_random <- length(unique(df_conversion1_random$convert_to))
proportion_chosen_conversion1_random <- nr_unique_conversion1_random / nr_plots_laub

######
df_conversion2_random <- conversion_df_random[conversion_df_random$start_year<=20,]

batches <- unique(df_conversion2_random$start_year)

for (batch in batches) {
  print(batch)
  df_for_plots <- df_all_laub
  df_batch <- df_conversion2_random[df_conversion2_random$start_year==batch,]
  df_for_plots$age_difference <- abs(df_for_plots$age - batch - 5) # is this -5 correct?
  df_for_plots <- df_for_plots[df_for_plots$age_difference <=max_age_difference, ]
  df_for_plots <- df_for_plots[!is.na(df_for_plots$id2),]
  
  plots_needed <- length(df_batch[,1])
  df_selected_plots <- df_for_plots[sample(plots_needed),]
  
  df_conversion2_random$convert_to[df_conversion2_random$start_year==batch] <- df_selected_plots$id2
}

write.csv(df_conversion2_random, "data/df_conversion2_random.csv")
nr_unique_conversion2_random <- length(unique(df_conversion2_random$convert_to))
proportion_chosen_conversion2_random <- nr_unique_conversion2_random / nr_plots_laub


######
df_conversion3_random <- conversion_df_random[conversion_df_random$start_year<=25,]



batches <- unique(df_conversion3_random$start_year)

for (batch in batches) {
  df_for_plots <- df_all_laub
  df_batch <- df_conversion3_random[df_conversion3_random$start_year==batch,]
  df_for_plots$age_difference <- abs(df_for_plots$age - batch - 5) # is this -5 correct?
  df_for_plots <- df_for_plots[df_for_plots$age_difference <=max_age_difference, ]
  df_for_plots <- df_for_plots[!is.na(df_for_plots$id2),]
  
  plots_needed <- length(df_batch[,1])
  df_selected_plots <- df_for_plots[sample(plots_needed),]
  
  df_conversion3_random$convert_to[df_conversion3_random$start_year==batch] <- df_selected_plots$id2
}

write.csv(df_conversion3_random, "data/df_conversion3_random.csv")
nr_unique_conversion3_random <- length(unique(df_conversion3_random$convert_to))
proportion_chosen_conversion3_random <- nr_unique_conversion3_random / nr_plots_laub

######
df_conversion4_random <- conversion_df_random[conversion_df_random$start_year<=30,]

df_for_plots <- df_all_laub

batches <- unique(df_conversion4_random$start_year)

for (batch in batches) {
  df_for_plots <- df_all_laub
  df_batch <- df_conversion4_random[df_conversion4_random$start_year==batch,]
  df_for_plots$age_difference <- abs(df_for_plots$age - batch - 5) # is this -5 correct?
  df_for_plots <- df_for_plots[df_for_plots$age_difference <=max_age_difference, ]
  df_for_plots <- df_for_plots[!is.na(df_for_plots$id2),]
  
  plots_needed <- length(df_batch[,1])
  df_selected_plots <- df_for_plots[sample(plots_needed),]
  
  df_conversion4_random$convert_to[df_conversion4_random$start_year==batch] <- df_selected_plots$id2
}

write.csv(df_conversion4_random, "data/df_conversion4_random.csv")
nr_unique_conversion4_random <- length(unique(df_conversion4_random$convert_to))
proportion_chosen_conversion4_random <- nr_unique_conversion4_random / nr_plots_laub






