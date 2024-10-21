rm(list=ls())
#setwd("/home/thirza/Documents/Waldspektrum/drought_paper/drought_paper/figures_timeseries")
simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
simdat <- simdat[order(simdat$id2), ]

library(Kendall)
library(RColorBrewer)
library(caTools)
library(terra)
library(ggplot2)
library(sf)
library(cowplot)
library(gridGraphics)
library(dplyr)
library(reshape2)
library(stringr)
library(plyr)


cols<-c("#1f77b4","#ff7f0e")

mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")

#E34017
col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

draw_key_polygon3 <- function(data, params, size) {
  lwd <- min(data$size, min(size) / 4)
  
  grid::rectGrob(
    width = grid::unit(0.6, "npc"),
    height = grid::unit(0.6, "npc"),
    gp = grid::gpar(
      col = data$colour,
      fill = alpha(data$fill, data$alpha),
      lty = data$linetype,
      lwd = lwd * .pt,
      linejoin = "mitre"
    ))
}


#loading weighted trota days (number days below 40% NFK)

#trotascen<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/simulated_trota_hist_fut_scen.rds")
#trota<-read.table("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/allweightedmeanGER_obs_6122_nfk40.txt")


#4 counterfactuals
cf1<-readRDS("../data/counterclim20CRv3-ERA5_2023/outlist_day40_1_7000.rds")
cf2<-readRDS("../data/counterclim20CRv3-ERA5_2023/outlist_day40_7001_14000.rds")
cf3<-readRDS("../data/counterclim20CRv3-ERA5_2023/outlist_day40_14001_21000.rds")
cf4<-readRDS("../data/counterclim20CRv3-ERA5_2023/outlist_day40_21001_28000.rds")
cf5<-readRDS("../data/counterclim20CRv3-ERA5_2023/outlist_day40_28001_35000.rds")
cf6<-readRDS("../data/counterclim20CRv3-ERA5_2023/outlist_day40_35001_42000.rds")
cf7<-readRDS("../data/counterclim20CRv3-ERA5_2023/outlist_day40_42001_48503.rds")
str(cf1)
cfall<-cbind(cf1,cf2,cf3,cf4,cf5,cf6,cf7)
str(cfall)

cfweimean<-apply(cfall*matrix(rep(simdat$repha,length(cfall[,1])),nrow = length(cfall[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

cfCRv3_W5E5_1<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_1_7000.rds")
cfCRv3_W5E5_2<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
cfCRv3_W5E5_3<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
cfCRv3_W5E5_4<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
cfCRv3_W5E5_5<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
cfCRv3_W5E5_6<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
cfCRv3_W5E5_7<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
cfallCRv3_W5E5<-cbind(cfCRv3_W5E5_1,cfCRv3_W5E5_2,cfCRv3_W5E5_3,cfCRv3_W5E5_4,cfCRv3_W5E5_5,cfCRv3_W5E5_6,cfCRv3_W5E5_7)
str(cfallCRv3_W5E5)
#cfweimeanCRv3_W5E5<-apply(cfallCRv3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
cfweimeanCRv3_W5E5<-apply(cfallCRv3_W5E5*matrix(rep(simdat$repha,length(cfallCRv3_W5E5[,1])),nrow = length(cfallCRv3_W5E5[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

cfCRv3_1<-readRDS("../data/counterclim20CRv3/outlist_day40_1_7000.rds")
cfCRv3_2<-readRDS("../data/counterclim20CRv3/outlist_day40_7001_14000.rds")
cfCRv3_3<-readRDS("../data/counterclim20CRv3/outlist_day40_14001_21000.rds")
cfCRv3_4<-readRDS("../data/counterclim20CRv3/outlist_day40_21001_28000.rds")
cfCRv3_5<-readRDS("../data/counterclim20CRv3/outlist_day40_28001_35000.rds")
cfCRv3_6<-readRDS("../data/counterclim20CRv3/outlist_day40_35001_42000.rds")
cfCRv3_7<-readRDS("../data/counterclim20CRv3/outlist_day40_42001_48503.rds")
cfallCRv3<-cbind(cfCRv3_1,cfCRv3_2,cfCRv3_3,cfCRv3_4,cfCRv3_5,cfCRv3_6,cfCRv3_7)
str(cfallCRv3)
#cfweimeanCRv3<-apply(cfallCRv3*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
cfweimeanCRv3<-apply(cfallCRv3*matrix(rep(simdat$repha,length(cfallCRv3[,1])),nrow = length(cfallCRv3[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

cfGSWP3_W5E5_1<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_1_7000.rds")
cfGSWP3_W5E5_2<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
cfGSWP3_W5E5_3<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
cfGSWP3_W5E5_4<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
cfGSWP3_W5E5_5<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
cfGSWP3_W5E5_6<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
cfGSWP3_W5E5_7<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
cfallGSWP3_W5E5<-cbind(cfGSWP3_W5E5_1,cfGSWP3_W5E5_2,cfGSWP3_W5E5_3,cfGSWP3_W5E5_4,cfGSWP3_W5E5_5,cfGSWP3_W5E5_6,cfGSWP3_W5E5_7)
str(cfallGSWP3_W5E5)
#cfweimeanGSWP3_W5E5<-apply(cfallGSWP3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
cfweimeanGSWP3_W5E5<-apply(cfallGSWP3_W5E5*matrix(rep(simdat$repha,length(cfallGSWP3_W5E5[,1])),nrow = length(cfallGSWP3_W5E5[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)


#4 obsclim
obs1<-readRDS("../data/obsclim20CRv3-ERA5_2023/outlist_day40_1_7000.rds")
obs2<-readRDS("../data/obsclim20CRv3-ERA5_2023/outlist_day40_7001_14000.rds")
obs3<-readRDS("../data/obsclim20CRv3-ERA5_2023/outlist_day40_14001_21000.rds")
obs4<-readRDS("../data/obsclim20CRv3-ERA5_2023/outlist_day40_21001_28000.rds")
obs5<-readRDS("../data/obsclim20CRv3-ERA5_2023/outlist_day40_28001_35000.rds")
obs6<-readRDS("../data/obsclim20CRv3-ERA5_2023/outlist_day40_35001_42000.rds")
obs7<-readRDS("../data/obsclim20CRv3-ERA5_2023/outlist_day40_42001_48503.rds")
obsall<-cbind(obs1,obs2,obs3,obs4,obs5,obs6,obs7)
str(obsall)
#obsweimean<-apply(obsall*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimean<-apply(obsall*matrix(rep(simdat$repha,length(obsall[,1])),nrow = length(obsall[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

obsCRv3_W5E5_1<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_1_7000.rds")
obsCRv3_W5E5_2<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
obsCRv3_W5E5_3<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
obsCRv3_W5E5_4<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
obsCRv3_W5E5_5<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
obsCRv3_W5E5_6<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
obsCRv3_W5E5_7<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
obsallCRv3_W5E5<-cbind(obsCRv3_W5E5_1,obsCRv3_W5E5_2,obsCRv3_W5E5_3,obsCRv3_W5E5_4,obsCRv3_W5E5_5,obsCRv3_W5E5_6,obsCRv3_W5E5_7)
str(obsallCRv3_W5E5)
#obsweimeanCRv3_W5E5<-apply(obsallCRv3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimeanCRv3_W5E5<-apply(obsallCRv3_W5E5*matrix(rep(simdat$repha,length(obsallCRv3_W5E5[,1])),nrow = length(obsallCRv3_W5E5[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

obsCRv3_1<-readRDS("../data/obsclim20CRv3/outlist_day40_1_7000.rds")
obsCRv3_2<-readRDS("../data/obsclim20CRv3/outlist_day40_7001_14000.rds")
obsCRv3_3<-readRDS("../data/obsclim20CRv3/outlist_day40_14001_21000.rds")
obsCRv3_4<-readRDS("../data/obsclim20CRv3/outlist_day40_21001_28000.rds")
obsCRv3_5<-readRDS("../data/obsclim20CRv3/outlist_day40_28001_35000.rds")
obsCRv3_6<-readRDS("../data/obsclim20CRv3/outlist_day40_35001_42000.rds")
obsCRv3_7<-readRDS("../data/obsclim20CRv3/outlist_day40_42001_48503.rds")
obsallCRv3<-cbind(obsCRv3_1,obsCRv3_2,obsCRv3_3,obsCRv3_4,obsCRv3_5,obsCRv3_6,obsCRv3_7)
str(obsallCRv3)
#obsweimeanCRv3<-apply(obsallCRv3*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimeanCRv3<-apply(obsallCRv3*matrix(rep(simdat$repha,length(obsallCRv3[,1])),nrow = length(obsallCRv3[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

obsGSWP3_W5E5_1<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_1_7000.rds")
obsGSWP3_W5E5_2<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
obsGSWP3_W5E5_3<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
obsGSWP3_W5E5_4<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
obsGSWP3_W5E5_5<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
obsGSWP3_W5E5_6<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
obsGSWP3_W5E5_7<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
obsallGSWP3_W5E5<-cbind(obsGSWP3_W5E5_1,obsGSWP3_W5E5_2,obsGSWP3_W5E5_3,obsGSWP3_W5E5_4,obsGSWP3_W5E5_5,obsGSWP3_W5E5_6,obsGSWP3_W5E5_7)
str(obsallGSWP3_W5E5)
#obsweimeanGSWP3_W5E5<-apply(obsallGSWP3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimeanGSWP3_W5E5<-apply(obsallGSWP3_W5E5*matrix(rep(simdat$repha,length(obsallGSWP3_W5E5[,1])),nrow = length(obsallGSWP3_W5E5[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

#loading DWD days (number days below 40% NFK)bwi3run/outlist_dwd6122_day40_",quv[i],".rds"
dwd1<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_1_7000.rds")
dwd2<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_7001_14000.rds")
dwd3<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_14001_21000.rds")
dwd4<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_21001_28000.rds")
dwd5<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_28001_35000.rds")
dwd6<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_35001_42000.rds")
dwd7<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_42001_48503.rds")
str(dwd1)
dwdall<-cbind(dwd1,dwd2,dwd3,dwd4,dwd5,dwd6,dwd7)
str(dwdall)

#dwdweimean<-apply(dwdall*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
dwdweimean<-apply(dwdall*matrix(rep(simdat$repha,length(dwdall[,1])),nrow = length(dwdall[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)



#loading DWD till 2023
dwd231<-readRDS("../data/dwd6123_bwi3/outlist_day40_1_7000.rds")
dwd232<-readRDS("../data/dwd6123_bwi3/outlist_day40_7001_14000.rds")
dwd233<-readRDS("../data/dwd6123_bwi3/outlist_day40_14001_21000.rds")
dwd234<-readRDS("../data/dwd6123_bwi3/outlist_day40_21001_28000.rds")
dwd235<-readRDS("../data/dwd6123_bwi3/outlist_day40_28001_35000.rds")
dwd236<-readRDS("../data/dwd6123_bwi3/outlist_day40_35001_42000.rds")
dwd237<-readRDS("../data/dwd6123_bwi3/outlist_day40_42001_48503.rds")
dwd23all<-cbind(dwd231,dwd232,dwd233,dwd234,dwd235,dwd236,dwd237)


#dwdweimean<-apply(dwdall*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
dwdweimean_23<-apply(dwd23all*matrix(rep(simdat$repha,length(dwd23all[,1])),nrow = length(dwd23all[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)


#############################################################################################################################
# make dfs with timeseries

# obsclim
obsclim_time <- data.frame(obsweimean,c(obsweimeanCRv3_W5E5,NA,NA,NA,NA),c(obsweimeanGSWP3_W5E5,NA,NA,NA,NA),
      c(obsweimeanCRv3,NA,NA,NA,NA,NA,NA,NA,NA))
colnames(obsclim_time) <- c('obs-CRv3_ERA5', 'obs-CRv3_W5E5','obs-GSWP3_W5E5','obs-CRv3')
obsclim_time$maximum <- apply(obsclim_time, 1, max, na.rm=TRUE)
obsclim_time$minimum <- apply(obsclim_time, 1, min, na.rm=TRUE)

# counterclim
counterclim_time <- data.frame(cfweimean,c(cfweimeanCRv3_W5E5,NA,NA,NA,NA),c(cfweimeanGSWP3_W5E5,NA,NA,NA,NA),
                          c(cfweimeanCRv3,NA,NA,NA,NA,NA,NA,NA,NA))
colnames(counterclim_time) <- c('cf-CRv3_ERA5', 'cf-CRv3_W5E5','cf-GSWP3_W5E5','cf-CRv3')
counterclim_time$maximum <- apply(counterclim_time, 1, max, na.rm=TRUE)
counterclim_time$minimum <- apply(counterclim_time, 1, min, na.rm=TRUE)

# dwd
dwd_data <- cbind(1961:2022,dwdweimean)
colnames(dwd_data) <- c('year', 'dwd')

# dwd 2023
dwd_data_23 <- cbind(1961:2023,dwdweimean_23)
colnames(dwd_data_23) <- c('year', 'dwd')


# attribution
attribution_data <- obsclim_time - counterclim_time
attribution_data <- subset(attribution_data, select = -c(maximum, minimum))
attribution_data$maximum <- apply(attribution_data, 1, max, na.rm=TRUE)
attribution_data$minimum <- apply(attribution_data, 1, min, na.rm=TRUE)
attribution_data$avg <- apply(attribution_data, 1, mean, na.rm=TRUE)

attribution_data$max_runmean <- runmean(attribution_data$maximum, 5)
attribution_data$min_runmean <- runmean(attribution_data$minimum, 5)
attribution_data$runmean <- runmean(attribution_data$avg, 5)


#write.table(obsclim_data, "obsclim.txt", quote=FALSE, row.names = FALSE, sep=",")
#write.table(counterclim_data, "counterclim.txt", quote=FALSE, row.names = FALSE, sep=",")
#write.table(dwd_data, "dwd.txt", quote=FALSE, row.names = FALSE, sep=",")

####

# remove not needed data

rm(cf1,cf2,cf3,cf4,cf5,cf6,cf7)
rm(cfCRv3_W5E5_1,cfCRv3_W5E5_2,cfCRv3_W5E5_3,cfCRv3_W5E5_4,cfCRv3_W5E5_5,cfCRv3_W5E5_6,cfCRv3_W5E5_7)
rm(cfCRv3_1,cfCRv3_2,cfCRv3_3,cfCRv3_4,cfCRv3_5,cfCRv3_6,cfCRv3_7)
rm(cfGSWP3_W5E5_1,cfGSWP3_W5E5_2,cfGSWP3_W5E5_3,cfGSWP3_W5E5_4,cfGSWP3_W5E5_5,cfGSWP3_W5E5_6,cfGSWP3_W5E5_7)


rm(obs1,obs2,obs3,obs4,obs5,obs6,obs7)
rm(obsCRv3_W5E5_1,obsCRv3_W5E5_2,obsCRv3_W5E5_3,obsCRv3_W5E5_4,obsCRv3_W5E5_5,obsCRv3_W5E5_6,obsCRv3_W5E5_7)
rm(obsCRv3_1,obsCRv3_2,obsCRv3_3,obsCRv3_4,obsCRv3_5,obsCRv3_6,obsCRv3_7)
rm(obsGSWP3_W5E5_1,obsGSWP3_W5E5_2,obsGSWP3_W5E5_3,obsGSWP3_W5E5_4,obsGSWP3_W5E5_5,obsGSWP3_W5E5_6,obsGSWP3_W5E5_7)

rm(dwd1,dwd2,dwd3,dwd4,dwd5,dwd6,dwd7)
rm(dwd231,dwd232,dwd233,dwd234,dwd235,dwd236,dwd237)

################################################################################
# Data for map obs



filelist <- list.files("../data/dwd6123_bwi3", full.names =TRUE)
filelist <- str_sort(filelist, numeric = TRUE)

files.list <- list()
for (i in 1:length(filelist)) {
  raw <- readRDS(filelist[i])
  raw <- as.data.frame(raw)
  colnames(raw) <- seq(1+7000*(i-1),length(raw)+7000*(i-1),1)
  raw <- raw[55:59,]
  means <- matrix(NA, nrow = ncol(raw), ncol = 2)
  means[,1] <- colnames(raw)
  means[,2]  <- colMeans(raw, na.rm = TRUE)
  files.list[[i]] <- means
}

files.list <- ldply(files.list)

colnames(files.list) <- c("traeck", "mean_Dpaw40")

shp_growth_area <- raster::shapefile("data/wgwb_wuchsbezirke_2011.shp")
repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
#growth_area <- read.csv("C:/Users/maxto/Desktop/Hiwi-Arbeit/drought/data/input_data/wuchsgebiete_2011.csv")
b3_ecke_raum <- read.csv("figures_recreation_max/data/input_data/b3_ecke_raum.csv") #data from NFI 

#merge repha and data 
df <- merge(files.list, repha, by.x = "traeck", by.y = "standid_bwi", all.x = TRUE)
plots <- df$standid_old
b3_ecke_raum <- subset(b3_ecke_raum, select = c(Tnr, Enr, Wb))
b3_ecke_raum$traeck <- paste0(b3_ecke_raum$Tnr, "x", b3_ecke_raum$Enr)
b3_ecke_raum$Wb <- as.integer(gsub('.{2}$', '', b3_ecke_raum$Wb))
b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)

#merge df with traeck_wb 
df <- merge(df, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
df <- subset(df, standid_old %in% plots)
df$mean_Dpaw40 <- as.numeric(df$mean_Dpaw40)

#build weighted mean for each forest growing area 
df <- df %>% 
  group_by(Wb) %>%
  dplyr::summarize(mean_Dpaw40 = weighted.mean(mean_Dpaw40, repha, na.rm = TRUE))

shp_growth_area_merged_obs <- terra::merge(shp_growth_area, df, by.x = "wg_bu", by.y = "Wb") 

#####################################################################
# Data for map attribution
models <- c("20CRv3", "20CRv3-ERA5", "20CRv3-W5E5", "GSWP3-W5E5")
#models <- c("20CRv3-ERA5", "20CRv3-W5E5", "GSWP3-W5E5")


#obsclim 
obsclim_data <- list()

for (m in 1:length(models)) {
  
  obsclim_list <- list.files(paste0("../data/obsclim", models[m]), full.names =TRUE)
  obsclim_list <- str_sort(obsclim_list, numeric = TRUE)
  
  files.list <- list()
  
  for (i in 1:length(obsclim_list)) {
    raw <- as.data.frame(readRDS(obsclim_list[i]))
    subset_raw <- raw[115:119,] # to get average over 2015-2019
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


#counterclim
counterclim_data <- list()
for (m in 1:length(models)) {
  counterclim_list <- list.files(paste0("../data/counterclim", models[m]), full.names =TRUE)
  counterclim_list <- str_sort(counterclim_list, numeric = TRUE)
  files.list <- list()
  for (i in 1:length(counterclim_list)) {
    raw <- as.data.frame(readRDS(counterclim_list[i]))
    subset_raw <- raw[115:119,] # to get average over 2015-2019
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

# Attribution
obscount_data <- merge(obsclim_mean, counterclim_mean, by = "names")
colnames(obscount_data) <- c("names", 'obsclim','countclim')
obscount_data$diff <- obscount_data$obsclim - obscount_data$countclim

#merge repha and data 
df <- merge(obscount_data, repha, by.x = "names", by.y = "standid_bwi", all.x = TRUE)
plots <- df$standid_old

b3_ecke_raum <- read.csv("figures_recreation_max/data/input_data/b3_ecke_raum.csv") #data from NFI 
b3_ecke_raum <- subset(b3_ecke_raum, select = c(Tnr, Enr, Wb))
b3_ecke_raum$traeck <- paste0(b3_ecke_raum$Tnr, "x", b3_ecke_raum$Enr)
b3_ecke_raum$Wb <- gsub('.{2}$', '', b3_ecke_raum$Wb)
b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)

#merge df with traeck_wb 
df <- merge(df, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
df <- subset(df, standid_old %in% plots)
df$diff <- as.numeric(df$diff)

#build weighted mean for each forest growing area 
df <- df %>% 
  group_by(Wb) %>%
  dplyr::summarize(diff = weighted.mean(diff, repha, na.rm = TRUE))

shp_growth_area_merged_att <- merge(shp_growth_area, df, by.x = "wg_bu", by.y = "Wb") 
shp_growth_area_mergeddata_att <- sf::st_as_sf(shp_growth_area_merged_att)



#################################################################################################################################
### Make figure 1

x_axis <- 1901:2023

png("figures_timeseries/timeseries_range.png",width=20,height=10,res=300,pointsize=11,units="cm")
par(mar=c(3,5,0.25,0))
plot(1901:2023,1901:2023,type="n",ylim=c(0,160),xlab="",ylab=expression(paste(italic(D[paw40])," [",days %*% year^-1,"]")),axes=F)
axis(1)
axis(2)

#lines(x_axis,obsclim_data$maximum,lwd=1.5,col='darkred')
#lines(x_axis,obsclim_data$minimum,lwd=1.5,col='darkred',lty=2)
polygon(c(x_axis, rev(x_axis)), c(counterclim_time$maximum, rev(counterclim_time$minimum)),lty=0,density = -1,col = col2alpha(mycols['lightblue'], 0.5))
polygon(c(x_axis, rev(x_axis)), c(obsclim_time$maximum, rev(obsclim_time$minimum)),lty=0,col = col2alpha(mycols['darkblue'], 0.5))
#polygon(x_axis,pmin(obsclim_data$maximum,obsclim_data$minimum),col="gray")

#polygon(c(x_axis, rev(x_axis)), c(obsclim_data$minimum, rev(counterclim_data$maximum)),col = "grey",lty=0)

#lines(x_axis,obsclim_data$maximum,lwd=1.5,col='darkgreen')
#lines(x_axis,obsclim_data$minimum,lwd=1.5,col='darkgreen')

#lines(x_axis,counterclim_data$maximum,lwd=1,col='darkblue')
#lines(x_axis,counterclim_data$minimum,lwd=1,col='darkblue')

#lines(1961:2022,dwdweimean,lwd=1.5,col="black",lty=2)
lines(1961:2023,dwdweimean_23,lwd=1.5,col="black",lty=2)

abline(v=c(2018),lty=2)
points(c(2018),dwd_data[which(1961:2021 %in% c(2018)),2],pch=19,col=mycols["orange"])
abline(v=c(2003),lty=2)
points(c(2003),dwd_data[which(1961:2021 %in% c(2003)),2],pch=19,col=mycols["orange"])
abline(v=c(1976),lty=2)
points(c(1976),dwd_data[which(1961:2021 %in% c(1976)),2],pch=19,col=mycols["orange"])

legend(1900,150,c("range obsclim","range counterclim","obs-DWD"),pch=c(15,15,NA),
        col=c(col2alpha(mycols['darkblue'], 0.5),col2alpha(mycols['lightblue'], 0.5),"black"),lty=c(NA,NA,2,2),lwd = c(NA,NA,2,2),bty="n",pt.cex = 2,cex=0.8)

dev.off()


### Make figure 2 - attribution

png("figures_timeseries/timeseries_attribution.png",width=20,height=10,res=300,pointsize=11,units="cm")
par(mar=c(3,5,0.25,0))
plot(1901:2022,1901:2022,type="n",ylim=c(0,30),xlab="",ylab=expression(paste("Attributed ",italic(D[paw40])," [",days %*% year^-1,"]")),axes=F)
axis(1)
axis(2)

lines(x_axis[1:123],attribution_data$avg[1:123],lwd=0.5,col='grey50')
polygon(c(x_axis, rev(x_axis)), c(attribution_data$max_runmean, rev(attribution_data$min_runmean)),lty=0,col = col2alpha(mycols['green'], 0.5))
lines(x_axis,attribution_data$runmean,lwd=1.0,col='black',lty=2)
#lines(x_axis[1:119],attribution_data$avg[1:119],lwd=0.5,col='grey50')

lines(x_axis,rep(attribution_data$runmean[which(1901:2023 %in% c(2018))], 123),lty=2)
abline(v=c(2018),lty=2)
points(c(2018),attribution_data$runmean[which(1901:2023 %in% c(2018))],pch=19,col=mycols["orange"])
text(2018,25,"2018",pos=2,cex=0.9)
text(1905,18.5,"18 days",pos=3,cex=0.9)


lines(x_axis,rep(attribution_data$runmean[which(1901:2023 %in% c(2003))], 123),lty=2)
abline(v=c(2003),lty=2)
points(c(2003),attribution_data$runmean[which(1901:2023 %in% c(2003))],pch=19,col=mycols["orange"])
text(2003,25,"2003",pos=2,cex=0.9)
text(1905,11,"10 days",pos=3,cex=0.9) #was 11, why is it now 10?


lines(x_axis,rep(attribution_data$runmean[which(1901:2023 %in% c(1976))], 123),lty=2)
abline(v=c(1976),lty=2)
points(c(1976),attribution_data$runmean[which(1901:2023 %in% c(1976))],pch=19,col=mycols["orange"])
text(1976,25,"1976",pos=2,cex=0.9)
text(1905,4.5,"4 days",pos=3,cex=0.9)


legend(1900,30,c("range obsclim-counterclim","5-year running mean","annual mean"),pch=c(15,NA,NA),
       col=c(col2alpha(mycols['green'], 0.5),"black","grey50"),lty=c(NA,2,1),lwd = c(NA,2,2),bty="n",pt.cex = 2,cex=0.8)

dev.off()

####################################
## Figure 1 - first only timeseries

x_axis <- 1901:2023

#png("figures_timeseries/figure1_complete.png",width=20,height=15,res=300,pointsize=11,units="cm")
#par(mar=c(1,5,0.25,0),mfrow = c(2, 2))
par(mar=c(4.6,5,0.25,0))
#par(mfrow = c(2, 1), shareX = TRUE)
plot(1901:2023,1901:2023,type="n",ylim=c(0,160),xlab="",ylab=expression(paste(italic(D[paw40])," [",days %*% year^-1,"]")),axes=F,xaxt='n')
#axis(1, labels = F)
axis(2)

polygon(c(x_axis, rev(x_axis)), c(counterclim_time$maximum, rev(counterclim_time$minimum)),lty=0,density = -1,col = col2alpha(mycols['lightblue'], 0.5))
polygon(c(x_axis, rev(x_axis)), c(obsclim_time$maximum, rev(obsclim_time$minimum)),lty=0,col = col2alpha(mycols['darkblue'], 0.5))
#lines(1961:2022,dwdweimean,lwd=1.5,col="black",lty=2)
lines(1961:2023,dwdweimean_23,lwd=1.5,col="black",lty=2)

abline(v=c(2018),lty=2)
text(2018,147,"2018",pos=2,cex=0.9)
points(c(2018),dwd_data[which(1961:2021 %in% c(2018)),2],pch=19,col=mycols["orange"])
abline(v=c(2003),lty=2)
text(2003,147,"2003",pos=2,cex=0.9)
points(c(2003),dwd_data[which(1961:2021 %in% c(2003)),2],pch=19,col=mycols["orange"])
abline(v=c(1976),lty=2)
text(1976,147,"1976",pos=2,cex=0.9)
points(c(1976),dwd_data[which(1961:2021 %in% c(1976)),2],pch=19,col=mycols["orange"])

legend(1900,150,c("range obsclim","range counterclim","obs-DWD"),pch=c(15,15,NA),
       col=c(col2alpha(mycols['darkblue'], 0.5),col2alpha(mycols['lightblue'], 0.5),"black"),lty=c(NA,NA,2),lwd = c(NA,NA,2),bty="n",pt.cex = 2,cex=0.8)
p1 <- recordPlot()

# panel 2
par(mar=c(3,5,0,0))
plot(1901:2023,1901:2023,type="n",ylim=c(0,30),xlab="",ylab=expression(paste("Attributed ",italic(D[paw40])," [",days %*% year^-1,"]")),axes=F,tck = 0.5)
axis(1)
axis(2)

lines(x_axis[1:123],attribution_data$avg[1:123],lwd=0.5,col='grey50')
polygon(c(x_axis, rev(x_axis)), c(attribution_data$max_runmean, rev(attribution_data$min_runmean)),lty=0,col = col2alpha(mycols['green'], 0.5))
lines(x_axis,attribution_data$runmean,lwd=1.0,col='black',lty=2)
#lines(x_axis[1:119],attribution_data$avg[1:119],lwd=0.5,col='grey50')

lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(2018))], 123),lty=2)
abline(v=c(2018),lty=2)
points(c(2018),attribution_data$avg[which(1901:2023 %in% c(2018))],pch=19,col=mycols["orange"])
#text(2018,25,"2018",pos=2,cex=0.9)
text(1905,17.5,"17 days",pos=3,cex=0.9)

lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(2003))], 123),lty=2)
abline(v=c(2003),lty=2)
points(c(2003),attribution_data$avg[which(1901:2023 %in% c(2003))],pch=19,col=mycols["orange"])
#text(2003,25,"2003",pos=2,cex=0.9)
text(1905,14.5,"14 days",pos=3,cex=0.9) #was 11, why is it now 10?

lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(1976))], 123),lty=2)
abline(v=c(1976),lty=2)
points(c(1976),attribution_data$avg[which(1901:2023 %in% c(1976))],pch=19,col=mycols["orange"])
#text(1976,25,"1976",pos=2,cex=0.9)
text(1905,6.5,"6 days",pos=3,cex=0.9)

legend(1900,30,c("range obsclim-counterclim","5-year running mean","annual mean"),pch=c(15,NA,NA),
       col=c(col2alpha(mycols['green'], 0.5),"black","grey50"),lty=c(NA,2,1),lwd = c(NA,2,2),bty="n",pt.cex = 2,cex=0.8)
p2 <- recordPlot()  


#panel 3


shp_growth_area_merged_obs@data$id <- rownames(shp_growth_area_merged_obs@data)
shp_growth_area_mergeddata_obs <- sf::st_as_sf(shp_growth_area_merged_obs)


#colours_for_plot <- c("#141899","#9ECCF2","#E09282","#B31310")

#"#B31310"


#colours_for_plot <- c("#fee5d9", "#fcbba1", "#fc9272", "#fb6a4a", "#ef3b2c", "#cb181d", "#99000d")
colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")


p3 <- ggplot(shp_growth_area_mergeddata_obs) +
  geom_sf(aes(fill = mean_Dpaw40)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 120),
                    n.breaks = 5, 
                    #name = expression(paste(italic(D[paw40])," [",days %*% year^-1,"]"))) +
                    name = expression(paste(atop(italic(D[paw40]),"\n[days/year]")))) +
  theme_classic(base_size = 2) + 
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        #legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        #legend.spacing.y = unit(1, "cm"), 
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 2,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  

# Panel 4
#colours_for_plot <- c("#FAFAFA", "#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")

p4 <- ggplot(data = shp_growth_area_mergeddata_att)+
  geom_sf(aes(fill = diff), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 40), 
                    n.breaks = 7, 
                    name = expression(paste(atop("Attributed ", italic(D[paw40]),"\n[days/year]")))) +
  theme_classic(base_size = 2) + 
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank())


png("figures_timeseries/figure1_complete.png",width=30,height=20,units="cm",res=300)
plot_grid(p1, p3, p2, p4,
          labels = 'AUTO',
          hjust = 0, vjust = 1, rel_widths = c(1.3,0.7,1.3,0.7))
dev.off()

#upper_row <- plot_grid(p1, p3, labels = c("A", "B"), rel_widths=c(1.3, 0.7))
#lower_row <- plot_grid(p2, p4, labels = c("C", "D"), rel_widths=c(1.3, 0.7))

#png("figures_timeseries/figure1_complete2.png",width=30,height=20,units="cm",res=300)
#plot_grid(upper_row, lower_row, nrow=2)
#dev.off()
