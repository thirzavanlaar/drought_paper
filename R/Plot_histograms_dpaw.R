library(dplyr)
library(ggplot2)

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

gf_pine <- wehamdata %>% filter(Ba3<30 & Ba3>=20) %>% group_by(id) %>%
  summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))

# make one df
gf_new <- left_join(gfAL  %>% rename(area_total=area) , gf_nadel %>% rename(area_nadel=area), join_by(id))
gf_new <- left_join(gf_new, gf_spruce %>% rename(area_spruce=area), join_by(id))
gf_new <- left_join(gf_new, gf_pine %>% rename(area_pine=area), join_by(id))

gf_new$area_nadel[is.na(gf_new$area_nadel)] <- 0.0
gf_new$area_spruce[is.na(gf_new$area_spruce)] <- 0.0
gf_new$area_pine[is.na(gf_new$area_pine)] <- 0.0

gf_new$proportion_nadel <- gf_new$area_nadel / gf_new$area_total
gf_new$proportion_spruce <- gf_new$area_spruce / gf_new$area_total
gf_new$proportion_pine <- gf_new$area_pine / gf_new$area_total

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

#######
# some first analysis of nr of drought days

df_all_nadel <- df_for_selection[df_for_selection$proportion_nadel>0.5,]

df_spruce_selection <- df_for_selection[df_for_selection$elevation<=600,]
df_spruce_selection <- df_spruce_selection[df_spruce_selection$proportion_spruce>0.5,]
#df_spruce_selection <- df_spruce_selection[df_spruce_selection$rootNFK>90,] # is nfk the same as maximal nutzbare Bodenwasserspeicherkapazität?
df_spruce_selection <- df_spruce_selection[!is.na(df_spruce_selection$repha),]

total_area_spruce_plots <- sum(df_spruce_selection$repha, na.rm=TRUE) 


df_pine <- df_for_selection[df_for_selection$proportion_pine>0.5,]


phist <- ggplot(df_spruce_selection, aes(x=dpaw,color='Spruce')) + geom_histogram(fill="darkblue", alpha=0.5, position="identity") +
  geom_histogram(data=df_all_nadel, aes(x=dpaw, color='All needle'), fill="lightblue", alpha=0.5, position="identity") +
  geom_histogram(data=df_pine, aes(x=dpaw, color='Pine'), fill="black", alpha=0.5, position="identity") +
  scale_color_manual(name='',
                     breaks=c('All needle', 'Spruce', 'Pine'),
                     values=c('All needle'='lightblue', 'Spruce'='darkblue', 'Pine'='black'))
ggsave("_targets/user/figures/histograms_dpaw40.png", phist)


phist <- ggplot(df_spruce_selection, aes(x=rootNFK,color='Spruce')) + geom_histogram(fill="darkblue", alpha=0.5, position="identity") +
  geom_histogram(data=df_all_nadel, aes(x=rootNFK, color='All needle'), fill="lightblue", alpha=0.5, position="identity") +
  geom_histogram(data=df_pine, aes(x=rootNFK, color='Pine'), fill="black", alpha=0.5, position="identity") +
  scale_color_manual(name='',
                     breaks=c('All needle', 'Spruce', 'Pine'),
                     values=c('All needle'='lightblue', 'Spruce'='darkblue', 'Pine'='black'))
ggsave("_targets/user/figures/histograms_nfk.png", phist)


phist

